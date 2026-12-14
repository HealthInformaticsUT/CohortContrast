"""Authenticated, process-shared RAM for unsaved Viewer edits.

Dash workers are separate processes. A loopback manager in the Viewer process
owns edits; neither pickle files nor the disposable disk cache store them.
Closing that process discards unsaved edits.
"""
import atexit
from contextlib import contextmanager
import json
from multiprocessing.managers import BaseManager
import os
import secrets
import threading
import time
import uuid

_ENV = 'CONTRAST_VIEWER_WORKING_MEMORY'
_guard = threading.Lock()
_client = None
_server = None


class _Store:
    def __init__(self):
        self.values = {}
        self.condition = threading.Condition()
        self.owner = None
        self.until = 0

    def _wait(self, token):
        while self.owner and self.owner != token:
            remaining = self.until - time.monotonic()
            if remaining <= 0:
                self.owner = None
                self.condition.notify_all()
                break
            self.condition.wait(min(remaining, 1))
        if token:
            if self.owner != token:
                raise RuntimeError('The working-memory transaction expired; retry the action.')
            self.until = time.monotonic() + 15

    def acquire(self, token):
        with self.condition:
            self._wait(None)
            self.owner, self.until = token, time.monotonic() + 15

    def release(self, token):
        with self.condition:
            if self.owner == token:
                self.owner = None
                self.condition.notify_all()

    def get(self, key, default=None, token=None):
        with self.condition:
            self._wait(token)
            entry = self.values.get(key)
            if entry is None:
                return default
            value, expiry = entry
            if expiry is not None and expiry < time.time():
                self.values.pop(key, None)
                return default
            return value

    def set(self, key, value, expire=None, token=None):
        with self.condition:
            self._wait(token)
            self.values[key] = (value, None if expire is None else time.time() + expire)
            return True

    def delete(self, key, token=None):
        with self.condition:
            self._wait(token)
            return self.values.pop(key, None) is not None

    def keys(self, token=None):
        with self.condition:
            self._wait(token)
            return list(self.values)


_store = _Store()


def _owned_store():
    return _store


class _Manager(BaseManager):
    pass


_Manager.register('store', callable=_owned_store,
                  exposed=('acquire', 'release', 'get', 'set', 'delete', 'keys'))


def _connection():
    global _client, _server
    with _guard:
        if _client is not None:
            return _client
        descriptor = os.environ.get(_ENV)
        if descriptor:
            value = json.loads(descriptor)
            manager = _Manager(address=('127.0.0.1', int(value['port'])),
                               authkey=bytes.fromhex(value['token']))
            try:
                manager.connect()
            except (OSError, EOFError) as error:
                raise RuntimeError('The Viewer working session ended. Unsaved edits are unavailable; reopen the source study.') from error
        else:
            token = secrets.token_bytes(32)
            manager = _Manager(address=('127.0.0.1', 0), authkey=token)
            _server = manager.get_server()
            thread = threading.Thread(target=_server.serve_forever,
                                      name='CohortContrast working memory', daemon=True)
            thread.start()
            os.environ[_ENV] = json.dumps(dict(port=_server.address[1], token=token.hex()))
            manager = _Manager(address=_server.address, authkey=token)
            manager.connect()
        _client = manager.store()
        return _client


class MemoryCache:
    """The small subset of Cache used by the session registry, with RAM only."""
    def __init__(self, namespace):
        self.namespace = str(namespace)
        self.local = threading.local()
        _connection()

    eviction_policy = 'none'
    cull_limit = 0

    @property
    def directory(self):
        return self.namespace

    def __getstate__(self):
        return {'namespace':self.namespace}

    def __setstate__(self,state):
        self.__init__(state['namespace'])

    def _key(self, key):
        return (self.namespace, key)

    def get(self, key, default=None):
        return _connection().get(self._key(key), default, getattr(self.local, 'token', None))

    def set(self, key, value, expire=None):
        return _connection().set(self._key(key), value, expire, getattr(self.local, 'token', None))

    def delete(self, key):
        return _connection().delete(self._key(key), getattr(self.local, 'token', None))

    def iterkeys(self):
        return [key for namespace, key in _connection().keys(getattr(self.local, 'token', None))
                if namespace == self.namespace]

    @contextmanager
    def transact(self):
        if getattr(self.local, 'token', None):
            yield
            return
        token = uuid.uuid4().hex
        _connection().acquire(token)
        self.local.token = token
        try:
            yield
        finally:
            self.local.token = None
            _connection().release(token)

    def close(self):
        # A callback closes its handle, never another worker's live session.
        pass


def _shutdown():
    if _server is not None and hasattr(_server, 'stop_event'):
        _server.stop_event.set()


atexit.register(_shutdown)
