"""Start fresh Dash workers and keep callback results in shared RAM.

Only this viewer manager uses spawn; other multiprocess users retain their
configured start method. Result, progress and cancellation follow Dash itself.
"""
import uuid

import diskcache
from dash import DiskcacheManager
from multiprocess import get_context


class MemoryBackgroundCache(diskcache.Cache):
    """The Dash cache protocol, without opening a SQLite database or value files.

    Dash checks for a Cache instance. Its manager uses only these operations;
    subclassing satisfies that check without running the disk-backed initializer.
    Spawn serializes the namespace, never the broker proxy or thread-local state.
    """
    def __init__(self, namespace=None):
        from data.working_memory import MemoryCache
        self.namespace = namespace or "dash-background-" + uuid.uuid4().hex
        self.memory = MemoryCache(self.namespace)

    def __getstate__(self):
        return {"namespace": self.namespace}

    def __setstate__(self, state):
        self.__init__(state["namespace"])

    def get(self, key, default=None):
        # A default sentinel must stay in the calling process: Dash tests its
        # identity, which a remote roundtrip would otherwise change.
        entry = self.memory.get(key)
        return entry[0] if entry is not None else default

    def set(self, key, value, expire=None):
        return self.memory.set(key, (value,), expire=expire)

    def delete(self, key):
        return self.memory.delete(key)

    def touch(self, key, expire=None):
        with self.memory.transact():
            entry = self.memory.get(key)
            return self.memory.set(key, entry, expire=expire) if entry is not None else False

    def transact(self):
        return self.memory.transact()

    def close(self):
        self.memory.close()

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.close()


class SpawnDiskcacheManager(DiskcacheManager):
    def __init__(self, cache=None, cache_by=None, expire=None):
        super().__init__(MemoryBackgroundCache() if cache is None else cache,
                         cache_by=cache_by, expire=expire)

    def call_job_fn(self, key, job_fn, args, context):
        process = get_context('spawn').Process(
            target=job_fn, args=(key, self._make_progress_key(key), args, context))
        process.start()
        return process.pid
