"""
Data caching utilities for ContrastViewer.

Provides centralized data loading with multi-level caching:
1. In-memory cache (fastest, process-local)
2. Disk cache (shared across background callback processes)
3. File system (fallback, loads from parquet files)

This solves the problem where background callbacks run in separate processes
and cannot share the in-memory `loaded_parquet_data` dictionary.
"""

from pathlib import Path
from typing import Dict, Optional
import logging
from collections import OrderedDict
import hashlib
import os
from functools import wraps
import threading
from weakref import WeakValueDictionary

import pandas as pd
import diskcache

from data.loader import load_parquet_files, load_clustering_file
from data.comparisons import resolve_study_path

logger = logging.getLogger('ContrastViewer.cache')

# Global in-memory cache (process-local, fastest)
_in_memory_cache: Dict[str, Dict[str, pd.DataFrame]] = {}
_in_memory_signatures: Dict[str, str] = {}

# Disk cache instance (shared across processes)
_disk_cache: Optional[diskcache.Cache] = None

# Cache key version for forward-compatible key migrations.
_CACHE_KEY_VERSION = "v5-occurrence-identity"
_load_locks_guard = threading.Lock()
_load_locks = WeakValueDictionary()


# Process-local ownership only; payload values are never transformed.
_PROCESS_CACHE_LIMIT_ENV = 'CONTRAST_VIEWER_PROCESS_CACHE_VIEWS'
_process_cache_lock = threading.RLock()
_process_view_lru = OrderedDict()
_complete_memory_views = set()
_process_mirrors = WeakValueDictionary()
_ABSENT = object()


def _process_cache_capacity():
    value = os.environ.get(_PROCESS_CACHE_LIMIT_ENV, '1').strip()
    if not value.isascii() or not value.isdecimal() or int(value) < 1:
        raise ValueError(f'{_PROCESS_CACHE_LIMIT_ENV} must be a positive integer.')
    return int(value)


def _clustering_only_payload(payload):
    return (isinstance(payload, dict) and any(str(key).startswith('clustering_k') for key in payload)
            and not any(key in payload for key in ('data_patients', 'data_initial', 'data_features',
                'concept_summaries', 'ordinal_summaries', 'data_features_summary')))


def _drop_memory_view(key):
    # Caller holds the short metadata lock. No payload object is mutated.
    _in_memory_cache.pop(key, None)
    _in_memory_signatures.pop(key, None)
    _complete_memory_views.discard(key)
    _process_view_lru.pop(key, None)
    for mirror in list(_process_mirrors.values()):
        for selected in list(dict.keys(mirror)):
            if mirror._memory_key(selected) == key:
                dict.pop(mirror, selected, None)


def _touch_memory_view(key, limit):
    _process_view_lru.pop(key, None)
    _process_view_lru[key] = None
    while len(_process_view_lru) > limit:
        _drop_memory_view(next(iter(_process_view_lru)))


def _remember_full_memory_view(key, payload, signature):
    if _clustering_only_payload(payload):
        return False
    limit = _process_cache_capacity()
    with _process_cache_lock:
        previous = _in_memory_cache.get(key, _ABSENT)
        if previous is not _ABSENT and previous is not payload:
            _drop_memory_view(key)
        _in_memory_cache[key] = payload
        if signature is None:
            _in_memory_signatures.pop(key, None)
        else:
            _in_memory_signatures[key] = signature
        _complete_memory_views.add(key)
        _touch_memory_view(key, limit)
    return True


def _complete_memory_view(key, signature):
    with _process_cache_lock:
        payload = _in_memory_cache.get(key, _ABSENT)
        if payload is not _ABSENT:
            if (key in _complete_memory_views and _in_memory_signatures.get(key) == signature
                    and not _clustering_only_payload(payload)):
                _touch_memory_view(key, _process_cache_capacity())
                return payload
            _drop_memory_view(key)
    return None


def _attach_clustering_memory_view(key, signature, name, frame):
    # A standalone clustering read must not create an apparently full study.
    with _process_cache_lock:
        payload = _in_memory_cache.get(key)
        if key in _complete_memory_views and _in_memory_signatures.get(key) == signature and payload is not None:
            payload[name] = frame
            _touch_memory_view(key, _process_cache_capacity())


class ProcessViewMirror(dict):
    """Dict-compatible, best-effort mirror of currently admitted full views."""
    def __init__(self, data_dir):
        super().__init__()
        _process_cache_capacity()
        self._namespace = _compute_data_dir_namespace(data_dir)
        with _process_cache_lock:
            _process_mirrors[id(self)] = self

    def _memory_key(self, selected):
        return f'{self._namespace}:{selected}'

    def __setitem__(self, selected, payload):
        key = self._memory_key(selected)
        with _process_cache_lock:
            if _in_memory_cache.get(key, _ABSENT) is payload and key in _complete_memory_views:
                limit = _process_cache_capacity()
                dict.__setitem__(self, selected, payload)
                _touch_memory_view(key, limit)
            elif (dict.get(self, selected, _ABSENT) is not _in_memory_cache.get(key, _ABSENT)
                  or key not in _complete_memory_views):
                # Ignore stale publication without displacing a newer valid
                # mirror of the same view. Never resurrect an evicted payload.
                dict.pop(self, selected, None)

    def __getitem__(self, selected):
        key = self._memory_key(selected)
        with _process_cache_lock:
            payload = dict.__getitem__(self, selected)
            if _in_memory_cache.get(key, _ABSENT) is not payload or key not in _complete_memory_views:
                dict.pop(self, selected, None)
                raise KeyError(selected)
            _touch_memory_view(key, _process_cache_capacity())
            return payload

    def get(self, selected, default=None):
        try:
            return self[selected]
        except KeyError:
            return default

    def update(self, other=(), **kwargs):
        values = dict(other, **kwargs)
        for selected, payload in values.items():
            self[selected] = payload

    def setdefault(self, selected, default=None):
        try:
            return self[selected]
        except KeyError:
            self[selected] = default
            return default

    def __ior__(self, other):
        self.update(other)
        return self


def _single_flight_load(reader):
    @wraps(reader)
    def get_or_load_parquet_data(study_name, data_dir, disk_cache=None, force_reload=False):
        key = _compute_memory_key(study_name, data_dir)
        with _load_locks_guard:
            lock = _load_locks.get(key)
            if lock is None:
                lock = threading.RLock()
                _load_locks[key] = lock
        # Signature checks and forced reload decisions stay inside the lock;
        # later callers reuse exactly the existing process-local warm payload.
        with lock:
            return reader(study_name, data_dir, disk_cache, force_reload)
    return get_or_load_parquet_data


def _configured_cache_size_bytes():
    value = os.environ.get("CONTRAST_VIEWER_CACHE_SIZE_BYTES")
    if value is None:
        return 8 * 1024 ** 3
    value = value.strip()
    if (not value.isascii() or not value.isdecimal() or len(value.lstrip("0")) > 19
            or not 0 < int(value) <= 2 ** 63 - 1):
        raise ValueError("CONTRAST_VIEWER_CACHE_SIZE_BYTES must be a positive whole number of bytes (at most 2^63-1).")
    return int(value)


def initialize_disk_cache(cache_dir: str = "./cache") -> diskcache.Cache:
    """
    Initialize the disk cache for data sharing across processes.
    
    Args:
        cache_dir: Directory for disk cache
        
    Returns:
        DiskCache instance
    """
    global _disk_cache
    if _disk_cache is None:
        _disk_cache = diskcache.Cache(cache_dir, size_limit=_configured_cache_size_bytes(), cull_limit=1)
        logger.info(f"Initialized disk cache at {cache_dir}")
    return _disk_cache


def _normalize_data_dir(data_dir: Optional[Path]) -> str:
    """
    Normalize data directory into a stable absolute path string.

    Args:
        data_dir: Data directory path

    Returns:
        Absolute normalized path string
    """
    if data_dir is None:
        return "default-data-dir"
    try:
        return str(Path(data_dir).expanduser().resolve())
    except Exception:
        return str(data_dir)


def _compute_data_dir_namespace(data_dir: Optional[Path]) -> str:
    """
    Compute a short namespace hash for a data directory.

    This prevents cache collisions when the same study name exists in
    multiple directories.
    """
    normalized = _normalize_data_dir(data_dir)
    return hashlib.md5(normalized.encode()).hexdigest()[:12]


def _compute_memory_key(study_name: str, data_dir: Optional[Path]) -> str:
    """
    Compute in-memory cache key scoped by study name and data directory.
    """
    namespace = _compute_data_dir_namespace(data_dir)
    return f"{namespace}:{study_name}"


def _compute_cache_key(study_name: str, file_type: str = "all", data_dir: Optional[Path] = None) -> str:
    """
    Compute a cache key for a study's data.
    
    Args:
        study_name: Name of the study
        file_type: Type of data ("all", "clustering_k3", etc.)
        
    Returns:
        Cache key string
    """
    namespace = _compute_data_dir_namespace(data_dir)
    return f"parquet_data:{_CACHE_KEY_VERSION}:{namespace}:{study_name}:{file_type}"


def _compute_study_signature(study_folder: Path) -> str:
    """
    Compute a deterministic signature of parquet files in a study folder.

    Uses relative path, size, and nanosecond mtime to invalidate stale cache
    entries when source data changes.
    """
    parquet_files = list(study_folder.glob("*.parquet")) + list(study_folder.glob("*.json"))
    if study_folder.parent.name == "comparisons":
        root = study_folder.parent.parent
        parquet_files += [root / "comparison_manifest.json", root / "concept_log.parquet"]
        if root.parent.name == "occurrences":
            root = root.parent.parent
            parquet_files += [root / "comparison_manifest.json", root / "concept_log.parquet"]
        parquet_files += list((root / "occurrences").glob("*/comparisons/*/*.parquet"))
        parquet_files += list((root / "occurrences").glob("*/comparisons/*/*.json"))
        if (root / "target").is_dir():
            parquet_files += list((root / "target").glob("*.parquet"))
    parquet_files = sorted(parquet_files)
    hasher = hashlib.md5()
    for parquet_file in parquet_files:
        try:
            stat = parquet_file.stat()
            rel_path = str(parquet_file.resolve())
            hasher.update(str(rel_path).encode())
            hasher.update(str(stat.st_size).encode())
            hasher.update(str(stat.st_mtime_ns).encode())
            if parquet_file.suffix == ".json":
                hasher.update(parquet_file.read_bytes())
        except OSError:
            # If file disappears mid-scan, continue and let subsequent reload handle it.
            continue
    return hasher.hexdigest()


@_single_flight_load
def get_or_load_parquet_data(
    study_name: str,
    data_dir: Path,
    disk_cache: Optional[diskcache.Cache] = None,
    force_reload: bool = False
) -> Optional[Dict[str, pd.DataFrame]]:
    """
    Get parquet data from cache or load from disk.
    
    Uses a three-tier caching strategy:
    1. Check in-memory cache (fastest, process-local)
    2. Check disk cache (shared across processes, for background callbacks)
    3. Load from file system and cache
    
    Args:
        study_name: Name of the study to load
        data_dir: Base directory containing study folders
        disk_cache: Optional diskcache instance (if None, uses global)
        force_reload: If True, bypass cache and reload from disk
        
    Returns:
        Dictionary of DataFrames keyed by file type, or None if study not found
    """
    global _in_memory_cache, _in_memory_signatures, _disk_cache
    
    # Initialize disk cache if not provided
    if disk_cache is None:
        disk_cache = _disk_cache
        if disk_cache is None:
            disk_cache = initialize_disk_cache()
    
    try:
        study_folder, identity = resolve_study_path(data_dir, study_name)
    except ValueError as exc:
        logger.error("Invalid study selection: %s", exc)
        return None
    if not study_folder.exists():
        logger.warning(f"Study folder not found: {study_folder}")
        return None

    study_signature = _compute_study_signature(study_folder)
    if identity.get('memory_draft'):
        from data.study_drafts import resolve_draft, working_draft_state
        from data.incremental_mapping import apply_working_view
        alias=identity['draft_alias']
        info=resolve_draft(data_dir,alias)
        state=working_draft_state(data_dir,alias)
        from data.r_mapping import _snapshot
        if _snapshot(Path(info['source_root']))!=state['source_fingerprint']:
            raise ValueError('The source study changed after this unsaved edit. Reopen the original study.')
        working_signature=info['signature']+':'+str(state['study_revision'])
        memory_key=_compute_memory_key(study_name,data_dir)
        if not force_reload:
            remembered=_complete_memory_view(memory_key,working_signature)
            if remembered is not None:
                return remembered
        mode=identity['occurrence_mode'];name=identity['comparison']
        source_selection=info['source_study']+'/occurrences/'+mode
        if name is not None:source_selection+='/comparisons/'+name
        source=get_or_load_parquet_data(source_selection,data_dir,disk_cache,force_reload=False)
        if source is None:
            raise ValueError('The original patient view is unavailable for this working session.')
        payload=apply_working_view(source,state,info,name or 'default',mode)
        _remember_full_memory_view(memory_key,payload,working_signature)
        return payload
    memory_key = _compute_memory_key(study_name, data_dir)
    cache_key = _compute_cache_key(study_name, "all", data_dir=data_dir)
    
    # Step 1: Check in-memory cache (fastest)
    if not force_reload:
        memory_payload = _complete_memory_view(memory_key, study_signature)
        if memory_payload is not None:
            return memory_payload
    
    # Step 2: Check disk cache (shared across processes)
    if not force_reload:
        try:
            cached_data = disk_cache.get(cache_key)
            if cached_data is not None:
                cached_payload = cached_data.get("data") if isinstance(cached_data, dict) and "data" in cached_data else cached_data
                cached_signature = cached_data.get("signature") if isinstance(cached_data, dict) else None
                if cached_signature is None or cached_signature == study_signature:
                    logger.info(f"Cache hit (disk): {study_name}")
                    # Also store in in-memory cache for faster future access
                    if _remember_full_memory_view(memory_key, cached_payload, study_signature):
                        return cached_payload
                logger.info(f"Cache invalidated (disk): {study_name} (source data changed)")
        except Exception as e:
            logger.warning(f"Error reading from disk cache: {e}")
    
    # Step 3: Load from file system
    logger.info(f"Loading parquet files from disk: {study_name}")
    try:
        parquet_data = load_parquet_files(study_folder, occurrence=identity["occurrence_mode"])
        parquet_data["_source_signature"] = study_signature
        # Disk paths are private for drafts; public provenance keeps the source
        # study name while opaque aliases scope caches and callback identities.
        parquet_data["_base_study"] = identity["study"]
        if identity.get("draft_alias"):
            parquet_data["_draft_alias"] = identity["draft_alias"]
            parquet_data["_original_study_root"] = identity["source_root"]
        
        # Store in both caches
        complete = _remember_full_memory_view(memory_key, parquet_data, study_signature)
        try:
            # Store in disk cache with a reasonable expiration (24 hours)
            if complete:
                disk_cache.set(cache_key, {"data": parquet_data, "signature": study_signature}, expire=86400)
        except Exception as e:
            logger.warning(f"Error writing to disk cache: {e}")
        
        return parquet_data
    except Exception as e:
        logger.error(f"Error loading parquet files for {study_name}: {e}")
        return None


def get_or_load_clustering_file(
    study_name: str,
    data_dir: Path,
    k_value: int,
    file_type: str = "summary",
    disk_cache: Optional[diskcache.Cache] = None,
    force_reload: bool = False
) -> Optional[pd.DataFrame]:
    """
    Get clustering file from cache or load from disk.
    
    Args:
        study_name: Name of the study
        data_dir: Base directory containing study folders
        k_value: Cluster count (k value)
        file_type: Type of clustering file ("summary" or "pairwise_overlap")
        disk_cache: Optional diskcache instance
        force_reload: If True, bypass cache and reload from disk
        
    Returns:
        DataFrame with clustering data, or None if not found
    """
    global _in_memory_cache, _in_memory_signatures, _disk_cache
    
    if disk_cache is None:
        disk_cache = _disk_cache
        if disk_cache is None:
            disk_cache = initialize_disk_cache()
    
    try:
        study_folder, _ = resolve_study_path(data_dir, study_name)
    except ValueError as exc:
        logger.error("Invalid study selection: %s", exc)
        return None
    if not study_folder.exists():
        return None

    study_signature = _compute_study_signature(study_folder)
    memory_key = _compute_memory_key(study_name, data_dir)

    summary_key = f"clustering_k{k_value}_{file_type}"

    # Check if study data is already loaded in-memory with matching signature
    parquet_data = _complete_memory_view(memory_key, study_signature)
    if parquet_data is not None and summary_key in parquet_data:
        return parquet_data[summary_key]
    
    # Check disk cache
    cache_key = _compute_cache_key(study_name, f"clustering_k{k_value}_{file_type}", data_dir=data_dir)
    if not force_reload:
        try:
            cached_data = disk_cache.get(cache_key)
            if cached_data is not None:
                cached_payload = cached_data.get("data") if isinstance(cached_data, dict) and "data" in cached_data else cached_data
                cached_signature = cached_data.get("signature") if isinstance(cached_data, dict) else None
                if cached_signature is None or cached_signature == study_signature:
                    # Also add to in-memory cache if study data exists
                    _attach_clustering_memory_view(memory_key, study_signature, summary_key, cached_payload)
                    return cached_payload
        except Exception as e:
            logger.warning(f"Error reading clustering file from disk cache: {e}")
    
    # Load from file system
    logger.info(f"Loading clustering file from disk: {study_name}, k={k_value}, type={file_type}")
    try:
        clustering_data = load_clustering_file(study_folder, k_value, file_type)
        
        if clustering_data is not None:
            # Store in in-memory cache
            _attach_clustering_memory_view(memory_key, study_signature, summary_key, clustering_data)
            
            # Store in disk cache
            try:
                disk_cache.set(
                    cache_key,
                    {"data": clustering_data, "signature": study_signature},
                    expire=86400
                )
            except Exception as e:
                logger.warning(f"Error writing clustering file to disk cache: {e}")
        
        return clustering_data
    except Exception as e:
        logger.error(f"Error loading clustering file: {e}")
        return None


def update_cache(
    study_name: str,
    parquet_data: Dict[str, pd.DataFrame],
    disk_cache: Optional[diskcache.Cache] = None,
    data_dir: Optional[Path] = None,
) -> None:
    """
    Update both in-memory and disk caches with new data.
    
    Useful when data is modified or when clustering files are loaded on demand.
    
    Args:
        study_name: Name of the study
        parquet_data: Dictionary of DataFrames to cache
        disk_cache: Optional diskcache instance
    """
    global _in_memory_cache, _in_memory_signatures, _disk_cache
    
    if disk_cache is None:
        disk_cache = _disk_cache
        if disk_cache is None:
            disk_cache = initialize_disk_cache()
    
    memory_key = _compute_memory_key(study_name, data_dir)

    if parquet_data.get('_memory_draft'):
        _remember_full_memory_view(memory_key,parquet_data,parquet_data.get('_source_signature'))
        return  # Unsaved edits are never serialized to the disk cache.

    # Update only complete study ownership, without changing payload contents.
    study_signature = None
    if data_dir is not None:
        study_folder, _ = resolve_study_path(data_dir, study_name)
        if study_folder.exists():
            study_signature = _compute_study_signature(study_folder)
    if not _remember_full_memory_view(memory_key, parquet_data, study_signature):
        return
    
    # Update disk cache
    cache_key = _compute_cache_key(study_name, "all", data_dir=data_dir)
    try:
        disk_cache.set(
            cache_key,
            {"data": parquet_data, "signature": study_signature},
            expire=86400
        )
    except Exception as e:
        logger.warning(f"Error updating disk cache: {e}")


def clear_cache(study_name: Optional[str] = None, data_dir: Optional[Path] = None) -> None:
    """
    Clear cache for a specific study or all studies.
    
    Args:
        study_name: If provided, clear only this study. If None, clear all.
    """
    global _in_memory_cache, _in_memory_signatures, _disk_cache
    
    if study_name:
        memory_key = _compute_memory_key(study_name, data_dir)
        with _process_cache_lock:
            _drop_memory_view(memory_key)
        
        if _disk_cache:
            try:
                _disk_cache.delete(_compute_cache_key(study_name, "all", data_dir=data_dir))
            except Exception:
                pass
    else:
        with _process_cache_lock:
            for key in list(_in_memory_cache):
                _drop_memory_view(key)
            _process_view_lru.clear()
            _complete_memory_views.clear()
            _in_memory_signatures.clear()
        if _disk_cache:
            _disk_cache.clear()
