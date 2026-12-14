"""Read a saved time origin without translating already shifted event data."""

import math
import json
from numbers import Integral
from pathlib import Path


_KEYS = ("time_origin_days", "timeOriginDays", "_time_origin_days")
_CONTAINERS = ("config", "_config", "metadata", "_metadata")


def validate_time_origin(value):
    """The saved origin is a finite whole number of days from original index."""
    if isinstance(value, bool) or value is None:
        raise ValueError("time_origin_days must be a finite whole number of days.")
    if isinstance(value, Integral):
        return int(value)
    try:
        number = float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError("time_origin_days must be a finite whole number of days.") from exc
    if not math.isfinite(number) or not number.is_integer():
        raise ValueError("time_origin_days must be a finite whole number of days.")
    return int(number)


def _declared_origins(data):
    if not isinstance(data, dict):
        return []
    values = [validate_time_origin(data[key]) for key in _KEYS if key in data]
    for key in _CONTAINERS:
        child = data.get(key)
        if isinstance(child, dict) and child is not data:
            values.extend(_declared_origins(child))
    return values


def has_time_origin(data):
    return bool(_declared_origins(data))


def read_time_origin(data=None, config=None, default=0):
    """Read snake/camel-case config and metadata; reject conflicting origins."""
    values = _declared_origins(data) + _declared_origins(config)
    if len(set(values)) > 1:
        raise ValueError("Conflicting time_origin_days values in study config and metadata.")
    return values[0] if values else validate_time_origin(default)


def read_time_origin_files(folder, config=None):
    """Return the validated origin and whether a source explicitly recorded it."""
    sources = {}
    for name in ("config", "metadata"):
        path = Path(folder) / f"{name}.json"
        if path.is_symlink():
            raise ValueError("Study time-origin metadata must not be a symlink.")
        if path.is_file():
            value = json.loads(path.read_text())
            if not isinstance(value, dict):
                raise ValueError(f"{name}.json must contain an object.")
            sources[name] = value
    return read_time_origin(sources, config), has_time_origin(sources) or has_time_origin(config)


def time_origin_label(value):
    origin = validate_time_origin(value)
    if not origin:
        return "Day 0 = original index"
    sign = "+" if origin > 0 else "−"
    return f"Day 0 = original index {sign} {abs(origin)} days"


def apply_time_origin_labels(figure, value=0, recorded=False):
    """Label event axes and provenance only; coordinates are already shifted."""
    origin = validate_time_origin(value)
    if not origin and not recorded:
        return figure
    label = time_origin_label(origin)
    figure.update_layout(meta={**(figure.layout.meta or {}), "time_origin_days": origin,
                               "time_origin_label": label})
    for key in figure.layout:
        if not key.startswith("xaxis"):
            continue
        title = figure.layout[key].title.text
        if title and any(word in title.lower() for word in ("event", "occurrence")):
            title = title.split("<br>Day 0 =", 1)[0]
            figure.layout[key].title.text = f"{title}<br>{label}"
    return figure
