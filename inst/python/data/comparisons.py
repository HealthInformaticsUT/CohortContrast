"""Validate named study views and resolve one complete comparison at a time."""

import json
import re
from pathlib import Path

import pandas as pd
from data.occurrences import OCCURRENCE_MODES, normalize_occurrence, occurrence_label

MANIFEST_FILE = "comparison_manifest.json"
NAME_PATTERN = re.compile(r"[A-Za-z][A-Za-z0-9_-]*\Z")
LOG_COLUMNS = {
    "operation_id", "id", "operation", "CONCEPT_ID", "NEW_CONCEPT_ID",
    "CONCEPT_NAME", "NEW_CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE",
    "reason", "scope", "comparison", "revision", "timestamp",
    "sourceComparison", "sourceRevision", "operationId",
    "OCCURRENCE",
}
FEATURE_COLUMNS = {
    "CONCEPT_ID", "CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL",
    "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
    "CONTROL_SUBJECT_PREVALENCE", "COMPARATOR_SUBJECT_PREVALENCE",
    "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST",
    "LOGITTEST_P_VALUE",
    "OCCURRENCE",
}


def _within(path, root):
    try:
        Path(path).resolve().relative_to(Path(root).resolve())
        return True
    except ValueError:
        return False


def load_comparison_manifest(folder):
    if Path(folder).is_symlink():
        raise ValueError("Comparison study folder must not be a symlink.")
    folder = Path(folder).resolve()
    path = folder / MANIFEST_FILE
    if path.is_symlink():
        raise ValueError("Comparison manifest must not be a symlink.")
    if not path.exists():
        return None
    if not _within(path, folder):
        raise ValueError("Comparison manifest must stay inside the study folder.")
    try:
        manifest = json.loads(path.read_text())
    except (OSError, ValueError) as exc:
        raise ValueError("Cannot read comparison_manifest.json.") from exc
    if (not isinstance(manifest, dict) or manifest.get("schema_version") != 2
            or manifest.get("mode") not in {"patient", "summary"}):
        raise ValueError("Comparison manifest requires schema_version 2 and a valid mode.")
    entries = manifest.get("comparisons")
    if not isinstance(entries, list) or not entries:
        raise ValueError("Comparison manifest must contain a nonempty comparisons list.")
    names = set()
    for entry in entries:
        if not isinstance(entry, dict):
            raise ValueError("Invalid comparison entry.")
        name = entry.get("name")
        if not isinstance(name, str) or not NAME_PATTERN.fullmatch(name) or name in names:
            raise ValueError("Comparison names must be safe and unique.")
        if entry.get("path") != f"comparisons/{name}":
            raise ValueError("Comparison path must be comparisons/<name>.")
        revision = entry.get("revision")
        if isinstance(revision, bool) or not isinstance(revision, (str, int)) or not str(revision):
            raise ValueError("Comparison revision must be a nonempty string or integer.")
        branch = folder / entry["path"]
        if not branch.is_dir() or branch.is_symlink() or branch.parent.is_symlink() or not _within(branch, folder):
            raise ValueError("Comparison folder is missing or outside the study folder.")
        if any(path.is_symlink() for path in branch.iterdir()):
            raise ValueError("Comparison files must not be symlinks.")
        required = (["concept_summaries.parquet", "data_features_summary.parquet", "metadata.json"]
                    if manifest["mode"] == "summary" else
                    ["data_patients.parquet", "data_initial.parquet", "data_person.parquet", "data_features.parquet"])
        if any(not (branch / name).is_file() or not _within(branch / name, branch)
               for name in required):
            raise ValueError(f"Comparison {name} is missing required {manifest['mode']} files.")
        names.add(name)
    if manifest.get("active_comparison") not in names:
        raise ValueError("Active comparison must name a declared comparison.")
    if manifest.get("occurrence_mode", "all") not in OCCURRENCE_MODES:
        raise ValueError("Invalid occurrence_mode in comparison manifest.")
    views = manifest.get("occurrence_views", {})
    if not isinstance(views, dict):
        raise ValueError("occurrence_views must map modes to fixed sidecar paths.")
    for mode, relative in views.items():
        if mode not in OCCURRENCE_MODES or relative != f"occurrences/{mode}":
            raise ValueError("Occurrence view paths must be occurrences/<all, first, or 2..10>.")
        view = folder / relative
        if not view.is_dir() or view.is_symlink() or view.parent.is_symlink() or not _within(view, folder):
            raise ValueError("Occurrence view folder is missing or unsafe.")
    return manifest


def resolve_comparison(folder, comparison=None, occurrence=None):
    """Return (branch folder, identity); legacy studies have no named identity."""
    folder = Path(folder).expanduser()
    if folder.is_symlink() or folder.parent.name == "comparisons" and folder.parent.is_symlink():
        raise ValueError("Comparison folders must not be symlinks.")
    folder = folder.resolve()
    root = folder
    branch_name = None
    path_occurrence = None
    if (folder.parent.name == "comparisons" and folder.parent.parent.parent.name == "occurrences"
            and (folder.parent.parent.parent.parent / MANIFEST_FILE).exists()):
        root, branch_name = folder.parent.parent.parent.parent, folder.name
        path_occurrence = folder.parent.parent.name
    elif folder.parent.name == "comparisons" and (folder.parent.parent / MANIFEST_FILE).exists():
        root, branch_name = folder.parent.parent, folder.name
    elif folder.parent.name == "occurrences" and (folder.parent.parent / MANIFEST_FILE).exists():
        root, path_occurrence = folder.parent.parent, folder.name
    manifest = load_comparison_manifest(root)
    if manifest is None:
        if comparison not in (None, "default"):
            raise ValueError("This legacy study has no named comparisons.")
        metadata_path = folder / "metadata.json"
        metadata = {}
        if metadata_path.exists():
            try:
                value = json.loads(metadata_path.read_text())
                metadata = value if isinstance(value, dict) else {}
            except (OSError, ValueError):
                pass
        saved = normalize_occurrence(metadata.get("occurrence_mode", "all"))
        mode = normalize_occurrence(saved if occurrence is None else occurrence)
        if occurrence is not None and (folder / "concept_summaries.parquet").exists() and mode != saved:
            raise ValueError("This summary has no global occurrence view. Re-export the study with occurrence views.")
        if saved != "all" and mode != saved:
            raise ValueError("Other occurrences are unavailable in this projected folder. Re-export the canonical study.")
        return folder, {"study": folder.name, "comparison": None, "revision": None, "root": root,
                        "occurrence_mode": mode, "saved_occurrence_mode": saved}
    saved = manifest.get("occurrence_mode", "all")
    mode = normalize_occurrence(occurrence if occurrence is not None else path_occurrence or saved)
    data_root, selected_manifest = root, manifest
    views = manifest.get("occurrence_views", {})
    if manifest["mode"] == "summary" and mode in views:
        data_root = root / views[mode]
        selected_manifest = load_comparison_manifest(data_root)
        if selected_manifest is None or selected_manifest["mode"] != "summary" or selected_manifest.get("occurrence_mode", "all") != mode:
            raise ValueError("Occurrence sidecar manifest does not describe the selected mode.")
    elif manifest["mode"] == "summary" and mode != saved:
        raise ValueError("This summary has no global occurrence view. Re-export the study with occurrence views.")
    chosen = comparison if comparison is not None else (branch_name or manifest["active_comparison"])
    entry = next((entry for entry in selected_manifest["comparisons"] if entry["name"] == chosen), None)
    if entry is None:
        raise ValueError(f"Unknown comparison: {chosen}.")
    branch = data_root / entry["path"]
    return branch, {"study": root.name, "comparison": chosen, "revision": entry["revision"],
                    "root": root, "data_root": data_root, "mode": manifest["mode"],
                    "occurrence_mode": mode, "saved_occurrence_mode": saved}


def study_root_path(data_dir, base_study):
    """Resolve an original study or an opaque server-registered draft alias."""
    from data.study_drafts import resolve_draft
    if not isinstance(base_study, str) or base_study in ("", ".", "..") or "/" in base_study or "\\" in base_study:
        raise ValueError("Invalid study selection.")
    data_dir = Path(data_dir).resolve()
    draft = resolve_draft(data_dir, base_study)
    if draft:
        return Path(draft["root"]), draft
    root = data_dir / base_study
    if root.is_symlink() or not _within(root, data_dir):
        raise ValueError("Study folder is outside the data directory or is a symlink.")
    return root, None


def resolve_study_path(data_dir, selected_study):
    """Only a direct study or a declared named branch may be selected by a client."""
    data_dir = Path(data_dir).resolve()
    parts = str(selected_study).split("/")
    occurrence = None
    if len(parts) in (3, 5) and parts[1] == "occurrences":
        occurrence = parts[2]
        if occurrence not in OCCURRENCE_MODES:
            raise ValueError("Invalid occurrence selection.")
        parts = [parts[0]] + parts[3:]
    if (len(parts) not in (1, 3) or any(part in ("", ".", "..") or "\\" in part for part in parts)
            or (len(parts) == 3 and parts[1] != "comparisons")):
        raise ValueError("Invalid study selection.")
    root, draft = study_root_path(data_dir, parts[0])
    if len(parts) == 3 and load_comparison_manifest(root) is None:
        raise ValueError("Study has no declared comparisons.")
    branch, identity = resolve_comparison(root, parts[2] if len(parts) == 3 else None, occurrence)
    if draft:
        identity.update(study=draft["source_study"], draft_alias=parts[0],
                        source_root=Path(draft["source_root"]))
        if draft.get('memory'):
            identity.update(memory_draft=True,revision=draft['revision'])
    return branch, identity


def available_occurrences(folder):
    manifest = load_comparison_manifest(folder)
    if manifest:
        saved = manifest.get("occurrence_mode", "all")
        if manifest["mode"] == "summary":
            available = set([saved] + list(manifest.get("occurrence_views", {})))
            return [mode for mode in OCCURRENCE_MODES if mode in available], saved
        if manifest.get("occurrence_view_type") == "features":
            available = set([saved] + list(manifest.get("occurrence_views", {})))
            return [mode for mode in OCCURRENCE_MODES if mode in available], saved
        has_canonical = (Path(folder) / "target" / "data_patients.parquet").exists() and all(
            (Path(folder) / entry["path"] / "control_data_patients.parquet").exists()
            for entry in manifest["comparisons"])
        return (list(OCCURRENCE_MODES) if has_canonical or saved == "all" else [saved]), saved
    _, identity = resolve_comparison(folder)
    saved = identity["occurrence_mode"]
    if (Path(folder) / "concept_summaries.parquet").exists() or saved != "all":
        return [saved], saved
    return list(OCCURRENCE_MODES), saved


def merge_summary_features(concepts, features):
    """Overlay exact recorded statistics without crossing clinical/occurrence keys.

    Missing legacy scope can be inferred only from a single compatible family.
    Explicit null metrics remain authoritative, including privacy suppression.
    """
    if features is None or features.empty:
        return concepts.copy()
    stats = features[[column for column in features if column in FEATURE_COLUMNS]].copy()
    left = concepts.copy()
    if "CONCEPT_ID" not in left or "CONCEPT_ID" not in stats:
        raise ValueError("Summary statistics require CONCEPT_ID.")
    for table in (left, stats):
        table["CONCEPT_ID"] = table["CONCEPT_ID"].astype(str).str.replace(r"\.0$", "", regex=True)
    scope = ("ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE")

    def value_key(value, column):
        if value is None or pd.isna(value):
            return None
        if column == "OCCURRENCE":
            mode = normalize_occurrence(value)
            return None if mode == "all" else mode
        text = str(value)
        return re.sub(r"\.0$", "", text) if column == "ABSTRACTION_LEVEL" else text

    def row_key(row, columns):
        return tuple(value_key(row[column], column) for column in columns)

    source_keys = ["CONCEPT_ID"] + [column for column in scope if column in stats]
    source_records = stats.to_dict("records")
    if len({row_key(row, source_keys) for row in source_records}) != len(stats):
        raise ValueError("Comparison summary statistics contain duplicate concept keys.")
    shared = ["CONCEPT_ID"] + [column for column in scope if column in left and column in stats]
    left_only = [column for column in scope if column in left and column not in stats]
    source_groups = {}
    for row in source_records:
        source_groups.setdefault(row_key(row, shared), []).append(row)
    left_groups = {}
    left_records = left.to_dict("records")
    for row in left_records:
        left_groups.setdefault(row_key(row, shared), []).append(row)
    ambiguous = {key for key, rows in left_groups.items()
                 if any(len({value_key(row[column], column) for row in rows}) > 1
                        for column in left_only)}

    identity = {"CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE", "CONCEPT_NAME"}
    statistical = FEATURE_COLUMNS - identity
    columns = list(dict.fromkeys([column for column in stats if column != "CONCEPT_ID"] +
                                [column for column in left if column in statistical]))
    values = {column: left[column].tolist() if column in left else [None] * len(left)
              for column in columns}
    for index, row in enumerate(left_records):
        key = row_key(row, shared)
        candidates = source_groups.get(key, [])
        if len(candidates) == 1 and key not in ambiguous:
            for column, value in candidates[0].items():
                # Preserve known identity; infer absent legacy columns only.
                if column != "CONCEPT_ID" and (column not in scope or column not in left):
                    values[column][index] = value
        elif candidates:
            # An ambiguous family cannot safely inherit either another scope's
            # results or an older estimate that a canonical row may suppress.
            for column in statistical.intersection(values):
                values[column][index] = None
    for column, column_values in values.items():
        if column in scope and column in concepts:
            continue
        if column in statistical and column not in {"CHI2Y", "LOGITTEST"}:
            left[column] = pd.to_numeric(pd.Series(column_values, index=left.index), errors="coerce")
        else:
            left[column] = column_values
    return left


def load_decision_log(root):
    path = Path(root) / "concept_log.parquet"
    if path.is_symlink():
        raise ValueError("Decision log must not be a symlink.")
    if not path.exists():
        return pd.DataFrame()
    if not _within(path, root):
        raise ValueError("Decision log must stay inside the study folder.")
    table = pd.read_parquet(path)
    return table[[column for column in table if column in LOG_COLUMNS]].copy()


def annotate_comparison(figure, identity):
    """Keep comparison provenance in metadata without a visible breadcrumb."""
    if not identity.get("comparison"):
        return
    details = {key: identity.get(key) for key in ("study", "comparison", "revision", "occurrence_mode")}
    figure.update_layout(meta={**(figure.layout.meta or {}), **details})
