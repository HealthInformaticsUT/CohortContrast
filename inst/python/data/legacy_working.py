"""Read-only request adapters for complete older patient studies.

No patient study or inferred view is written to disk. Missing declared files
remain errors; only ranks above a declared complete maximum are inferred zero.
"""
from pathlib import Path
import copy
import json
import math
import numbers

import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq


def _frame(value):
    return value.copy() if isinstance(value, pd.DataFrame) else pd.DataFrame(value)


def _schema(frame):
    result = {}
    for field in pa.Schema.from_pandas(frame, preserve_index=False):
        if field.name == 'TIME_TO_EVENT':
            continue
        result[field.name] = ('logical' if pa.types.is_boolean(field.type) else
                              'integer' if pa.types.is_int32(field.type) else
                              'double' if pa.types.is_integer(field.type) or pa.types.is_floating(field.type)
                              else 'character')
    result['OCCURRENCE'] = 'integer'
    return result


def _view(all_frame, mode, target_counts, control_counts, target_n, control_n):
    from data.incremental_mapping import keys, rows
    result = all_frame.copy()
    result['TARGET_SUBJECT_COUNT'] = [int(target_counts.get(k, 0)) for k in keys(result)]
    result['CONTROL_SUBJECT_COUNT'] = [int(control_counts.get(k, 0)) for k in keys(result)]
    result['TARGET_SUBJECT_PREVALENCE'] = result.TARGET_SUBJECT_COUNT / target_n if target_n else float('nan')
    result['CONTROL_SUBJECT_PREVALENCE'] = result.CONTROL_SUBJECT_COUNT / control_n if control_n else float('nan')
    result['PREVALENCE_DIFFERENCE_RATIO'] = result.TARGET_SUBJECT_PREVALENCE / result.CONTROL_SUBJECT_PREVALENCE
    for name in ('CHI2Y_P_VALUE', 'LOGITTEST_P_VALUE'):
        if name in result:
            result[name] = float('nan')
    for name in ('CHI2Y', 'LOGITTEST'):
        if name in result:
            result[name] = False
    result['OCCURRENCE'] = 1 if mode == 'first' else int(mode)
    # These are baseline counts, not statistical authority. The R engine
    # recomputes the complete Nth test family from these counts and updated All.
    return rows(result), _schema(all_frame)


def named_missing_view(root, manifest, name, mode, all_frame, all_schema, *, target_n, control_n):
    """Infer only undeclared ranks above the continuous saved maximum."""
    from data.incremental_mapping import MODES
    mode = str(mode)
    views = manifest.get('occurrence_views') or {}
    if mode in views:
        raise ValueError('A declared occurrence feature file is missing. Restore or re-save the complete patient study.')
    if not views:
        raise ValueError('This older named study needs legacy request preparation from its complete All records.')
    maximum = max([1] + [int(v) for v in views if str(v).isdigit()])
    expected = {'all', 'first'} | {str(n) for n in range(2, maximum + 1)}
    if set(views) != expected or mode not in MODES or mode in ('all', 'first') or int(mode) <= maximum:
        raise ValueError('The saved occurrence family is incomplete. Restore or re-save the complete patient study.')
    result, schema = _view(_frame(all_frame), mode, {}, {}, target_n, control_n)
    return result, dict(all_schema, OCCURRENCE='integer')


def _identifiers(frame, column):
    if column not in frame:
        raise ValueError('The complete patient study is missing its cohort identifiers.')
    def exact(value):
        if value is None or pd.isna(value):
            return None
        if isinstance(value, numbers.Real) and not isinstance(value, numbers.Integral):
            if not math.isfinite(value) or not float(value).is_integer() or abs(value) >= 2**53:
                raise ValueError('Legacy floating patient identifiers are not exact. Re-save exact identifiers from R.')
            return str(int(value))
        return str(value)
    result = frame.copy()
    result[column] = result[column].map(exact)
    return result


def _scoped(features, patients):
    from data.incremental_mapping import KEY, number
    result = features.copy()
    if 'CONCEPT_ID' not in result or any(name not in patients for name in KEY):
        raise ValueError('Legacy merging requires complete concept, domain and abstraction-level keys. Re-save the study from R.')
    for name in KEY[1:]:
        if name in result:
            continue
        lookup = patients.assign(_cid=patients.CONCEPT_ID.map(number)).groupby('_cid', sort=False)[name].agg(lambda v: list(pd.unique(v)))
        values = []
        for cid in result.CONCEPT_ID.map(number):
            candidate = lookup.get(cid, [])
            if len(candidate) != 1:
                raise ValueError('Legacy feature scope is ambiguous across domains or levels. Re-save the complete scoped study from R.')
            values.append(candidate[0])
        result[name] = values
    return result


def _counts(frame):
    from data.incremental_mapping import KEY, keys
    if frame.empty:
        return {}
    unique = frame.dropna(subset=['PERSON_ID']).drop_duplicates([*KEY, 'PERSON_ID'])
    values = unique.groupby(list(KEY), sort=False, dropna=False).size().reset_index(name='count')
    return dict(zip(keys(values), values['count']))


def _timings(frame, features):
    from data.incremental_mapping import keys, scalar
    gathered = {}
    for k, value in zip(keys(frame), frame.get('TIME_TO_EVENT', [])):
        if isinstance(value, str):
            value = json.loads(value)
        if value is None:
            value = [None]
        if not isinstance(value, (list, tuple)):
            value = [value]
        gathered.setdefault(k, []).extend(scalar(value))
    return [dict(CONCEPT_ID=k[0], ABSTRACTION_LEVEL=k[1], HERITAGE=k[2], TIME_TO_EVENT=gathered.get(k, []))
            for k in keys(features)]


def legacy_request(root, mapping, previous=None, comparison=None, occurrence='all', *, manifest=None):
    """Prepare older complete All studies without changing their source files.

    Also accepts an older named All study without occurrence sidecars. Its
    independent comparators remain named; a flat study is normalized to default.
    """
    from data.incremental_mapping import (KEY, MODES, _scope_keys, key, keys,
                                          read_frame, read_json, rows, scope_mask)
    from data.occurrences import project_occurrences
    root = Path(root)
    previous = previous or {}
    named = manifest is not None
    if not named and not all((root/(name+'.parquet')).is_file() for name in ('data_patients','data_initial','data_person','data_features')):
        raise ValueError('Legacy merging requires the complete All patient study, including person and cohort tables.')
    entries = manifest['comparisons'] if named else [dict(name='default', path='.')]
    names = [entry['name'] for entry in entries]
    if comparison is None:
        comparison = manifest['active_comparison'] if named else 'default'
    if comparison not in names:
        raise ValueError('The requested legacy comparison is unavailable.')
    declaration = read_json(root/'config.json', {})
    metadata = read_json(root/'metadata.json', {})
    modes = [declaration.get('occurrenceMode', declaration.get('occurrence_mode', 'all')),
             metadata.get('occurrence_mode', 'all')]
    if named:
        modes.append(manifest.get('occurrence_mode', 'all'))
    if any(v not in (None, 'all') for v in modes):
        raise ValueError('Legacy in-memory merging needs original complete All records, not an occurrence projection.')
    initial = _identifiers(read_frame(root/('target/data_initial.parquet' if named else 'data_initial.parquet')), 'SUBJECT_ID')
    target_initial = initial.loc[initial.COHORT_DEFINITION_ID.astype(str).isin(['target', '2'])].copy()
    target_initial['COHORT_DEFINITION_ID'] = 'target'
    original = _identifiers(read_frame(root/('target/data_patients.parquet' if named else 'data_patients.parquet')), 'PERSON_ID')
    if 'OCCURRENCE' in original and original.OCCURRENCE.notna().any():
        raise ValueError('Projected legacy patient records cannot reconstruct complete All occurrences.')
    target = original if named else original.loc[original.COHORT_DEFINITION_ID.astype(str).isin(['target', '2'])]
    target = target.copy(); target['COHORT_DEFINITION_ID'] = 'target'
    roles = {'target': target}
    controls = {}
    for entry in entries:
        name = entry['name']; branch = root/entry['path']
        control = _identifiers(read_frame(branch/'control_data_patients.parquet'), 'PERSON_ID') if named else original.loc[original.COHORT_DEFINITION_ID.astype(str).isin(['control', '1'])].copy()
        from data.incremental_mapping import control_role
        control['COHORT_DEFINITION_ID'] = 'control'; roles[control_role(name)] = control
        cohort = _identifiers(read_frame(branch/'data_initial.parquet'), 'SUBJECT_ID') if named else initial
        cohort = cohort.loc[cohort.COHORT_DEFINITION_ID.astype(str).isin(['control', '1'])].copy()
        cohort['COHORT_DEFINITION_ID'] = 'control'; controls[name] = cohort
    removed = {tuple(v) for v in previous.get('removed_keys', [])}
    current = {}
    for role, frame in roles.items():
        kept = frame.loc[~scope_mask(frame, removed)].copy()
        extra = pd.DataFrame(previous.get('canonical', {}).get(role, []))
        if not extra.empty:
            kept = pd.concat([kept, extra], ignore_index=True)
        if 'TIME_TO_EVENT' in kept:
            kept['TIME_TO_EVENT'] = kept.TIME_TO_EVENT.map(lambda v: json.loads(v) if isinstance(v, str) else v)
        current[role] = kept
    wanted = _scope_keys(mapping)
    affected = {role: rows(frame.loc[scope_mask(frame, wanted)]) for role, frame in current.items()}
    catalog = pd.concat([frame[list(KEY)+['CONCEPT_NAME']] for frame in current.values()], ignore_index=True).drop_duplicates()
    state = read_json(root/'target/target_state.json', {}) if named else {}
    history = rows(read_frame(root/'complementaryMappingTable.parquet')) if (root/'complementaryMappingTable.parquet').exists() else []
    request = dict(schema_version=1, mapping_rows=mapping,
        affected=dict(target=affected['target'], controls={n: affected[control_role(n)] for n in names}),
        target_initial=rows(target_initial), comparisons={}, concept_catalog=rows(catalog),
        mapping_history=previous.get('mapping_history', history),
        concept_log=rows(read_frame(root/'concept_log.parquet')) if (root/'concept_log.parquet').exists() else [],
        target_revision=previous.get('target_revision', state.get('revision', 1)),
        revision=previous.get('study_revision', (manifest or {}).get('revision', 1)),
        active_comparison=comparison, occurrence=occurrence, available_occurrences=['all', 'first'],
        legacy_derived_views=True, legacy_identity=not named, _inherited_occurrence_timings={})
    maximum = 1
    for entry in entries:
        name = entry['name']; branch = root/entry['path']
        features_path = branch/'data_features.parquet'
        all_values = previous.get('features', {}).get(name, {}).get('all')
        if all_values is None:
            features = _scoped(read_frame(features_path), pd.concat(list(roles.values()), ignore_index=True))
            if 'OCCURRENCE' in features and features.OCCURRENCE.notna().any():
                raise ValueError('Legacy saved features describe an occurrence projection, not All.')
            features['OCCURRENCE'] = pd.Series([None]*len(features), dtype=object)
            base_schema = _schema(features)
            for field in pq.read_schema(features_path):
                if field.name == 'TIME_TO_EVENT':
                    continue
                base_schema[field.name] = ('logical' if pa.types.is_boolean(field.type) else 'integer' if pa.types.is_int32(field.type) else 'double' if pa.types.is_integer(field.type) or pa.types.is_floating(field.type) else 'character')
            all_values = rows(features.drop(columns=['TIME_TO_EVENT'], errors='ignore'))
        else:
            features = _frame(all_values)
            base_schema = previous.get('feature_schema', {}).get(name, {}).get('all', _schema(features))
        features = _frame(all_values)
        config = read_json(branch/'config.json', {})
        if not named:
            for setting, columns in [('runChi2YTests', ('CHI2Y', 'CHI2Y_P_VALUE')), ('runLogitTests', ('LOGITTEST', 'LOGITTEST_P_VALUE'))]:
                if config.get(setting) is None:
                    config[setting] = any(column in features for column in columns)
        config.setdefault('patientLevelData', True); config.setdefault('complName', root.name)
        branch_state = read_json(branch/'comparison_state.json', {}) if named else {}
        target_ids = branch_state.get('targetIds')
        members = set(target_initial.SUBJECT_ID.dropna())
        if target_ids is not None:
            members &= {str(v) for v in target_ids}
        target_events = current['target'].loc[current['target'].PERSON_ID.isin(members)]
        control_events = current[control_role(name)].loc[current[control_role(name)].PERSON_ID.isin(set(controls[name].SUBJECT_ID.dropna()))]
        views = {'all': all_values}; schemas = {'all': base_schema}; inherited = {}
        for mode in MODES[1:]:
            left = project_occurrences(target_events, mode); right = project_occurrences(control_events, mode)
            if not left.empty or not right.empty:
                maximum = max(maximum, 1 if mode == 'first' else int(mode))
            views[mode], schemas[mode] = _view(features, mode, _counts(left), _counts(right), len(members), controls[name].SUBJECT_ID.nunique())
            schemas[mode] = dict(base_schema, OCCURRENCE='integer')
            inherited[mode] = _timings(left, features)
            if mode in previous.get('features', {}).get(name, {}):
                views[mode] = previous['features'][name][mode]
                schemas[mode] = previous.get('feature_schema', {}).get(name, {}).get(mode, schemas[mode])
        request['_inherited_occurrence_timings'][name] = inherited
        family = rows(features[[c for c in (*KEY, 'CONCEPT_NAME') if c in features]])
        request['comparisons'][name] = dict(control_initial=rows(controls[name]), target_ids=target_ids,
            config=config, features=views, feature_schema=schemas,
            tested_concepts=previous.get('tested_concepts', {}).get(name, family),
            revision=previous.get('comparison_revisions', {}).get(name, branch_state.get('revision', entry.get('revision', 1))),
            target_revision=previous.get('target_revision', branch_state.get('targetRevision', 1)),
            selection_catalog_all=rows(target_events[list(KEY)+['CONCEPT_NAME']].dropna().drop_duplicates()))
    # Availability belongs to the full shared target, including members outside
    # explicit comparison target subsets. Previous merges may add later ranks.
    for frame in current.values():
        for mode in MODES[1:]:
            if not project_occurrences(frame, mode).empty:
                maximum = max(maximum, 1 if mode == 'first' else int(mode))
    maximum = max([maximum] + [1 if mode == 'first' else int(mode) for mode in previous.get('available_occurrences', []) if mode != 'all'])
    request['available_occurrences'] = MODES[:min(maximum, 10)+1]
    return request
