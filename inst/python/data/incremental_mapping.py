"""Affected-record R requests and RAM-only overlays for unsaved patient edits."""
from pathlib import Path
import copy
import json
import math
import numbers
from datetime import date, datetime

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq

KEY = ('CONCEPT_ID', 'ABSTRACTION_LEVEL', 'HERITAGE')
MODES = ['all', 'first'] + [str(n) for n in range(2, 11)]


def scalar(value):
    if value is None or value is pd.NA or value is pd.NaT:
        return None
    if isinstance(value, np.generic):
        value = value.item()
    if isinstance(value, numbers.Real) and not math.isfinite(value):
        return None
    if isinstance(value, (pd.Timestamp,date,datetime)):
        return value.isoformat()
    if isinstance(value, dict):
        return {str(k): scalar(v) for k, v in value.items()}
    if isinstance(value, (list, tuple, np.ndarray)):
        return [scalar(v) for v in value]
    return value


def rows(frame, omit=()):
    return [{str(k): scalar(v) for k, v in row.items() if k not in omit}
            for row in frame.to_dict('records')]


def number(value):
    if value is None or pd.isna(value):
        return None
    return str(int(value)) if isinstance(value, numbers.Real) and float(value).is_integer() else str(value)


def key(row):
    return (number(row.get('CONCEPT_ID')), number(row.get('ABSTRACTION_LEVEL')), str(row.get('HERITAGE')))


def keys(frame):
    return list(zip(frame['CONCEPT_ID'].map(number), frame['ABSTRACTION_LEVEL'].map(number),
                    frame['HERITAGE'].astype(str)))


def scope_mask(frame,wanted):
    mask=pd.Series(False,index=frame.index)
    if frame.empty or not wanted:
        return mask
    cids=frame.CONCEPT_ID.map(number)
    levels=frame.ABSTRACTION_LEVEL.map(number)
    for cid,level,heritage in wanted:
        mask |= cids.eq(cid) & levels.eq(level) & frame.HERITAGE.eq(heritage)
    return mask


def read_json(path, default=None):
    return json.loads(Path(path).read_text()) if Path(path).is_file() else default


def read_frame(path):
    path = Path(path)
    if path.is_symlink() or any(p.is_symlink() for p in path.parents):
        raise ValueError('Saved patient files must not be symlinks.')
    return pd.read_parquet(path, engine='pyarrow')


def role_paths(root, manifest):
    return dict(target=root/'target/data_patients.parquet', **{
        control_role(name): root/entry['path']/'control_data_patients.parquet'
        for entry in manifest['comparisons'] for name in [entry['name']]})


def control_role(name):
    # Comparator names are user labels; "target" is a valid comparator name.
    return 'comparison:target' if name=='target' else name


def _read_scope(path, wanted):
    schema = pq.read_schema(path)
    filters = []
    for cid, level, heritage in wanted:
        clause = []
        for name, value in zip(KEY, (cid, level, heritage)):
            typ = schema.field(name).type
            native = float(value) if pa.types.is_floating(typ) else int(value) if pa.types.is_integer(typ) else value
            clause.append((name, '=', native))
        filters.append(clause)
    if not filters:
        return read_frame(path).iloc[:0]
    frame = pq.read_table(path, filters=filters, use_threads=False).to_pandas()
    if 'TIME_TO_EVENT' in frame:
        frame['TIME_TO_EVENT'] = frame.TIME_TO_EVENT.map(lambda v: json.loads(v) if isinstance(v, str) else scalar(v))
    if 'PERSON_ID' in frame and any(not isinstance(v, str) for v in frame.PERSON_ID):
        # Integer Arrow IDs are exact; a floating physical ID cannot be assumed exact.
        if pa.types.is_floating(schema.field('PERSON_ID').type):
            raise ValueError('Patient identifiers stored as floating values are unsupported for in-memory merging. Re-save exact identifiers from R.')
        frame['PERSON_ID'] = frame.PERSON_ID.map(str)
    return frame


def _scope_keys(mapping):
    wanted = set()
    for row in mapping:
        wanted.add((number(row['CONCEPT_ID']), number(row['ABSTRACTION_LEVEL']), str(row['HERITAGE'])))
        wanted.add((number(row['NEW_CONCEPT_ID']), number(row['ABSTRACTION_LEVEL']), str(row['HERITAGE'])))
    return wanted


def prepare_request(root, mapping, previous=None, comparison=None, occurrence='all'):
    from data.comparisons import load_comparison_manifest
    root = Path(root)
    manifest = load_comparison_manifest(root)
    if not manifest or (manifest.get('mode')=='patient' and not manifest.get('occurrence_views')):
        from data.legacy_working import legacy_request
        return legacy_request(root,mapping,previous,comparison,occurrence,manifest=manifest)
    if manifest['mode'] != 'patient' or manifest.get('feature_only'):
        raise ValueError('In-memory editing requires canonical patient records, not an aggregate or projected study.')
    previous = previous or {}
    paths = role_paths(root, manifest)
    wanted = _scope_keys(mapping)
    removed = {tuple(v) for v in previous.get('removed_keys', [])}
    affected = {}
    catalog = []
    for role, path in paths.items():
        base = _read_scope(path, wanted)
        if removed:
            base = base.loc[[v not in removed for v in keys(base)]]
        overlay = pd.DataFrame(previous.get('canonical', {}).get(role, []))
        if not overlay.empty:
            overlay = overlay.loc[[v in wanted for v in keys(overlay)]]
            base = pd.concat([base, overlay], ignore_index=True)
        affected[role] = rows(base)
        # Dictionary-encoded columns make this cheap and avoid materializing timings.
        frame = pq.read_table(path, columns=list(KEY)+['CONCEPT_NAME'], use_threads=False).to_pandas().drop_duplicates()
        if removed:
            frame = frame.loc[[v not in removed for v in keys(frame)]]
        catalog.extend(rows(frame))
    for values in previous.get('canonical', {}).values():
        catalog.extend({k: row[k] for k in (*KEY, 'CONCEPT_NAME')} for row in values)
    unique = {(key(row),row.get('CONCEPT_NAME')): row for row in catalog}
    target_state = read_json(root/'target/target_state.json', {})
    request = dict(schema_version=1, mapping_rows=mapping,
        affected=dict(target=affected['target'],controls={entry['name']:affected[control_role(entry['name'])] for entry in manifest['comparisons']}),
        target_initial=rows(read_frame(root/'target/data_initial.parquet')),
        comparisons={}, concept_catalog=list(unique.values()),
        mapping_history=previous.get('mapping_history', rows(read_frame(root/'complementaryMappingTable.parquet'))
            if (root/'complementaryMappingTable.parquet').exists() else []),
        concept_log=rows(read_frame(root/'concept_log.parquet')) if (root/'concept_log.parquet').exists() else [],
        target_revision=previous.get('target_revision', target_state.get('revision',1)),
        revision=previous.get('study_revision', manifest.get('revision',1)),
        active_comparison=comparison or manifest['active_comparison'], occurrence=occurrence,
        available_occurrences=previous.get('available_occurrences',list(manifest.get('occurrence_views', {manifest.get('occurrence_mode','all'):''}))))
    for entry in manifest['comparisons']:
        name=entry['name']; branch=root/entry['path']
        state=read_json(branch/'comparison_state.json', {})
        initial=read_frame(branch/'data_initial.parquet')
        initial=initial.loc[initial.COHORT_DEFINITION_ID.astype(str).isin(['control','1'])]
        feature_views={}
        feature_schema={}
        for mode in MODES:
            if mode in previous.get('features', {}).get(name, {}):
                feature_views[mode]=previous['features'][name][mode]
                feature_schema[mode]=previous.get('feature_schema',{}).get(name,{}).get(mode,{})
                continue
            path=root/f'occurrences/{mode}/comparisons/{name}/data_features.parquet'
            if not path.exists():
                from data.legacy_working import named_missing_view
                target_n=len(set(state['targetIds'])) if state.get('targetIds') is not None else len({r['SUBJECT_ID'] for r in request['target_initial']})
                feature_views[mode],feature_schema[mode]=named_missing_view(root,manifest,name,mode,
                    pd.DataFrame(feature_views['all']),feature_schema['all'],
                    target_n=target_n,control_n=initial.SUBJECT_ID.nunique())
                continue
            schema=pq.read_schema(path)
            feature_schema[mode]={field.name:('logical' if pa.types.is_boolean(field.type) else
                'integer' if pa.types.is_int32(field.type) else 'double' if (pa.types.is_integer(field.type) or pa.types.is_floating(field.type)) else 'character')
                for field in schema if field.name!='TIME_TO_EVENT'}
            compact=pq.read_table(path,columns=[n for n in schema.names if n!='TIME_TO_EVENT'],use_threads=False).to_pandas()
            feature_views[mode]=rows(compact)
        request['comparisons'][name]=dict(control_initial=rows(initial),target_ids=state.get('targetIds'),
        config=read_json(branch/'config.json',{}),features=feature_views,feature_schema=feature_schema,
            tested_concepts=previous.get('tested_concepts',{}).get(name,
                rows(read_frame(branch/'tested_concepts.parquet')) if (branch/'tested_concepts.parquet').exists() else []),
            revision=previous.get('comparison_revisions',{}).get(name,state.get('revision',entry['revision'])),
            target_revision=previous.get('target_revision',state.get('targetRevision')))
        names=pq.read_table(paths['target'],columns=['CONCEPT_ID','CONCEPT_NAME','ABSTRACTION_LEVEL','HERITAGE','PERSON_ID','PREVALENCE'],use_threads=False).to_pandas()
        if state.get('targetIds') is not None:
            names=names.loc[names.PERSON_ID.astype(str).isin(state['targetIds'])]
        names=names.dropna(subset=['PERSON_ID','PREVALENCE','CONCEPT_NAME'])
        names=names.loc[~scope_mask(names,removed)]
        addition=pd.DataFrame(previous.get('canonical',{}).get('target',[]))
        if not addition.empty:
            if state.get('targetIds') is not None:addition=addition.loc[addition.PERSON_ID.astype(str).isin(state['targetIds'])]
            names=pd.concat([names,addition],ignore_index=True)
        request['comparisons'][name]['selection_catalog_all']=rows(names[list(KEY)+['CONCEPT_NAME']].drop_duplicates())
    return request


def combine_state(previous, response, request):
    """Compose immutable small deltas, retaining no duplicate full patient study."""
    state=copy.deepcopy(previous or {})
    removed={tuple(v) for v in state.get('removed_keys',[])}
    new_removed={key(v) if isinstance(v,dict) else tuple(map(str,v)) for v in response['removed_keys']}
    removed.update(new_removed)
    canonical=response.get('canonical_affected',response.get('affected', response.get('canonical', {})))
    replacements=dict(target=canonical.get('target',[]),**{
        control_role(name):values for name,values in canonical.get('controls',{}).items()})
    old=state.get('canonical',{})
    for role, values in replacements.items():
        old[role]=[r for r in old.get(role,[]) if key(r) not in new_removed]+values
    state.update(canonical=old,removed_keys=[list(v) for v in sorted(removed)],
        canonical_scope_order=state.get('canonical_scope_order',[])+response.get('canonical_scope_order',[]),
        features={n:b['features'] for n,b in response['comparisons'].items()},timing_replacements=state.get('timing_replacements',{}),
        mapping_history=response['mapping_history'],target_revision=response['target_revision'],
        study_revision=response['revision'],comparison_revisions={n:b['revision'] for n,b in response['comparisons'].items()},
        selections={n:b.get('selections',{}) for n,b in response['comparisons'].items()},
        tested_concepts={n:b.get('tested_concepts',[]) for n,b in response['comparisons'].items()},
        feature_schema={n:b.get('feature_schema',{}) for n,b in response['comparisons'].items()},
        available_occurrences=response.get('available_occurrences',MODES))
    for name,branch in response['comparisons'].items():
        modes=branch['timing_replacements']
        for mode,values in modes.items():
            oldtimes=state['timing_replacements'].setdefault(name,{}).setdefault(mode,[])
            state['timing_replacements'][name][mode]=[v for v in oldtimes if key(v) not in new_removed]+values
    state.setdefault('mapping_batches',[]).append(dict(mapping_rows=request['mapping_rows'],
        comparison=request['active_comparison'],occurrence=request['occurrence']))
    if request.get('_inherited_occurrence_timings'):
        state['inherited_occurrence_timings']=request['_inherited_occurrence_timings']
    return state


def _feature_frame(original, compact, timing, schema=None):
    old={key(row):(json.loads(row['TIME_TO_EVENT']) if isinstance(row.get('TIME_TO_EVENT'),str) else row.get('TIME_TO_EVENT')) for row in original.to_dict('records')}
    changed={key(row):row.get('TIME_TO_EVENT',[]) for row in timing}
    frame=pd.DataFrame(compact)
    frame['TIME_TO_EVENT']=[copy.deepcopy(changed.get(key(row),old.get(key(row),[]))) for row in compact]
    for name in original.columns:
        if name not in frame:
            frame[name]=None
    columns=list(original.columns)+[name for name in frame if name not in original]
    frame=frame[columns]
    for name,kind in (schema or {}).items():
        if name not in frame or name=='TIME_TO_EVENT':continue
        if kind=='logical':frame[name]=frame[name].astype('boolean')
        elif kind=='double':frame[name]=pd.to_numeric(frame[name],errors='raise').astype(float)
        elif kind=='integer':
            frame[name]=pd.to_numeric(frame[name],errors='raise').astype('Int32' if frame[name].isna().any() else np.int32)
        elif kind=='character':frame[name]=frame[name].map(lambda v: None if pd.isna(v) else str(v))
    for name in ('CHI2Y','LOGITTEST'):
        if name in frame:frame[name]=frame[name].astype('boolean')
    return frame


def apply_working_view(source_payload, state, info, comparison, occurrence):
    from data.occurrences import project_occurrences, retained_patient_records, occurrence_columns
    payload=dict(source_payload)
    name=comparison
    oldviews=source_payload.get('_occurrence_features',{})
    updated={}
    for mode,compact in state['features'][name].items():
        original=oldviews.get(mode,source_payload['data_features'])
        if mode not in oldviews and mode not in ('all',source_payload.get('_occurrence_mode')):
            original=original.copy()
            original['TIME_TO_EVENT']=[[] for _ in range(len(original))]
        inherited=state.get('inherited_occurrence_timings',{}).get(name,{}).get(mode,[])
        if inherited:
            inherited_map={key(row):row['TIME_TO_EVENT'] for row in inherited}
            original=original.copy()
            original['TIME_TO_EVENT']=[inherited_map.get(key(row),[]) for row in original.to_dict('records')]
        updated[mode]=occurrence_columns(_feature_frame(original,compact,
            state['timing_replacements'].get(name,{}).get(mode,[]),
            state.get('feature_schema',{}).get(name,{}).get(mode,{})),mode)
    original=source_payload.get('_canonical_patients',source_payload['data_patients'])
    removed={tuple(v) for v in state['removed_keys']}
    keep=original.loc[~scope_mask(original,removed)].copy()
    additions=[]
    for role,label in [('target','target'),(control_role(name),'control')]:
        frame=pd.DataFrame(state['canonical'].get(role,[]))
        if not frame.empty:
            frame['COHORT_DEFINITION_ID']=label
            additions.append(frame)
    canonical=pd.concat([keep]+additions,ignore_index=True)
    # Match the mapper's stable heritage partitions, including repeated merges.
    for heritage in state.get('canonical_scope_order',[]):
        if isinstance(heritage,dict):heritage=heritage.get('HERITAGE')
        block=canonical.loc[canonical.HERITAGE==heritage]
        canonical=pd.concat([canonical.loc[canonical.HERITAGE!=heritage],block],ignore_index=True)
    canonical=pd.concat([canonical.loc[canonical.COHORT_DEFINITION_ID.eq(role)]
        for role in ('target','control')],ignore_index=True)
    canonical=retained_patient_records(canonical,source_payload['data_initial'],updated['all'])
    payload['_canonical_patients']=canonical
    projected=source_payload['data_patients']
    retained=projected.loc[~scope_mask(projected,removed)]
    changed=pd.concat(additions,ignore_index=True) if additions else canonical.iloc[:0]
    changed=retained_patient_records(changed,source_payload['data_initial'],updated['all'])
    parts=[frame for frame in (retained,project_occurrences(changed,occurrence)) if len(frame)]
    projected=(pd.concat(parts,ignore_index=True) if len(parts)>1 else
        parts[0].reset_index(drop=True).copy() if parts else retained.iloc[:0].copy())
    for heritage in state.get('canonical_scope_order',[]):
        if isinstance(heritage,dict):heritage=heritage.get('HERITAGE')
        projected=pd.concat([projected.loc[projected.HERITAGE!=heritage],
            projected.loc[projected.HERITAGE==heritage]],ignore_index=True)
    payload['data_patients']=pd.concat([projected.loc[projected.COHORT_DEFINITION_ID.eq(role)]
        for role in ('target','control')],ignore_index=True)
    payload['_occurrence_features']=updated
    payload['data_features']=updated[occurrence].copy()
    payload['complementaryMappingTable']=pd.DataFrame(state['mapping_history'])
    payload['_memory_draft']=True
    payload['_draft_alias']=info['alias']
    payload['_original_study_root']=Path(info['source_root'])
    payload['_comparison_revision']=state['comparison_revisions'][name]
    payload['_source_signature']=info['signature']+':'+str(state['study_revision'])
    payload['_original_source_signature']=source_payload.get('_source_signature')
    payload['_source_study_generation']=state['study_revision']
    payload['_working_affected_keys']=[list(v) for v in state['removed_keys']]
    return payload
