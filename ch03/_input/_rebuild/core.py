# -*- coding: utf-8 -*-
"""核心：按 R 代码 v4 语义，从 base(有向,含维度)/nodes/edges352/period_dfs 派生全部 sheet。
仅用 openpyxl 读写，逻辑用纯 Python 复刻 dplyr。"""
from collections import OrderedDict, Counter

def pair_of(s, t):
    return s + "-" + t if s < t else t + "-" + s

def u_pair(s, t):
    # returns (u_source, u_target) sorted
    return (s, t) if s < t else (t, s)

def group_ordered(rows, keyfn):
    """保持首次出现顺序的分组: dict key -> list[row]"""
    g = OrderedDict()
    for r in rows:
        k = keyfn(r)
        if k not in g:
            g[k] = []
        g[k].append(r)
    return g

def mx(vals):
    return max(vals)

def agg_22(rows):
    """R 2.2: pair agg over directed rows. Returns dict pair -> (STR,REL,COG,Primary_Dim,Dim_Count)."""
    g = group_ordered(rows, lambda r: pair_of(r['source'], r['target']))
    out = OrderedDict()
    for k, grp in g.items():
        out[k] = (
            max(r['STR'] for r in grp),
            max(r['REL'] for r in grp),
            max(r['COG'] for r in grp),
            grp[0]['Primary_Dim'],
            grp[0]['Dim_Count'],
        )
    return out

def agg_23(rows):
    """R 2.3: pair agg over directed rows for 352.
    STR/REL/COG=max; Primary_Dim = names(which.max(table(labels))) tie->alphabetical;
    Dim_Count = sum(STR+REL+COG)."""
    g = group_ordered(rows, lambda r: pair_of(r['source'], r['target']))
    out = OrderedDict()
    for k, grp in g.items():
        labels = []
        dimsum = 0
        for r in grp:
            if r['STR'] == 1:
                labels.append("Structural")
            if r['REL'] == 1:
                labels.append("Relational")
            if r['COG'] == 1:
                labels.append("Cognitive")
            dimsum += (r['STR'] or 0) + (r['REL'] or 0) + (r['COG'] or 0)
        cnt = Counter(labels)
        maxc = max(cnt.values())
        # tie-break: alphabetically smallest (R table sorts names asc; which.max -> first)
        primary = sorted([lab for lab, c in cnt.items() if c == maxc])[0]
        out[k] = (
            max(r['STR'] for r in grp),
            max(r['REL'] for r in grp),
            max(r['COG'] for r in grp),
            primary,
            dimsum,
        )
    return out


def project(rows, cols, extra=None):
    """rows: list[dict]; cols: list of keys; extra: dict col->value constant.
    returns list[list] aligned to cols."""
    out = []
    for r in rows:
        row = []
        for c in cols:
            if extra is not None and c in extra:
                row.append(extra[c])
            else:
                row.append(r.get(c))
        out.append(row)
    return out


def generate_sheets(base, nodes_cols, nodes_rows, edges352, period_dfs, tag,
                    identity_col='身份'):
    """base: list[dict] with 13 keys.
    nodes_cols: list (may contain None for trailing).
    nodes_rows: list[list] aligned to nodes_cols.
    edges352: list[dict] 12 keys (7 base + STR,REL,COG,Primary_Dim,Dim_Count).
    period_dfs: dict p->list[dict], each dict has 7 base keys + STR,REL,COG,Primary_Dim,Dim_Count.
    tag: '748' or '746'.
    Returns OrderedDict sheet_name -> (cols, rows(list[list]))."""
    S = OrderedDict()
    nodes_by_id = {row[0]: row for row in nodes_rows}
    idmap = {row[0]: row[nodes_cols.index(identity_col)] for row in nodes_rows}

    BASE13 = ['source','target','label_s','label_t','relationship_type','relationship_dir',
              'period','STR','REL','COG','Primary_Dim','Secondary_Dim','Dim_Count']
    BASE12 = ['source','target','label_s','label_t','relationship_type','relationship_dir',
              'period','STR','REL','COG','Primary_Dim','Dim_Count']

    # ---- A ----
    S[f'A0_原始数据_{tag}'] = (list(BASE13), project(base, BASE13))
    S['A1_原始数据_352'] = (list(BASE12), project(edges352, BASE12))
    S['A2_节点表'] = (list(nodes_cols), [list(r) for r in nodes_rows])

    # ---- D ----
    d1 = [dict(r, is_directed=1, data_version='D1_有向原始') for r in base]
    d1_cols = BASE13 + ['is_directed','data_version']
    S[f'D1_{tag}_有向原始'] = (d1_cols, project(d1, d1_cols))

    # D2 undirected
    g2 = group_ordered(base, lambda r: pair_of(r['source'], r['target']))
    d2_rows = []
    for k, grp in g2.items():
        us, ut = u_pair(grp[0]['source'], grp[0]['target'])
        d2_rows.append({
            'source': us, 'target': ut,
            'STR': max(r['STR'] for r in grp), 'REL': max(r['REL'] for r in grp),
            'COG': max(r['COG'] for r in grp),
            'relationship_type': grp[0]['relationship_type'],
            'period': grp[0]['period'],
            'Primary_Dim': grp[0]['Primary_Dim'],
            'Secondary_Dim': grp[0]['Secondary_Dim'],
            'Dim_Count': grp[0]['Dim_Count'],
            'directed_count': len(grp),
            'is_directed': 0, 'data_version': 'D2_无向化',
        })
    d2_cols = ['source','target','STR','REL','COG','relationship_type','period',
               'Primary_Dim','Secondary_Dim','Dim_Count','directed_count','is_directed','data_version']
    S[f'D2_{tag}_无向化'] = (d2_cols, project(d2_rows, d2_cols))

    # D3/D4 bidirectionality: distinct directed (source,target) per pair
    pair_dirs = OrderedDict()
    for r in base:
        p = pair_of(r['source'], r['target'])
        pair_dirs.setdefault(p, set()).add((r['source'], r['target']))
    bi_pairs = {p for p, s in pair_dirs.items() if len(s) >= 2}
    d3_rows, d4_rows = [], []
    for r in base:
        p = pair_of(r['source'], r['target'])
        rr = dict(r, data_version='D3_双向互惠' if p in bi_pairs else 'D4_单向非互惠')
        if p in bi_pairs:
            d3_rows.append(rr)
        else:
            d4_rows.append(rr)
    d3_cols = BASE13 + ['data_version']
    S[f'D3_{tag}_双向互惠'] = (d3_cols, project(d3_rows, d3_cols))
    S[f'D4_{tag}_单向非互惠'] = (d3_cols, project(d4_rows, d3_cols))

    # D5 summary
    gbi = group_ordered([r for r in base if pair_of(r['source'], r['target']) in bi_pairs],
                        lambda r: pair_of(r['source'], r['target']))
    d5_rows = []
    for k, grp in gbi.items():
        d5_rows.append({
            'source': grp[0]['source'], 'target': grp[0]['target'],
            'n_edges': len(grp),
            'relationship_types': '; '.join(_stable_unique([r['relationship_type'] for r in grp])),
            'periods': '; '.join(_stable_unique([r['period'] for r in grp])),
            'STR': max(r['STR'] for r in grp), 'REL': max(r['REL'] for r in grp),
            'COG': max(r['COG'] for r in grp), 'data_version': 'D5_互惠对摘要',
        })
    d5_cols = ['source','target','n_edges','relationship_types','periods','STR','REL','COG','data_version']
    S[f'D5_{tag}_互惠对摘要'] = (d5_cols, project(d5_rows, d5_cols))

    # ---- W ----
    gw = group_ordered(base, lambda r: pair_of(r['source'], r['target']))
    w1_rows = []
    for k, grp in gw.items():
        us, ut = u_pair(grp[0]['source'], grp[0]['target'])
        w1_rows.append({
            'source': us, 'target': ut, 'weight_freq': len(grp),
            'STR': max(r['STR'] for r in grp), 'REL': max(r['REL'] for r in grp),
            'COG': max(r['COG'] for r in grp),
            'Primary_Dim': grp[0]['Primary_Dim'], 'Dim_Count': grp[0]['Dim_Count'],
            'data_version': 'W1_频次权重',
        })
    w1_cols = ['source','target','weight_freq','STR','REL','COG','Primary_Dim','Dim_Count','data_version']
    S['W1_352_频次权重'] = (w1_cols, project(w1_rows, w1_cols))

    # W2: edges352 + weight=1
    w2_rows = [dict(r, weight=1, data_version='W2_二元') for r in edges352]
    w2_cols = ['source','target','weight','label_s','label_t','relationship_type','relationship_dir',
               'period','STR','REL','COG','Primary_Dim','Dim_Count','data_version']
    S['W2_352_二元'] = (w2_cols, project(w2_rows, w2_cols))

    # W3: base + weight=1
    w3_rows = [dict(r, weight=1, data_version='W3_原始加权') for r in base]
    w3_cols = BASE13 + ['weight','data_version']
    S[f'W3_{tag}_原始加权'] = (w3_cols, project(w3_rows, w3_cols))

    # W4: weight_type_freq per (source,target,relationship_type); preserve base order
    g4 = group_ordered(base, lambda r: (r['source'], r['target'], r['relationship_type']))
    w4_size = {k: len(v) for k, v in g4.items()}
    w4_rows = []
    for r in base:
        k = (r['source'], r['target'], r['relationship_type'])
        w4_rows.append(dict(r, weight_type_freq=w4_size[k], data_version='W4_类型频次加权'))
    w4_cols = BASE13 + ['weight_type_freq','data_version']
    S[f'W4_{tag}_类型频次加权'] = (w4_cols, project(w4_rows, w4_cols))

    # W5: edges352 + weight_dim
    w5_rows = [dict(r, weight_dim=(r['STR'] or 0)*0.9 + (r['REL'] or 0)*0.6 + (r['COG'] or 0)*0.4,
                    data_version='W5_维度加权') for r in edges352]
    w5_cols = ['source','target','weight_dim','label_s','label_t','relationship_type','relationship_dir',
               'period','STR','REL','COG','Primary_Dim','Dim_Count','data_version']
    S['W5_352_维度加权'] = (w5_cols, project(w5_rows, w5_cols))

    # ---- R ----
    r1_rows = [dict(r, data_version='R1_原始') for r in base]
    r1_cols = BASE13 + ['data_version']
    S[f'R1_{tag}_原始'] = (r1_cols, project(r1_rows, r1_cols))

    g2t = group_ordered(base, lambda r: (r['source'], r['target'], r['relationship_type']))
    r2_rows = []
    for k, grp in g2t.items():
        r2_rows.append({
            'source': grp[0]['source'], 'target': grp[0]['target'],
            'relationship_type': grp[0]['relationship_type'], 'type_count': len(grp),
            'STR': max(r['STR'] for r in grp), 'REL': max(r['REL'] for r in grp),
            'COG': max(r['COG'] for r in grp),
            'period': grp[0]['period'], 'Primary_Dim': grp[0]['Primary_Dim'],
            'Dim_Count': grp[0]['Dim_Count'], 'data_version': 'R2_类型去重',
        })
    r2_cols = ['source','target','relationship_type','type_count','STR','REL','COG',
               'period','Primary_Dim','Dim_Count','data_version']
    r2_name = f'R2_{len(r2_rows)}_类型去重'
    S[r2_name] = (r2_cols, project(r2_rows, r2_cols))

    # R3 = D2 + data_version (overwrite)
    r3_rows = [dict(r, data_version='R3_节点对去重') for r in
               [dict((c, row[i]) for i, c in enumerate(d2_cols)) for row in project(d2_rows, d2_cols)]]
    S['R3_352_节点对去重'] = (d2_cols, project(r3_rows, d2_cols))

    # R4: pair,type type_freq; per pair pick max type_freq first
    # compute type_freq per (pair, relationship_type)
    pt = OrderedDict()
    for r in base:
        pt.setdefault((pair_of(r['source'],r['target']), r['relationship_type']), []).append(r)
    tf = {}
    for k, grp in pt.items():
        tf[k] = len(grp)
    # group by pair, choose row
    rp = group_ordered(base, lambda r: pair_of(r['source'], r['target']))
    r4_rows = []
    for k, grp in rp.items():
        best = None; bestf = -1
        for r in grp:
            f = tf[(k, r['relationship_type'])]
            if f > bestf:
                bestf = f; best = r
        r4_rows.append(dict(best, data_version='R4_主要类型保留'))
    r4_cols = BASE13 + ['data_version']
    S['R4_352_主要类型保留'] = (r4_cols, project(r4_rows, r4_cols))

    # R5
    r5_rows = [
        ['R1_原始', len(r1_rows), '无', '是', '全部'],
        ['R2_类型去重', len(r2_rows), '同source-target-type合并', '是', '同类型合并'],
        ['R3_节点对去重', len(d2_rows), '同source-target合并(无向)', '否', '第一条'],
        ['R4_主要类型保留', len(r4_rows), '同source-target保留最频繁类型', '是', '最频繁类型'],
    ]
    S['R5_去重对比表'] = (['版本','行数','去重逻辑','方向保留','类型保留'], r5_rows)

    # ---- T ----
    periods = ['P1','P2','P3','P4']
    t_directed_counts = []
    for i, p in enumerate(periods):
        pds = period_dfs[p]
        rows = [dict(r, data_version=f'T{i+1}_{tag}_{p}_有向') for r in pds]
        cols = ['source','target','label_s','label_t','relationship_type','relationship_dir',
                'period','STR','REL','COG','Primary_Dim','Dim_Count','data_version']
        S[f'T{i+1}_{tag}_{p}_有向'] = (cols, project(rows, cols))
        t_directed_counts.append(len(rows))

    t_undirected_counts = []
    for i, p in enumerate(periods):
        pds = period_dfs[p]
        g = group_ordered(pds, lambda r: pair_of(r['source'], r['target']))
        rows = []
        for k, grp in g.items():
            us, ut = u_pair(grp[0]['source'], grp[0]['target'])
            rows.append({
                'source': us, 'target': ut,
                'STR': max(r['STR'] for r in grp), 'REL': max(r['REL'] for r in grp),
                'COG': max(r['COG'] for r in grp),
                'relationship_type': grp[0]['relationship_type'],
                'Primary_Dim': grp[0]['Primary_Dim'], 'Dim_Count': grp[0]['Dim_Count'],
                'directed_count': len(grp), 'period': p,
                'data_version': f'T{4+i+1}_352_{p}_无向',
            })
        cols = ['source','target','STR','REL','COG','relationship_type','Primary_Dim',
                'Dim_Count','directed_count','period','data_version']
        S[f'T{4+i+1}_352_{p}_无向'] = (cols, project(rows, cols))
        t_undirected_counts.append(len(rows))

    t9_rows = []
    for i, p in enumerate(periods):
        dn = t_directed_counts[i]; un = t_undirected_counts[i]
        rate = 'N/A' if dn == 0 else f'{100*(1-un/dn):.1f}%'
        t9_rows.append([p, dn, un, rate])
    S['T9_四期对比汇总'] = (['时期','有向边数','无向边数','去重压缩率'], t9_rows)

    # ---- M ----
    dim_map = [('STR','结构'),('REL','关系'),('COG','认知')]
    m_counts_d = {}
    for i,(col,lab) in enumerate(dim_map):
        rows = [dict(r, data_version=f'M{i+1}_{tag}_{lab}_有向') for r in base if r[col]==1]
        S[f'M{i+1}_{tag}_{lab}_有向'] = (BASE13+['data_version'], project(rows, BASE13+['data_version']))
        m_counts_d[col] = len(rows)
    m_counts_u = {}
    for i,(col,lab) in enumerate(dim_map):
        rows = [dict(r, data_version=f'M{3+i+1}_352_{lab}_无向') for r in edges352 if r[col]==1]
        cols = BASE12+['data_version']
        S[f'M{3+i+1}_352_{lab}_无向'] = (cols, project(rows, cols))
        m_counts_u[col] = len(rows)
    # M7
    def combo(r):
        s,rl,c = r['STR'],r['REL'],r['COG']
        if s==1 and rl==0 and c==0: return 'STR_only'
        if s==0 and rl==1 and c==0: return 'REL_only'
        if s==0 and rl==0 and c==1: return 'COG_only'
        if s==1 and rl==1 and c==0: return 'STR_REL'
        if s==1 and rl==0 and c==1: return 'STR_COG'
        if s==0 and rl==1 and c==1: return 'REL_COG'
        if s==1 and rl==1 and c==1: return 'ALL_3'
        return 'None'
    m7_rows = [dict(r, Dim_Combo=combo(r)) for r in edges352]
    m7_cols = BASE12+['Dim_Combo']
    S['M7_352_维度组合'] = (m7_cols, project(m7_rows, m7_cols))
    cc = Counter(r['Dim_Combo'] for r in m7_rows)
    order = ['STR_only','REL_only','COG_only','STR_REL','STR_COG','REL_COG','ALL_3','None']
    m7s_rows = [[k, cc.get(k,0)] for k in order if cc.get(k,0) > 0]
    S['M7_维度组合汇总'] = (['组合','边数'], m7s_rows)
    # M8
    m8_rows = [
        ['结构(STR)', m_counts_d['STR'], m_counts_u['STR']],
        ['关系(REL)', m_counts_d['REL'], m_counts_u['REL']],
        ['认知(COG)', m_counts_d['COG'], m_counts_u['COG']],
    ]
    S['M8_三维度对比汇总'] = (['维度','有向边数','无向边数'], m8_rows)

    # ---- S ----
    def with_id(r):
        return dict(r, source_identity=idmap.get(r['source']),
                    target_identity=idmap.get(r['target']))
    base_id = [with_id(r) for r in base]
    s_cols = BASE13 + ['source_identity','target_identity','data_version']
    for i, it in enumerate(['皇帝','官员','僧人']):
        rows = [dict(r, data_version=f'S{i+1}_{tag}_{it}') for r in base_id
                if r['source_identity']==it or r['target_identity']==it]
        S[f'S{i+1}_{tag}_{it}'] = (s_cols, project(rows, s_cols))
    # S4 cross
    s4_rows = []
    for r in base_id:
        if r['source_identity'] != r['target_identity']:
            s4_rows.append(dict(r, cross_type=f"{r['source_identity']}-{r['target_identity']}",
                                data_version='S4_跨身份'))
    s4_cols = BASE13 + ['source_identity','target_identity','cross_type','data_version']
    S[f'S4_{tag}_跨身份'] = (s4_cols, project(s4_rows, s4_cols))
    # S5 same
    s5_rows = [dict(r, data_version='S5_同身份') for r in base_id
               if r['source_identity']==r['target_identity']]
    S[f'S5_{tag}_同身份'] = (s_cols, project(s5_rows, s_cols))
    # S6 summary
    s6 = OrderedDict()
    for r in base_id:
        if r['source_identity']==r['target_identity']:
            ct = f"{r['source_identity']}-{r['source_identity']}"
        else:
            ct = f"{r['source_identity']}-{r['target_identity']}"
        s6[ct] = s6.get(ct, 0) + 1
    S['S6_身份交叉汇总'] = (['身份组合','边数'], [[k,v] for k,v in s6.items()])

    # ---- E ----
    e0_rows = [list(nodes_by_id['MO00'])]
    S['E0_0阶_澄观属性'] = (list(nodes_cols), e0_rows)
    e1_rows = [dict(r, data_version='E1_1阶_澄观直接') for r in edges352
               if r['source']=='MO00' or r['target']=='MO00']
    e_cols = BASE12+['data_version']
    S['E1_1阶_澄观直接'] = (e_cols, project(e1_rows, e_cols))
    first_order = []
    seen = set()
    for r in e1_rows:
        for nid in (r['source'], r['target']):
            if nid not in seen:
                seen.add(nid); first_order.append(nid)
    e2_rows = [dict(r, data_version='E2_2阶_邻居间') for r in edges352
               if r['source'] in seen and r['target'] in seen
               and not (r['source']=='MO00' or r['target']=='MO00')]
    S['E2_2阶_邻居间'] = (e_cols, project(e2_rows, e_cols))
    # E3
    e3_cols = ['id','is_chengguan','order'] + [c for c in nodes_cols if c != 'id']
    e3_rows = []
    for nid in first_order:
        nrow = nodes_by_id[nid]
        rec = {'id': nid, 'is_chengguan': nid=='MO00',
               'order': 0 if nid=='MO00' else 1}
        for j, c in enumerate(nodes_cols):
            if c != 'id':
                rec[c] = nrow[j]
        e3_rows.append(rec)
    S['E3_1阶邻居节点'] = (e3_cols, project(e3_rows, e3_cols))
    e2_nodes = set()
    for r in e2_rows:
        e2_nodes.add(r['source']); e2_nodes.add(r['target'])
    e4_rows = [
        [0, 1, 0, '澄观自身'],
        [1, len(first_order)-1, len(e1_rows), '直接与澄观相连'],
        [2, len(e2_nodes), len(e2_rows), '澄观邻居之间'],
    ]
    S['E4_Ego汇总'] = (['阶数','节点数','边数','说明'], e4_rows)

    return S, r2_name


def _stable_unique(seq):
    out = []; seen = set()
    for x in seq:
        if x not in seen:
            seen.add(x); out.append(x)
    return out

def _find_base(base, rr):
    # rr is a copy of a base row dict; find original by identity of base dict
    for r in base:
        if r is rr:
            return r
    # fallback: compare content
    for r in base:
        if (r['source']==rr['source'] and r['target']==rr['target'] and
            r['relationship_type']==rr['relationship_type'] and r['period']==rr['period']):
            return r
    return base[0]
