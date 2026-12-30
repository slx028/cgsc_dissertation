# -*- coding: utf-8 -*-
"""新构建：745 基础（删 P2 期德宗适->灵邃「政治系统」重复对后），输出 DW_CGSC_多版本数据库_v5_745.xlsx
派生自 new_driver.py（v5_746），仅改 tag/OUT/断言/order 中的版本号。new_driver.py 保持不动。"""
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import os
from collections import Counter
import openpyxl
sys.path.insert(0, r"D:\cgsc_dissertation\_data\_rebuild")
from core import generate_sheets, agg_22, agg_23, pair_of

DIM = r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx"
NEW = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"
OUT = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_745.xlsx"

def read_sheet(path, sheet):
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    ws = wb[sheet]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    rows = [list(r) for r in it]
    wb.close()
    return hdr, rows

# ---------- read dim edges748 ----------
dh, drows = read_sheet(DIM, 'edges748')
didx = {c:i for i,c in enumerate(dh)}
dim_rows = []
for r in drows:
    dim_rows.append({c: r[didx[c]] for c in dh})

# ---------- read new edges_746 / edges_352 / nodes ----------
h746, r746 = read_sheet(NEW, 'edges_746')
h352, r352 = read_sheet(NEW, 'edges_352')
nh, nrows = read_sheet(NEW, 'nodes_total')

# ---------- build new_base: edges_746 + dims by 5-tuple ----------
# lookup dim by (source,target,relationship_type,relationship_dir, period.lower())
dim_lookup = {}
for r in dim_rows:
    key = (r['source'], r['target'], r['relationship_type'], r['relationship_dir'],
           str(r['period']).lower())
    dim_lookup.setdefault(key, r)

BASE7 = ['source','target','label_s','label_t','relationship_type','relationship_dir','period']
new_base = []
miss = 0
for r in r746:
    rec = {c: r[i] for i, c in enumerate(h746)}
    key = (rec['source'], rec['target'], rec['relationship_type'], rec['relationship_dir'],
           str(rec['period']).lower())
    if key not in dim_lookup:
        miss += 1
        print("JOIN MISS:", rec)
        continue
    d = dim_lookup[key]
    for c in ['STR','REL','COG','Primary_Dim','Secondary_Dim','Dim_Count']:
        rec[c] = d[c]
    rec['period'] = str(rec['period']).upper()  # normalize P1-P4
    new_base.append(rec)

print("new_base rows:", len(new_base), "join miss:", miss)
assert len(new_base) == 745, f"new_base != 745: {len(new_base)}"
assert miss == 0

# multiset check: 7-col tuple (period lower) == edges_746 raw
def tup(rec, lower=False):
    p = str(rec['period']).lower() if lower else rec['period']
    return (rec['source'],rec['target'],rec['label_s'],rec['label_t'],
            rec['relationship_type'],rec['relationship_dir'],p)
base_ms = Counter(tup(r, lower=True) for r in new_base)
raw_ms = Counter(tup({c:r[i] for i,c in enumerate(h746)}, lower=True) for r in r746)
assert base_ms == raw_ms, "multiset mismatch"
print("multiset == edges_746 : OK")
pd_counter = Counter(r['period'] for r in new_base)
print("period dist:", pd_counter)
assert pd_counter == {'P1':45,'P2':218,'P3':253,'P4':229}, f"period dist mismatch: {pd_counter}"

# ---------- edges_352 inherit via 2.3 ----------
i352 = {c:i for i,c in enumerate(h352)}
e352_raw = [{c: r[i352[c]] for c in h352} for r in r352 if r[i352['source']] is not None]
a23 = agg_23(new_base)
edges352 = []
for r in e352_raw:
    k = pair_of(r['source'], r['target'])
    assert k in a23, f"352 pair missing: {k}"
    s,rl,c,pr,dc = a23[k]
    edges352.append(dict(r, STR=s, REL=rl, COG=c, Primary_Dim=pr, Dim_Count=dc))
print("edges352:", len(edges352))
assert len(edges352) == 352

# ---------- period_dfs: filter new_base by period, 2.2 agg join ----------
a22 = agg_22(new_base)
period_dfs = {}
for p in ['P1','P2','P3','P4']:
    pds = []
    for r in new_base:
        if r['period'] != p:
            continue
        k = pair_of(r['source'], r['target'])
        s,rl,c,pr,dc = a22[k]
        rec = {c2: r[c2] for c2 in BASE7}
        rec.update(STR=s, REL=rl, COG=c, Primary_Dim=pr, Dim_Count=dc)
        pds.append(rec)
    period_dfs[p] = pds
    print(f"{p}: {len(pds)} directed")
assert len(period_dfs['P1'])==45 and len(period_dfs['P2'])==218 and len(period_dfs['P3'])==253 and len(period_dfs['P4'])==229

# ---------- generate all sheets ----------
S, r2name = generate_sheets(new_base, nh, nrows, edges352, period_dfs, tag='745')
print("R2 name:", r2name)

# ---------- C0 / Z0 ----------
def series_id(name):
    import re
    if name.startswith('A'):
        return 'A-基础', re.sub(r'^A[0-9]_','',name)
    if name.startswith('D'):
        return 'D-方向性', re.sub(r'^D[0-9]_','',name)
    if name.startswith('W'):
        return 'W-加权', re.sub(r'^W[0-9]_','',name)
    if name.startswith('R'):
        return 'R-去重', re.sub(r'^R[0-9]_','',name)
    if name.startswith('T'):
        return 'T-时期', re.sub(r'^T[0-9]_','',name)
    if name.startswith('M'):
        return 'M-维度', re.sub(r'^M[0-9]_','',name)
    if name.startswith('S'):
        return 'S-身份', re.sub(r'^S[0-9]_','',name)
    if name.startswith('E'):
        return 'E-Ego', re.sub(r'^E[0-9]_','',name)
    return '其他', name

# build C0 over all sheets (placeholder rows for C0/Z0 themselves appended later)
c0_rows = []
for name,(cols,rows) in S.items():
    ser, sid = series_id(name)
    c0_rows.append([ser, sid, name, len(rows), ''])
# add rows for C0 and Z0 themselves
c0_rows.append(['其他','C0_比较框架总表','C0_比较框架总表', 49, ''])
c0_rows.append(['其他','Z0_数据字典','Z0_数据字典', 49, ''])
S['C0_比较框架总表'] = (['系列','编号','Sheet名称','行数','数据说明'], c0_rows)
z0_rows = [[r[0], r[1], r[2], r[3], f"{r[0]}-{r[1]}"] for r in c0_rows]
S['Z0_数据字典'] = (['系列','编号','Sheet名称','行数','数据说明'], z0_rows)

# ---------- desired sheet order ----------
order = ['A0_原始数据_745','A1_原始数据_352','A2_节点表',
 'D1_745_有向原始','D2_745_无向化','D3_745_双向互惠','D4_745_单向非互惠','D5_745_互惠对摘要',
 'W2_352_二元','W1_352_频次权重','W3_745_原始加权','W4_745_类型频次加权','W5_352_维度加权',
 'R1_745_原始', r2name,'R3_352_节点对去重','R4_352_主要类型保留','R5_去重对比表',
 'T1_745_P1_有向','T2_745_P2_有向','T3_745_P3_有向','T4_745_P4_有向',
 'T5_352_P1_无向','T6_352_P2_无向','T7_352_P3_无向','T8_352_P4_无向','T9_四期对比汇总',
 'M1_745_结构_有向','M2_745_关系_有向','M3_745_认知_有向',
 'M4_352_结构_无向','M5_352_关系_无向','M6_352_认知_无向',
 'M7_352_维度组合','M7_维度组合汇总','M8_三维度对比汇总',
 'S1_745_皇帝','S2_745_官员','S3_745_僧人','S4_745_跨身份','S5_745_同身份','S6_身份交叉汇总',
 'E0_0阶_澄观属性','E1_1阶_澄观直接','E2_2阶_邻居间','E3_1阶邻居节点','E4_Ego汇总',
 'C0_比较框架总表','Z0_数据字典']
assert set(order) == set(S.keys()), (set(order)^set(S.keys()))
print("total sheets:", len(order))
assert len(order) == 49

# ---------- write ----------
wb = openpyxl.Workbook()
wb.remove(wb.active)
for name in order:
    cols, rows = S[name]
    ws = wb.create_sheet(title=name)
    ws.append([('' if c is None else c) for c in cols])
    for r in rows:
        ws.append([('' if v is None else v) for v in r])
wb.save(OUT)
print("saved:", OUT, os.path.getsize(OUT), "bytes")
