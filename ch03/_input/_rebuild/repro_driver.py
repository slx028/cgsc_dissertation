# -*- coding: utf-8 -*-
"""复现验证：用旧输入(dim edges748 原样 + 旧 node_edge 的 edges_352/P1-P4_edges/nodes_total)
跑 generate_sheets，比对旧 v4 行数。"""
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
sys.path.insert(0, r"D:\cgsc_dissertation\_data\_rebuild")
from core import generate_sheets, agg_22, agg_23, pair_of

DIM = r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx"
OLDNEO = r"D:\【三版本数据库】\nodes85+edges(p1-p4).xlsx"
OLDV4 = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v4.xlsx"

def read_sheet(path, sheet):
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    ws = wb[sheet]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    rows = [list(r) for r in it]
    wb.close()
    return hdr, rows

# --- base = dim edges748 (13 cols) ---
dh, drows = read_sheet(DIM, 'edges748')
didx = {c:i for i,c in enumerate(dh)}
base = []
for r in drows:
    base.append({c: r[didx[c]] for c in dh})
# period lowercase as-is
print("base rows:", len(base))

# --- nodes_total ---
nh, nrows = read_sheet(OLDNEO, 'nodes_total')
print("nodes cols:", nh)

# --- edges_352 raw ---
h352, r352 = read_sheet(OLDNEO, 'edges_352')
i352 = {c:i for i,c in enumerate(h352)}
e352_raw = []
for r in r352:
    e352_raw.append({c: r[i352[c]] for c in h352})
print("edges352 raw:", len(e352_raw))

# 2.3 agg over base
a23 = agg_23(base)
edges352 = []
miss = 0
for r in e352_raw:
    k = pair_of(r['source'], r['target'])
    if k not in a23:
        miss += 1
        continue
    s,rl,c,pr,dc = a23[k]
    edges352.append(dict(r, STR=s, REL=rl, COG=c, Primary_Dim=pr, Dim_Count=dc))
print("edges352 inherited:", len(edges352), "miss:", miss)

# --- period_dfs from old P sheets ---
a22 = agg_22(base)
period_dfs = {}
for p in ['P1','P2','P3','P4']:
    h, rows = read_sheet(OLDNEO, f'{p}_edges')
    pi = {c:i for i,c in enumerate(h) if c is not None}
    pds = []
    for r in rows:
        if r[pi['source']] is None:
            continue
        rec = {c: (r[pi[c]] if c in pi else None) for c in
               ['source','target','label_s','label_t','relationship_type','relationship_dir']}
        rec['period'] = r[pi['period']] if 'period' in pi else p
        k = pair_of(rec['source'], rec['target'])
        s,rl,c,pr,dc = a22[k]
        rec.update(STR=s, REL=rl, COG=c, Primary_Dim=pr, Dim_Count=dc)
        pds.append(rec)
    period_dfs[p] = pds
    print(f"{p}_edges rows used:", len(pds))

S, r2name = generate_sheets(base, nh, nrows, edges352, period_dfs, tag='748')
print("R2 sheet name:", r2name)

# --- old v4 row counts ---
oh, orows = read_sheet(OLDV4, None) if False else (None, None)
wb = openpyxl.load_workbook(OLDV4, read_only=True, data_only=True)
old_counts = {}
for ws in wb.worksheets:
    old_counts[ws.title] = ws.max_row - 1
wb.close()

# expected (old v4) key numbers
print("\n=== 复现比对 (new_rows vs old_v4_rows) ===")
mismatch = []
for name, (cols, rows) in S.items():
    nc = len(rows)
    oc = old_counts.get(name, 'MISSING')
    flag = '' if nc == oc else '  <<< MISMATCH'
    if nc != oc:
        mismatch.append((name, nc, oc))
    print(f"  {name:28s} new={nc:4d}  old={oc}{flag}")

print("\nMISMATCHES:", mismatch)
