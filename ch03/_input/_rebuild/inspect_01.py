# -*- coding: utf-8 -*-
"""Dump sheet map of DW_CGSC_多版本数据库_v4.xlsx (the _data copy) + diff check vs edges_746."""
import openpyxl, sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')

MV = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v4.xlsx"
A  = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"

def cell(v, n=14):
    s = "" if v is None else str(v)
    s = s.replace("\n", "\\n")
    return s[:n] + ("…" if len(s) > n else "")

wb = openpyxl.load_workbook(MV, read_only=True, data_only=True)
print("SHEETS:", len(wb.sheetnames))
for name in wb.sheetnames:
    ws = wb[name]
    rows = list(ws.iter_rows(values_only=True))
    if not rows:
        print(f"[{name}] EMPTY"); continue
    hdr = rows[0]
    data = rows[1:]
    ncols = len(hdr)
    print(f"\n=== {name} | data_rows={len(data)} | cols={ncols}")
    print("  HDR :", " | ".join(cell(h, 20) for h in hdr))
    for i, r in enumerate(data[:2]):
        print(f"  R{i+1}:", " | ".join(cell(v) for v in r))
    if len(data) > 2:
        print(f"  Rlast:", " | ".join(cell(v) for v in data[-1]))
wb.close()

# ---- diff A0_748 vs edges_746 ----
wb = openpyxl.load_workbook(A, read_only=True, data_only=True)
ws = wb["edges_746"]
rows = list(ws.iter_rows(values_only=True))
hdr = [str(h) for h in rows[0]]
idx = {h: i for i, h in enumerate(hdr)}
print("\n\n### edges_746 headers:", hdr)
print("edges_746 data_rows:", len(rows) - 1)
# period distribution
pcol = None
for cand in ["period", "时期", "P", "phase"]:
    if cand in idx: pcol = cand
print("period col:", pcol)
from collections import Counter
c = Counter(r[idx[pcol]] for r in rows[1:])
print("period dist:", dict(c))
new_edges = []
for r in rows[1:]:
    key = (r[idx.get("source",0)], r[idx.get("target",1)])
    new_edges.append(r)
wb.close()

wb = openpyxl.load_workbook(MV, read_only=True, data_only=True)
ws = wb["A0_原始数据_748"]
rows = list(ws.iter_rows(values_only=True))
hdr0 = [str(h) for h in rows[0]]
print("\nA0 headers:", hdr0)
print("A0 data_rows:", len(rows) - 1)
idx0 = {h: i for i, h in enumerate(hdr0)}
c0 = Counter(r[idx0.get("period", 2)] for r in rows[1:])
print("A0 period dist:", dict(c0))

# tuple comparison on common columns
def tups(rows, hdrs):
    out = []
    for r in rows[1:]:
        out.append(tuple(str(r[hdrs.index(h)]) if hdrs.index(h) < len(r) and r[hdrs.index(h)] is not None else "" for h in hdrs))
    return out
common = [h for h in hdr if h in hdr0]
t_new = tups(list(ws_edges(rows)) if False else [], [])
# simpler: use openpyxl again for edges
wb2 = openpyxl.load_workbook(A, read_only=True, data_only=True)
ws2 = wb2["edges_746"]
r2 = list(ws2.iter_rows(values_only=True))
common = [h for h in hdr if h in hdr0]
def mk(rows):
    out = []
    for r in rows[1:]:
        out.append(tuple(str(r[i]) if i < len(r) and r[i] is not None else "" for i in range(len(hdr))))
    return out
set_new = set(mk(r2))
set_old = set(mk(rows))
only_new = set_new - set_old
only_old = set_old - set_new
print("\nCOMMON cols:", common)
print("rows only in edges_746 (new):", len(only_new))
for r in list(only_new)[:10]: print("  NEW:", r)
print("rows only in A0_748 (old):", len(only_old))
for r in list(only_old)[:10]: print("  OLD:", r)
wb2.close()
wb.close()
