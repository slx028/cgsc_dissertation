# -*- coding: utf-8 -*-
"""Verify inputs for the multi-version DB rebuild."""
import openpyxl, sys, io
from collections import Counter
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')

DIM = r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx"
A   = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"

def norm_period(v):
    return str(v).strip().lower() if v is not None else ""

wb = openpyxl.load_workbook(DIM, read_only=True, data_only=True)
print("DIM sheetnames:", wb.sheetnames)
# find the edges-748-like sheet
target = None
for n in wb.sheetnames:
    if "748" in n or "edges" in n.lower():
        ws = wb[n]
        rows = list(ws.iter_rows(values_only=True))
        print(f"[DIM:{n}] data_rows={len(rows)-1} cols={len(rows[0])}")
        print("   hdr:", [str(h) for h in rows[0]])
        target = (n, rows)
wb.close()
assert target is not None, "no 748 sheet found in dim file"
dim_name, dim_rows = target
hdr_dim = [str(h) for h in dim_rows[0]]
idx_dim = {h: i for i, h in enumerate(hdr_dim)}

# load edges_746 + other sheets from corrected A file
wb = openpyxl.load_workbook(A, read_only=True, data_only=True)
print("\nA sheetnames:", wb.sheetnames)
es = wb["edges_746"]; erows = list(es.iter_rows(values_only=True))
hdr_e = [str(h) for h in erows[0]]
print("edges_746 data_rows:", len(erows)-1, "hdr:", hdr_e)
print("edges_746 period dist:", dict(Counter(norm_period(r[6]) for r in erows[1:])))

# P1-P4 edges sheets
for p in ["P1","P2","P3","P4"]:
    found = [n for n in wb.sheetnames if n.lower() == (p+"_edges").lower() or n.lower().startswith((p+"_edges").lower())]
    for n in found:
        ws = wb[n]; rows = list(ws.iter_rows(values_only=True))
        print(f"[A:{n}] data_rows={len(rows)-1} hdr={[str(h) for h in rows[0]][:8]}")

# edges_352 dims?
ws = wb["edges_352"]; r352 = list(ws.iter_rows(values_only=True))
hdr352 = [str(h) for h in r352[0]]
print("\nedges_352 data_rows:", len(r352)-1, "hdr:", hdr352)
print("edges_352 has dims:", all(c in hdr352 for c in ["STR","REL","COG"]))
print("edges_352 dir dist:", dict(Counter(r[hdr352.index('relationship_dir')] for r in r352[1:])))

# nodes_total identity
ws = wb["nodes_total"]; nr = list(ws.iter_rows(values_only=True))
hdrn = [str(h) for h in nr[0]]
idi = hdrn.index("身份")
print("\nnodes_total rows:", len(nr)-1, "identity dist:", dict(Counter(r[idi] for r in nr[1:])))

# ---- DIFF dim-748 vs edges_746 on 7 cols (period case-normalized) ----
cols = ["source","target","label_s","label_t","relationship_type","relationship_dir","period"]
def tup_of(rows, hdr, idxmap):
    out = set()
    for r in rows[1:]:
        out.add(tuple((str(r[idxmap[c]]) if r[idxmap[c]] is not None else "") if c != "period"
                      else norm_period(r[idxmap[c]]) for c in cols))
    return out
idx_e = {h: i for i, h in enumerate(hdr_e)}
set_dim = tup_of(dim_rows, hdr_dim, idx_dim)
set_e = tup_of(erows, hdr_e, idx_e)
only_dim = set_dim - set_e
only_e = set_e - set_dim
print("\nDIFF: rows only in DIM(748):", len(only_dim))
for t in sorted(only_dim): print("   DIM-only:", t)
print("DIFF: rows only in edges_746:", len(only_e))
for t in sorted(only_e): print("   E746-only:", t)

# ---- specific edges in dim file ----
print("\n--- dim 748: key edges ---")
for r in dim_rows[1:]:
    s, t = r[idx_dim['source']], r[idx_dim['target']]
    if (s, t) in {("MO04","MO00"),("MO00","MO04"),("EM04","MO44"),("MO45","MO44"),("EM04","MO36"),("MO45","MO45"),("EM04","MO45")}:
        print("   ", tuple(str(x) if x is not None else "" for x in r[:7]), "| dims:", r[7:10])
print("--- edges_746: key edges ---")
for r in erows[1:]:
    s, t = r[0], r[1]
    if (s, t) in {("MO04","MO00"),("MO00","MO04"),("EM04","MO44"),("MO45","MO44"),("EM04","MO36"),("MO45","MO45")}:
        print("   ", tuple(str(x) if x is not None else "" for x in r))
wb.close()
