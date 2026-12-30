# -*- coding: utf-8 -*-
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
from collections import Counter

DIM = r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx"
NEW = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"

def rows_of(path, sheet):
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    ws = wb[sheet]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    data = [list(r) for r in it]
    wb.close()
    return hdr, data

dh, d748 = rows_of(DIM, 'edges748')
print("dim edges748 header:", dh)
print("dim rows:", len(d748))
pidx = {c:i for i,c in enumerate(dh)}
print("dim period values:", Counter(r[pidx['period']] for r in d748))
print("dim relationship_dir values:", Counter(r[pidx['relationship_dir']] for r in d748))
print("dim Primary_Dim values:", Counter(r[pidx['Primary_Dim']] for r in d748))
print("dim Secondary_Dim values:", Counter(r[pidx['Secondary_Dim']] for r in d748))
print("dim STR/REL/COG sample types:", [type(r[pidx['STR']]).__name__ for r in d748[:3]])

nh, e746 = rows_of(NEW, 'edges_746')
print("\nnew edges_746 header:", nh)
print("new edges_746 rows:", len(e746))
nidx = {c:i for i,c in enumerate(nh)}
print("new period values:", Counter(r[nidx['period']] for r in e746))
print("new relationship_dir values:", Counter(r[nidx['relationship_dir']] for r in e746))

# three corrections
print("\n--- correction check in dim edges748 ---")
for r in d748:
    s,t,rt,rd,p = r[pidx['source']],r[pidx['target']],r[pidx['relationship_type']],r[pidx['relationship_dir']],r[pidx['period']]
    if (s=='MO04' and t=='MO00') or (s=='MO00' and t=='MO04'):
        print("dim 牛头慧忠-MO00:", r)
    if s=='EM04' or t=='EM04':
        print("dim EM04 row:", r)

print("\n--- correction check in new edges_746 ---")
for r in e746:
    s,t,rt,rd,p = r[nidx['source']],r[nidx['target']],r[nidx['relationship_type']],r[nidx['relationship_dir']],r[nidx['period']]
    if (s=='MO04' and t=='MO00') or (s=='MO00' and t=='MO04'):
        print("new 牛头慧忠-MO00:", r)
    if s=='EM04' or t=='EM04':
        print("new EM04 row:", r)
    if s=='MO45' or t=='MO45':
        print("new MO45 row:", r)

# self loops
selfloops_dim = [r for r in d748 if r[pidx['source']]==r[pidx['target']]]
selfloops_new = [r for r in e746 if r[nidx['source']]==r[nidx['target']]]
print("\nself loops dim:", len(selfloops_dim), " new:", len(selfloops_new))
for r in selfloops_dim: print("  dim selfloop:", r)
for r in selfloops_new: print("  new selfloop:", r)

# nodes_total identity
hh, nodes = rows_of(NEW, 'nodes_total')
print("\nnodes_total header:", hh)
i_id = hh.index('身份')
print("身份 dist:", Counter(r[i_id] for r in nodes))
# MO00 row
for r in nodes:
    if r[0]=='MO00':
        print("MO00 row:", r)
