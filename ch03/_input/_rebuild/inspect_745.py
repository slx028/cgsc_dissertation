# -*- coding: utf-8 -*-
"""检查更新后的主数据 A/B 与 dim 文件：sheet 名、行数、期分布、德宗适→灵邃行。"""
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
from collections import Counter

FILES = {
    'A':   r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx",
    'B':   r"D:\cgsc_dissertation\_data\0_CGSC_v1.0_85_4p.xlsx",
    'DIM': r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx",
}

for tag, path in FILES.items():
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    print(f"=== {tag}: {path}")
    for ws in wb.worksheets:
        n = ws.max_row - 1 if ws.max_row else 0
        print(f"  {ws.title}: rows={n} cols={ws.max_column}")
    wb.close()

print()
print("=== A 各边表明细 ===")
path = FILES['A']
wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
for sh in wb.sheetnames:
    ws = wb[sh]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    rows = [list(r) for r in it]
    idx = {c: i for i, c in enumerate(hdr)}
    print(f"-- sheet '{sh}': n={len(rows)}  cols={hdr}")
    if 'period' in idx and rows:
        pd = Counter(str(r[idx['period']]) for r in rows if r[idx['period']] is not None)
        print(f"   period分布: {dict(pd)}")
    if 'label_s' in idx and 'label_t' in idx:
        hits = [r for r in rows
                if r[idx['label_s']] is not None and r[idx['label_t']] is not None
                and '德宗' in str(r[idx['label_s']]) and '灵邃' in str(r[idx['label_t']])]
        for r in hits:
            rel = r[idx.get('relationship_type', -1)] if 'relationship_type' in idx else '?'
            per = r[idx['period']] if 'period' in idx else '?'
            src = r[idx['source']] if 'source' in idx else '?'
            tgt = r[idx['target']] if 'target' in idx else '?'
            print(f"   德宗适→灵邃: {src}->{tgt} 关系={rel} 期={per}")
wb.close()

print()
print("=== B 各边表明细 ===")
wb = openpyxl.load_workbook(FILES['B'], read_only=True, data_only=True)
for sh in wb.sheetnames:
    ws = wb[sh]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    rows = [list(r) for r in it]
    idx = {c: i for i, c in enumerate(hdr)}
    print(f"-- sheet '{sh}': n={len(rows)}  cols={hdr}")
    if 'period' in idx and rows:
        pd = Counter(str(r[idx['period']]) for r in rows if r[idx['period']] is not None)
        print(f"   period分布: {dict(pd)}")
    if 'label_s' in idx and 'label_t' in idx:
        hits = [r for r in rows
                if r[idx['label_s']] is not None and r[idx['label_t']] is not None
                and '德宗' in str(r[idx['label_s']]) and '灵邃' in str(r[idx['label_t']])]
        for r in hits:
            rel = r[idx.get('relationship_type', -1)] if 'relationship_type' in idx else '?'
            per = r[idx['period']] if 'period' in idx else '?'
            src = r[idx['source']] if 'source' in idx else '?'
            tgt = r[idx['target']] if 'target' in idx else '?'
            print(f"   德宗适→灵邃: {src}->{tgt} 关系={rel} 期={per}")
wb.close()

print()
print("=== DIM edges748 期分布与德宗适→灵邃行 ===")
wb = openpyxl.load_workbook(FILES['DIM'], read_only=True, data_only=True)
for sh in wb.sheetnames:
    ws = wb[sh]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    rows = [list(r) for r in it]
    idx = {c: i for i, c in enumerate(hdr)}
    print(f"-- sheet '{sh}': n={len(rows)}  cols={hdr}")
    if sh.lower() == 'edges748':
        if 'period' in idx:
            pd = Counter(str(r[idx['period']]) for r in rows if r[idx['period']] is not None)
            print(f"   period分布: {dict(pd)}")
        if 'label_s' in idx and 'label_t' in idx:
            hits = [r for r in rows
                    if r[idx['label_s']] is not None and r[idx['label_t']] is not None
                    and '德宗' in str(r[idx['label_s']]) and '灵邃' in str(r[idx['label_t']])]
            for r in hits:
                rel = r[idx.get('relationship_type', -1)] if 'relationship_type' in idx else '?'
                per = r[idx['period']] if 'period' in idx else '?'
                print(f"   德宗适→灵邃: 关系={rel} 期={per}")
wb.close()
