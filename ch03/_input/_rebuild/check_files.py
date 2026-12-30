# -*- coding: utf-8 -*-
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl

DIM = r"D:\【三版本数据库】\three_dimension_edges_多维度归属.xlsx"
NEW = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"
OLDV4 = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v4.xlsx"
OLDNEO = r"D:\【三版本数据库】\nodes85+edges(p1-p4).xlsx"

def dump(path, tag):
    print("="*70)
    print(f"[{tag}] {path}")
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    for ws in wb.worksheets:
        rows = ws.max_row
        cols = ws.max_column
        hdr = [c.value for c in next(ws.iter_rows(min_row=1, max_row=1))]
        print(f"  - '{ws.title}': rows={rows} cols={cols}")
        print(f"      header={hdr}")
    wb.close()

dump(DIM, "DIM")
dump(NEW, "NEW corrected node_edge")
dump(OLDV4, "OLD v4 output")
dump(OLDNEO, "OLD 18:05 node_edge")
