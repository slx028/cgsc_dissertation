# -*- coding: utf-8 -*-
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
NEW = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_746.xlsx"
wb = openpyxl.load_workbook(NEW, read_only=True, data_only=True)
for sh in ['T1_746_P1_有向','T2_746_P2_有向','T3_746_P3_有向','T4_746_P4_有向',
           'T5_352_P1_无向','A0_原始数据_746','R2_622_类型去重','E3_1阶邻居节点','C0_比较框架总表']:
    ws = wb[sh]
    it = ws.iter_rows(values_only=True)
    hdr = list(next(it))
    r1 = list(next(it))
    print(f"[{sh}]")
    print("  hdr:", hdr)
    print("  row1:", r1)

# scan any cell containing '748'
print("\n--- scan for '748' residue ---")
hits = 0
for ws in wb.worksheets:
    for row in ws.iter_rows(values_only=True):
        for v in row:
            if isinstance(v,str) and '748' in v:
                hits += 1
                if hits < 10: print("  ", ws.title, v)
print("total '748' cells:", hits)
wb.close()
