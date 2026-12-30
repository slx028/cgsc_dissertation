# -*- coding: utf-8 -*-
"""独立复核（组织方）：只读核对 v5_745 关键数字、删除残留、主数据一致性、旧库未动。"""
import sys, io, os
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
from collections import Counter

NEW = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_745.xlsx"
OLD = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_746.xlsx"
A   = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"

def load(path):
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    out = {}
    for ws in wb.worksheets:
        it = ws.iter_rows(values_only=True)
        hdr = list(next(it))
        rows = [list(r) for r in it]
        out[ws.title] = (hdr, rows)
    wb.close()
    return out

new = load(NEW)
print("new sheets 总数:", len(new))
anchors = ['A0_原始数据_745','A1_原始数据_352','A2_节点表','D1_745_有向原始','D2_745_无向化',
           'D3_745_双向互惠','D4_745_单向非互惠','W1_352_频次权重','W2_352_二元','W3_745_原始加权',
           'W4_745_类型频次加权','W5_352_维度加权','R1_745_原始','R3_352_节点对去重',
           'R4_352_主要类型保留','R5_去重对比表','T1_745_P1_有向','T2_745_P2_有向',
           'T3_745_P3_有向','T4_745_P4_有向','E1_1阶_澄观直接','E2_2阶_邻居间',
           'E3_1阶邻居节点','E4_Ego汇总']
print("--- 锚点 ---")
for n in anchors:
    h, rows = new.get(n, (None, []))
    print(f"  {n}: {len(rows)}" + ("" if h is not None else "   <<MISSING"))
r2 = {k: len(new[k][1]) for k in new if k.startswith('R2_')}
print("  R2 sheets:", r2)
print("  C0:", len(new['C0_比较框架总表'][1]), " Z0:", len(new['Z0_数据字典'][1]))

print("--- 删除残留检查（全库扫描） ---")
bad = 0
for n, (h, rows) in new.items():
    idx = {c: i for i, c in enumerate(h)}
    if 'source' in idx and 'target' in idx and 'relationship_type' in idx:
        for r in rows:
            if (r[idx['source']] == 'EM04' and r[idx['target']] == 'MO36'
                    and r[idx['relationship_type']] == '政治系统'):
                bad += 1
print("  EM04→MO36 政治系统 残留:", bad)

print("--- A0 与 A.edges_746 多重集一致性 ---")
ah, arows = load(A)['edges_746']
a_idx = {c: i for i, c in enumerate(ah)}
h0, r0 = new['A0_原始数据_745']
n_idx = {c: i for i, c in enumerate(h0)}
cols7 = ['source', 'target', 'label_s', 'label_t', 'relationship_type', 'relationship_dir', 'period']
amulti = Counter(tuple(r[a_idx[c]] for c in cols7) for r in arows)
nmulti = Counter(tuple(r[n_idx[c]] for c in cols7) for r in r0)
print("  新-旧 差集:", dict(nmulti - amulti), " 旧-新 差集:", dict(amulti - nmulti))
print("  A0 期分布:", dict(Counter(r[n_idx['period']] for r in r0)))

print("--- A2 身份分布 ---")
h2, r2_ = new['A2_节点表']
i2 = {c: i for i, c in enumerate(h2)}
print("  ", dict(Counter(r[i2['身份']] for r in r2_)))

print("--- 主数据 A 检查 ---")
A_ = load(A)
for sh, exp in [('edges_746', 745), ('edges_607', 606), ('edges_352', 352),
                ('P1_edges', 45), ('P2_edges', 218), ('nodes_total', 85)]:
    h, rows = A_[sh]
    print(f"  A.{sh} = {len(rows)} (期望 {exp})")

print("--- 新库内部一致性 ---")
t = [len(new[f'T{i}_745_{p}_有向'][1]) for i, p in [(1, 'P1'), (2, 'P2'), (3, 'P3'), (4, 'P4')]]
print("  T1-T4:", t, " 和:", sum(t))
d3 = len(new['D3_745_双向互惠'][1]); d4 = len(new['D4_745_单向非互惠'][1])
s4 = len(new['S4_745_跨身份'][1]); s5 = len(new['S5_745_同身份'][1])
print("  D3+D4:", d3 + d4, " S4+S5:", s4 + s5)

print("--- 旧文件未动检查 ---")
print("  v5_746 字节:", os.path.getsize(OLD), "(此前记录 828316)")
print("  v5_745 字节:", os.path.getsize(NEW))
print("  备份存在:", os.path.exists(r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_745.xlsx.bak_20261025"))
