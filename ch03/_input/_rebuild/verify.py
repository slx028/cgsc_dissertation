# -*- coding: utf-8 -*-
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
from collections import Counter

NEW = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_746.xlsx"
OLD = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v4.xlsx"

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
old = load(OLD)

# expected new counts (from agent-hint)
exp = {
 'A0_原始数据_746':746,'A1_原始数据_352':352,'A2_节点表':85,
 'D1_746_有向原始':746,'D2_746_无向化':352,'D3_746_双向互惠':552,'D4_746_单向非互惠':194,
 'W1_352_频次权重':352,'W2_352_二元':352,'W3_746_原始加权':746,'W4_746_类型频次加权':746,'W5_352_维度加权':352,
 'R1_746_原始':746,'R2_622_类型去重':622,'R3_352_节点对去重':352,'R4_352_主要类型保留':352,'R5_去重对比表':4,
 'T1_746_P1_有向':45,'T2_746_P2_有向':219,'T3_746_P3_有向':253,'T4_746_P4_有向':229,
 'M1_746_结构_有向':455,'M2_746_关系_有向':363,'M3_746_认知_有向':395,
 'M4_352_结构_无向':243,'M5_352_关系_无向':173,'M6_352_认知_无向':191,
 'M7_352_维度组合':352,'M8_三维度对比汇总':3,
 'S1_746_皇帝':373,'S2_746_官员':443,'S3_746_僧人':422,'S4_746_跨身份':492,'S5_746_同身份':254,
 'E0_0阶_澄观属性':1,'E1_1阶_澄观直接':84,'E2_2阶_邻居间':268,'E3_1阶邻居节点':85,'E4_Ego汇总':3,
}

print("=== 行数断言 ===")
fails = []
for name, ec in exp.items():
    nc = len(new[name][1])
    ok = nc==ec
    if not ok: fails.append((name, nc, ec))
    print(f"  {'OK ' if ok else 'FAIL'} {name:26s} new={nc:4d} exp={ec}")
# computed sheets
for name in ['D5_746_互惠对摘要','T5_352_P1_无向','T6_352_P2_无向','T7_352_P3_无向','T8_352_P4_无向',
             'T9_四期对比汇总','M7_维度组合汇总','S6_身份交叉汇总','C0_比较框架总表','Z0_数据字典']:
    print(f"  (calc) {name:26s} new={len(new[name][1])}")
print("FAILS:", fails)

# --- correction checks ---
print("\n=== 三处边修正 ===")
def find_in(name, pred):
    h, rows = new[name]
    idx = {c:i for i,c in enumerate(h)}
    return [r for r in rows if pred(r, idx)]

# 1) 牛头慧忠->澄观 师徒 in A0/D1/W3/W4/R1 should be P1x1+P2x1 = 2 rows
for sh in ['A0_原始数据_746','D1_746_有向原始','W3_746_原始加权','W4_746_类型频次加权','R1_746_原始']:
    h, rows = new[sh]; idx={c:i for i,c in enumerate(h)}
    hits = [r for r in rows if r[idx['source']]=='MO04' and r[idx['target']]=='MO00' and r[idx['relationship_type']]=='师徒']
    pd = Counter(r[idx['period']] for r in hits)
    print(f"  {sh}: 牛头慧忠->澄观师徒 rows={len(hits)} period={dict(pd)}")

# 2) no 德宗适->智真 政治系统 anywhere; 德宗适->智真 only 译经
for sh in ['A0_原始数据_746','D1_746_有向原始','R1_746_原始']:
    h, rows = new[sh]; idx={c:i for i,c in enumerate(h)}
    bad = [r for r in rows if r[idx['source']]=='EM04' and r[idx['target']]=='MO44' and r[idx['relationship_type']]=='政治系统']
    good = [r for r in rows if r[idx['source']]=='EM04' and r[idx['target']]=='MO44']
    print(f"  {sh}: EM04->MO44 政治系统 rows={len(bad)}; EM04->MO44 all types={[r[idx['relationship_type']] for r in good]}")

# 3) no self loops; MO45->MO44 exists
for sh in ['A0_原始数据_746','D1_746_有向原始']:
    h, rows = new[sh]; idx={c:i for i,c in enumerate(h)}
    sl = [r for r in rows if r[idx['source']]==r[idx['target']]]
    m45 = [r for r in rows if r[idx['source']]=='MO45' and r[idx['target']]=='MO44']
    print(f"  {sh}: selfloops={len(sl)}; MO45->MO44 rows={[(r[idx['relationship_type']],r[idx['period']]) for r in m45]}")

# --- internal consistency ---
print("\n=== 内部自洽 ===")
h,rows=new['S6_身份交叉汇总']; print("  S6:", [(r[0],r[1]) for r in rows])
h,rows=new['T9_四期对比汇总']; print("  T9:", [tuple(r) for r in rows])
h,rows=new['M8_三维度对比汇总']; print("  M8:", [tuple(r) for r in rows])
h,rows=new['R5_去重对比表']; print("  R5:", [tuple(r) for r in rows])
h,rows=new['M7_维度组合汇总']; print("  M7汇总:", [tuple(r) for r in rows])
# S4+S5 == 746
print("  S4+S5 =", len(new['S4_746_跨身份'][1])+len(new['S5_746_同身份'][1]))

# --- old->new comparison ---
print("\n=== 旧->新 sheet 名称与行数对照 ===")
old_map = {'A0_原始数据_748':'A0_原始数据_746','A1_原始数据_352':'A1_原始数据_352','A2_节点表':'A2_节点表',
 'D1_748_有向原始':'D1_746_有向原始','D2_748_无向化':'D2_746_无向化','D3_748_双向互惠':'D3_746_双向互惠',
 'D4_748_单向非互惠':'D4_746_单向非互惠','D5_748_互惠对摘要':'D5_746_互惠对摘要',
 'W2_352_二元':'W2_352_二元','W1_352_频次权重':'W1_352_频次权重','W3_748_原始加权':'W3_746_原始加权',
 'W4_748_类型频次加权':'W4_746_类型频次加权','W5_352_维度加权':'W5_352_维度加权',
 'R1_748_原始':'R1_746_原始','R2_600_类型去重':'R2_622_类型去重','R3_352_节点对去重':'R3_352_节点对去重',
 'R4_352_主要类型保留':'R4_352_主要类型保留','R5_去重对比表':'R5_去重对比表',
 'T1_748_P1_有向':'T1_746_P1_有向','T2_748_P2_有向':'T2_746_P2_有向','T3_748_P3_有向':'T3_746_P3_有向',
 'T4_748_P4_有向':'T4_746_P4_有向','T5_352_P1_无向':'T5_352_P1_无向','T6_352_P2_无向':'T6_352_P2_无向',
 'T7_352_P3_无向':'T7_352_P3_无向','T8_352_P4_无向':'T8_352_P4_无向','T9_四期对比汇总':'T9_四期对比汇总',
 'M1_748_结构_有向':'M1_746_结构_有向','M2_748_关系_有向':'M2_746_关系_有向','M3_748_认知_有向':'M3_746_认知_有向',
 'M4_352_结构_无向':'M4_352_结构_无向','M5_352_关系_无向':'M5_352_关系_无向','M6_352_认知_无向':'M6_352_认知_无向',
 'M7_352_维度组合':'M7_352_维度组合','M7_维度组合汇总':'M7_维度组合汇总','M8_三维度对比汇总':'M8_三维度对比汇总',
 'S1_748_皇帝':'S1_746_皇帝','S2_748_官员':'S2_746_官员','S3_748_僧人':'S3_746_僧人',
 'S4_748_跨身份':'S4_746_跨身份','S5_748_同身份':'S5_746_同身份','S6_身份交叉汇总':'S6_身份交叉汇总',
 'E0_0阶_澄观属性':'E0_0阶_澄观属性','E1_1阶_澄观直接':'E1_1阶_澄观直接','E2_2阶_邻居间':'E2_2阶_邻居间',
 'E3_1阶邻居节点':'E3_1阶邻居节点','E4_Ego汇总':'E4_Ego汇总',
 'C0_比较框架总表':'C0_比较框架总表','Z0_数据字典':'Z0_数据字典'}
print(f"{'旧 sheet':26s} {'旧行':>5s} -> {'新 sheet':26s} {'新行':>5s}")
for o,n in old_map.items():
    oc = len(old[o][1]); nc = len(new[n][1])
    print(f"{o:26s} {oc:5d} -> {n:26s} {nc:5d}")
