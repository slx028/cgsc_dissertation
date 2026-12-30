# -*- coding: utf-8 -*-
"""核验 v5_745.xlsx：锚点断言、删除验证、内部自洽、旧(v5_746)->新(v5_745) 49 表对照。
派生自 verify.py（v5_746），verify.py 保持不动。"""
import sys, io
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8', errors='replace')
import openpyxl
from collections import Counter

NEW = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_745.xlsx"
OLD = r"D:\cgsc_dissertation\_data\DW_CGSC_多版本数据库_v5_746.xlsx"
SRC = r"D:\cgsc_dissertation\_data\nodes85+edges(p1-p4).xlsx"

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
src = load(SRC)

print("=== 自检 ===")
print("  new sheet count:", len(new), "(expect 49)")
assert len(new) == 49
print("  old sheet count:", len(old))

# expected anchors (task-specified)
exp = {
 'A0_原始数据_745':745,'A1_原始数据_352':352,'A2_节点表':85,
 'D1_745_有向原始':745,'D2_745_无向化':352,
 'W1_352_频次权重':352,'W2_352_二元':352,'W3_745_原始加权':745,'W4_745_类型频次加权':745,'W5_352_维度加权':352,
 'R1_745_原始':745,'R2_621_类型去重':621,'R3_352_节点对去重':352,'R4_352_主要类型保留':352,'R5_去重对比表':4,
 'T1_745_P1_有向':45,'T2_745_P2_有向':218,'T3_745_P3_有向':253,'T4_745_P4_有向':229,
 'E1_1阶_澄观直接':84,'E2_2阶_邻居间':268,'E3_1阶邻居节点':85,'E4_Ego汇总':3,
}

print("\n=== 行数锚点断言 ===")
fails = []
for name, ec in exp.items():
    nc = len(new[name][1])
    ok = nc==ec
    if not ok: fails.append((name, nc, ec))
    print(f"  {'PASS' if ok else 'FAIL'} {name:26s} new={nc:4d} exp={ec}")

# D3+D4 = 745 (anchor as sum)
d3 = len(new['D3_745_双向互惠'][1]); d4 = len(new['D4_745_单向非互惠'][1])
print(f"  D3={d3}  D4={d4}  D3+D4={d3+d4}  (expect sum=745) {'PASS' if d3+d4==745 else 'FAIL'}")
if d3+d4!=745: fails.append(('D3+D4', d3+d4, 745))

# computed sheets print
print("\n=== 计算型 sheet 实际行数 ===")
for name in ['D5_745_互惠对摘要','T5_352_P1_无向','T6_352_P2_无向','T7_352_P3_无向','T8_352_P4_无向',
             'T9_四期对比汇总',
             'M1_745_结构_有向','M2_745_关系_有向','M3_745_认知_有向',
             'M4_352_结构_无向','M5_352_关系_无向','M6_352_认知_无向',
             'M7_352_维度组合','M7_维度组合汇总','M8_三维度对比汇总',
             'S1_745_皇帝','S2_745_官员','S3_745_僧人','S4_745_跨身份','S5_745_同身份','S6_身份交叉汇总',
             'E0_0阶_澄观属性','C0_比较框架总表','Z0_数据字典']:
    print(f"  {name:26s} rows={len(new[name][1])}")
print("FAILS:", fails)

# --- deletion verification ---
print("\n=== 删除验证：全库不得出现 EM04->MO36 政治系统 ===")
def cols_idx(h): return {c:i for i,c in enumerate(h)}
bad_total = 0
em04_types = Counter()
for name,(h,rows) in new.items():
    idx = cols_idx(h)
    if 'source' not in idx or 'target' not in idx: continue
    for r in rows:
        if r[idx['source']]=='EM04' and r[idx['target']]=='MO36':
            rt = r[idx['relationship_type']] if 'relationship_type' in idx else '?'
            em04_types[rt] += 1
            if rt=='政治系统':
                bad_total += 1
                print("  !! 残留政治系统:", name, r)
print("  EM04->MO36 全部类型计数:", dict(em04_types))
print("  残留「政治系统」行数:", bad_total, "(expect 0)", "PASS" if bad_total==0 else "FAIL")
assert bad_total==0

# A0 multiset == source edges_746 (745 rows)
print("\n=== A0 多重集 == A 的 edges_746 ===")
ah, arows = new['A0_原始数据_745']
sid = cols_idx(ah)
def a0_tup(r):
    return (r[sid['source']],r[sid['target']],r[sid['label_s']],r[sid['label_t']],
            r[sid['relationship_type']],r[sid['relationship_dir']],str(r[sid['period']]).lower())
a0_ms = Counter(a0_tup(r) for r in arows)
sh, srows = src['edges_746']
ssid = cols_idx(sh)
def src_tup(r):
    return (r[ssid['source']],r[ssid['target']],r[ssid['label_s']],r[ssid['label_t']],
            r[ssid['relationship_type']],r[ssid['relationship_dir']],str(r[ssid['period']]).lower())
src_ms = Counter(src_tup(r) for r in srows if r[ssid['source']] is not None)
print("  A0 rows:", len(arows), " src edges_746 rows:", len(src_ms))
print("  multiset equal:", a0_ms==src_ms, "PASS" if a0_ms==src_ms else "FAIL")
assert a0_ms==src_ms

# --- internal consistency ---
print("\n=== 内部自洽 ===")
s4 = len(new['S4_745_跨身份'][1]); s5 = len(new['S5_745_同身份'][1])
print(f"  S4+S5 = {s4}+{s5} = {s4+s5} (expect 745)", "PASS" if s4+s5==745 else "FAIL")
t_sum = sum(len(new[f'T{i}_745_{p}_有向'][1]) for i,p in zip(range(1,5),['P1','P2','P3','P4']))
print(f"  T1..T4 sum = {t_sum} (expect 745)", "PASS" if t_sum==745 else "FAIL")

# A2 identity distribution
print("\n=== A2 身份分布 ===")
h,rows = new['A2_节点表']; idx=cols_idx(h)
idcol = 'identity' if 'identity' in idx else ('身份' if '身份' in idx else None)
print("  A2 cols:", h)
if idcol:
    dist = Counter(r[idx[idcol]] for r in rows if r[idx[idcol]] is not None)
    print("  identity dist:", dict(dist))

# print T9/M8/R5/M7汇总/S6
h,rows=new['S6_身份交叉汇总']; print("  S6:", [tuple(r) for r in rows])
h,rows=new['T9_四期对比汇总']; print("  T9:", [tuple(r) for r in rows])
h,rows=new['M8_三维度对比汇总']; print("  M8:", [tuple(r) for r in rows])
h,rows=new['R5_去重对比表']; print("  R5:", [tuple(r) for r in rows])
h,rows=new['M7_维度组合汇总']; print("  M7汇总:", [tuple(r) for r in rows])

# --- old -> new comparison ---
print("\n=== 旧(v5_746) -> 新(v5_745) 49 sheet 行数对照 ===")
old_map = {
 'A0_原始数据_746':'A0_原始数据_745','A1_原始数据_352':'A1_原始数据_352','A2_节点表':'A2_节点表',
 'D1_746_有向原始':'D1_745_有向原始','D2_746_无向化':'D2_745_无向化','D3_746_双向互惠':'D3_745_双向互惠',
 'D4_746_单向非互惠':'D4_745_单向非互惠','D5_746_互惠对摘要':'D5_745_互惠对摘要',
 'W2_352_二元':'W2_352_二元','W1_352_频次权重':'W1_352_频次权重','W3_746_原始加权':'W3_745_原始加权',
 'W4_746_类型频次加权':'W4_745_类型频次加权','W5_352_维度加权':'W5_352_维度加权',
 'R1_746_原始':'R1_745_原始','R2_622_类型去重':'R2_621_类型去重','R3_352_节点对去重':'R3_352_节点对去重',
 'R4_352_主要类型保留':'R4_352_主要类型保留','R5_去重对比表':'R5_去重对比表',
 'T1_746_P1_有向':'T1_745_P1_有向','T2_746_P2_有向':'T2_745_P2_有向','T3_746_P3_有向':'T3_745_P3_有向',
 'T4_746_P4_有向':'T4_745_P4_有向','T5_352_P1_无向':'T5_352_P1_无向','T6_352_P2_无向':'T6_352_P2_无向',
 'T7_352_P3_无向':'T7_352_P3_无向','T8_352_P4_无向':'T8_352_P4_无向','T9_四期对比汇总':'T9_四期对比汇总',
 'M1_746_结构_有向':'M1_745_结构_有向','M2_746_关系_有向':'M2_745_关系_有向','M3_746_认知_有向':'M3_745_认知_有向',
 'M4_352_结构_无向':'M4_352_结构_无向','M5_352_关系_无向':'M5_352_关系_无向','M6_352_认知_无向':'M6_352_认知_无向',
 'M7_352_维度组合':'M7_352_维度组合','M7_维度组合汇总':'M7_维度组合汇总','M8_三维度对比汇总':'M8_三维度对比汇总',
 'S1_746_皇帝':'S1_745_皇帝','S2_746_官员':'S2_745_官员','S3_746_僧人':'S3_745_僧人',
 'S4_746_跨身份':'S4_745_跨身份','S5_746_同身份':'S5_745_同身份','S6_身份交叉汇总':'S6_身份交叉汇总',
 'E0_0阶_澄观属性':'E0_0阶_澄观属性','E1_1阶_澄观直接':'E1_1阶_澄观直接','E2_2阶_邻居间':'E2_2阶_邻居间',
 'E3_1阶邻居节点':'E3_1阶邻居节点','E4_Ego汇总':'E4_Ego汇总',
 'C0_比较框架总表':'C0_比较框架总表','Z0_数据字典':'Z0_数据字典'}
print(f"{'旧 sheet (v5_746)':26s} {'旧行':>5s} -> {'新 sheet (v5_745)':26s} {'新行':>5s}  {'变化':>6s}")
changed = []; same = []
for o,n in old_map.items():
    oc = len(old[o][1]); nc = len(new[n][1])
    delta = nc-oc
    tag = f"{delta:+d}" if delta!=0 else "0"
    (changed if delta!=0 else same).append((o,oc,n,nc,delta))
    print(f"{o:26s} {oc:5d} -> {n:26s} {nc:5d}  {tag:>6s}")
print(f"\n变化 sheet 数: {len(changed)}; 不变 sheet 数: {len(same)}; 对照总数: {len(old_map)}")
print("变化明细:")
for o,oc,n,nc,d in changed:
    print(f"  {o} ({oc}) -> {n} ({nc})  delta={d:+d}")
print("\nALL FAILS:", fails)
