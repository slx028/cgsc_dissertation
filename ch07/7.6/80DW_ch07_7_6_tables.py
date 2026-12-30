# -*- coding: utf-8 -*-
"""
ch07 7.6 第六节附表：两轮盘点对照、盘点漏斗
输出：_output/tbl_s7_6_inventory.csv、_output/tbl_s7_6_funnel.csv
数字来源：
  746 表    ← 76DW_ch07_rem_year_coverage.py 运行结果（year_coverage.csv 汇总）
  年谱       ← 2025澄观年谱_new.docx 结构统计（95 年份头 / 262 归年条目 / 87 段点名）
  38 条      ← 78DW_ch07_events_rem_coded.py 输出 events_rem.csv
"""
import csv, os

OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "_output")
os.makedirs(OUT, exist_ok=True)

INV = [
    ["总边表 edges_746", "746", "258", "6（0.8%）", "无年份列；确年者全在 P1–P2，P3/P4 为零"],
    ["年谱 2025", "262", "87", "43（可系年）", "年谱 38 加传记 5；仍止于年精度，tied 54%"],
]

FUN = [
    ["年谱归年条目", 262, "覆盖 92 个年份"],
    ["其中点名对方且涉澄观", 87, "按（年、对方）并事得 80 组"],
    ["子句级展开候选", 102, "含群像、误配、字面误判"],
    ["剔除：群像与他人传记误配", 32, "798 年十七人、837 年十八人、智頵/志鸿/僧标"],
    ["剔除：转入无时点表", 32, "837 请撰 15、839 归向 12、弟子法脉 4、玄璧追认 1"],
    ["保留：年谱可系年事件", 38, "覆盖 18 个年份，四期 6/23/4/5"],
    ["传记补入", 5, "771 进经、798-02 译就、798-04 麟德殿、805 造殿、831 受心戒"],
    ["合计：可系年事件", 43, "覆盖 22 个年份，四期 6/26/5/6"],
]

for name, rows, head in [
    ("tbl_s7_6_inventory.csv", INV, ["数据源", "记录数", "涉澄观", "可入事件表", "性质"]),
    ("tbl_s7_6_funnel.csv", FUN, ["阶段", "条数", "说明"]),
]:
    p = os.path.join(OUT, name)
    with open(p, "w", encoding="utf-8-sig", newline="") as f:
        w = csv.writer(f)
        w.writerow(head)
        w.writerows(rows)
    print("写出", p)

print("核对：102 =", 32 + 32 + 38, "；38 + 5 =", 38 + 5)
