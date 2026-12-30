# -*- coding: utf-8 -*-
"""
把 list_top50_degree.R 输出的 top50_degree_source.csv 里的繁体标签
用 opencc（t2s）转为简体，生成最终表 top50_degree_cbhsna.csv。
仅改显示用的人名，不改任何数值与数据结构。
"""
import csv, os
from opencc import OpenCC

BASE = r"D:\cgsc_dissertation\_code chapter\ch01\output"
src = os.path.join(BASE, "top50_degree_source.csv")
dst = os.path.join(BASE, "top50_degree_cbhsna.csv")
cc = OpenCC("t2s")

# 例外：opencc 会把「顗」转成扩展区生僻字（U+2B5AE），字体多不覆盖，
# 学界通用写法仍是「智顗」，此处强制保留。
OVERRIDE = {"智\U0002B5AE": "智顗"}

with open(src, encoding="utf-8-sig", newline="") as f:
    rows = list(csv.DictReader(f))

out = []
for r in rows:
    lab = OVERRIDE.get(cc.convert(r["label_raw"]), cc.convert(r["label_raw"]))
    out.append({
        "rank": r["rank"],
        "node_id": r["node_id"],
        "label": lab,
        "label_raw": r["label_raw"],
        "degree": r["degree"],
        "birth": r["birth"],
        "death": r["death"],
        "dynasty": cc.convert(r["dynasty"]),
    })

with open(dst, "w", encoding="utf-8-sig", newline="") as f:
    w = csv.DictWriter(f, fieldnames=list(out[0].keys()))
    w.writeheader()
    w.writerows(out)

print(f"已生成：{dst}（{len(out)} 行）")
for r in out:
    print(f'{r["rank"]:>3} {r["node_id"]} {r["label"]:<8} {r["degree"]:>4} {r["dynasty"]}')
