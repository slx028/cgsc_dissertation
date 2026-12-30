# -*- coding: utf-8 -*-
"""
fig7_cbhsna_structure.png —— CB_HSNA 数据集：来源、结构与指标（示意图）

可复现说明：
  1) 数据来源中的「网络规模 / 拓扑指标」不硬编码，运行时从本章分析产物读取：
     - CB_HSNA_运行结果_出图版v5.txt  → 节点数、边数、主成分占比、直径、平均路径、聚类系数、连通分量、平均度
     - output/dynasty_summary_main.csv → 各朝代节点数（据此算占比）
     若任一必需指标解析失败，脚本直接报错退出，绝不用旧数字悄悄出图。
  2) 三个数据来源（约 3,000 个 TEI/XML、约 43,000 条人名、CBETA）属数据集的固有描述，
     与 Bingenheimer et al. (2021) 原文口径一致，写在常量里。

用法：
    python draw_fig7_cbhsna_structure.py
输出：
    output/fig7_cbhsna_structure.png   (4158 x 2961 px，300 dpi)
"""

import csv
import os
import re
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

# ---------------------------------------------------------------- 路径
BASE = os.path.dirname(os.path.abspath(__file__))
LOG = os.path.join(BASE, "CB_HSNA_运行结果_出图版v5.txt")
DYN = os.path.join(BASE, "output", "dynasty_summary_main.csv")
OUTDIR = os.path.join(BASE, "output")
OUT = os.path.join(OUTDIR, "fig7_cbhsna_structure.png")

# ---------------------------------------------------------------- 字体
plt.rcParams["font.family"] = ["SimSun", "Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False


# ---------------------------------------------------------------- 读数据
def read_text(path):
    for enc in ("utf-8", "gbk", "utf-8-sig"):
        try:
            with open(path, "r", encoding=enc) as f:
                return f.read()
        except UnicodeDecodeError:
            continue
    raise RuntimeError("无法解码文件：%s" % path)


def grab(pattern, text, name, cast=float):
    m = re.search(pattern, text)
    if not m:
        raise RuntimeError("未能从运行日志解析出「%s」，请检查 %s 是否为本脚本期望的格式" % (name, LOG))
    return cast(m.group(1))


def load_metrics():
    txt = read_text(LOG)
    d = {}
    d["nodes"] = grab(r"网络规模：(\d+)个节点", txt, "节点数", int)
    d["edges"] = grab(r"网络规模：\d+个节点，(\d+)条边", txt, "边数", int)
    d["raw_edges"] = grab(r"原始(\d+)条 ->", txt, "原始引证记录数", int)
    d["main_share"] = grab(r"主成分占比：([\d.]+)%", txt, "主成分占比")
    d["ncomp"] = grab(r"连通分量：(\d+)个", txt, "连通分量数", int)
    d["diameter"] = grab(r"主成分直径：(\d+)", txt, "主成分直径", int)
    d["path"] = grab(r"平均路径长度：([\d.]+)", txt, "平均路径长度")
    d["clustering"] = grab(r"平均聚类系数：([\d.]+)", txt, "平均聚类系数")
    d["clustering_global"] = grab(r"全局聚类系数：([\d.]+)", txt, "全局聚类系数")
    d["avg_degree"] = grab(r"平均度：([\d.]+)", txt, "平均度")
    return d


def load_dynasty():
    with open(DYN, "r", encoding="utf-8-sig", newline="") as f:
        rows = [r for r in csv.DictReader(f)]
    counts = []
    for r in rows:
        try:
            n = int(float(r["n_nodes"]))
        except (KeyError, ValueError):
            continue
        if r["dynasty"] in ("tbd", "", None):
            continue
        counts.append((r["dynasty"], n))
    counts.sort(key=lambda x: -x[1])
    total = sum(n for _, n in counts)
    return counts, total


# ---------------------------------------------------------------- 绘图工具
BLUE, GREEN, PINK = "#c5d9f1", "#c9e2c0", "#f4b7b6"
YELLOW, RED_FILL, RED_TXT = "#fdf1a8", "#fbe2e2", "#c00000"
GRAY_FILL, EDGE = "#efefef", "#7f7f7f"


def box(ax, x0, y0, w, h, fc, lw=1.2, ls="-", z=2, radius=0.018):
    ax.add_patch(FancyBboxPatch((x0, y0), w, h,
                                boxstyle="round,pad=0,rounding_size=%.4f" % radius,
                                facecolor=fc, edgecolor=EDGE, linewidth=lw,
                                linestyle=ls, zorder=z))


def arrow(ax, p0, p1, lw=1.6):
    ax.add_patch(FancyArrowPatch(p0, p1, arrowstyle="-|>", mutation_scale=18,
                                 linewidth=lw, color="#808080",
                                 shrinkA=0, shrinkB=0, zorder=3))


def main():
    m = load_metrics()
    counts, total = load_dynasty()
    top4 = counts[:4]

    os.makedirs(OUTDIR, exist_ok=True)
    fig = plt.figure(figsize=(13.86, 9.87), dpi=300)
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.axis("off")

    # ---- 标题
    ax.text(0.5, 0.960, "CB_HSNA数据集：来源、结构与指标", ha="center", va="center",
            fontsize=24, fontweight="bold", family="Microsoft YaHei", color="#000000")

    # ---- 三来源框
    sy, sh = 0.742, 0.128
    src = [(0.030, 0.270, BLUE, "高僧传系列\n（~3,000个\nTEI/XML文件）"),
           (0.365, 0.630, GREEN, "法鼓佛教人名\n规范数据库\n（~43,000条）"),
           (0.730, 0.970, PINK, "CBETA电子\n佛典文献")]
    for x0, x1, fc, label in src:
        box(ax, x0, sy, x1 - x0, sh, fc)
        ax.text((x0 + x1) / 2, sy + sh / 2, label, ha="center", va="center",
                fontsize=13, fontweight="bold", family="Microsoft YaHei", linespacing=1.6)

    # ---- 整合框
    iy0, ih = 0.585, 0.115
    ix0, ix1 = 0.185, 0.815
    box(ax, ix0, iy0, ix1 - ix0, ih, YELLOW)
    ax.text((ix0 + ix1) / 2, iy0 + ih / 2,
            "数据整合：节点属性（朝代/生卒年/性别/宗派/著作） + 边类型（师承/政教/译事/书信）",
            ha="center", va="center", fontsize=13, fontweight="bold", family="Microsoft YaHei")

    # 来源 → 整合：三条汇聚线
    tgt = ((ix0 + ix1) / 2, iy0 + ih)
    arrow(ax, (0.150, sy), (0.320, tgt[1]))
    arrow(ax, ((0.365 + 0.630) / 2, sy), (0.500, tgt[1]))
    arrow(ax, (0.850, sy), (0.680, tgt[1]))

    # 整合 → 规模
    ry0, rh = 0.435, 0.105
    rx0, rx1 = 0.130, 0.870
    arrow(ax, (0.5, iy0), (0.5, ry0 + rh))
    box(ax, rx0, ry0, rx1 - rx0, rh, RED_FILL)
    ax.text((rx0 + rx1) / 2, ry0 + rh / 2,
            "网络规模：{:,}节点（人物）  +  {:,}边（关系）  +  {}跳直径（~{}代师承）".format(
                m["nodes"], m["edges"], m["diameter"], m["diameter"]),
            ha="center", va="center", fontsize=15, fontweight="bold",
            family="Microsoft YaHei", color=RED_TXT)

    # ---- 三列指标
    hy0, hh = 0.352, 0.050          # 小标题框
    cy0, ch_ = 0.098, 0.238         # 内容框
    cols = [(0.060, 0.300), (0.380, 0.620), (0.700, 0.940)]
    heads = ["网络拓扑指标", "朝代分布", "中心性特征"]
    for (x0, x1), h in zip(cols, heads):
        box(ax, x0, hy0, x1 - x0, hh, "#e8e8e8")
        ax.text((x0 + x1) / 2, hy0 + hh / 2, h, ha="center", va="center",
                fontsize=13, fontweight="bold", family="Microsoft YaHei")

    body = [
        ["• 节点 {:,} / 边 {:,}".format(m["nodes"], m["edges"]),
         "• 直径：{} 跳（主成分）".format(m["diameter"]),
         "• 主成分：{:.2f}% 节点".format(m["main_share"]),
         "• 平均路径：{} 步".format(m["path"]),
         "• 聚类系数：{:.4f}（全局 {:.4f}）".format(m["clustering"], m["clustering_global"]),
         "• 连通分量：{} 个（平均度 {:.2f}）".format(m["ncomp"], m["avg_degree"])],
        ["• %s：%.1f%%（%s 人）" % (name, 100.0 * n / total, "{:,}".format(n))
         for name, n in top4],
        ["• 度中心性：禅宗祖师、帝王护法",
         "• 中介中心性：明清禅门祖师",
         "• 结构特征：宗派—政治—译经"],
    ]
    for (x0, x1), lines in zip(cols, body):
        box(ax, x0, cy0, x1 - x0, ch_, "#ffffff", lw=1.0)
        step = min(0.050, (ch_ - 0.062) / max(len(lines) - 1, 1))
        top = cy0 + ch_ - 0.032
        for i, line in enumerate(lines):
            ax.text(x0 + 0.018, top - i * step, line, ha="left", va="center", fontsize=11.5)

    # ---- 脚注（按用户要求：不画底部方框与说明，仅保留控制台输出以便复核）
    print("数据来源：Bingenheimer et al. (2021), CB_HSNA: A Chinese Buddhist Historical Social Network.")
    print("注：边数 %s 为折叠平行边后的唯一关系数（原始引证记录 %s 条）；所有边均有 CBETA 文献出处标注。"
          % ("{:,}".format(m["edges"]), "{:,}".format(m["raw_edges"])))

    fig.savefig(OUT, dpi=300, facecolor="white")
    print("已生成：", OUT)
    print("节点 %d | 边 %d | 原始 %d | 主成分 %.2f%% | 直径 %d | 平均路径 %.2f | 聚类 %.4f / 全局 %.4f | 分量 %d | 平均度 %.2f"
          % (m["nodes"], m["edges"], m["raw_edges"], m["main_share"], m["diameter"],
             m["path"], m["clustering"], m["clustering_global"], m["ncomp"], m["avg_degree"]))
    print("朝代总数 %d，前四：%s" % (total, "、".join("%s %s 人" % (k, v) for k, v in top4)))


if __name__ == "__main__":
    main()
