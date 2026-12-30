# -*- coding: utf-8 -*-
"""生成 ch06 维度机制·三善结构框架图（仿 ch09 fig-影响机制对应关系）。
数据口径见《初善首义.qmd》与 ch06-维度结构.qmd，均为 746 基准权威值。
运行：python 绘制维度机制结构图.py
输出：fig-维度机制结构.png
"""
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle

matplotlib.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei"]
matplotlib.rcParams["axes.unicode_minus"] = False

BLUE = "#2b5ea7"
ORANGE = "#b5792f"
ROSE = "#9c2f6f"
OUT = r"D:\cgsc_dissertation\_code chapter\ch06\fig-维度机制结构.png"

fig, ax = plt.subplots(figsize=(15, 11))
ax.set_xlim(0, 100)
ax.set_ylim(0, 100)
ax.axis("off")

def box(x, y, w, h, fc, ec, lw=1.2):
    ax.add_patch(Rectangle((x, y), w, h, facecolor=fc, edgecolor=ec, linewidth=lw))

def bar(x, y, h, color):
    ax.add_patch(Rectangle((x, y), 1.6, h, facecolor=color, edgecolor=color))

def txt(x, y, s, size=10, color="#222", ha="center", va="center", weight="normal"):
    ax.text(x, y, s, ha=ha, va=va, fontsize=size, color=color, fontweight=weight)

# ---- 顶部横幅（核心命题） ----
box(4, 93, 92, 5.5, "#eaf1fb", BLUE, 1.6)
txt(50, 95.7, "维度机制（核心命题）：三维度如何使“网”成“体”、何以“不坏”",
    size=14.5, color="#12365c", weight="bold")

# ---- 1. 问题层（初善首义） ----
box(2, 70, 8, 22, "#f2f2f2", "#999")
txt(6, 81, "1.问题层\n初善首义", size=9, color="#333", weight="bold")
box(15, 85, 60, 4.5, "#f7f3e9", "#c9b98a")
txt(45, 87.2, "核心问题：三维度何以可分、又互为条件", size=10, color="#5a4a22", weight="bold")

qs = [
    ("可分之问", "总体能否\n无损耗分解", BLUE),
    ("耦合之问", "关系认知\n为何强耦合", ORANGE),
    ("转化之问", "维度如何\n转化为权威", BLUE),
    ("本体之问", "网络生成的\n结构本体", BLUE),
    ("验证之问", "统计根基\n是否成立", BLUE),
    ("韧性之问", "冲击之下\n何以不坏", BLUE),
]
x0, qw, gap, y0, qh = 15, 12.8, 0.6, 72, 12
for i, (t1, t2, c) in enumerate(qs):
    bx = x0 + i * (qw + gap)
    box(bx, y0, qw, qh, "#fff", "#8aa6c9")
    bar(bx, y0, qh, c)
    txt(bx + qw / 2, y0 + qh - 3.2, t1, size=9, weight="bold")
    txt(bx + qw / 2, y0 + 4, t2, size=8)

# ---- 2. 中善正文（效应层） ----
box(2, 43, 8, 22, "#f2f2f2", "#999")
txt(6, 54, "2.中善正文\n效应层", size=9, color="#333", weight="bold")
secs = [
    ("6.1 三维模型", "可分之“体”\nM1 R²=1.0 恒等", BLUE),
    ("6.2 SEM互动", "互动之“相”\n关系-认知 β0.96/1.03", ORANGE),
    ("6.3 中介效应", "转化之“用”\n桥接·替代", BLUE),
    ("6.4 结构决定", "深化之“体”\nMRQAP 网络本体", BLUE),
    ("6.5 MRQAP验证", "验证之“验”\nVIF≈66 统计根基", BLUE),
    ("6.6 韧性与演化", "统摄之“韧”\n删除冲击·Jaccard", BLUE),
]
y1, sh = 47, 16
for i, (t1, t2, c) in enumerate(secs):
    bx = x0 + i * (qw + gap)
    box(bx, y1, qw, sh, "#fff", "#6a8fc7")
    bar(bx, y1, sh, c)
    txt(bx + qw / 2, y1 + sh - 3.6, t1, size=8.5, weight="bold")
    txt(bx + qw / 2, y1 + 5, t2, size=7.8)
box(15, 42.5, 60, 3, "#f4f6f8", "#7a8794")
txt(45, 44, "六节与核心命题之关系：体→相→用→验→证→韧，层层递进统摄“维度机制”",
    size=8.5, color="#2c3e50")

# ---- 3. 后善末义（结论层） ----
box(2, 26, 8, 13, "#f2f2f2", "#999")
txt(6, 32.5, "3.后善末义\n结论层", size=9, color="#333", weight="bold")
box(15, 27, 81, 11, "#eef6ee", "#5f9c5f")
txt(50, 32.5,
    "维度机制的根本解答：三维度可无损耗分解（M1 R²=1.0）· 关系-认知双向强耦合\n"
    "· 结构维度相对独立（M2 R²=0.071，皇权“追认”）· 经结构洞桥接与制度替代双重转化",
    size=9.5, color="#1f3d1f", weight="bold")

# ---- 回扣 ----
txt(70, 19.5, "┅┅ 回扣维度机制（网何以成体、何以不坏）", size=9, color=ROSE, weight="bold")

# ---- 图例 ----
box(6, 6, 88, 9, "#fff", "#ccc")
txt(13, 10.5, "━ 直接对应（可分/转化/本体/验证/韧性之问→对应节）",
    size=7.5, color=BLUE, ha="left")
txt(51, 10.5, "┄ 跨越对应（耦合之问→6.2 强耦合）", size=7.5, color=ORANGE, ha="left")
txt(77, 10.5, "┅ 回扣维度机制核心命题", size=7.5, color=ROSE, ha="left")

fig.savefig(OUT, dpi=200, bbox_inches="tight")
print("saved:", OUT)
