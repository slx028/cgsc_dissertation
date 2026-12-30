# ============================================================
# 30DW_ch03_章级结构图.R
# ch03 研究设计与数据方法·章级结构图（引言处用，骨架版）
# 版式、画幅、字号与 ch01／ch04 章级结构图一致
# 结构：横幅—三善之序—五节（1＋2＋2）—右栏四事—底部七纲与规模
# ============================================================
OUT_FIG <- "D:/cgsc_dissertation/_code chapter/ch03/output/ch03_fig3_chapter_map.png"
if (!dir.exists(dirname(OUT_FIG))) dir.create(dirname(OUT_FIG), recursive = TRUE)

png(OUT_FIG, width = 2420, height = 1240, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(11, 132), ylim = c(37, 101))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}
sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

# ── 0. 文字
L1 <- c("1. 立纲", "总体架构与七纲", "问／纲／架")
L2 <- c("2. 立义", "资本之理　网络之器", "义／器")
L3 <- c("3. 立据", "模型之式　数据之实", "式／据")

h1 <- c("第一节　研究总体架构")
s1 <- c("双层诠释·五问·七纲")
u1 <- c("问／纲／架")

h2 <- c("第二节　社会资本的结构视角", "第三节　社会网络分析方法")
s2 <- c("五种界定·四源·三径", "结构指标·QAP·限度")
u2 <- c("义／值", "器／算")

h3 <- c("第四节　模型设定与时空结构", "第五节　数据来源与稳健性")
s3 <- c("ERGM·TERGM·识别·SEM", "史料·编码·权重·缺失")
u3 <- c("式／模", "据／稳")

rtx <- c("四事归总",
         "问　五问、五项判据",
         "理　五界定、四来源",
         "器　指标、模型、编码",
         "限　偏差、识别、测量",
         "往后　七至九章用其器",
         "自限　数值皆有其界")
rcex <- c(0.95, 0.84, 0.84, 0.84, 0.84, 0.84, 0.8)

# ── 1. 量宽
LW <- max(sw(L1, 0.98, 2), sw(L2, 0.98, 2), sw(L3, 0.98, 2),
          sw(L1[2], 0.82), sw(L2[2], 0.82), sw(L3[2], 0.82),
          sw(L1[3], 0.82), sw(L2[3], 0.82)) + 1.4
CW <- max(max(sw(h1, 0.88, 2)), max(sw(s1, 0.76)), max(sw(u1, 0.68)),
          max(sw(h2, 0.88, 2)), max(sw(s2, 0.76)), max(sw(u2, 0.68)),
          max(sw(h3, 0.88, 2)), max(sw(s3, 0.76)), max(sw(u3, 0.68))) + 3.0
RW <- max(sw(rtx, rcex), sw(rtx[1], 0.95, 3)) + 3.6

# ── 2. 三栏定位
GAP <- 3.6
LB0 <- 12.0;       LB1 <- LB0 + LW
MB0 <- LB1 + 3.8;  MB1 <- MB0 + 2 * CW + GAP
RB0 <- MB1 + 4.0;  RB1 <- RB0 + RW
MCX <- (MB0 + MB1) / 2
LCX <- (LB0 + LB1) / 2
RCX <- (RB0 + RB1) / 2

SHIFT <- ((132 - RB1) - (LB0 - 11)) / 2
LB0 <- LB0 + SHIFT; LB1 <- LB1 + SHIFT
MB0 <- MB0 + SHIFT; MB1 <- MB1 + SHIFT
RB0 <- RB0 + SHIFT; RB1 <- RB1 + SHIFT
MCX <- MCX + SHIFT; LCX <- LCX + SHIFT; RCX <- RCX + SHIFT

# ── 3. 横幅
box(LB0, 94.3, RB1, 100.4, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text((LB0 + RB1) / 2, 97.3, "第三章　研究设计与数据方法", cex = 1.4, font = 2)

# ── 4. 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引　言", cex = 0.98, font = 3)
text(MCX, 86.8, "五节之序", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 5. 第一排：立纲（第一节，单块居中）
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 79.6, L1[1], cex = 0.98, font = 2)
text(LCX, 76.9, L1[2], cex = 0.82)
text(LCX, 75.2, L1[3], cex = 0.82)

box(MCX - CW / 2, 74.0, MCX + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
text(MCX, 79.6, h1[1], cex = 0.88, font = 2)
text(MCX, 76.9, s1[1], cex = 0.76)
text(MCX, 75.2, u1[1], cex = 0.68, col = "#666666")

arrows(MCX, 74.0, MCX, 72.0, length = 0.05, angle = 22, col = "#3f51b5", lwd = 1.2)

# ── 6. 第二排：立义（第二、三节）
box(LB0, 61.5, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 69.8, L2[1], cex = 0.98, font = 2)
text(LCX, 66.8, L2[2], cex = 0.82)
text(LCX, 63.8, L2[3], cex = 0.82)

w2 <- 2 * CW + GAP
cx2 <- MCX - w2 / 2 + CW / 2 + (0:1) * (CW + GAP)
for (i in 1:2) {
  box(cx2[i] - CW / 2, 61.5, cx2[i] + CW / 2, 72.0, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(cx2[i], 69.8, h2[i], cex = 0.88, font = 2)
  text(cx2[i], 66.4, s2[i], cex = 0.76)
  text(cx2[i], 63.4, u2[i], cex = 0.68, col = "#666666")
  if (i < 2) arrows(cx2[i] + CW / 2 + 0.2, 67.0, cx2[i + 1] - CW / 2 - 0.2, 67.0,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}

for (i in 1:2) {
  arrows(cx2[i], 61.5, cx2[i], 59.5, length = 0.05, angle = 22,
         lty = 2, lwd = 1.1, col = "#2E7D32")
}

# ── 7. 第三排：立据（第四、五节）
box(LB0, 49.0, LB1, 59.5, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 57.6, L3[1], cex = 0.98, font = 2)
text(LCX, 54.6, L3[2], cex = 0.82)
text(LCX, 51.8, L3[3], cex = 0.82)

cx3 <- MCX - w2 / 2 + CW / 2 + (0:1) * (CW + GAP)
for (i in 1:2) {
  box(cx3[i] - CW / 2, 49.0, cx3[i] + CW / 2, 59.5, "#E0E0E0")
  text(cx3[i], 57.6, h3[i], cex = 0.88, font = 2)
  text(cx3[i], 54.2, s3[i], cex = 0.76)
  text(cx3[i], 51.6, u3[i], cex = 0.68, col = "#666666")
  if (i < 2) arrows(cx3[i] + CW / 2 + 0.2, 55.4, cx3[i + 1] - CW / 2 - 0.2, 55.4,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}

# ── 8. 右栏：后善末义（四事）
box(RB0, 49.0, RB1, 82.0, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
ry <- seq(80.0, 51.2, length.out = length(rtx))
for (k in seq_along(rtx)) {
  text(RCX, ry[k], rtx[k], cex = rcex[k],
       font = if (k == 1) 3 else 1,
       col = if (k > 6) "#666666" else "black")
}

# ── 9. 底部：七纲与规模
box(LB0, 39.4, RB1, 46.6, "#FFFDF6", border = "#B08968", lwd = 1.2)
text((LB0 + RB1) / 2, 44.9, "七纲：定维 · 定时 · 定地 · 定阶 · 定人 · 定边 · 定类", cex = 0.98, font = 2)
text((LB0 + RB1) / 2, 41.9, "85 节点　746 条边（去重 352 对）　四期 P1—P4　0—3 阶 1,335 人／2,385 边", cex = 0.82)

dev.off()
cat("saved:", OUT_FIG, "\n")