# ============================================================
# 40DW_ch04_章级结构图_骨架版.R
# ch04 初善首义章级结构图·骨架版（引言处用）
# 与 40DW_ch04_章级结构图.R 同版式、同画幅、同字号
# 惟删去实证之数（寿命、四期节点、身份均值、AUC与缺口、追溯比、网络规模、开放度），
# 只留三善之序、九节之题与三层之目
# ============================================================
OUT_FIG <- "D:/cgsc_dissertation/_code chapter/ch04/4.0/ch04_fig4_chapter_map_skeleton.png"
if (!dir.exists(dirname(OUT_FIG))) dir.create(dirname(OUT_FIG), recursive = TRUE)

png(OUT_FIG, width = 2420, height = 1140, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(11, 132), ylim = c(44, 101))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}
sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

# ── 0. 文字（不含实证之数）
L1 <- c("1. 立人层", "对象之考与量", "史／传／码／效")
L2 <- c("2. 立义层", "帝网之义与型", "疏／图")
L3 <- c("3. 立网层", "三网之实", "脉／合／播")

h1 <- c("一 生平考证", "二 人即帝网", "三 五重禀赋", "四 澄观效应")
s1 <- c("多源传记互证", "四期资本之序", "五基质之编码", "禀赋之外超额")
u1 <- c("史／年", "传／期", "码／值", "模／算")

h2 <- c("五 帝网即法界", "六 帝网之模型")
s2 <- c("七层义理重构", "五视角之验证")
u2 <- c("疏／义", "数／图")

h3 <- c("七 师承法脉", "八 双重方法", "九 跨圈层传播")
s3 <- c("凝聚—辐射", "三重义对读", "三层与双轨")
u3 <- c("脉／位", "网／义", "圈／径")

ry  <- c(79.8, 77.0, 74.0, 71.2, 68.4, 65.6, 62.8, 60.0, 57.2, 54.4, 51.4, 48.6)
rtx <- c("九答归总", "人、义、网三层递进",
         "一答　生平可信之数", "二答　四期资本之序",
         "三答　五重禀赋之转", "四答　超额何在",
         "五答　帝网之统摄", "六答　帝网之可算",
         "七答　法脉之重", "八答　三重义之对读",
         "九答　双轨之分工", "自限　四口径不可互穿")
rcex <- c(0.95, 0.85, 0.85, 0.85, 0.85, 0.85, 0.85, 0.85, 0.85, 0.85, 0.82, 0.8)

# ── 1. 量宽
LW <- max(sw(L1, 0.98, 2), sw(L2, 0.98, 2), sw(L3, 0.98, 2),
          sw(L1[-1], 0.86), sw(L2[-1], 0.86), sw(L3[-1], 0.86)) + 1.2
CW <- max(max(sw(h1, 0.88, 2)), max(sw(s1, 0.78)), max(sw(u1, 0.68)),
          max(sw(h2, 0.88, 2)), max(sw(s2, 0.78)), max(sw(u2, 0.68)),
          max(sw(h3, 0.88, 2)), max(sw(s3, 0.78)), max(sw(u3, 0.68))) + 3.0
RW <- max(sw(rtx, rcex), sw(rtx[1], 0.95, 3)) + 3.4

# ── 2. 三栏定位
GAP <- 3.6
LB0 <- 12.0;       LB1 <- LB0 + LW
MB0 <- LB1 + 3.8;  MB1 <- MB0 + 4 * CW + 3 * GAP
RB0 <- MB1 + 4.0;  RB1 <- RB0 + RW
MCX <- (MB0 + MB1) / 2
LCX <- (LB0 + LB1) / 2
RCX <- (RB0 + RB1) / 2

# ── 骨架版较窄，整组水平居中
SHIFT <- ((132 - RB1) - (LB0 - 11)) / 2
LB0 <- LB0 + SHIFT; LB1 <- LB1 + SHIFT
MB0 <- MB0 + SHIFT; MB1 <- MB1 + SHIFT
RB0 <- RB0 + SHIFT; RB1 <- RB1 + SHIFT
MCX <- MCX + SHIFT; LCX <- LCX + SHIFT; RCX <- RCX + SHIFT

cat("LW CW RW:", round(c(LW, CW, RW), 2), " SHIFT:", round(SHIFT, 2), "\n")
cat("LB", round(c(LB0, LB1), 2), "MB", round(c(MB0, MB1), 2), "RB", round(c(RB0, RB1), 2), "\n")

# ── 3. 横幅
box(LB0, 94.3, RB1, 100.4, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text((LB0 + RB1) / 2, 97.3, "研究对象：澄观其人、其义与其网", cex = 1.4, font = 2)

# ── 4. 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引　言", cex = 0.98, font = 3)
text(MCX, 86.8, "具体内容与结构", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 5. 第一排：立人层四节
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 79.6, L1[1], cex = 0.98, font = 2)
text(LCX, 76.8, L1[2], cex = 0.86)
text(LCX, 75.2, L1[3], cex = 0.86)
cx1 <- MB0 + CW / 2 + (0:3) * (CW + GAP)
for (i in 1:4) {
  box(cx1[i] - CW / 2, 74.0, cx1[i] + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(cx1[i], 79.6, h1[i], cex = 0.88, font = 2)
  text(cx1[i], 76.8, s1[i], cex = 0.78)
  text(cx1[i], 75.2, u1[i], cex = 0.68, col = "#666666")
  if (i < 4) arrows(cx1[i] + CW / 2 + 0.2, 78.0, cx1[i + 1] - CW / 2 - 0.2, 78.0,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}
arrows(MCX, 74.0, MCX, 72.0, length = 0.05, angle = 22, col = "#3f51b5", lwd = 1.2)

# ── 6. 第二排：立义层两节
box(LB0, 61.5, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 69.8, L2[1], cex = 0.98, font = 2)
text(LCX, 66.6, L2[2], cex = 0.86)
text(LCX, 63.6, L2[3], cex = 0.86)
w2 <- 2 * CW + GAP
cx2 <- MCX - w2 / 2 + CW / 2 + (0:1) * (CW + GAP)
for (i in 1:2) {
  box(cx2[i] - CW / 2, 61.5, cx2[i] + CW / 2, 72.0, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(cx2[i], 69.8, h2[i], cex = 0.88, font = 2)
  text(cx2[i], 66.4, s2[i], cex = 0.78)
  text(cx2[i], 63.4, u2[i], cex = 0.68, col = "#666666")
  if (i < 2) arrows(cx2[i] + CW / 2 + 0.2, 67.0, cx2[i + 1] - CW / 2 - 0.2, 67.0,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}
arrows(MCX, 61.5, MCX, 59.5, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#2E7D32")

# ── 7. 第三排：立网层三节
box(LB0, 51.0, LB1, 59.5, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 57.6, L3[1], cex = 0.98, font = 2)
text(LCX, 55.4, L3[2], cex = 0.86)
text(LCX, 53.4, L3[3], cex = 0.86)
w3 <- 3 * CW + 2 * GAP
cx3 <- MCX - w3 / 2 + CW / 2 + (0:2) * (CW + GAP)
for (i in 1:3) {
  box(cx3[i] - CW / 2, 51.0, cx3[i] + CW / 2, 59.5, "#E0E0E0")
  text(cx3[i], 57.6, h3[i], cex = 0.88, font = 2)
  text(cx3[i], 54.2, s3[i], cex = 0.78)
  text(cx3[i], 52.6, u3[i], cex = 0.68, col = "#666666")
  if (i < 3) arrows(cx3[i] + CW / 2 + 0.2, 55.4, cx3[i + 1] - CW / 2 - 0.2, 55.4,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}

# ── 8. 右栏：后善末义（九答之名目）
box(RB0, 47.0, RB1, 82.0, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
for (k in seq_along(rtx)) {
  text(RCX, ry[k], rtx[k], cex = rcex[k],
       font = if (k == 1) 3 else 1,
       col = if (k > 11) "#666666" else "black")
}

dev.off()
cat("saved\n")
