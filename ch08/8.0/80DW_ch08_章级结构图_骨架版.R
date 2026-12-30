# ============================================================
# 80DW_ch08_章级结构图_骨架版.R
# ch08 初善首义章级结构图·骨架版（引言处用）
# 与 80DW_ch08_章级结构图.R 同版式、同画幅、同字号
# 惟删去实证之数（生续灭之数、dyad-期之量、持续率、OR、一界、六答之数值），
 # 只留三善之序、十节之题与三层之目
# ============================================================
OUT_FIG <- "D:/cgsc_dissertation/_code chapter/ch08/8.0/ch08_fig8_chapter_map_skeleton.png"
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
L1 <- c("1. 概念层", "帝网之动的提出", "生／续／灭 三分")
L2 <- c("2. 模型层", "dyad-期 之量", "属性侧／加权侧／分离侧")
L3 <- c("3. 实证层", "持续率之合", "澄观之 OR", "一界之限")

h1 <- c("一 帝网之成", "二 帝网之住", "三 帝网之转", "四 帝网之障", "五 帝网之网")
s1 <- c("属性驱动", "跨期不坏", "主导转移", "分离之限", "双层之合")
u1 <- rep("数／表", 5)

h2 <- c("六 六十六类", "七 三张网", "八 三种密度", "九 生与住", "十 翻案否")
s2 <- c("何归四支三维", "哪张靠他", "同一批关系", "能否分开算", "三不翻一翻")
u2 <- rep("补与验", 5)

t3 <- c("数据　CSV 为凭", "界限　分离之界", "义理　帝网诠释")
d3 <- c("占比、持续、转移", "不可估之数值记号", "可述者述之")

ry  <- c(79.2, 76.6, 73.6, 70.6, 67.6, 64.6, 61.6, 58.8, 56.2, 53.6, 51.3)
rtx <- c("十节归总", "成、住、转、障、网＋五节补验", "一答　主珠之光／网线传光",
         "二答　不坏的证明", "持续率与跨期之合",
         "三答　脉→影→光", "四答　障即称性", "分离的界限即称性",
         "五答　能所交彻", "自限　三不翻一翻",
         "不是物理不朽，而是符号常住")
rcex <- c(0.95, 0.85, 0.85, 0.85, 0.8, 0.85, 0.85, 0.8, 0.85, 0.85, 0.82)

# ── 1. 量宽
LW <- max(sw(L1, 0.98, 2), sw(L2, 0.98, 2), sw(L3, 0.98, 2),
          sw(L1[-1], 0.86), sw(L2[-1], 0.86), sw(L3[-1], 0.86)) + 1.2
CW <- max(max(sw(h1, 0.88, 2)), max(sw(s1, 0.78)), max(sw(u1, 0.68)),
          max(sw(h2, 0.88, 2)), max(sw(s2, 0.78)), max(sw(u2, 0.68)),
          max(sw(t3, 0.95, 2)), max(sw(d3, 0.78))) + 3.0
RW <- max(sw(rtx, rcex), sw(rtx[1], 0.95, 3)) + 3.4

# ── 2. 三栏定位
GAP <- 3.6
LB0 <- 12.0;       LB1 <- LB0 + LW
MB0 <- LB1 + 3.8;  MB1 <- MB0 + 5 * CW + 4 * GAP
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
text((LB0 + RB1) / 2, 97.3, "动态演化：帝网之动（TERGM 模型）", cex = 1.4, font = 2)

# ── 4. 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引　言", cex = 0.98, font = 3)
text(MCX, 86.8, "具体内容与结构", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 5. 第一排：前五节
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 79.6, L1[1], cex = 0.98, font = 2)
text(LCX, 76.8, L1[2], cex = 0.86)
text(LCX, 75.2, L1[3], cex = 0.86)
cx1 <- MB0 + CW / 2 + (0:4) * (CW + GAP)
for (i in 1:5) {
  box(cx1[i] - CW / 2, 74.0, cx1[i] + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(cx1[i], 79.6, h1[i], cex = 0.88, font = 2)
  text(cx1[i], 76.8, s1[i], cex = 0.78)
  text(cx1[i], 75.2, u1[i], cex = 0.68, col = "#666666")
  if (i < 5) arrows(cx1[i] + CW / 2 + 0.2, 78.0, cx1[i + 1] - CW / 2 - 0.2, 78.0,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}
arrows(cx1[3], 74.0, cx1[3], 72.0, length = 0.05, angle = 22, col = "#3f51b5", lwd = 1.2)

# ── 6. 第二排：后五节
box(LB0, 61.5, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 70.4, L2[1], cex = 0.98, font = 2)
text(LCX, 67.4, L2[2], cex = 0.86)
text(LCX, 64.0, L2[3], cex = 0.86)
cx2 <- MB0 + CW / 2 + (0:4) * (CW + GAP)
for (i in 1:5) {
  box(cx2[i] - CW / 2, 61.5, cx2[i] + CW / 2, 72.0, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(cx2[i], 69.8, h2[i], cex = 0.88, font = 2)
  text(cx2[i], 66.4, s2[i], cex = 0.78)
  text(cx2[i], 63.4, u2[i], cex = 0.68, col = "#666666")
  if (i < 5) arrows(cx2[i] + CW / 2 + 0.2, 65.0, cx2[i + 1] - CW / 2 - 0.2, 65.0,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}
arrows(cx2[3], 61.5, cx2[3], 59.5, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#2E7D32")

# ── 7. 第三排：三层之序
box(LB0, 51.0, LB1, 59.5, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 57.8, L3[1], cex = 0.98, font = 2)
text(LCX, 55.6, L3[2], cex = 0.86)
text(LCX, 53.6, L3[3], cex = 0.86)
text(LCX, 51.9, L3[4], cex = 0.86)
w3 <- 3 * CW + 2 * GAP
cx3 <- MCX - w3 / 2 + CW / 2 + (0:2) * (CW + GAP)
for (i in 1:3) {
  box(cx3[i] - CW / 2, 51.0, cx3[i] + CW / 2, 59.5, "#E0E0E0")
  text(cx3[i], 57.6, t3[i], cex = 0.95, font = 2)
  text(cx3[i], 54.2, d3[i], cex = 0.78)
  if (i < 3) arrows(cx3[i] + CW / 2 + 0.2, 55.4, cx3[i + 1] - CW / 2 - 0.2, 55.4,
                    length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
}

# ── 8. 右栏：后善末义（九节归一，六答之名目）
box(RB0, 49.6, RB1, 82.0, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
for (k in seq_along(rtx)) {
  text(RCX, ry[k], rtx[k], cex = rcex[k],
       font = if (k == 1) 3 else 1,
       col = if (k == length(rtx)) "#666666" else "black")
}

# ── 9. 注

dev.off()
cat("saved\n")

