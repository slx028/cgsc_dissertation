# ============================================================
# 50DW_ch05_三善结构图.R
# ch05 引言三善结构图（按 ch09 定稿版式：三栏、列宽贴字、行距收紧）
# 左栏三层灰框与主栏三排上下齐；主栏第一排四命题、第二排九节三行、第三排义理条。
# 文字与数值照 5.1 之 tbl-isc-coef／tbl-isc-space，不改动。
# ============================================================
OUT_FIG <- "D:/cgsc_dissertation/_code chapter/ch05/5.0/ch05_fig5_three_stage.png"
if (!dir.exists(dirname(OUT_FIG))) dir.create(dirname(OUT_FIG), recursive = TRUE)

png(OUT_FIG, width = 2100, height = 1470, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(11, 116), ylim = c(27.5, 101))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}
sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

# ── 0. 文字
q  <- c("距离无效", "皇权主珠", "官员转正", "空间无自相关")
qd <- c("四期皆不过线（HC3）", "四期皆正，P3 达峰", "P2 为负且显著，P3 转正", "Moran 皆负且不显著")

s1 <- c("第一节　距离无效", "第二节　由谁裁断", "第三节　制度性突破",
        "第四节　制度化拐点", "第五节　六类子网", "第六节　空间超越",
        "第七节　帝网初张", "第八节　多阶帝网", "第九节　帝网之纬")
s2 <- c("HC3 三法互校", "结构洞·三维协同", "ERGM 三模型嵌套",
        "16 模型·四期分估", "三型六类的辨析", "MRQAP 统一回归",
        "85 节点·四期描述", "1335 节点·三层", "十道结构·四重稳健检验")

rtx <- c("九节归总", "空间不是约束，而是被压缩",
         "一答　距离无效", "0.182／0.907／0.289／0.406",
         "二答　皇帝项裁", "4.235→25.707→16.710", "P4 回落 −8.997",
         "三答　官员转正", "−5.085→1.982（+7.068）",
         "四答　空间无自相关", "Moran −0.153…皆不显著",
         "五答　单中心", "长安 4→21→19→15", "五台山 0→3→3→2",
         "六答　裁断者：制度渠道", "诏令·奏请·译场·驿传",
         "帝网：主珠发光，众珠映照")
rcex <- c(0.86, 0.74, 0.78, 0.72, 0.78, 0.72, 0.72, 0.78, 0.72,
          0.78, 0.72, 0.78, 0.72, 0.72, 0.76, 0.72, 0.72)

# ── 1. 量宽
LW <- max(sw("1. 问题层", 1.0, 2), sw("2. 实证层", 1.0, 2), sw("3. 义理层", 1.0, 2),
          sw("四大命题", 0.8), sw("（H1—H4）", 0.8), sw("九节", 0.8),
          sw("（三层剥进）", 0.8), sw("帝网诠释", 0.8), sw("双向互释", 0.8)) + 1.4
CW <- max(max(sw(q, 0.98, 2)), max(sw(qd, 0.78)),
          max(sw(s1, 0.9, 2)), max(sw(s2, 0.78))) + 3.0
RW <- max(sw(rtx, rcex)) + 3.4
cat("LW CW RW:", round(c(LW, CW, RW), 2), "\n")

# ── 2. 三栏定位
GAP <- 3.6
LB0 <- 12.0;       LB1 <- LB0 + LW
MB0 <- LB1 + 3.8;  MB1 <- MB0 + 4 * CW + 3 * GAP
RB0 <- MB1 + 4.0;  RB1 <- RB0 + RW
MCX <- (MB0 + MB1) / 2
LCX <- (LB0 + LB1) / 2
RCX <- (RB0 + RB1) / 2
cat("LB", round(c(LB0, LB1), 2), "MB", round(c(MB0, MB1), 2),
    "RB", round(c(RB0, RB1), 2), "\n")

# ── 3. 横幅（左右与左框、右栏齐平）
box(LB0, 94.3, RB1, 100.4, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text((LB0 + RB1) / 2, 97.3, "制度性空间压缩（核心命题）：距离无效，制度有效", cex = 1.4, font = 2)

# ── 4. 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引　言", cex = 0.98, font = 3)
text(MCX, 86.8, "具体内容与结构", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 5. 第一排：四命题（74.0–82.0）
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 79.6, "1. 问题层", cex = 1.0, font = 2)
text(LCX, 76.6, "四大命题\n（H1—H4）", cex = 0.8)
cx1 <- MB0 + CW / 2 + (0:3) * (CW + GAP)
for (i in 1:4) {
  box(cx1[i] - CW / 2, 74.0, cx1[i] + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(cx1[i], 79.6, q[i], cex = 0.98, font = 2)
  text(cx1[i], 76.4, qd[i], cex = 0.78, col = "#333333")
  if (i %in% 2:3) arrows(cx1[i], 74.0, cx1[i], 72.2, length = 0.05, angle = 22, lty = 2,
                        lwd = 1.1, col = "#5C6BC0")
}

# ── 6. 第二排：九节三行（罩 42.0–72.0；行框 64.0–72.0／53.0–61.0／42.0–50.0）
box(LB0, 42.0, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 59.4, "2. 实证层", cex = 1.0, font = 2)
text(LCX, 55.4, "九节\n（三层剥进）", cex = 0.8)

w9 <- 3 * CW + 2 * GAP
gx <- MCX - w9 / 2 + CW / 2 + (0:2) * (CW + GAP)
gy <- c(64.0, 53.0, 42.0)      # 各行框底
BH <- 8.0
k <- 0
for (r in 1:3) {
  for (c in 1:3) {
    k <- k + 1
    box(gx[c] - CW / 2, gy[r], gx[c] + CW / 2, gy[r] + BH, "#E8F5E9", border = "#43A047", lwd = 1.2)
    text(gx[c], gy[r] + 5.9, s1[k], cex = 0.9, font = 2)
    text(gx[c], gy[r] + 2.6, s2[k], cex = 0.78, col = "#444444")
  }
}
arrows(gx[2], 64.0, gx[2], 61.4, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#2E7D32")
arrows(gx[2], 53.0, gx[2], 50.4, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#2E7D32")

# ── 7. 第三排：义理条（34.0–40.0），跨九节同宽居中
box(LB0, 34.0, LB1, 40.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 38.2, "3. 义理层", cex = 1.0, font = 2)
text(LCX, 35.8, "帝网诠释\n双向互释", cex = 0.8)
box(MCX - w9 / 2, 34.0, MCX + w9 / 2, 40.0, "#ECEFF1", border = "#546E7A", lwd = 1.2)
text(MCX, 38.0, "空间被制度压缩：远的变近，疏的变亲", cex = 0.98, font = 2)
text(MCX, 35.6, "主珠发光，众珠映照", cex = 0.84)
arrows(MCX, 42.0, MCX, 40.4, length = 0.05, angle = 22, col = "#546E7A", lwd = 1.3)
arrows(MCX + w9 / 2 + 0.5, 37.0, RB0 - 0.7, 37.0, length = 0.05, angle = 22,
       col = "#37474F", lwd = 1.5)

# ── 8. 右栏：后善末义（九节归总）
box(RB0, 34.0, RB1, 82.0, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
ry <- seq(80.6, 34.9, length.out = length(rtx))
for (k in seq_along(rtx)) {
  cl <- "black"
  if (k %in% c(4, 6, 7, 9, 11, 13, 14, 16)) cl <- "#444444"
  if (k == 17) cl <- "#666666"
  if (k == 2)   cl <- "black"
  text(RCX, ry[k], rtx[k], cex = rcex[k], font = if (k == 1) 3 else 1, col = cl)
}

# ── 9. 注

dev.off()
cat("saved\n")
