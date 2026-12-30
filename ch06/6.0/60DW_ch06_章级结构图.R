# ============================================================
# 60DW_ch06_章级结构图.R
# ch06 章级结构图（版式同 ch09／ch08：三栏、列宽贴字、行距收紧）
# 左栏三层灰框（概念层／实证层／义理层）；主栏三排：三维度、六节、义理条；
# 右栏六答归总。文字与数值照 ch06 6.1 之三维度记录与各节之数，不改动。
# ============================================================
OUT_FIG <- "D:/cgsc_dissertation/_code chapter/ch06/6.0/ch06_fig6_chapter_map.png"
if (!dir.exists(dirname(OUT_FIG))) dir.create(dirname(OUT_FIG), recursive = TRUE)

png(OUT_FIG, width = 2940, height = 1450, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(11, 158), ylim = c(28.5, 101))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}
sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

# ── 0. 文字
dn  <- c("结构", "关系", "认知")
dd  <- c("455 条／61.0%", "363 条／48.7%", "395 条／53.0%")
dn2 <- c("皇权所授，位置给定", "人际往来，信任所依", "共享范式，义学所成")

sn <- c("第一节　三维模型", "第二节　相互影响", "第三节　中介效应",
        "第四节　MRQAP 验证", "第五节　结构决定因素", "第六节　韧性与演化")
sm <- c("三维回归·恒等分解", "SEM 四模型", "结构洞·三阶段",
        "VIF·条件数·互回归", "MRQAP·四类子群", "删除冲击·Jaccard")
sd <- c("M1 R² = 1.000", "M3 0.955／M4 1.030", "资本→洞→权威",
        "VIF ≈ 66", "澄观效应为首", "单一故障点")

rtx <- c("六答归总",
         "结构由外部赋予，关系与认知由内生",
         "一答　可分",
         "M1 R² = 1.000",
         "二答　互动",
         "M3 0.955／M4 1.030",
         "M2 0.071，结构独立",
         "三答　转化",
         "资本→结构洞→权威",
         "结构→制度替代",
         "四答　验证",
         "VIF ≈ 66，可加性成立",
         "五答　生成：澄观效应为主",
         "六答　不坏：单一故障点",
         "一界：结构不能由内生条件兑换")
rcex <- c(0.86, 0.70, 0.74, 0.70, 0.74, 0.70, 0.70, 0.74, 0.70, 0.70,
          0.74, 0.70, 0.70, 0.70, 0.70)
rfont <- c(3, rep(1, 14))
ry <- seq(78.9, 36.9, length.out = 15)

# ── 1. 量宽
LW <- max(sw("1. 概念层", 1.0, 2), sw("2. 实证层", 1.0, 2), sw("3. 义理层", 1.0, 2),
          sw("三维度", 0.8), sw("三分与互构", 0.8), sw("六节", 0.8),
          sw("三维度", 0.8), sw("桥接", 0.8), sw("与替代", 0.8)) + 1.4
CW <- max(max(sw(dn, 0.98, 2)), max(sw(dd, 0.78)), max(sw(dn2, 0.7)),
          max(sw(sn, 0.88, 2)), max(sw(sm, 0.72)), max(sw(sd, 0.72))) + 3.0
RW <- max(sw(rtx, rcex)) + 3.4
cat("LW CW RW:", round(c(LW, CW, RW), 2), "\n")

# ── 2. 三栏定位
GAP <- 3.6
LB0 <- 12.0;       LB1 <- LB0 + LW
MB0 <- LB1 + 3.8;  MB1 <- MB0 + 6 * CW + 5 * GAP
RB0 <- MB1 + 4.0;  RB1 <- RB0 + RW
MCX <- (MB0 + MB1) / 2
LCX <- (LB0 + LB1) / 2
RCX <- (RB0 + RB1) / 2
cat("LB", round(c(LB0, LB1), 2), "MB", round(c(MB0, MB1), 2),
    "RB", round(c(RB0, RB1), 2), "\n")

# ── 3. 横幅
box(LB0, 94.3, RB1, 100.4, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text((LB0 + RB1) / 2, 97.3, "维度结构：网能成体，靠的是可分解，不是密度", cex = 1.4, font = 2)

# ── 4. 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引言", cex = 0.98, font = 3)
text(MCX, 86.8, "具体内容与结构", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 5. 第一排：三维度（74.0–82.0），三列居中于主栏
cx1 <- MCX + c(-1, 0, 1) * (CW + GAP)
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 78.9, "1. 概念层", cex = 1.0, font = 2)
text(LCX, 75.9, "三维度\n三分与互构", cex = 0.8)
for (i in 1:3) {
  box(cx1[i] - CW / 2, 74.0, cx1[i] + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(cx1[i], 79.5, dn[i], cex = 0.98, font = 2)
  text(cx1[i], 77.2, dd[i], cex = 0.78)
  text(cx1[i], 75.5, dn2[i], cex = 0.7, col = "#444444")
}

# ── 6. 第二排：六节（58.0–72.0）
box(LB0, 58.0, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 68.4, "2. 实证层", cex = 1.0, font = 2)
text(LCX, 64.4, "六节\n三维度", cex = 0.8)
cx2 <- MB0 + CW / 2 + (0:5) * (CW + GAP)
for (i in 1:6) {
  box(cx2[i] - CW / 2, 58.0, cx2[i] + CW / 2, 72.0, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(cx2[i], 69.2, sn[i], cex = 0.88, font = 2)
  text(cx2[i], 65.0, sm[i], cex = 0.72, col = "#333333")
  text(cx2[i], 60.9, sd[i], cex = 0.72, col = "#444444")
}

# ── 7. 第三排：义理条（40.0–52.0），跨六节同宽
box(LB0, 40.0, LB1, 52.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 47.4, "3. 义理层", cex = 1.0, font = 2)
text(LCX, 43.4, "桥接\n与替代", cex = 0.8)
box(MB0, 40.0, MB1, 52.0, "#ECEFF1", border = "#546E7A", lwd = 1.2)
text(MCX, 48.2, "结构由外部赋予，关系与认知由内生", cex = 0.98, font = 2)
text(MCX, 45.2, "桥接：资本→结构洞→权威　　替代：结构→制度追认", cex = 0.84)
text(MCX, 42.4, "体→相→用→验→证→韧，六节顺序不可颠倒", cex = 0.82, col = "#444444")
arrows(MCX, 58.0, MCX, 52.6, length = 0.05, angle = 22, col = "#546E7A", lwd = 1.3)
arrows(MB1 + 0.5, 46.0, RB0 - 0.7, 46.0, length = 0.05, angle = 22,
       col = "#37474F", lwd = 1.5)

# ── 8. 右栏：后善末义（六答归总，34.0–82.0）
box(RB0, 34.0, RB1, 82.0, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
for (k in seq_along(rtx)) {
  cl <- if (k >= 2) "#444444" else "black"
  text(RCX, ry[k], rtx[k], cex = rcex[k], font = rfont[k], col = cl)
}

# ── 9. 注

dev.off()
cat("saved\n")
