# ch09 初善首义三善结构图·骨架版（引言处用）
# 与 90DW_ch09_三善结构图.R 同一版式、同一画幅、同一字号
# 惟删去一切实证之数，只留六问、六效应、机制层与六答之名目
png("D:/cgsc_dissertation/_code chapter/ch09/9.0_权威韧性实证_初善首义/ch09_fig9_three_stage_skeleton.png",
    width = 2780, height = 1350, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(11, 150), ylim = c(33.5, 101))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}
sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

# ── 六列内容（第二、三排为定性短语，不含实证之数）
q  <- c("存在之问", "机制之问", "性质之问", "门槛之问", "情境之问", "因果之问")
qd <- c("总效应是否存在", "跨期转化机制", "一次红利／可持续", "非线性临界", "竞争密度调节", "严格因果识别")
e1 <- c("基准效应(9.1)", "中介效应(9.2)", "异质性效应(9.3)", "门槛效应(9.4)", "竞争效应(9.5)", "反事实效应(9.6)")
e2 <- c("Logit／Firth 估计", "Bootstrap 中介分解", "剔除个案·分期对照", "门槛回归·分区", "密度交互项", "合成控制·反事实")
e3 <- c("总效应奠基", "机制分解", "划边界", "非线性转换", "情境依赖", "因果识别")
r1 <- c("估计总效应", "分解总效应", "划边界", "检验非线性", "检验情境", "因果识别")
r2 <- c("总效应的基础", "总效应的分解", "总效应的边界", "总效应的形态", "总效应的情境", "总效应的成因")

# ── 各框宽度：框内最长行 + 2（单侧留白 1）
colw <- sapply(1:6, function(i) max(
  sw(q[i], 0.98, 2), sw(qd[i], 0.72), sw(e1[i], 0.88, 2), sw(e2[i], 0.71),
  sw(e3[i], 0.72), sw(r1[i], 0.85, 2), sw(r2[i], 0.74)))
CW <- max(colw) + 3.0                                     # 六列同宽

LW <- max(sw("1. 问题层", 1.0, 2), sw("2. 效应层", 1.0, 2), sw("3. 机制层", 1.0, 2),
          sw("六效应", 0.85), sw("总效应之", 0.8), sw("子问题", 0.8)) + 2      # 左标签框

MW <- max(sw("总效应—根本机制", 0.95, 2), sw("基准效应估计的结构洞总效应", 0.74),
          sw("依附于皇权嵌入", 0.74)) + 2                                     # 机制框

OW <- max(sw("结构洞还是皇权嵌入（9.7）", 0.98, 2), sw("皇权嵌入是支配机制", 0.82),
          sw("结构洞总效应是它的伴影", 0.82), sw("机制层：总效应依附皇权", 0.8),
          sw("权威韧性由此得到根本解答", 0.78)) + 2                              # 皇权框

RW <- max(sw("六答归总", 0.95, 3), sw("位置下降，权威维持", 0.82),
          sw("一答　总效应存否", 0.82), sw("二答　跨期转化路径", 0.82),
          sw("三答　边界与门槛", 0.82), sw("四答　情境变化", 0.82),
          sw("五答　因果识别", 0.82), sw("六答　根本机制", 0.82),
          sw("自限　共线与个案依赖", 0.82), sw("结构洞总效应", 0.82),
          sw("是皇权嵌入的伴随特征", 0.82), sw("六效应共证，第七节溯源", 0.8)) + 3.4  # 右栏

# ── 三栏定位
GAP  <- 3.6
LB0  <- 12.0;      LB1 <- LB0 + LW
MB0  <- LB1 + 3.8; MB1 <- MB0 + 6 * CW + 5 * GAP
RB0  <- MB1 + 4.0; RB1 <- RB0 + RW
MCX  <- (MB0 + MB1) / 2
LCX  <- (LB0 + LB1) / 2
RCX  <- (RB0 + RB1) / 2
cx   <- MB0 + CW / 2 + (0:5) * (CW + GAP)

# ── 骨架版内容较窄，整组水平居中（图幅与字号不变）
SHIFT <- ((150 - RB1) - (LB0 - 11)) / 2
LB0 <- LB0 + SHIFT; LB1 <- LB1 + SHIFT
MB0 <- MB0 + SHIFT; MB1 <- MB1 + SHIFT
RB0 <- RB0 + SHIFT; RB1 <- RB1 + SHIFT
MCX <- MCX + SHIFT; LCX <- LCX + SHIFT; RCX <- RCX + SHIFT
cx  <- cx + SHIFT

cat("LW CW MW OW RW:", round(c(LW, CW, MW, OW, RW), 2), " SHIFT:", round(SHIFT, 2), "\n")
cat("LB", round(c(LB0, LB1), 2), "MB", round(c(MB0, MB1), 2), "RB", round(c(RB0, RB1), 2), "\n")

# ── 核心命题横幅
box(LB0, 94.3, RB1, 100.4, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text((LB0 + RB1) / 2, 97.3, "权威韧性（核心命题）：位置下降，权威维持", cex = 1.4, font = 2)

# ── 三善之序
text(LCX, 90.4, "初善首义", cex = 1.4, font = 2)
text(MCX, 90.4, "中善正义", cex = 1.4, font = 2)
text(RCX, 90.4, "后善末义", cex = 1.4, font = 2)
segments(LCX + 4.2, 90.4, MCX - 7, 90.4, col = "#9a9a9a", lwd = 1.2)
segments(MCX + 7, 90.4, RCX - 4.6, 90.4, col = "#9a9a9a", lwd = 1.2)
text(LCX, 86.8, "引　言", cex = 0.98, font = 3)
text(MCX, 86.8, "具体内容与结构", cex = 0.98, font = 3)
text(RCX, 86.8, "本章小结", cex = 0.98, font = 3)

# ── 1. 问题层
box(LB0, 74.0, LB1, 82.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 79.4, "1. 问题层", cex = 1.0, font = 2)
text(LCX, 76.2, "子问题\n（六问）", cex = 0.8)
for (i in 1:6) {
  box(cx[i] - CW / 2, 74.0, cx[i] + CW / 2, 82.0, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(cx[i], 79.6, q[i], cex = 0.98, font = 2)
  text(cx[i], 76.2, qd[i], cex = 0.72, col = "#333333")
  arrows(cx[i], 74.0, cx[i], 72.0, length = 0.05, angle = 22, col = "#3f51b5", lwd = 1.2)
}
arrows(cx[3] + 0.9, 74.4, cx[4] - 0.9, 72.2, length = 0.05, angle = 22, lty = 2, lwd = 1.2, col = "#E64A19")

# ── 2. 效应层
box(LB0, 61.5, LB1, 72.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 69.9, "2. 效应层", cex = 1.0, font = 2)
text(LCX, 66.6, "总效应的\n多维检验", cex = 0.8)
for (i in 1:6) {
  box(cx[i] - CW / 2, 61.5, cx[i] + CW / 2, 72.0, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(cx[i], 69.9, e1[i], cex = 0.88, font = 2)
  text(cx[i], 66.6, e2[i], cex = 0.71)
  text(cx[i], 63.0, e3[i], cex = 0.72, col = "#555555")
  arrows(cx[i], 61.5, cx[i], 59.5, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#2E7D32")
}

# ── 六效应与总效应
box(LB0, 51.0, LB1, 59.5, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 56.7, "六效应\n与总效应", cex = 0.85)
for (i in 1:6) {
  box(cx[i] - CW / 2, 51.0, cx[i] + CW / 2, 59.5, "#E0E0E0")
  text(cx[i], 57.4, r1[i], cex = 0.85, font = 2)
  text(cx[i], 53.6, r2[i], cex = 0.74)
}

# ── 3. 机制层
box(LB0, 38.0, LB1, 48.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(LCX, 45.6, "3. 机制层", cex = 1.0, font = 2)
text(LCX, 42.4, "总效应的\n根本机制", cex = 0.8)

MG0 <- MCX - (MW + 5 + OW) / 2
box(MG0, 38.0, MG0 + MW, 48.0, "#ECEFF1", border = "#546E7A", lwd = 1.2)
text(MG0 + MW / 2, 46.6, "总效应—根本机制", cex = 0.95, font = 2)
text(MG0 + MW / 2, 45.1, "基准效应估计的结构洞总效应", cex = 0.74)
text(MG0 + MW / 2, 43.7, "依附于皇权嵌入", cex = 0.74)
arrows(MG0 + MW / 2 + 5, 51.0, MG0 + MW / 2 - 4, 48.6, length = 0.05, angle = 22, col = "#546E7A", lwd = 1.3)

OG0 <- MG0 + MW + 5
box(OG0, 38.4, OG0 + OW, 48.0, "#FFF3E0", border = "#F4511E", lwd = 1.5)
text(OG0 + OW / 2, 46.6, "结构洞还是皇权嵌入（9.7）", cex = 0.98, font = 2)
text(OG0 + OW / 2, 45.1, "皇权嵌入是支配机制", cex = 0.82)
text(OG0 + OW / 2, 43.7, "结构洞总效应是它的伴影", cex = 0.82)
text(OG0 + OW / 2, 42.3, "机制层：总效应依附皇权", cex = 0.8)
text(OG0 + OW / 2, 40.9, "权威韧性由此得到根本解答", cex = 0.78, col = "#555555")
arrows(MG0 + MW + 0.6, 43.0, OG0 - 0.6, 43.0, length = 0.05, angle = 22, col = "#37474F", lwd = 1.6)

# 回扣权威韧性
text(RB0 - 1.2, 58.0, "回扣权威韧性", cex = 0.66, srt = 90, col = "#C2185B")
arrows(RB0 - 3.0, 38.4, RB0 - 3.0, 94.2, length = 0.05, angle = 22, lty = 3, lwd = 1.1, col = "#C2185B")

# ── 右栏：后善末义（六答之名目）
box(RB0, 38.4, RB1, 82, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
text(RCX, 79.0, "六答归总", cex = 0.95, font = 3)
text(RCX, 76.4, "位置下降，权威维持", cex = 0.82)
text(RCX, 73.0, "一答　总效应存否", cex = 0.82)
text(RCX, 69.6, "二答　跨期转化路径", cex = 0.82)
text(RCX, 66.2, "三答　边界与门槛", cex = 0.82)
text(RCX, 62.8, "四答　情境变化", cex = 0.82)
text(RCX, 59.4, "五答　因果识别", cex = 0.82)
text(RCX, 56.0, "六答　根本机制", cex = 0.82)
text(RCX, 52.6, "自限　共线与个案依赖", cex = 0.82)
text(RCX, 48.6, "结构洞总效应", cex = 0.82, col = "#555555")
text(RCX, 45.4, "是皇权嵌入的伴随特征", cex = 0.82, col = "#555555")
text(RCX, 41.5, "六效应共证，第七节溯源", cex = 0.8, col = "#555555")

# ── 注

dev.off()
cat("saved\n")
