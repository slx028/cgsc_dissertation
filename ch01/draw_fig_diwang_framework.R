# -*- coding: utf-8 -*-
# ch01 帝网研究框架图 —— 重绘版（同心三层：一真法界／四法界／十章＋方法标注）
# 运行：Rscript draw_fig_diwang_framework.R

outdir <- "output"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

windowsFonts(zh = windowsFont("SimSun"))

png(file.path(outdir, "帝网研究框架图.png"), width = 1800, height = 1800,
    res = 200, type = "windows", family = "zh")
par(mar = c(0, 0, 0, 0), xpd = NA)

plot(NA, xlim = c(-104, 116), ylim = c(-108, 118),
     axes = FALSE, xlab = "", ylab = "", asp = 1)

xy <- function(r, deg) c(r * cos(deg * pi / 180), r * sin(deg * pi / 180))

col_shi   <- "#EFDFC0"
col_li    <- "#E4E0D5"
col_wai   <- "#D8CEBB"
col_wuwai <- "#C4B79C"
col_gold  <- "#E8B84B"
col_dark  <- "#4A3524"
col_line  <- "#8C7A63"

# ---------- 外框 ----------
theta <- seq(0, 2 * pi, length.out = 200)
lines(86 * cos(theta), 86 * sin(theta), col = col_line, lwd = 1.2)

# ---------- 四法界扇环 ----------
fan <- function(from, to, col, name, sub) {
  a <- seq(from, to, length.out = 60)
  polygon(c(18 * cos(a * pi / 180), rev(40 * cos(a * pi / 180))),
          c(18 * sin(a * pi / 180), rev(40 * sin(a * pi / 180))),
          col = col, border = col_line, lwd = 0.8)
  mid <- (from + to) / 2
  p <- xy(29, mid)
  text(p[1], p[2] + 1.4, name, cex = 1.1, font = 2, col = col_dark)
  text(p[1], p[2] - 2.0, sub, cex = 0.72, col = "#6B5946")
}

fan(2, 88,    col_shi,   "事法界",   "ch02–ch03｜半分析")
fan(272, 358, col_li,    "理法界",   "ch04–ch06｜全分析")
fan(182, 268, col_wai,   "理事无碍", "ch07–ch08｜综合")
fan(92, 178,  col_wuwai, "事事无碍", "ch09｜全综合")

# ---------- 中心：一真法界（两半） ----------
th <- seq(0, 2 * pi, length.out = 120)
polygon(c(18 * cos(seq(pi, 0, length.out = 80)), 18),
        c(18 * sin(seq(pi, 0, length.out = 80)), 0), col = col_gold, border = NA)
polygon(c(18 * cos(seq(0, -pi, length.out = 80)), -18),
        c(18 * sin(seq(0, -pi, length.out = 80)), 0), col = col_dark, border = NA)
lines(18 * cos(th), 18 * sin(th), col = col_line, lwd = 1.2)
segments(-18, 0, 18, 0, col = "#7A6144", lwd = 1)

text(0, 10.0, "ch01 真界缘起", cex = 0.78, col = "#3A2A16")
text(0, 3.6, "一真法界", cex = 1.2, font = 2, col = "#3A2A16")
text(0, -4.2, "帝网之网", cex = 0.9, col = "#F2E4C8")
text(0, -10.2, "ch10 帝网总义", cex = 0.78, col = "#F2E4C8")

# ---------- 十章圆 ----------
chap <- data.frame(
  id = c("ch01","ch02","ch03","ch04","ch05","ch06","ch07","ch08","ch09","ch10"),
  nm = c("真界缘起","帝网之意","研究设计","研究对象","网络空间","维度结构",
         "形成机制","动态演化","影响机制","帝网总义"),
  deg = c(NA, 65, 25, 345, 315, 285, 245, 205, 135, NA),
  stringsAsFactors = FALSE
)

for (i in which(!is.na(chap$deg))) {
  p <- xy(56, chap$deg[i])
  symbols(p[1], p[2], circles = 7.0, inches = FALSE, add = TRUE,
          bg = "#FBF7EE", fg = col_dark, lwd = 1.1)
  text(p[1], p[2] + 1.9, chap$id[i], cex = 0.8, font = 2, col = col_dark)
  text(p[1], p[2] - 2.4, chap$nm[i], cex = 0.64, col = "#5E4B38")
}

# ---------- 方法标注（外环） ----------
tool <- data.frame(
  lab = c("GIS","SEM","MRQAP","ERGM","TERGM","Logit"),
  deg = c(315, 295, 272, 245, 205, 135),
  r   = c(77,  77,  77,  77,  77,  77),
  ch  = c("ch05","ch06","ch06","ch07","ch08","ch09"),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(tool))) {
  p <- xy(tool$r[i], tool$deg[i])
  w <- 7.2
  rect(p[1] - w, p[2] - 2.8, p[1] + w, p[2] + 2.8,
       col = "#FFFDF7", border = col_line, lwd = 0.8)
  text(p[1], p[2] + 0.85, tool$lab[i], cex = 0.7, font = 2, col = col_dark)
  text(p[1], p[2] - 1.5, tool$ch[i], cex = 0.54, col = "#7A6650")
}

# ---------- 右上说明框 ----------
rect(66, 58, 112, 98, col = "#FBF8F1", border = col_line, lwd = 1)
text(89, 94.2, "实证—诠释三层结构", cex = 0.82, font = 2, col = col_dark)
notes <- c(
  "① 实证层：SNA 指标",
  "　　（度、聚类、结构洞）",
  "② 第一层：SNA 理论",
  "　　（社会资本、弱关系）",
  "③ 第二层：华严帝网",
  "　　（三义融四法界）"
)
yy <- 87.5
for (k in seq_along(notes)) {
  text(69, yy, notes[k], adj = 0, cex = 0.56, col = "#4A3524")
  yy <- yy - 5.0
}

# ---------- 标题 ----------
text(0, 112, "《华严帝网之网》：一真法界 · 四法界 · 十章之展开",
     cex = 1.42, font = 2, col = "#2E2013")

# ---------- 底部图例 ----------
ly <- -100
items <- list(
  list(x = -88, col = col_gold,  lab = "中心：一真法界"),
  list(x = -46, col = col_wai,   lab = "内环：四法界"),
  list(x = -6,  col = "#FBF7EE", lab = "中环：十章"),
  list(x = 34,  col = "#FFFDF7", lab = "外环：方法标注")
)
for (it in items) {
  rect(it$x, ly - 3.4, it$x + 8, ly + 3.4, col = it$col, border = col_line, lwd = 0.8)
  text(it$x + 11, ly, it$lab, adj = 0, cex = 0.68, col = "#4A3524")
}

dev.off()
cat("done:", normalizePath(file.path(outdir, "帝网研究框架图.png")), "\n")
