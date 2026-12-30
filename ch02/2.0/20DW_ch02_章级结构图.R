# ============================================================
# 20DW_ch02_章级结构图.R
# ch02 章级结构图：证（第一、二节）—体（第三节四论）—相（第四节三论）—用（第五节三论）
# 同版式出两幅：
#   ch02_fig2_chapter_map_skeleton.png  骨架版（引言处用，不填实证之数）
#   ch02_fig2_chapter_map.png           填数版（第一、二节填词频与比较之数，右栏填网络指标）
# ============================================================
windowsFonts(zh = windowsFont("SimSun"))
OUTDIR <- "D:/cgsc_dissertation/_code chapter/ch02/2.0"
if (!dir.exists(OUTDIR)) dir.create(OUTDIR, recursive = TRUE)

draw <- function(fill_num, out) {
  png(out, width = 2420, height = 1420, res = 150, type = "windows")
  par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
  plot.new(); plot.window(xlim = c(11, 132), ylim = c(37, 101))

  box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
    rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
  }
  sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

  # ── 左栏：四层
  L1 <- c("1. 证　层", "释题与计量", "题义／分布")
  L2 <- c("2. 体　层", "义理之体", "所　是")
  L3 <- c("3. 相　层", "运行之相", "所　现")
  L4 <- c("4. 用　层", "操作之用", "能　为")

  # ── 中栏：第一、二节（证）
  h1 <- c("一 题目阐释", "二 帝网的文本地位")
  s1 <- c("释题·递归·四法界", "口径·分布·比较·注疏")
  u1 <- if (fill_num) c("题目即方法", "1308 条／1135 处") else c("题目即框架之浓缩", "词频／藏别／文献")

  # ── 中栏：第三节 体四论
  h2 <- c("三 本体论", "四 义理论", "五 认识论", "六 结构论")
  s2 <- c("帝网即一真法界", "义理十门", "能所交彻", "帝网五要素")
  u2 <- c("体之究竟", "十门分释", "四重主体与三机制", "珠线光影")

  # ── 中栏：第四节 相三论
  h3 <- c("七 运动论", "八 时空论", "九 递归论")
  s3 <- c("动态五机制", "时空融摄", "五重层级")
  u3 <- c("五机制", "四维度", "递归三律")

  # ── 中栏：第五节 用三论
  h4 <- c("十 方法论", "十一 工具论", "十二 显化论")
  s4 <- c("德用十门", "二十细目", "意象十门")
  u4 <- c("操作程序", "技术接口", "视觉还归")

  # ── 右栏：十层总摄
  ry  <- c(81.6, 79.0, 76.4, 73.8, 71.2, 68.6,
           65.2, 62.4, 59.6, 56.8,
           53.0, 50.4, 47.8, 45.2, 42.6, 40.0)
  rtx <- c("十层义理",
           "体四　本体·义理·认识·结构",
           "相三　运动·时空·递归",
           "用三　方法·工具·显化",
           "以十为尊之华严传统",
           "体用相之圆融",
           "由体起用　由用显相　由相归体",
           "帝网即法界",
           "以澄观释澄观",
           "十层随缘　选择性调用")
  if (fill_num) {
    rtx <- c(rtx, "澄观网络　密度 0.104　聚类 0.690", "自限　词频非义理地位")
  } else {
    rtx <- c(rtx, "自限　词频非义理地位")
  }
  rcex <- c(0.95, rep(0.82, length(rtx) - 1))
  ry <- seq(81.6, 42.0, length.out = length(rtx))

  # ── 量宽
  LW <- max(sw(L1, 0.98, 2), sw(L2, 0.98, 2), sw(L3, 0.98, 2), sw(L4, 0.98, 2),
            sw(L1[-1], 0.84), sw(L2[-1], 0.84), sw(L3[-1], 0.84), sw(L4[-1], 0.84)) + 1.4
  CW <- max(max(sw(h1, 0.88, 2)), max(sw(s1, 0.80)), max(sw(u1, 0.70)),
            max(sw(h2, 0.86, 2)), max(sw(s2, 0.80)), max(sw(u2, 0.70)),
            max(sw(h3, 0.88, 2)), max(sw(s3, 0.80)), max(sw(u3, 0.70)),
            max(sw(h4, 0.88, 2)), max(sw(s4, 0.80)), max(sw(u4, 0.70)) + 0) + 2.6
  RW <- max(sw(rtx, rcex), sw(rtx[1], 0.95, 3)) + 3.6

  GAP <- 3.4
  LB0 <- 12.0;       LB1 <- LB0 + LW
  MB0 <- LB1 + 3.6;  MB1 <- MB0 + 4 * CW + 3 * GAP
  RB0 <- MB1 + 4.0;  RB1 <- RB0 + RW
  MCX <- (MB0 + MB1) / 2
  LCX <- (LB0 + LB1) / 2
  RCX <- (RB0 + RB1) / 2

  SHIFT <- ((132 - RB1) - (LB0 - 11)) / 2
  LB0 <- LB0 + SHIFT; LB1 <- LB1 + SHIFT
  MB0 <- MB0 + SHIFT; MB1 <- MB1 + SHIFT
  RB0 <- RB0 + SHIFT; RB1 <- RB1 + SHIFT
  MCX <- MCX + SHIFT; LCX <- LCX + SHIFT; RCX <- RCX + SHIFT

  # ── 横幅
  box(LB0, 93.6, RB1, 100.0, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
  text((LB0 + RB1) / 2, 96.8, "第二章　华严帝网：义理与诠释框架", cex = 1.42, font = 2)

  # ── 三段之名
  text(LCX, 89.6, "引　言", cex = 1.4, font = 2)
  text(MCX, 89.6, "证·体·相·用　十层", cex = 1.4, font = 2)
  text(RCX, 89.6, "本章小结", cex = 1.4, font = 2)
  segments(LCX + 4.6, 89.6, MCX - 10.5, 89.6, col = "#9a9a9a", lwd = 1.2)
  segments(MCX + 10.5, 89.6, RCX - 5.2, 89.6, col = "#9a9a9a", lwd = 1.2)
  text(LCX, 86.6, "为何需要帝网诠释框架", cex = 0.96, font = 3)
  text(MCX, 86.6, "五节十二论", cex = 0.96, font = 3)
  text(RCX, 86.6, "十层总摄与结语", cex = 0.96, font = 3)

  # ── 行 1：证层（两节）
  y1a <- 75.6; y1b <- 83.6
  box(LB0, y1a, LB1, y1b, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
  text(LCX, 81.4, L1[1], cex = 0.98, font = 2)
  text(LCX, 78.6, L1[2], cex = 0.84)
  text(LCX, 76.8, L1[3], cex = 0.84, col = "#666666")
  w1 <- 2 * CW + GAP
  cx1 <- MCX - w1 / 2 + CW / 2 + (0:1) * (CW + GAP)
  for (i in 1:2) {
    box(cx1[i] - CW / 2, y1a, cx1[i] + CW / 2, y1b, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
    text(cx1[i], 81.2, h1[i], cex = 0.86, font = 2)
    text(cx1[i], 78.4, s1[i], cex = 0.80)
    text(cx1[i], 76.6, u1[i], cex = 0.70, col = "#666666")
    if (i < 2) arrows(cx1[i] + CW / 2 + 0.2, 79.4, cx1[i + 1] - CW / 2 - 0.2, 79.4,
                      length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
  }
  arrows(MCX, y1a, MCX, 73.8, length = 0.05, angle = 22, col = "#3f51b5", lwd = 1.2)

  # ── 行 2：体层（四论）
  y2a <- 60.6; y2b <- 73.8
  box(LB0, y2a, LB1, y2b, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
  text(LCX, 70.4, L2[1], cex = 0.98, font = 2)
  text(LCX, 66.0, L2[2], cex = 0.84)
  text(LCX, 62.6, L2[3], cex = 0.84, col = "#666666")
  cx2 <- MB0 + CW / 2 + (0:3) * (CW + GAP)
  for (i in 1:4) {
    box(cx2[i] - CW / 2, y2a, cx2[i] + CW / 2, y2b, "#E8F5E9", border = "#43A047", lwd = 1.2)
    text(cx2[i], 70.2, h2[i], cex = 0.86, font = 2)
    text(cx2[i], 66.2, s2[i], cex = 0.80)
    text(cx2[i], 62.6, u2[i], cex = 0.70, col = "#666666")
    if (i < 4) arrows(cx2[i] + CW / 2 + 0.2, 67.4, cx2[i + 1] - CW / 2 - 0.2, 67.4,
                      length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
  }
  arrows(MCX, y2a, MCX, 58.9, length = 0.05, angle = 22, col = "#2E7D32", lwd = 1.2)

  # ── 行 3：相层（三论）
  y3a <- 50.8; y3b <- 58.9
  box(LB0, y3a, LB1, y3b, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
  text(LCX, 56.6, L3[1], cex = 0.98, font = 2)
  text(LCX, 54.0, L3[2], cex = 0.84)
  text(LCX, 52.2, L3[3], cex = 0.84, col = "#666666")
  w3 <- 3 * CW + 2 * GAP
  cx3 <- MCX - w3 / 2 + CW / 2 + (0:2) * (CW + GAP)
  for (i in 1:3) {
    box(cx3[i] - CW / 2, y3a, cx3[i] + CW / 2, y3b, "#E3F2FD", border = "#1E88E5", lwd = 1.2)
    text(cx3[i], 56.4, h3[i], cex = 0.88, font = 2)
    text(cx3[i], 53.8, s3[i], cex = 0.80)
    text(cx3[i], 51.8, u3[i], cex = 0.70, col = "#666666")
    if (i < 3) arrows(cx3[i] + CW / 2 + 0.2, 54.6, cx3[i + 1] - CW / 2 - 0.2, 54.6,
                      length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
  }
  arrows(MCX, y3a, MCX, 49.1, length = 0.05, angle = 22, lty = 2, lwd = 1.1, col = "#1565C0")

  # ── 行 4：用层（三论）
  y4a <- 41.0; y4b <- 49.1
  box(LB0, y4a, LB1, y4b, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
  text(LCX, 46.8, L4[1], cex = 0.98, font = 2)
  text(LCX, 44.2, L4[2], cex = 0.84)
  text(LCX, 42.4, L4[3], cex = 0.84, col = "#666666")
  for (i in 1:3) {
    box(cx3[i] - CW / 2, y4a, cx3[i] + CW / 2, y4b, "#FFF3E0", border = "#FB8C00", lwd = 1.2)
    text(cx3[i], 46.6, h4[i], cex = 0.88, font = 2)
    text(cx3[i], 44.0, s4[i], cex = 0.80)
    text(cx3[i], 42.0, u4[i], cex = 0.70, col = "#666666")
    if (i < 3) arrows(cx3[i] + CW / 2 + 0.2, 44.8, cx3[i + 1] - CW / 2 - 0.2, 44.8,
                      length = 0.05, angle = 22, col = "#7a7a7a", lwd = 1.2)
  }

  # ── 右栏
  box(RB0, 40.0, RB1, 83.6, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
  for (k in seq_along(rtx)) {
    text(RCX, ry[k], rtx[k], cex = rcex[k],
         font = if (k == 1) 3 else 1,
         col = if (k == length(rtx)) "#666666" else "black")
  }
  dev.off()
}

draw(FALSE, file.path(OUTDIR, "ch02_fig2_chapter_map_skeleton.png"))
draw(TRUE,  file.path(OUTDIR, "ch02_fig2_chapter_map.png"))
cat("saved two figures\n")
