# -*- coding: utf-8 -*-
# ============================================================
# ch01_章级结构图.R
# ch01 章级结构图：三善分工（初善首义—中善正义—后善末义）＋六节路线
# 同版式出两幅：
#   ch01_fig1_chapter_map_skeleton.png  骨架版（引言处用，不填实证之数）
#   ch01_fig1_chapter_map.png           填数版（本章小结处用，填五层网络实测）
# ============================================================
windowsFonts(zh = windowsFont("SimSun"))
OUTDIR <- "D:/cgsc_dissertation/_code chapter/ch01/output"
if (!dir.exists(OUTDIR)) dir.create(OUTDIR, recursive = TRUE)

draw <- function(fill_num, out) {
  png(out, width = 2420, height = 1560, res = 150, type = "windows")
  par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
  plot.new(); plot.window(xlim = c(11, 132), ylim = c(30, 101))

  box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
    rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
  }
  sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

  # ── 左栏：三善六职
  L <- list(
    c("1. 考名溯源", "中善正义", "第一节"),
    c("2. 铺陈背景", "中善正义", "第二节"),
    c("3. 确立问题", "中善正义", "引言＋第三节"),
    c("4. 铺陈缺口", "中善正义", "第四节"),
    c("5. 落定方法", "中善正义", "第五节"),
    c("6. 收束归总", "中善＋后善", "第六节＋小结")
  )

  # ── 中栏：六节
  h <- c("第一节　真界缘起，名之所立",
         "第二节　研究背景，逐层聚焦",
         "第三节　研究设计，八事之序",
         "第四节　文献评论，四域之隙",
         "第五节　分析框架，工具之备",
         "第六节　新论之新，十点归纲")
  s <- c("序文·判宗·四门十玄·性起·限度",
         "汉传·唐代·澄观时代",
         "问·名·界·器·序·值·止·位",
         "澄观·社会资本·宗教社会资本·SNA",
         "理论根基·前沿缺口·设计建构·工具箱",
         "三实·三理·两创·两立")
  u <- if (fill_num) {
    c("四条根：真界·理实·十玄·性起",
      "18,130→3,493→1,604 节点",
      "五问；85 节点／746 边（352 对）",
      "四域文献之缺口",
      "四期累积口径；352 对入网",
      "十点归纲，以启二章")
  } else {
    c("名从序文、判宗、十玄、性起而来",
      "由远及近，皆以数据说话",
      "五问与 85 节点之网",
      "四域文献之缺口",
      "双层诠释之操作方案",
      "十点归纲，以启二章")
  }

  # ── 右栏：总摄
  rtx <- c("三善次第",
           "初善首义　确立问题",
           "中善正义　六节展开",
           "后善末义　收束承接",
           "背景铺开　宏观→唐代→澄观",
           "名目有根　序文·判宗·十玄·性起",
           "方法并置　SNA／帝网",
           "框架承诺　双层诠释",
           "释题外移　详第二章",
           "创新归总　十点归纲")
  if (fill_num) {
    rtx <- c(rtx,
             "汉传　18,130 节点／26,822 边",
             "唐代　3,493 节点／6,196 边",
             "澄观时代　1,604 节点／1,879 边",
             "自建库　85 节点／746 边（352 对）")
  } else {
    rtx <- c(rtx, "自限　导论不涉实证细节")
  }

  # ── 量宽
  LW <- max(sapply(L, function(v) max(sw(v[1], 0.94, 2), sw(v[2], 0.80), sw(v[3], 0.74)))) + 1.6
  CW <- max(max(sw(h, 0.84, 2)), max(sw(s, 0.76)), max(sw(u, 0.68))) + 2.4
  RW <- max(sw(rtx, 0.80), sw(rtx[1], 0.95, 3)) + 3.6

  LB0 <- 12.0;      LB1 <- LB0 + LW
  MB0 <- LB1 + 3.6; MB1 <- MB0 + CW
  RB0 <- MB1 + 4.0; RB1 <- RB0 + RW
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
  text((LB0 + RB1) / 2, 96.8, "第一章　导论：真界缘起", cex = 1.42, font = 2)

  # ── 三段之名
  text(LCX, 89.8, "初善首义　引言", cex = 1.24, font = 2)
  text(MCX, 89.8, "中善正义　六节", cex = 1.24, font = 2)
  text(RCX, 89.8, "后善末义　本章小结", cex = 1.24, font = 2)
  segments(LCX + 5.0, 89.8, MCX - 9.5, 89.8, col = "#9a9a9a", lwd = 1.2)
  segments(MCX + 8.6, 89.8, RCX - 9.2, 89.8, col = "#9a9a9a", lwd = 1.2)
  text(LCX, 86.6, "真界缘起的提出", cex = 0.86, font = 3)
  text(MCX, 86.6, "名目—背景—设计—文献—方法—创新", cex = 0.78, font = 3)
  text(RCX, 86.6, "六项学术任务的收束", cex = 0.90, font = 3)

  # ── 六行
  rows <- list(
    c(77.2, 84.2, "#E8EAF6", "#5C6BC0"),
    c(68.2, 75.2, "#E8F5E9", "#43A047"),
    c(59.2, 66.2, "#FFF3E0", "#FB8C00"),
    c(50.2, 57.2, "#F3E5F5", "#8E24AA"),
    c(41.2, 48.2, "#E0F7FA", "#00ACC1"),
    c(32.2, 39.2, "#FCE4EC", "#D81B60")
  )

  for (i in 1:6) {
    yr <- as.numeric(rows[[i]])
    y0 <- yr[1]; y1 <- yr[2]

    # 左栏
    box(LB0, y0, LB1, y1, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
    text(LCX, y1 - 1.9, L[[i]][1], cex = 0.92, font = 2)
    text(LCX, y1 - 3.7, L[[i]][2], cex = 0.78)
    text(LCX, y0 + 1.4, L[[i]][3], cex = 0.72, col = "#666666")

    # 中栏
    box(MB0, y0, MB1, y1, rows[[i]][3], border = rows[[i]][4], lwd = 1.2)
    text(MCX, y1 - 1.9, h[i], cex = 0.82, font = 2)
    text(MCX, y1 - 3.7, s[i], cex = 0.74)
    text(MCX, y0 + 1.4, u[i], cex = 0.64, col = "#666666")
  }

  # 节间箭头
  for (i in 1:5) {
    ytop <- as.numeric(rows[[i]])[1]
    ybot <- as.numeric(rows[[i + 1]])[2]
    arrows(MCX, ytop - 0.1, MCX, ybot + 0.1, length = 0.05, angle = 22,
           col = "#3f51b5", lwd = 1.2)
  }

  # ── 右栏
  box(RB0, 32.2, RB1, 84.2, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
  ry <- seq(81.6, 36.2, length.out = length(rtx))
  for (k in seq_along(rtx)) {
    text(RCX, ry[k], rtx[k], cex = if (k == 1) 0.95 else 0.78,
         font = if (k == 1) 3 else 1,
         col = if (k == length(rtx)) "#666666" else "black")
  }

  dev.off()
}

draw(FALSE, file.path(OUTDIR, "ch01_fig1_chapter_map_skeleton.png"))
draw(TRUE,  file.path(OUTDIR, "ch01_fig1_chapter_map.png"))
cat("saved two figures\n")