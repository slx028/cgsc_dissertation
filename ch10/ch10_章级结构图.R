# -*- coding: utf-8 -*-
# ============================================================
# ch10_章级结构图.R
# ch10 章级结构图：三善分工（初善首义—中善正义—后善末义）＋四节路线
# 同版式出两幅：
#   ch10_fig10_chapter_map_skeleton.png  骨架版（引言处用，不填实证之数）
#   ch10_fig10_chapter_map.png           填数版（本章小结处用，填四重实证之数）
# ============================================================
windowsFonts(zh = windowsFont("SimSun"))
OUTDIR <- "D:/cgsc_dissertation/_code chapter/ch10/output"
if (!dir.exists(OUTDIR)) dir.create(OUTDIR, recursive = TRUE)

draw <- function(fill_num, out) {
  png(out, width = 2420, height = 1420, res = 150, type = "windows")
  par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
  plot.new(); plot.window(xlim = c(11, 134), ylim = c(37, 101))

  box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
    rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
  }
  sw <- function(s, cex = 1, font = 1) strwidth(s, cex = cex, font = font)

  # ── 左栏：四层
  L <- list(
    c("1. 解构本体", "初善首义", "第一节"),
    c("2. 观其镜像", "中善正义", "第二节"),
    c("3. 听其回响", "中善正义", "第三节"),
    c("4. 收其还归", "后善末义", "第四节")
  )

  # ── 中栏：四节
  h <- c("第一节　取信于佛，无取信于人：本体论解构",
         "第二节　众人眼里观澄观：社会资本的多元镜像",
         "第三节　帝网之网的理论回响",
         "第四节　结论与展望")
  s <- c("偶运无功·大明不破长夜·取信于佛·对境无心·思想史·当代对话",
         "皇权·宰辅·弟子·多元认证·镜像之网",
         "关系本体论·三维度转化·四个“不一样”·超越东方主义·局限",
         "研究结论·理论启示·实践启示·未来展望")
  u <- if (fill_num) {
    c("入度第一；中介 0.67；ERGM 澄观效应",
      "四眼叠加，单一中心转为多中心",
      "三条法则：互即·全息·层级",
      "密度 0.104；OR 45.16→8.43")
  } else {
    c("三重预设之解构与认识论边界",
      "四眼所见的“多中心”",
      "与西方四理论之对话",
      "全书之还归与未竟之路")
  }

  # ── 右栏：总摄
  rtx <- c("从实证到反思",
           "外部人凝视　→　内部人体解",
           "文本核心　《清凉遗嘱》百余字",
           "四句解构　偶运无功／大明不破长夜／取信于佛／对境无心",
           "四眼　皇权·宰辅·弟子·多元认证",
           "对话　理性选择·场域·新制度·关系社会学",
           "反向东方主义　被研究之对象→方法论之来源",
           "三条法则　互即·全息·层级")
  if (fill_num) {
    rtx <- c(rtx,
             "实证回响　OR 45.16→22.56→8.66→8.43",
             "Firth β 0.934　ITE +40pp",
             "MRQAP β 0.514–0.774",
             "自限　个案不外推")
  } else {
    rtx <- c(rtx, "自限　个案不外推；可测不可尽测")
  }

  # ── 量宽
  LW <- max(sapply(L, function(v) max(sw(v[1], 0.96, 2), sw(v[2], 0.82), sw(v[3], 0.76)))) + 1.8
  CW <- max(max(sw(h, 0.82, 2)), max(sw(s, 0.72)), max(sw(u, 0.66))) + 2.2
  RW <- max(sw(rtx, 0.78), sw(rtx[1], 0.98, 3)) + 3.4

  LB0 <- 12.0;      LB1 <- LB0 + LW
  MB0 <- LB1 + 3.6; MB1 <- MB0 + CW
  RB0 <- MB1 + 4.0; RB1 <- RB0 + RW
  MCX <- (MB0 + MB1) / 2
  LCX <- (LB0 + LB1) / 2
  RCX <- (RB0 + RB1) / 2

  SHIFT <- ((134 - RB1) - (LB0 - 11)) / 2
  LB0 <- LB0 + SHIFT; LB1 <- LB1 + SHIFT
  MB0 <- MB0 + SHIFT; MB1 <- MB1 + SHIFT
  RB0 <- RB0 + SHIFT; RB1 <- RB1 + SHIFT
  MCX <- MCX + SHIFT; LCX <- LCX + SHIFT; RCX <- RCX + SHIFT

  # ── 横幅
  box(LB0, 93.6, RB1, 100.0, "#F3EFE2", border = "#A1887F", lwd = 1.4)
  text((LB0 + RB1) / 2, 96.8, "第十章　讨论与结论", cex = 1.42, font = 2)

  # ── 三段之名
  text(LCX, 89.8, "初善首义　第一节", cex = 1.18, font = 2)
  text(MCX, 89.8, "中善正义　第二、三节", cex = 1.18, font = 2)
  text(RCX, 89.8, "后善末义　第四节", cex = 1.18, font = 2)
  segments(LCX + 5.2, 89.8, MCX - 9.2, 89.8, col = "#9a9a9a", lwd = 1.2)
  segments(MCX + 9.2, 89.8, RCX - 5.4, 89.8, col = "#9a9a9a", lwd = 1.2)
  text(LCX, 86.8, "遗嘱四句之解构", cex = 0.90, font = 3)
  text(MCX, 86.8, "四眼镜像与理论回响", cex = 0.90, font = 3)
  text(RCX, 86.8, "结论·启示·展望", cex = 0.90, font = 3)

  # ── 四行
  rows <- list(
    c(74.6, 84.2, "#EFE6DC", "#8D6E63"),
    c(63.6, 73.2, "#E4EBE4", "#607D8B"),
    c(52.6, 62.2, "#E1EAF2", "#5470A0"),
    c(41.6, 51.2, "#F2E9DD", "#A1887F")
  )

  for (i in 1:4) {
    yr <- as.numeric(c(rows[[i]][1], rows[[i]][2]))
    y0 <- yr[1]; y1 <- yr[2]

    box(LB0, y0, LB1, y1, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
    text(LCX, y1 - 2.6, L[[i]][1], cex = 0.94, font = 2)
    text(LCX, y1 - 5.6, L[[i]][2], cex = 0.80)
    text(LCX, y0 + 2.1, L[[i]][3], cex = 0.74, col = "#555555")

    box(MB0, y0, MB1, y1, rows[[i]][3], border = rows[[i]][4], lwd = 1.2)
    text(MCX, y1 - 2.6, h[i], cex = 0.80, font = 2)
    text(MCX, y1 - 5.6, s[i], cex = 0.68)
    text(MCX, y0 + 2.1, u[i], cex = 0.64, col = "#555555")
  }

  for (i in 1:3) {
    arrows(MCX, as.numeric(rows[[i]][1]) - 0.1, MCX, as.numeric(rows[[i + 1]][2]) + 0.1,
           length = 0.05, angle = 22, col = "#5D4037", lwd = 1.2)
  }

  # ── 右栏
  box(RB0, 41.6, RB1, 84.2, "#F7F3EA", border = "#8a8a8a", lwd = 1.1)
  ry <- seq(81.4, 44.4, length.out = length(rtx))
  for (k in seq_along(rtx)) {
    text(RCX, ry[k], rtx[k], cex = if (k == 1) 0.95 else 0.78,
         font = if (k == 1) 3 else 1,
         col = if (k == length(rtx)) "#666666" else "black")
  }

  dev.off()
}

draw(FALSE, file.path(OUTDIR, "ch10_fig10_chapter_map_skeleton.png"))
draw(TRUE,  file.path(OUTDIR, "ch10_fig10_chapter_map.png"))
cat("saved two figures\n")
