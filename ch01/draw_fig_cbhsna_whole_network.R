# ============================================================
# fig_cbhsna_whole_network.png —— CB_HSNA 全网络（全部节点与全部边）
# 数据口径与主分析脚本完全一致：
#   调 read_cb_hsna() 读 GEXF → 删自环、折叠平行边 → 18,130 节点 / 26,822 边
# 布局：DRL 力导向（igraph 网格实现，可复现：固定 seed）
# 样式参照 Gephi 出图：节点蓝色、按度大小缩放；度中心性前 10 位标红；
#   ｜本研究对象澄观（A001755）标橙并加引线标注
# 图中显示的文字一律转简体（数据集标签为繁体）
#
# 用法（在 RStudio 里打开本文件直接 Source，或命令行）：
#   "C:\Program Files\R\R-4.6.0\bin\Rscript.exe" draw_fig_cbhsna_whole_network.R
# 输出：
#   output/fig_cbhsna_whole_network.png   (300 dpi)
# ============================================================

# ---- 0. 只借用主脚本的读取函数，不重跑整套分析
SKIP_FULL_ANALYSIS <- TRUE
local({
  here <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),
                   error = function(e) getwd())
  assign("HERE", here, envir = globalenv())
})
if (!exists("HERE")) HERE <- getwd()
source(file.path(HERE, "CB_HSNA_分析代码_路径修正.R"), encoding = "UTF-8")

suppressPackageStartupMessages({
  library(igraph)
  library(ragg)
})

out_dir <- file.path(HERE, "output")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_png <- file.path(out_dir, "fig_cbhsna_whole_network.png")

# ---- 1. 读网络（与主分析同一口径）
cat("读取 GEXF …\n")
g <- read_cb_hsna(filepath)
cat(sprintf("节点 %d / 边 %d\n", vcount(g), ecount(g)))

# ---- 2. 节点属性：度中心性 + 朝代（取自主脚本落盘的三级标签表）
deg <- degree(g)
dyn <- read.csv(file.path(out_dir, "dynasty_three_level.csv"),
                stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
dyn <- dyn[match(V(g)$name, dyn$node_id), ]
V(g)$dynasty_main <- ifelse(is.na(dyn$dynasty_main), "未标注", dyn$dynasty_main)
V(g)$deg <- deg
cat(sprintf("度中心性：最大 %d，中位 %g\n", max(deg), median(deg)))

# ---- 3. 布局（DRL：面向大规模网络的力导向布局；固定种子保证每次一样）
set.seed(20261110)
l_cache <- file.path(out_dir, "fig_cbhsna_layout.rds")
if (file.exists(l_cache)) {
  cat("复用已缓存的布局：", l_cache, "\n")
  l <- readRDS(l_cache)
} else {
  cat("计算 DRL 布局（可能需要 20–60 秒）…\n")
  l <- layout_with_drl(g, options = drl_defaults$default, weights = NULL)
  saveRDS(l, l_cache)
}
cat("布局 y 分位点：", paste(sprintf("%.3f", quantile(l[, 2],
    c(0, 0.003, 0.01, 0.02, 0.05, 0.10), names = FALSE)), collapse = " / "), "\n")

# ---- 4. 样式
top10 <- order(deg, decreasing = TRUE)[1:10]
vcol <- rep("#2171b5", vcount(g))
vcol[top10] <- "#e41a1c"
vsize <- 3.2 + 5.2 * sqrt(deg / max(deg))
vsize[top10] <- 7.2

# 本研究对象：澄观（node_id A001755，原标签 澄觀，738—839，唐）
cb_id <- "A001755"
cb <- which(V(g)$name == cb_id)
if (!length(cb)) cb <- grep("澄觀|澄观", as.character(V(g)$label))[1]
cb_ok <- length(cb) == 1 && !is.na(cb)
if (cb_ok) {
  vcol[cb] <- "#f28e2b"                      # 橙色，与蓝/红都区分开
  vsize[cb] <- 9
  cat(sprintf("澄观节点：%s / %s，度中心性 %d，全网排名第 %d\n",
              V(g)$name[cb], as.character(V(g)$label)[cb], deg[cb],
              sum(deg > deg[cb]) + 1))
} else {
  cat("警告：未找到澄观节点，图中不作标注\n")
}

# 图内文字转简体（数据集标签是繁体；只影响显示，不改数据）
lab_show <- chartr("馬楊堅儲續禮觀", "马杨坚储续礼观",
                   trimws(as.character(V(g)$label)))

ecol <- adjustcolor("#7d9ec4", alpha.f = 0.75)
ewd <- 0.35 + 0.6 * pmin(E(g)$cite_count, 10) / 10

# ---- 5. 画幅：裁掉最外围极稀疏的孤立点，让主体占满画面
#      画框下沿直接压到图例底部，使得画面下方不留空白
xq <- quantile(l[, 1], c(0.003, 0.997), names = FALSE)
yq <- quantile(l[, 2], c(0.003, 0.997), names = FALSE)
xr <- range(c(xq, l[top10, 1], l[cb, 1]))      # 标名节点一定在框内
yr_top <- max(c(yq[2], l[top10, 2], l[cb, 2]))

span_y0 <- yr_top - yq[1]
xr <- xr + c(-1, 1) * diff(xr) * 0.012
yr_top <- yr_top + span_y0 * 0.012

legend_top <- as.numeric(quantile(l[, 2], 0.035))   # 图例顶边：主体下沿附近
legend_h   <- span_y0 * 0.075                       # 4 行图例的估计高度（实测约 0.065）
yr <- c(legend_top - legend_h, yr_top)              # 画框底 = 图例底

clipped <- sum(l[, 1] < xr[1] | l[, 1] > xr[2] |
               l[, 2] < yr[1] | l[, 2] > yr[2])
cat(sprintf("画幅裁剪：%d 个节点（%.2f%%）落在画框外（均为外围孤立点）\n",
            clipped, 100 * clipped / vcount(g)))

ratio <- diff(xr) / diff(yr)
if (ratio >= 1) {
  W <- 3200; H <- round(W / ratio)
} else {
  H <- 3200; W <- round(H * ratio)
}

agg_png(out_png, width = W, height = H, units = "px", res = 300,
        background = "white")
par(mar = c(0.25, 0.25, 0.25, 0.25), xpd = NA, family = "SimSun")

plot(g,
     layout = l,
     rescale = FALSE,
     xlim = xr, ylim = yr,
     asp = 1,
     axes = FALSE,
     vertex.size = vsize,
     vertex.color = vcol,
     vertex.frame.color = NA,
     vertex.label = NA,
     edge.color = ecol,
     edge.width = ewd,
     edge.curved = 0.15,
     edge.arrow.mode = 0)

# 度中心性前 10 位标注姓名（白色描边，避免压在节点/边上认不出）
lab_x <- l[top10, 1]; lab_y <- l[top10, 2]
for (dx in c(-0.0018, 0.0018)) {
  for (dy in c(-0.0018, 0.0018)) {
    text(lab_x + dx, lab_y + dy, labels = lab_show[top10],
         pos = 3, offset = 0.5, cex = 0.55, col = "white", family = "SimSun")
  }
}
text(lab_x, lab_y, labels = lab_show[top10],
     pos = 3, offset = 0.5, cex = 0.55, col = "#7f0000", family = "SimSun")

# 澄观：橙色点 + 外圈环 + 引线拉出标注（核心区太挤，就地标会压住别的名字）
if (cb_ok) {
  cbr <- diff(xr) * 0.010
  symbols(l[cb, 1], l[cb, 2], circles = cbr, inches = FALSE, add = TRUE,
          fg = "#f28e2b", lwd = 2.4)

  ax <- l[cb, 1] + diff(xr) * 0.13
  ay <- l[cb, 2] + diff(yr) * 0.16
  segments(l[cb, 1], l[cb, 2], ax, ay, col = "#f28e2b", lwd = 1.6)

  lab_txt <- sprintf("澄观（%s，度中心性 %d）", cb_id, deg[cb])
  w <- strwidth(lab_txt, cex = 0.95, family = "SimSun")
  h <- strheight(lab_txt, cex = 0.95, family = "SimSun")
  rect(ax - h * 0.6, ay - h * 0.9, ax + w + h * 0.7, ay + h * 0.9,
       col = "white", border = NA)
  text(ax, ay, lab_txt, adj = c(0, 0.5), cex = 0.95, col = "#b35c00",
       family = "SimSun")
}

# 图例：紧贴主体左下方，画框下沿即图例下沿
legend(x = xr[1] + diff(xr) * 0.015,
       y = legend_top,
       legend = c("节点大小 ∝ √度中心性",
                  "红色：度中心性前 10 位（已标名）",
                  sprintf("橙色：澄观（%s，度中心性 %d）", cb_id,
                          if (cb_ok) deg[cb] else NA),
                  sprintf("N = %s 节点 ｜ E = %s 边 ｜ 主成分 88.52%%",
                          format(vcount(g), big.mark = ","),
                          format(ecount(g), big.mark = ","))),
       pch = c(16, 16, 16, NA),
       pt.cex = c(1.0, 1.6, 1.5, NA),
       col = c("#2171b5", "#e41a1c", "#f28e2b", NA),
       text.col = "#303030",
       bty = "o", bg = "white", box.col = "white", cex = 0.8,
       y.intersp = 1.25, xjust = 0, yjust = 1)

dev.off()
cat("已生成：", out_png, "\n")

# ---- 6. 供正文/图题引用的关键数字
cat(sprintf("校验：节点 %d，边 %d，最大度 %d（%s），前 10 度：%s\n",
            vcount(g), ecount(g), max(deg), lab_show[which.max(deg)],
            paste(sprintf("%s(%d)", lab_show[top10], deg[top10]), collapse = "、")))
