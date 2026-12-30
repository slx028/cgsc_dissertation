# ============================================================
# fig_chengguan_degree_rank.png
# 澄观度中心性的“名次—度数”对照图：
#   左板：CB_HSNA 全网度中心性前 14 名 + 假设“澄观 84”插入第 10 位
#   右板：前 60 名的名次—度数阶梯，标出“现状 50/第 43 位”与“假设 84/第 10 位”
# 数据：与主分析同一口径（read_cb_hsna 读 GEXF → 删自环、折叠平行边）
# 注：84 来自自建库（746 边口径），此处仅作“若在该网络有 84 条关系”的算术定位
#
# 用法：
#   "C:\Program Files\R\R-4.6.0\bin\Rscript.exe" draw_fig_chengguan_degree_rank.R
# 输出：output/fig_chengguan_degree_rank.png
# ============================================================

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
out_png <- file.path(out_dir, "fig_chengguan_degree_rank.png")

g <- read_cb_hsna(filepath)
d <- degree(g)
lab <- chartr("馬楊堅儲續禮觀", "马杨坚储续礼观",
              trimws(as.character(V(g)$label)))

cb_id <- "A001755"
cb <- which(V(g)$name == cb_id)
d_cb <- d[cb]                       # 现状：50
r_cb <- sum(d > d_cb) + 1           # 现状名次：43
d_hypo <- 84
r_hypo <- sum(d > d_hypo) + 1       # 假设名次：10

cat(sprintf("现状：度 %d，第 %d 位；假设：度 %d，第 %d 位\n",
            d_cb, r_cb, d_hypo, r_hypo))

o <- order(d, decreasing = TRUE)
top <- o[1:14]

BLUE   <- "#2171b5"
ORANGE <- "#f28e2b"
GREY   <- "#c9d6e3"
DARK   <- "#2b2b2b"

W <- 3600; H <- 1560
agg_png(out_png, width = W, height = H, units = "px", res = 300,
        background = "white")
par(mfrow = c(1, 2), mar = c(3.2, 6.5, 2.6, 2.0),
    family = "SimSun", las = 1, mgp = c(2.4, 0.7, 0))

# ---------- 左板：排名条（前 14 名 + 假设插入第 10 位） ----------
n_show <- 14
sc_lab <- character(0); sc_deg <- numeric(0); sc_col <- character(0)
j <- 0
for (i in seq_len(n_show + 1)) {
  if (i == r_hypo) {
    sc_lab <- c(sc_lab, "澄观（假设）")
    sc_deg <- c(sc_deg, d_hypo)
    sc_col <- c(sc_col, ORANGE)
  } else {
    j <- j + 1
    sc_lab <- c(sc_lab, lab[top[j]])
    sc_deg <- c(sc_deg, d[top[j]])
    sc_col <- c(sc_col, BLUE)
  }
}

bp <- barplot(rev(sc_deg), horiz = TRUE, names.arg = rev(sc_lab),
              col = rev(sc_col), border = NA,
              xlim = c(0, 175), axes = FALSE, las = 1,
              cex.names = 0.78, space = 0.55, cex.axis = 0.7)
axis(1, at = seq(0, 150, 30), cex.axis = 0.7, col = "#9a9a9a", col.axis = DARK)
mtext("度中心性", side = 1, line = 1.7, cex = 0.8, family = "Microsoft YaHei")
text(x = rev(sc_deg) + 4, y = bp, labels = rev(sc_deg), cex = 0.62,
     col = DARK, adj = 0)
mtext("（一）若澄观在该网络有 84 条关系：位列第 10",
      side = 3, line = 0.9, cex = 0.92, family = "Microsoft YaHei")

# ---------- 右板：前 60 名的名次—度数阶梯 ----------
n2 <- 60
rk <- seq_len(n2)
deg_k <- d[o[1:n2]]
plot(NA, xlim = c(0.5, n2 + 1.5), ylim = c(30, 160),
     xlab = "", ylab = "", axes = FALSE)
grid(col = "#ececec", lwd = 1)
axis(1, at = seq(5, 55, 10), cex.axis = 0.7, col = "#9a9a9a", col.axis = DARK)
axis(2, at = c(40, 70, 100, 130, 150), cex.axis = 0.7, col = "#9a9a9a", col.axis = DARK)
mtext("全网名次", side = 1, line = 1.7, cex = 0.8, family = "Microsoft YaHei")
mtext("度中心性", side = 2, line = 2.0, cex = 0.8, family = "Microsoft YaHei")

lines(rk, deg_k, col = "#b9c9da", lwd = 1.6, type = "s")
points(rk, deg_k, pch = 19, cex = 0.45, col = BLUE)

# 现状点
points(r_cb, d_cb, pch = 21, bg = "white", col = ORANGE, cex = 1.7, lwd = 2)
# 假设点
points(r_hypo, d_hypo, pch = 21, bg = ORANGE, col = ORANGE, cex = 1.9, lwd = 2)

# 两条参考线把“度数水平”与“落到的名次”连起来
abline(h = d_hypo, col = adjustcolor(ORANGE, 0.55), lty = 2, lwd = 1.2)
abline(h = d_cb,   col = adjustcolor(ORANGE, 0.55), lty = 3, lwd = 1.2)
segments(r_hypo, y0 = 30, y1 = d_hypo, col = adjustcolor(ORANGE, 0.25), lty = 3)
segments(r_cb,   y0 = 30, y1 = d_cb,   col = adjustcolor(ORANGE, 0.25), lty = 3)

legend("topright",
       legend = c(sprintf("假设：%d 度 → 第 %d 位", d_hypo, r_hypo),
                  sprintf("现状：%d 度 → 第 %d 位", d_cb, r_cb)),
       pch = c(19, 1), pt.cex = c(1.2, 1.5),
       col = ORANGE, text.col = "#8a4a12", bty = "n", cex = 0.7,
       y.intersp = 1.35)

mtext("（二）名次—度数阶梯：同样一个人，度一变，名次跳 33 位",
      side = 3, line = 0.9, cex = 0.92, family = "Microsoft YaHei")

dev.off()
cat("已生成：", out_png, "\n")

# ---------- 供给正文的说明数字 ----------
cat(sprintf("校核：全网 %d 人；度 > 84 者 %d 人；度 = 84 者 %d 人\n",
            vcount(g), sum(d > 84), sum(d == 84)))
cat(sprintf("第 9 位 %s（%d 度），第 10 位（现） %s（%d 度）\n",
            lab[o[9]], d[o[9]], lab[o[10]], d[o[10]]))
