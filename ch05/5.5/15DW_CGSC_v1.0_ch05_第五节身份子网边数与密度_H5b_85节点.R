##############################################################
# 15DW_CGSC_v1.0_ch05_第五节身份子网边数与密度_H5b_85节点.R
#   目的：以 R 为唯一数值来源，重算 H5b“身份分层”一段所用
#         同身份子网边数、密度与跨身份记录，并重绘该段的图。
#   数据：nodes85+edges(p1-p4).xlsx（nodes_total / edges_746）
#   口径：85 节点、746 条有向记录；子网=该身份节点诱导子图；
#         密度分母 n(n-1)（有向）；跨身份=端点身份不同之记录
##############################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.5"
OUT  <- file.path(BASE, "_output/output_第五节身份子网")
TBL  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(TBL, showWarnings = FALSE, recursive = TRUE)
sink(file.path(OUT, "运行日志.txt"), split = TRUE)
say <- function(...) cat(..., "\n", sep = "")

suppressPackageStartupMessages(library(igraph))
say("=== 15DW 身份子网边数与密度（85 节点 / 746 记录）===")

XL <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
nd <- as.data.frame(readxl::read_excel(XL, sheet = "nodes_total"))
e  <- as.data.frame(readxl::read_excel(XL, sheet = "edges_746"))

idmap <- setNames(nd$身份, nd$id)
e$is <- idmap[trimws(e$source)]
e$it <- idmap[trimws(e$target)]

g <- igraph::graph_from_data_frame(e[, c("source", "target")],
                                   directed = TRUE,
                                   vertices = data.frame(name = nd$id))
V(g)$idn <- idmap[V(g)$name]

say("节点 ", vcount(g), "；有向记录 ", ecount(g), "；有边节点 ",
    sum(igraph::degree(g, mode = "total") > 0))

lv <- c("僧人", "官员", "皇帝")
res <- do.call(rbind, lapply(lv, function(k) {
  vs <- V(g)$name[!is.na(V(g)$idn) & V(g)$idn == k]
  sg <- induced_subgraph(g, vs)
  n  <- vcount(sg); m <- ecount(sg)
  mu <- ecount(as_undirected(sg, mode = "collapse"))
  out_x <- sum(e$is == k & e$it != k & !is.na(e$is) & !is.na(e$it), na.rm = TRUE)
  in_x  <- sum(e$it == k & e$is != k & !is.na(e$is) & !is.na(e$it), na.rm = TRUE)
  data.frame(身份 = k,
             节点数 = n,
             同身份弧 = m,
             密度_有向 = round(m / (n * (n - 1)), 4),
             密度_无向 = round(mu / (n * (n - 1) / 2), 4),
             对外出边 = out_x,
             对外入边 = in_x,
             外内比 = round(out_x / in_x, 2),
             stringsAsFactors = FALSE)
}))
say("\n-- 各身份子网（有向密度分母 n(n-1)）--")
print(res)
write.csv(res, file.path(TBL, "tbl-h5b-identity-subnet.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

same <- sum(e$is == e$it, na.rm = TRUE)
cross <- sum(e$is != e$it, na.rm = TRUE)
say("\n同身份记录 ", same, "；跨身份记录 ", cross,
    "；跨/同 = ", round(cross / same, 2))

tt <- table(起点 = e$is, 终点 = e$it, useNA = "no")
say("\n-- 身份 × 身份记录矩阵 --")
print(tt)
# ---- 导出：同/跨身份汇总、身份×身份矩阵 ----
cross_tbl <- data.frame(
  项目 = c("同身份记录", "跨身份记录", "合计记录", "跨同比"),
  数值 = c(same, cross, same + cross, round(cross / same, 2)),
  stringsAsFactors = FALSE)
say("\n-- 同/跨身份汇总（导出 tbl-h5b-cross-identity.csv）--")
print(cross_tbl)
write.csv(cross_tbl, file.path(TBL, "tbl-h5b-cross-identity.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

mat_tbl <- as.data.frame(tt, stringsAsFactors = FALSE)
names(mat_tbl) <- c("起点", "终点", "记录数")
say("\n-- 身份×身份矩阵（导出 tbl-h5b-identity-matrix.csv）--")
print(mat_tbl)
write.csv(mat_tbl, file.path(TBL, "tbl-h5b-identity-matrix.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# 图：三类身份“内部弧数”与“对外记录数”并列
png(file.path(OUT, "fig_h5b_identity_density_v2.png"), width = 1600, height = 1000, res = 200)
par(mar = c(4.5, 4.5, 2.4, 1))
m <- rbind(内部 = res$同身份弧, 对外 = res$对外出边 + res$对外入边)
colnames(m) <- sprintf("%s\n(n=%d)", res$身份, res$节点数)
bp <- barplot(m, beside = TRUE, col = c("#8FAE7C", "#B3423B"), border = NA,
              ylab = "关系记录数", las = 1, ylim = c(0, max(m) * 1.22))
legend("top", legend = c("身份内部记录", "对外记录（出+入）"),
       fill = c("#8FAE7C", "#B3423B"), bty = "n", cex = 0.95, horiz = TRUE, inset = 0.01)
text(bp, m, labels = m, pos = 3, cex = 0.78)
mtext(sprintf("内部密度（有向）：僧人 %.4f、官员 %.4f、皇帝 %.4f",
              res$密度_有向[1], res$密度_有向[2], res$密度_有向[3]),
      side = 3, line = 0.3, cex = 0.85)
dev.off()

# ---- 图 A：身份×身份 3×3 有向记录矩阵（热力格）----
id_lv <- c("僧人", "官员", "皇帝")
mm <- matrix(0L, 3, 3, dimnames = list(id_lv, id_lv))
for (i in seq_len(nrow(mat_tbl))) mm[mat_tbl$起点[i], mat_tbl$终点[i]] <- mat_tbl$记录数[i]
say("\n-- 图 A 所用矩阵（同 tbl-h5b-identity-matrix.csv）--")
print(mm)
png(file.path(OUT, "fig_h5b_identity_matrix_v2.png"), width = 1500, height = 1300, res = 220)
par(mar = c(0.6, 0.6, 0.6, 0.6))
plot.new(); plot.window(xlim = c(-1.5, 3.1), ylim = c(-0.1, 4.25))
mx <- max(mm)
for (i in 1:3) for (j in 1:3) {
  v  <- mm[i, j]
  gr <- 0.97 - 0.72 * (v / mx)
  rect(j - 1, 3 - i, j, 4 - i, col = gray(gr), border = "white", lwd = 1)
  if (i == j) rect(j - 1, 3 - i, j, 4 - i, border = "black", lwd = 3)
  text(j - 0.5, 3.5 - i, labels = v, cex = 1.5, font = 2,
       col = if (gr < 0.55) "white" else "black")
}
text((1:3) - 0.5, 3.30, id_lv, cex = 1.3, font = 2)
text(1.5, 3.72, "终点身份", cex = 1.1)
text(-0.12, 3 - (1:3) + 0.5, id_lv, adj = 1, cex = 1.3, font = 2)
text(-0.98, 1.5, "起点身份", cex = 1.1, srt = 90)
text(1.5, 4.08, "身份×身份有向记录矩阵（黑框＝同身份）",
     cex = 1.15, font = 2)
dev.off()

# ---- 图 B：三类身份诱导子网并列 ----
png(file.path(OUT, "fig_h5b_identity_subgraphs_v2.png"), width = 2400, height = 900, res = 200)
par(mfrow = c(1, 3), mar = c(1.5, 1.5, 4.4, 1.5))
for (k in id_lv) {
  vs <- V(g)$name[!is.na(V(g)$idn) & V(g)$idn == k]
  sg <- induced_subgraph(g, vs)
  dg <- igraph::degree(sg, mode = "total")
  lab <- rep(NA_character_, vcount(sg))
  set.seed(20261114 + which(id_lv == k))
  lay <- igraph::layout_with_fr(sg)
  plot(sg, layout = lay,
       vertex.size = 3.4 + 1.5 * log1p(dg),
       vertex.color = c(僧人 = "#7E9971", 官员 = "#B9B9B9", 皇帝 = "#4C4C4C")[[k]],
       vertex.frame.color = "grey25",
       vertex.label = lab,
       vertex.label.dist = 1.35,
       vertex.label.degree = pi / 2,
       vertex.label.cex = 0.95,
       vertex.label.font = 2,
       vertex.label.color = "black",
       edge.color = "grey40", edge.width = 0.9,
       edge.arrow.size = 0.25, edge.arrow.width = 0.6,
       main = paste0(sprintf("%s子网\n%d 节点｜%d 弧｜密度 %.4f", k,
                             vcount(sg), ecount(sg),
                             ecount(sg) / (vcount(sg) * (vcount(sg) - 1))),
                     if (k == "僧人") "\n中心最大者为澄观" else ""))
}
dev.off()

say("\n输出：", OUT, "；", TBL)
sink()
