# =====================================================================
# 17DW_CGSC_v1.0_ch05_第七节描述统计与结构指标_双口径.R
#   目的：第七节全部数字与图，一律由本脚本从源数据算出——
#         源数据：5.4/多阶(1335n+2385e)边表.xlsx（nodes1335 / edges2385）
#                 5.4/nodes85+edges(p1-p4).xlsx（nodes_total / edges_746）
#         产出：7/_output/tbl-s7-*.csv 与 7/_output/output_第七节/*.png
#   口径：① 1,335 节点 0—3 阶多阶网络（度分布、幂律、层均度）
#         ② 85 节点 746 条有向记录，D1 有向 / D2 无向（度中心性、tau、Mantel、互惠）
#   禁止：任何数字不得从论文正文反推。
# =====================================================================

suppressPackageStartupMessages({
  library(readxl); library(igraph); library(ggplot2)
})

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节"
X1335 <- "D:/cgsc_dissertation/_code chapter/ch05/5.4/多阶(1335n+2385e)边表.xlsx"
X85   <- "D:/cgsc_dissertation/_code chapter/ch05/5.4/nodes85+edges(p1-p4).xlsx"
EGO   <- "D:/cgsc_dissertation/_code chapter/ch05/5.4/_output/tbl-ch04-ego-layer.csv"
H6T   <- "D:/cgsc_dissertation/_code chapter/ch05/5.6/_output/tbl-h6-topology.csv"
TBL   <- BASE
FIG   <- file.path(BASE, "图表")
dir.create(TBL, showWarnings = FALSE, recursive = TRUE)
dir.create(FIG, showWarnings = FALSE, recursive = TRUE)

LOG <- file.path(FIG, "运行日志.txt")
con <- file(LOG, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)

say <- function(...) cat(..., "\n", sep = "")
say("=== 17DW 第七节描述统计（1335 多阶 + 85 单期双口径）===")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))

# ---------- 1. 1,335 节点多阶网络 ----------
nd <- as.data.frame(readxl::read_excel(X1335, sheet = "nodes1335"))
ed <- as.data.frame(readxl::read_excel(X1335, sheet = "edges2385"))
say("\n多阶节点表 ", nrow(nd), " 行；关系记录 ", nrow(ed), " 行")

# edges2385 列序：id_source（起点码）/ id_target（终点码）/ source（起点名）/ target（终点名）
say("边表列名：", paste(names(ed), collapse = " | "))
say("起点 id 样例：", paste(head(trimws(as.character(ed$id_source)), 3), collapse = ","))

s <- trimws(as.character(ed$id_source)); t <- trimws(as.character(ed$id_target))
gd <- igraph::simplify(igraph::graph_from_data_frame(
  data.frame(s = s, t = t), directed = TRUE,
  vertices = data.frame(name = nd$id)
))
gu <- igraph::as_undirected(gd, mode = "collapse")
gu <- igraph::simplify(gu)

d_u <- igraph::degree(gu)
say("无向图：节点 ", vcount(gu), "；边 ", ecount(gu),
    "；孤立节点 ", sum(d_u == 0))

deg_tab <- data.frame(度 = as.integer(d_u), stringsAsFactors = FALSE)
bins <- as.data.frame(table(deg_tab$度), stringsAsFactors = FALSE)
names(bins) <- c("度", "节点数")
bins$度 <- as.integer(bins$度)
bins$占比 <- sprintf("%.4f", bins$节点数 / sum(bins$节点数))
bins <- bins[order(bins$度), ]
write.csv(bins, file.path(TBL, "tbl-s7-degree-bins.csv"), row.names = FALSE, fileEncoding = "UTF-8")

skew <- function(x) {
  n <- length(x); m <- mean(x); s <- sd(x)
  (sum((x - m)^3) / n) / (((sum((x - m)^2) / n))^(3/2))
}
dstat <- data.frame(
  指标 = c("节点数", "无向边数", "平均度", "度标准差", "度偏度",
           "最大度", "最大度节点", "度为1之节点数", "度为1占比"),
  数值 = c(as.character(vcount(gu)), as.character(ecount(gu)),
           sprintf("%.2f", mean(d_u)), sprintf("%.2f", sd(d_u)),
           sprintf("%.2f", skew(d_u)), as.character(max(d_u)),
           V(gu)$name[which.max(d_u)],
           as.character(sum(d_u == 1)), sprintf("%.2f%%", 100 * mean(d_u == 1))),
  stringsAsFactors = FALSE
)
lab <- nd$label[match(V(gu)$name[which.max(d_u)], nd$id)]
dstat$数值[7] <- ifelse(is.na(lab), V(gu)$name[which.max(d_u)], lab)

# 有向总度口径（论文旧值与本节部分表述混用此口径，双列并存以免歧义）
d_tot <- igraph::degree(gd, mode = "all")
d_in  <- igraph::degree(gd, mode = "in")
d_out <- igraph::degree(gd, mode = "out")
lab_tot <- nd$label[match(V(gd)$name[which.max(d_tot)], nd$id)]

dstat2 <- data.frame(
  指标 = c("节点数", "有向弧数", "有向总度均值", "有向总度标准差", "有向总度偏度",
           "有向最大总度", "最大总度节点", "有向总度为1之节点数", "有向总度为1占比",
           "入度均值", "出度均值"),
  数值 = c(as.character(vcount(gd)), as.character(ecount(gd)),
           sprintf("%.2f", mean(d_tot)), sprintf("%.2f", sd(d_tot)),
           sprintf("%.2f", skew(d_tot)), as.character(max(d_tot)),
           ifelse(is.na(lab_tot), V(gd)$name[which.max(d_tot)], lab_tot),
           as.character(sum(d_tot == 1)), sprintf("%.2f%%", 100 * mean(d_tot == 1)),
           sprintf("%.2f", mean(d_in)), sprintf("%.2f", mean(d_out))),
  stringsAsFactors = FALSE
)
write.csv(rbind(dstat, dstat2), file.path(TBL, "tbl-s7-degree-stat.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
say("\n1335 无向度：均值 ", round(mean(d_u), 2), "；sd ", round(sd(d_u), 2),
    "；偏度 ", round(skew(d_u), 2), "；max ", max(d_u),
    "（", dstat$数值[7], "）；度=1 占比 ", round(100 * mean(d_u == 1), 2), "%")
say("1335 有向总度：均值 ", round(mean(d_tot), 2), "；sd ", round(sd(d_tot), 2),
    "；偏度 ", round(skew(d_tot), 2), "；max ", max(d_tot),
    "（", dstat2$数值[7], "）；总度=1 占比 ", round(100 * mean(d_tot == 1), 2), "%")

# 幂律：xmin 由 KS 最小化选取，alpha 用 MLE
pl <- function(x, xmin) {
  xs <- x[x >= xmin]
  1 + length(xs) / sum(log(xs / xmin))
}
ks <- function(x, xmin) {
  xs <- sort(x[x >= xmin])
  a <- pl(x, xmin)
  Femp <- seq_along(xs) / length(xs)
  Fthe <- 1 - (xmin / xs)^(a - 1)
  max(abs(Femp - Fthe))
}
cand <- sort(unique(d_u[d_u >= 1]))
ksv <- vapply(cand, function(m) ks(d_u, m), numeric(1))
xmin_best <- cand[which.min(ksv)]
alpha <- pl(d_u, xmin_best)
# 旧文口径：有向总度、xmin 固定为 1
alpha_tot <- pl(d_tot, 1)
plaw <- data.frame(
  指标 = c("无向度 xmin（KS 最小化）", "无向度 alpha", "无向度参与拟合节点数",
           "无向度 KS 距离", "有向总度 xmin（固定）", "有向总度 alpha", "有向总度节点数"),
  数值 = c(as.character(xmin_best), sprintf("%.4f", alpha), as.character(sum(d_u >= xmin_best)),
           sprintf("%.4f", min(ksv)), "1", sprintf("%.4f", alpha_tot), as.character(length(d_tot))),
  stringsAsFactors = FALSE
)
write.csv(plaw, file.path(TBL, "tbl-s7-powerlaw.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("幂律：无向度 xmin ", xmin_best, " alpha ", round(alpha, 4), " KS ", round(min(ksv), 4),
    "；有向总度 xmin=1 alpha ", round(alpha_tot, 4))

# 度分布图（1,335）
p1 <- ggplot(bins[bins$度 <= 60, ], aes(x = 度, y = 节点数)) +
  geom_col(fill = "#4682B4", width = 0.9) +
  labs(title = "1,335 节点网络度分布（无向，度 ≤ 60 区间）", x = "度", y = "节点数") +
  theme_minimal(base_size = 12)
ggsave(file.path(FIG, "fig_s7_degree_hist_1335.png"), p1, width = 10, height = 6, dpi = 300)

# 各层级平均度（读 14DW 产出，单向链）
ego <- read.csv(EGO, fileEncoding = "UTF-8", check.names = FALSE)
names(ego)[1] <- "层级"
p2 <- ggplot(ego, aes(x = 层级, y = 平均总度)) +
  geom_col(fill = "#B8860B", width = 0.6) +
  geom_text(aes(label = sprintf("%.2f", 平均总度)), vjust = -0.4, size = 3.5) +
  labs(title = "各 ego 层级平均总度（1,335 节点）", x = "", y = "平均总度") +
  theme_minimal(base_size = 12)
ggsave(file.path(FIG, "fig_s7_layer_degree.png"), p2, width = 10, height = 6, dpi = 300)

# ---------- 2. 85 节点 D1/D2 ----------
nd85 <- as.data.frame(readxl::read_excel(X85, sheet = "nodes_total"))
e746 <- as.data.frame(readxl::read_excel(X85, sheet = "edges_746"))
say("\n85 节点表 ", nrow(nd85), " 行；edges_746 ", nrow(e746), " 行")

id85 <- trimws(as.character(nd85$id))
labcol <- if ("Label" %in% names(nd85)) "Label" else "label"
lab85 <- trimws(as.character(nd85[[labcol]])
)
idty <- if ("身份" %in% names(nd85)) trimws(as.character(nd85$身份)) else rep(NA_character_, nrow(nd85))

es <- trimws(as.character(e746$source)); et <- trimws(as.character(e746$target))
d1 <- igraph::simplify(igraph::graph_from_data_frame(data.frame(s = es, t = et), directed = TRUE,
                                                     vertices = data.frame(name = id85)))
d2 <- igraph::as_undirected(d1, mode = "collapse")
d2 <- igraph::simplify(d2)
V(d2)$lab <- lab85[match(V(d2)$name, id85)]
V(d2)$idty <- idty[match(V(d2)$name, id85)]

deg2 <- igraph::degree(d2)
say("D2 无向：节点 ", vcount(d2), "；边 ", ecount(d2),
    "；澄观度 ", deg2[["MO00"]], "；德宗度 ", deg2[["EM04"]])
say("D2 度：均值 ", round(mean(deg2), 3), "；sd ", round(sd(deg2), 2),
    "；偏度 ", round(skew(deg2), 2), "；max ", max(deg2))

# 结构洞约束系数：按身份汇总（85 节点无向图，igraph::constraint 原定义）
con2 <- as.numeric(igraph::constraint(d2))
dfc <- data.frame(身份 = V(d2)$idty, 名称 = V(d2)$lab, 约束 = con2, stringsAsFactors = FALSE)
agg_all <- aggregate(约束 ~ 身份, dfc, mean)
agg_ex <- aggregate(约束 ~ 身份, dfc[dfc$名称 != "澄观", ], mean)
n_all <- as.integer(table(dfc$身份)); names(n_all) <- names(table(dfc$身份))
con_tbl <- data.frame(
  身份 = agg_all$身份,
  节点数 = n_all[agg_all$身份],
  平均约束 = sprintf("%.4f", agg_all$约束),
  平均约束_不含澄观 = sprintf("%.4f", agg_ex$约束[match(agg_all$身份, agg_ex$身份)]),
  stringsAsFactors = FALSE
)
con_tbl <- con_tbl[order(-con_tbl$节点数), ]
write.csv(con_tbl, file.path(TBL, "tbl-s7-constraint-identity.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n约束系数（85 无向图，含澄观）: ",
    paste(con_tbl$身份, con_tbl$平均约束, "n=", con_tbl$节点数, sep = "", collapse = "；"))
say("澄观约束 ", sprintf("%.4f", con2[V(d2)$name == "MO00"]),
    "；全网比其更低者 ", sum(con2 < con2[V(d2)$name == "MO00"]), " 个")

# D1（746 条记录）/ D2（352 对）指标对照：聚类按无向投影计（两口径同值），路径与直径按唯一弧的有向图计
n85 <- vcount(d1)
d1_edges <- nrow(e746)
d2_edges <- ecount(d2)
met <- data.frame(
  指标 = c("边数（记录数）", "密度", "聚类系数", "平均路径长度", "直径"),
  D1有向 = c(d1_edges,
             sprintf("%.4f", d1_edges / (n85 * (n85 - 1))),
             sprintf("%.4f", transitivity(d2)),
             sprintf("%.3f", mean_distance(d1, directed = TRUE)),
             as.character(diameter(d1, directed = TRUE))),
  D2无向 = c(d2_edges,
             sprintf("%.4f", d2_edges / (n85 * (n85 - 1) / 2)),
             sprintf("%.4f", transitivity(d2)),
             sprintf("%.3f", mean_distance(d2)),
             as.character(diameter(d2))),
  stringsAsFactors = FALSE
)
met$变化率 <- c(
  sprintf("%.1f%%", 100 * (d2_edges - d1_edges) / d1_edges),
  sprintf("%.1f%%", 100 * (d2_edges / (n85 * (n85 - 1) / 2) - d1_edges / (n85 * (n85 - 1))) / (d1_edges / (n85 * (n85 - 1)))),
  "0.0%",
  sprintf("%.1f%%", 100 * (mean_distance(d2) - mean_distance(d1, directed = TRUE)) / mean_distance(d1, directed = TRUE)),
  sprintf("%.1f%%", 100 * (diameter(d2) - diameter(d1, directed = TRUE)) / diameter(d1, directed = TRUE))
)
write.csv(met, file.path(TBL, "tbl-s7-d1d2-metrics.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\nD1/D2 指标对照：", paste(met$指标, met$D1有向, met$D2无向, met$变化率, sep = " | ", collapse = "；"))

# 密度三种算法
dens_tbl <- data.frame(
  计算方式 = c("标准方式（分母不同）", "统一分母（均用无向分母）", "边数比例"),
  D1密度 = c(sprintf("%.4f", d1_edges / (n85 * (n85 - 1))),
             sprintf("%.4f", d1_edges / (n85 * (n85 - 1) / 2)), "—"),
  D2密度 = c(sprintf("%.4f", d2_edges / (n85 * (n85 - 1) / 2)),
             sprintf("%.4f", d2_edges / (n85 * (n85 - 1) / 2)), "—"),
  stringsAsFactors = FALSE
)
dens_tbl$变化率 <- c(
  sprintf("%.1f%%", 100 * (d2_edges / (n85 * (n85 - 1) / 2) - d1_edges / (n85 * (n85 - 1))) / (d1_edges / (n85 * (n85 - 1)))),
  sprintf("%.1f%%", 100 * (d2_edges - d1_edges) / d1_edges),
  sprintf("%.1f%%", 100 * (d1_edges - d2_edges) / d1_edges)
)
write.csv(dens_tbl, file.path(TBL, "tbl-s7-density-calc.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("密度三算法：", paste(dens_tbl$计算方式, dens_tbl$变化率, sep = "=", collapse = "；"))

dens_tbl$解读 <- c("分母差异抵消了边数变化",
                  "真实结构变化：方向性信息贡献约半数规模",
                  sprintf("边数压缩率反映信息损失；去重后剩余 %d/%d = %.1f%%", d2_edges, d1_edges,
                          100 * d2_edges / d1_edges))
write.csv(dens_tbl, file.path(TBL, "tbl-s7-density-calc.csv"), row.names = FALSE, fileEncoding = "UTF-8")


# D2 度中心性前 20 与 Z 分数
zt <- (deg2 - mean(deg2)) / sd(deg2)
ord <- order(-deg2)
allrank <- data.frame(
  节点ID = V(d2)$name[ord],
  名称 = V(d2)$lab[ord],
  身份 = V(d2)$idty[ord],
  度中心性 = as.integer(deg2[ord]),
  Z分数 = sprintf("%.2f", zt[ord]),
  stringsAsFactors = FALSE
)
allrank <- cbind(排名 = seq_len(nrow(allrank)), allrank)
top20 <- head(allrank, 20)
write.csv(top20, file.path(TBL, "tbl-s7-degree-top20.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(top20[1:10, ], file.path(TBL, "tbl-s7-degree-top10.csv"), row.names = FALSE, fileEncoding = "UTF-8")

p3 <- ggplot(top20, aes(x = reorder(名称, 度中心性), y = 度中心性, fill = 身份)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = 度中心性), hjust = -0.25, size = 3.2) +
  coord_flip() +
  labs(title = "D2 无向网络度中心性前 20（85 节点、352 条去重边）", x = "", y = "度中心性") +
  theme_minimal(base_size = 11)
ggsave(file.path(FIG, "fig_s7_top20_degree.png"), p3, width = 9, height = 7, dpi = 300)

# 85 D2 度分布
b85 <- as.data.frame(table(degree = deg2), stringsAsFactors = FALSE)
names(b85) <- c("度", "节点数"); b85$度 <- as.integer(b85$度)
p4 <- ggplot(b85, aes(x = 度, y = 节点数)) +
  geom_col(fill = "#2E8B57", width = 0.85) +
  labs(title = "85 节点 D2 无向网络度分布", x = "度", y = "节点数") +
  theme_minimal(base_size = 12)
ggsave(file.path(FIG, "fig_s7_degree_hist_85.png"), p4, width = 9, height = 6, dpi = 300)

# D1(有向总度) 与 D2(无向度)：Kendall tau
tot1 <- igraph::degree(d1, mode = "all")
common <- intersect(names(tot1), names(deg2))
tau <- cor(tot1[common], deg2[common], method = "kendall")
kt <- data.frame(指标 = c("比较对象", "共同节点数", "Kendall tau", "p值"),
                 数值 = c("D1 有向总度 vs D2 无向度", length(common),
                          sprintf("%.4f", tau),
                          sprintf("%.4g", cor.test(tot1[common], deg2[common],
                                                   method = "kendall")$p.value)),
                 stringsAsFactors = FALSE)
write.csv(kt, file.path(TBL, "tbl-s7-kendall-d1d2.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("Kendall tau（D1 总度 vs D2 度）= ", round(tau, 4), "，n = ", length(common))

# Mantel：D1 与 D2 邻接矩阵（999 次置换）
A1 <- igraph::as_adjacency_matrix(d1, sparse = FALSE)[common, common]
A2 <- igraph::as_adjacency_matrix(d2, sparse = FALSE)[common, common]
lt <- lower.tri(A1, diag = FALSE)
v1 <- A1[lt]; v2 <- A2[lt]
r_obs <- cor(v1, v2)
set.seed(20261114)
rp <- replicate(999, cor(v1, sample(v2)))
r_p <- (sum(abs(rp) >= abs(r_obs)) + 1) / (length(rp) + 1)
mt <- data.frame(指标 = c("Mantel r", "置换 p", "置换次数", "二元组数"),
                 数值 = c(sprintf("%.4f", r_obs), sprintf("%.4f", r_p), 999, length(v1)),
                 stringsAsFactors = FALSE)
write.csv(mt, file.path(TBL, "tbl-s7-mantel.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("Mantel r = ", round(r_obs, 4), "；p = ", round(r_p, 4), "（999 次置换）")

# 互惠：二元组层次（双向＝同一对内部两个方向均有记录）
A1b <- (A1 + t(A1)) > 0
lt2 <- lower.tri(A1b, diag = FALSE)
both <- sum(A1[lt2] > 0 & t(A1)[lt2] > 0)
single <- sum(A1b[lt2]) - both
reci <- data.frame(
  二元组类型 = c("单向（仅一个方向）", "双向（两个方向均有）"),
  对数 = c(single, both)
)
reci$占比 <- sprintf("%.2f%%", 100 * reci$对数 / sum(reci$对数))
write.csv(reci, file.path(TBL, "tbl-s7-reciprocity.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("互惠：二元组共 ", sum(reci$对数), "（无向边 ", ecount(d2), "）；单向 ", single,
    "；双向 ", both, "；双向占比 ", reci$占比[2])

p5 <- ggplot(reci, aes(x = 二元组类型, y = 对数, fill = 二元组类型)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%d（%s）", 对数, 占比)), vjust = -0.4, size = 4) +
  scale_fill_manual(values = c("#4682B4", "#DC143C")) +
  labs(title = "85 节点 746 条记录之互惠构成", x = "", y = "二元组对数") +
  theme_minimal(base_size = 12) + theme(legend.position = "none")
ggsave(file.path(FIG, "fig_s7_reciprocity.png"), p5, width = 8, height = 6, dpi = 300)

# 澄观四期度中心性（读 5.6 表1，单向链）
h6 <- read.csv(H6T, fileEncoding = "UTF-8", check.names = FALSE)
p6 <- ggplot(h6, aes(x = 时期, y = 澄观度数)) +
  geom_line(group = 1, colour = "#FF4500", linewidth = 1.2) +
  geom_point(size = 3, colour = "#FF4500") +
  geom_text(aes(label = 澄观度数), vjust = -0.9, size = 4) +
  labs(title = "澄观度中心性四期演化（85 节点口径，无向）", x = "", y = "澄观度数") +
  theme_minimal(base_size = 12)
ggsave(file.path(FIG, "fig_s7_chengguan_period_degree.png"), p6, width = 9, height = 6, dpi = 300)

# 四期密度与边数演化（读 5.6 表1，避免沿用 v4 旧图的 3.70%/4.88% 口径）
h6$密度 <- as.numeric(h6$网络密度)
p7 <- ggplot(h6, aes(x = 时期)) +
  geom_col(aes(y = 关系记录数), fill = "#4682B4", width = 0.5, alpha = 0.85) +
  geom_line(aes(y = 密度 * 2000, group = 1), colour = "#DC143C", linewidth = 1.2) +
  geom_point(aes(y = 密度 * 2000), colour = "#DC143C", size = 3) +
  geom_text(aes(y = 密度 * 2000, label = sprintf("%.1f%%", 密度 * 100)),
            vjust = -1.1, colour = "#DC143C", size = 3.6) +
  geom_text(aes(y = 关系记录数, label = 关系记录数), vjust = -0.5, size = 3.6) +
  scale_y_continuous(name = "关系记录数（柱）", sec.axis = sec_axis(~ . / 2000,
                     name = "有向密度（线）", labels = function(x) sprintf("%.1f%%", x * 100))) +
  labs(title = "四期关系记录数与有向密度演化（85 节点口径）", x = "") +
  theme_minimal(base_size = 12)
ggsave(file.path(FIG, "fig_s7_four_period_density.png"), p7, width = 9, height = 6, dpi = 300)

# 六类关系 × 方向构成（edges_746 经 66→6 映射后统计）
map66 <- read.csv("D:/cgsc_dissertation/_code chapter/ch05/5.4/ch01_关系类型_66to6_映射.csv",
                  fileEncoding = "UTF-8", check.names = FALSE)
e746$六类 <- map66$归入类别[match(trimws(as.character(e746$relationship_type)),
                                trimws(as.character(map66$原始关系类型)))]
say("\n未能映射到六类的记录数：", sum(is.na(e746$六类)))

# 每条记录按其所属六类，逐类统计记录数与双向/单向二元组
rel <- do.call(rbind, lapply(sort(unique(na.omit(e746$六类))), function(k) {
  sub <- e746[e746$六类 == k, ]
  s <- trimws(as.character(sub$source)); t <- trimws(as.character(sub$target))
  fw <- unique(paste0(s, "|", t)); rv <- unique(paste0(t, "|", s))
  key <- paste(pmin(s, t), pmax(s, t))
  n_und <- length(unique(key))
  sp <- strsplit(intersect(fw, rv), "|", fixed = TRUE)
  both <- length(unique(vapply(sp, function(x) paste(sort(x), collapse = " "), character(1)))
)
  data.frame(关系类型 = k, 记录数 = nrow(sub), 双向记录 = both,
             无向对数 = n_und, 单向对数 = n_und - both, stringsAsFactors = FALSE)
}))
write.csv(rel, file.path(TBL, "tbl-s7-relation-direction.csv"), row.names = FALSE, fileEncoding = "UTF-8")
rel_long <- rbind(
  data.frame(关系类型 = rel$关系类型, 方向 = "单向", 对数 = rel$单向对数),
  data.frame(关系类型 = rel$关系类型, 方向 = "双向", 对数 = rel$双向记录)
)
p8 <- ggplot(rel_long, aes(x = 关系类型, y = 对数, fill = 方向)) +
  geom_col(position = "dodge", width = 0.7) +
  labs(title = "六类关系之方向构成（746 条记录，352 个二元组）", x = "", y = "二元组对数") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
ggsave(file.path(FIG, "fig_s7_relation_direction.png"), p8, width = 10, height = 6, dpi = 300)
# 四期去重压缩率（P1-P4 各期唯一有向对与唯一无向对）
comp <- do.call(rbind, lapply(1:4, function(p) {
  ee <- as.data.frame(readxl::read_excel(X85, sheet = paste0("P", p, "_edges")))
  s <- trimws(as.character(ee[[1]])); t <- trimws(as.character(ee[[2]]))
  data.frame(时期 = paste0("P", p),
             有向边数 = nrow(ee),
             无向边数 = length(unique(paste(pmin(s, t), pmax(s, t)))),
             stringsAsFactors = FALSE)
}))
comp$压缩边数 <- comp$有向边数 - comp$无向边数
comp$压缩率 <- sprintf("%.1f%%", 100 * comp$压缩边数 / comp$有向边数)
write.csv(comp, file.path(TBL, "tbl-s7-compression.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n四期压缩率：", paste(comp$时期, comp$有向边数, comp$无向边数, comp$压缩率, sep = "/", collapse = "；"))

# 三维度边数（源：5.7/_build_746_input/edges_746_三维度.xlsx 的 STR/REL/COG 标记）
DIM <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/_build_746_input/edges_746_三维度.xlsx"
if (file.exists(DIM)) {
  dimd <- as.data.frame(readxl::read_excel(DIM, sheet = "edges_746_dim"))
  dim3 <- data.frame(
    维度 = c("结构(STR)", "认知(COG)", "关系(REL)"),
    边数 = c(sum(dimd$STR == 1), sum(dimd$COG == 1), sum(dimd$REL == 1)),
    stringsAsFactors = FALSE
  )
  dim3$占比 <- sprintf("%.1f%%", 100 * dim3$边数 / sum(dim3$边数))
  dim3$占记录比 <- sprintf("%.1f%%", 100 * dim3$边数 / nrow(dimd))
  # 各维度子网：唯一无向对 / 本维度涉及节点之可能对（标准密度）
  upair <- function(flag) {
    ss <- trimws(as.character(dimd$source[dimd[[flag]] == 1]))
    tt <- trimws(as.character(dimd$target[dimd[[flag]] == 1]))
    key <- paste(pmin(ss, tt), pmax(ss, tt))
    c(唯一对 = length(unique(key)), 节点数 = length(unique(c(ss, tt))))
  }
  st <- upair("STR"); cg <- upair("COG"); rl <- upair("REL")
  dim3$唯一对 <- c(st[["唯一对"]], cg[["唯一对"]], rl[["唯一对"]])
  dim3$节点数 <- c(st[["节点数"]], cg[["节点数"]], rl[["节点数"]])
  dim3$密度 <- dim3$唯一对 / (dim3$节点数 * (dim3$节点数 - 1) / 2)
  dim3$密度占比 <- sprintf("%.1f%%", 100 * dim3$密度 / sum(dim3$密度))
  dim3$密度优势 <- sprintf("%+.1f 个百分点", 100 * (dim3$密度 / sum(dim3$密度) - 1/3))
  dim3$密度 <- sprintf("%.4f", dim3$密度)
  dim3$备注 <- "占比=占维度提及总数；占记录比=占 746 条记录（一条可同属多维）；密度按本维度子网节点数计"
  write.csv(dim3, file.path(TBL, "tbl-s7-dimension-count.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n三维度边数：", paste(dim3$维度, dim3$边数, dim3$占比, sep = "/", collapse = "；"),
      "（分母 ", nrow(dimd), " 条记录）")
} else {
  say("\n[跳过] 三维度源表不存在：", DIM)
}



say("\n=== 产出 ===")
say("表：", paste(list.files(TBL, pattern = "^tbl-s7-"), collapse = " / "))
say("图：", paste(list.files(FIG, pattern = "^fig_s7_"), collapse = " / "))
sink()
close(con)
say("=== 17DW 完成 ===")
