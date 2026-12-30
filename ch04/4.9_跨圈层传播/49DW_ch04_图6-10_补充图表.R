# ============================================================================
# ch04 第九节　图6–图10 补充图表（125 节点、253 边，无向口径重算）
# 输入：ch04/_output/tbl-4-9-node-metrics.csv
# 输出：图6_PageRank分布图.png、图7_聚类系数分布图.png、
#       图8_核心指标箱线图.png、图10_TOP5节点雷达图.png（本目录）
# 说明：Hub 与权威值在无向图中恒等，箱线图与对比图只保留 Hub 一项。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(ggplot2); library(fmsb) })

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
FIG <- SCRIPT_DIR

nm <- read.csv(file.path(OUT, "tbl-4-9-node-metrics.csv"),
               fileEncoding = "UTF-8-BOM", check.names = FALSE)

# ---------------------------------------------------------------- 图6 PageRank
pr_mean <- mean(nm$PageRank)
p6 <- ggplot(nm, aes(x = PageRank)) +
  geom_histogram(bins = 30, fill = "#4a6fa5", colour = "white") +
  geom_vline(xintercept = pr_mean, colour = "#a6342b", linetype = "dashed") +
  annotate("text", x = 0.152, y = Inf, label = "澄观 0.1515", hjust = 1, vjust = 1.6, size = 2.9) +
  annotate("text", x = 0.048, y = Inf, label = "《八十华严》0.0400", hjust = 0, vjust = 1.6, size = 2.9) +
  annotate("text", x = pr_mean, y = Inf, label = "均值 0.0080", hjust = -0.12, vjust = 4.0,
           size = 2.9, colour = "#a6342b") +
  labs(x = "PageRank", y = "节点数") +
  theme_bw(base_size = 10) + theme(panel.grid.minor = element_blank())
ggsave(file.path(FIG, "图6_PageRank分布图.png"), p6, width = 6.4, height = 4.0, dpi = 160)

# ------------------------------------------------------------ 图7 聚类系数
cl <- nm[!is.na(nm$聚类系数), ]
cl_mean <- mean(cl$聚类系数)
p7 <- ggplot(cl, aes(x = 聚类系数)) +
  geom_histogram(bins = 20, boundary = 0, fill = "#2f6f4e", colour = "white") +
  geom_vline(xintercept = cl_mean, colour = "#a6342b", linetype = "dashed") +
  annotate("text", x = cl_mean, y = Inf, label = sprintf("均值 %.4f", cl_mean),
           hjust = -0.1, vjust = 1.8, size = 3.0, colour = "#a6342b") +
  labs(x = "聚类系数", y = "节点数",
       subtitle = sprintf("n = %d（度<2 的节点无聚类系数定义，未计入）", nrow(cl))) +
  theme_bw(base_size = 10) + theme(panel.grid.minor = element_blank())
ggsave(file.path(FIG, "图7_聚类系数分布图.png"), p7, width = 6.4, height = 4.0, dpi = 160)

# ------------------------------------------------------------ 图8 六项箱线
vars6 <- c("度", "中介中心", "接近中心", "PageRank", "Hub", "聚类系数")
long <- do.call(rbind, lapply(vars6, function(v) {
  data.frame(指标 = v, 值 = nm[[v]][!is.na(nm[[v]])])
}))
long$指标 <- factor(long$指标, levels = vars6)
p8 <- ggplot(long, aes(x = 指标, y = 值)) +
  geom_boxplot(fill = "#c9d6e8", colour = "grey25", outlier.colour = "#a6342b",
               outlier.size = 1.6, width = 0.6) +
  facet_wrap(~指标, nrow = 2, scales = "free_y") +
  labs(x = NULL, y = NULL) +
  theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        axis.text.x = element_blank(), axis.ticks.x = element_blank())
ggsave(file.path(FIG, "图8_核心指标箱线图.png"), p8, width = 7.2, height = 4.6, dpi = 160)

# ------------------------------------------------------------ 图10 TOP5 对比
top5 <- nm[order(-nm$度), ][1:5, ]
norm <- function(v) { r <- range(v, na.rm = TRUE); (v - r[1]) / (r[2] - r[1]) }
nd <- data.frame(节点 = top5$Label)
for (v in vars6) nd[[v]] <- round(norm(top5[[v]]), 4)
nd$节点 <- factor(nd$节点, levels = rev(top5$Label))
lb <- reshape2::melt(nd, id.vars = "节点")
names(lb) <- c("节点", "指标", "归一值")
lb$指标 <- factor(lb$指标, levels = vars6)
p10 <- ggplot(lb, aes(x = 节点, y = 归一值, fill = 节点)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = sprintf("%.2f", 归一值)), hjust = -0.15, size = 2.4) +
  coord_flip() +
  facet_wrap(~指标, nrow = 2, scales = "free_y") +
  scale_fill_manual(values = c("#a6342b", "#2f6f4e", "#4a6fa5", "#b58a1f", "#6b4c8a")) +
  labs(x = NULL, y = "TOP5 内部归一（0–1）") +
  theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(), legend.position = "none")
ggsave(file.path(FIG, "图10b_TOP5核心指标对比.png"), p10, width = 7.6, height = 5.2, dpi = 160)

cat("已出图：图6、图7、图8、图10\n")
cat("PR 均值", sprintf("%.4f", pr_mean), "／聚类均值", sprintf("%.4f", cl_mean), "\n")
