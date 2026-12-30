# ============================================================================
# ch04 第九节　图9：度中心—中介中心联合分布（125 节点、253 边，无向口径）
# 输入：ch04/_output/tbl-4-9-node-metrics.csv
# 输出：图9_度中心中介中心联合分布图.png（本目录），供正文第九节引用
# 说明：中介值跨度大（澄观 0.845，其余多不足 0.12，且有 0 值），纵轴取对数；
#       点色按度分三层（核心≥10、半核心 2–9、边缘<2），气泡大小为 PageRank。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(ggplot2) })

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
FIG <- SCRIPT_DIR

nm <- read.csv(file.path(OUT, "tbl-4-9-node-metrics.csv"),
               fileEncoding = "UTF-8-BOM", check.names = FALSE)
nm$层级 <- factor(ifelse(nm$度 >= 10, "核心",
                   ifelse(nm$度 >= 2, "半核心", "边缘")),
               levels = c("核心", "半核心", "边缘"))
# 对数轴需要正值：0 值以 1e-5 占位并单独说明
nm$中介绘图 <- pmax(nm$中介中心, 1e-5)
r <- cor(nm$度, nm$中介中心, method = "pearson")

p <- ggplot(nm, aes(x = 度, y = 中介绘图)) +
  geom_point(aes(colour = 层级, size = PageRank), alpha = 0.75) +
  scale_y_log10(limits = c(1e-5, 1),
                breaks = c(1e-5, 1e-4, 1e-3, 0.01, 0.1, 1),
                labels = c("0", "0.0001", "0.001", "0.01", "0.1", "1")) +
  scale_colour_manual(values = c("核心" = "#a6342b", "半核心" = "#d58527", "边缘" = "#3d6fa5")) +
  scale_size_continuous(range = c(1.2, 7), breaks = c(0.05, 0.10)) +
  labs(x = "度中心值（Degree）", y = "中介中心值（Betweenness，对数刻度）",
       subtitle = sprintf("Pearson r = %.2f；纵轴 0 处以 1e-5 占位", r),
       colour = "节点层级", size = "PageRank") +
  theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank())

ggsave(file.path(FIG, "图9_度中心中介中心联合分布图.png"), p,
       width = 7.6, height = 5.8, dpi = 170)

cat("已出图：", file.path(FIG, "图9_度中心中介中心联合分布图.png"), "\n")
cat(sprintf("r = %.4f\n", r))
