# ============================================================================
# ch04 第九节　图4：七项核心指标相关矩阵（125 节点、253 边，无向口径）
# 输入：ch04/_output/tbl-4-9-node-metrics.csv
# 输出：图4_核心指标相关热力图.png（本目录），供正文第九节引用
# 说明：Pearson 相关，pairwise 剔除缺失（聚类系数仅 85 个节点有定义）。
#       Hub 与权威值在无向图中恒等，故两者相关系数为 1，同列同色。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(ggplot2) })
if (!requireNamespace("reshape2", quietly = TRUE)) stop("需 reshape2")

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
FIG <- SCRIPT_DIR

nm <- read.csv(file.path(OUT, "tbl-4-9-node-metrics.csv"),
               fileEncoding = "UTF-8-BOM", check.names = FALSE)
vars <- c("度", "中介中心", "接近中心", "PageRank", "Hub", "权威值", "聚类系数")
m <- cor(nm[, vars], use = "pairwise.complete.obs", method = "pearson")

df <- reshape2::melt(round(m, 3))
names(df) <- c("行", "列", "r")
df$行 <- factor(df$行, levels = rev(vars))
df$列 <- factor(df$列, levels = vars)

p <- ggplot(df, aes(x = 列, y = 行, fill = r)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.4, colour = "grey10") +
  scale_fill_gradient2(low = "#2f6f4e", mid = "#ffffff", high = "#a6342b",
                       midpoint = 0, limits = c(-1, 1), name = " Pearson r ") +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 40, hjust = 1))

ggsave(file.path(FIG, "图4_核心指标相关热力图.png"), p, width = 6.2, height = 5.4, dpi = 150)

cat("已出图：", file.path(FIG, "图4_核心指标相关热力图.png"), "\n")
print(round(m, 3))
