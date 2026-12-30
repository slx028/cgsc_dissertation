# ============================================================================
# ch04 第九节　图3：TOP30 节点中介中心值排序（125 节点、253 边，无向口径）
# 输入：ch04/_output/tbl-4-9-node-metrics.csv（由 49DW_ch04_著作网络_清洗与重算.R 产出）
# 输出：图3_中介中心排序图.png（本目录），供正文第九节引用
# 说明：澄观 0.845 与第二名 0.116 相差一个量级，线性刻度下其余节点不可辨，
#       故横轴取对数刻度，并在图内标出澄观实际值。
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
top <- head(nm[order(-nm[["中介中心"]]), ], 30)

top$层级 <- ifelse(top[["度"]] >= 10, "核心（度≥10）",
            ifelse(top[["度"]] >= 2, "半核心（2≤度<10）", "边缘（度<2）"))
top$Label <- factor(top$Label, levels = rev(top$Label))

p <- ggplot(top, aes(x = 中介中心, y = Label, fill = 层级)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = sprintf("%.4f", 中介中心)), hjust = -0.12, size = 2.5) +
  scale_x_log10(labels = function(x) sprintf("%.3f", x),
                expand = expansion(mult = c(0.03, 0.32))) +
  scale_fill_manual(values = c("核心（度≥10）" = "#c0392b",
                               "半核心（2≤度<10）" = "#d68910",
                               "边缘（度<2）" = "#5d8aa8")) +
  labs(x = "中介中心值（对数刻度）", y = NULL, fill = NULL) +
  theme_bw(base_size = 9) +
  theme(panel.grid.major.y = element_blank(), legend.position = "bottom")

ggsave(file.path(FIG, "图3_中介中心排序图.png"), p, width = 6.6, height = 7.6, dpi = 150)
cat("已出图：", file.path(FIG, "图3_中介中心排序图.png"), "\n")
cat("TOP5：\n"); print(head(top[, c("Label", "度", "中介中心")], 5))
