suppressMessages({library(readxl); library(ggplot2)})
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
FIG <- "D:/cgsc_dissertation/images"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

m <- read.csv(file.path(OUT, "tbl-4-9-node-metrics.csv"), fileEncoding = "UTF-8-BOM",
              check.names = FALSE, stringsAsFactors = FALSE)

# 分层规则沿用 Gephi 版的实测界：度 >=10 核心、2-9 半核心、1 边缘
lvl <- ifelse(m$度 >= 10, "核心节点", ifelse(m$度 >= 2, "半核心节点", "边缘节点"))
lvl <- factor(lvl, levels = c("核心节点", "半核心节点", "边缘节点"))
m$层级 <- lvl

cat("总节点", nrow(m), "\n"); print(table(lvl))
cat("各层度域:\n")
for (k in levels(lvl)) {
  d <- m$度[lvl == k]
  cat(sprintf("  %-8s n=%3d degree %d-%d\n", k, length(d), min(d), max(d)))
}

tab <- as.data.frame(table(lvl), stringsAsFactors = FALSE)
names(tab) <- c("节点层级", "节点数量")
tab$占比 <- sprintf("%.1f%%", tab$节点数量 / sum(tab$节点数量) * 100)
write.csv(tab, file.path(OUT, "tbl-4-9-node-level.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n已写出 tbl-4-9-node-level.csv\n"); print(tab)

fill <- c("核心节点" = "#2b2b2b", "半核心节点" = "#8a8a8a", "边缘节点" = "#d9d9d9")
lab  <- setNames(sprintf("%s\n%d（%.0f%%）", tab$节点层级, tab$节点数量,
                         tab$节点数量 / sum(tab$节点数量) * 100), tab$节点层级)
p <- ggplot(tab, aes(x = "", y = 节点数量, fill = 节点层级)) +
  geom_col(width = 1, colour = "white", linewidth = 0.8) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = fill, breaks = names(fill)) +
  labs(title = "澄观著作—人际复合网络：节点层级分布（125 节点）", fill = NULL) +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, size = 13),
        legend.position = "right",
        legend.text = element_text(size = 11))
ggsave(file.path(FIG, "图6_节点层级分布.png"), p, width = 6.4, height = 5.2, dpi = 200)
cat("已重绘 图6_节点层级分布.png\n")
