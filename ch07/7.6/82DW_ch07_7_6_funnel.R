# ch07 · 7.6 第六节 图 fig-s7-6-funnel
# 两栏对照：总边表 746→258→6；年谱 262→87→102→38，加传记补入 5 条得 43
# 输出：_output/图表/fig-s7-6-funnel.png
# 用法：Rscript 82DW_ch07_7_6_funnel.R

suppressPackageStartupMessages({
  library(ggplot2)
})

windowsFonts(msyh = windowsFont("Microsoft YaHei"))
base <- "D:/cgsc_dissertation/_code chapter/ch07/7.6/_output/图表"
dir.create(base, showWarnings = FALSE, recursive = TRUE)

d <- data.frame(
  panel = factor(c(rep("A 总边表 edges_746", 3), rep("B 年谱 2025", 5)),
                 levels = c("A 总边表 edges_746", "B 年谱 2025")),
  step  = c("全部记录", "涉澄观", "有确年",
            "归年条目", "涉澄观且点名对方", "事件候选（子句展开）",
            "年谱可系年", "传记补入后"),
  n     = c(746, 258, 6,
            262, 87, 102, 38, 43)
)
d$step <- factor(d$step, levels = c(
  "有确年", "涉澄观", "全部记录",
  "传记补入后", "年谱可系年", "事件候选（子句展开）",
  "涉澄观且点名对方", "归年条目"
))

# 强调 0.8%
d$grp <- ifelse(d$step == "有确年", "确年缺口", as.character(d$panel))

p <- ggplot(d, aes(x = step, y = n, fill = grp)) +
  geom_col(width = 0.62, show.legend = FALSE) +
  geom_text(aes(label = n, hjust = ifelse(n < 20, -1.6, -0.25)), size = 3.5,
            family = "msyh", colour = "grey15") +
  coord_flip() +
  facet_wrap(~ panel, scales = "free", nrow = 1) +
  scale_fill_manual(values = c("A 总边表 edges_746" = "#4D4D4D",
                               "B 年谱 2025" = "#9E9E9E",
                               "确年缺口" = "#B4472F")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  labs(x = NULL, y = NULL,
       caption = "注：右栏 87→102 系一段含多人、多事者按子句展开所致，非新增事件；102 经剔除与转表得 38，另由八版本录文补 5 条，合 43。") +
  theme_minimal(base_family = "msyh") +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    strip.text = element_text(size = 10.5, hjust = 0, face = "bold"),
    axis.text  = element_text(size = 9.5, colour = "grey20"),
    plot.caption = element_text(size = 7.8, colour = "grey40", hjust = 0),
    plot.margin = margin(12, 22, 8, 8)
  )

ggsave(file.path(base, "fig-s7-6-funnel.png"), p,
       width = 9, height = 4.2, dpi = 320, bg = "white")

cat("written:", file.path(base, "fig-s7-6-funnel.png"), "\n")
