# ============================================================================
# ch04 5.x 三图重绘（按 _data 四期新口径）
#   图10 结构洞四指标（2×2 分面）
#   图13 799 年赐号冲击效应（六项变化率条形）
#   图14 置换检验分布（节点数、密度两幅）
# 输入：_output/tbl-4-5-cg-period.csv、tbl-4-5-fourperiods.csv、
#       tbl-sec5-permutation-null.csv、tbl-sec5-permutation.csv
# 输出：images/ 下同名 PNG
# ============================================================================

suppressMessages({ library(ggplot2); library(reshape2) })

BASE <- "D:/cgsc_dissertation"
OUT  <- file.path(BASE, "_code chapter/ch04/_output")
IMG  <- file.path(BASE, "images")
if (!dir.exists(IMG)) dir.create(IMG, recursive = TRUE)

cg <- read.csv(file.path(OUT, "tbl-4-5-cg-period.csv"), fileEncoding = "UTF-8")
fp <- read.csv(file.path(OUT, "tbl-4-5-fourperiods.csv"), fileEncoding = "UTF-8")
per <- c("P1", "P2", "P3", "P4")
lab <- c("P1 积累期", "P2 转型期", "P3 输出期", "P4 固化期")

# ---------------------------------------------------------------- 图10
sh <- data.frame(
  期 = factor(lab, levels = lab),
  有效规模 = fp$cc_effsize,
  效率 = fp$cc_efficiency,
  层级 = fp$cc_hierarchy,
  约束 = fp$cc_constraint
)
m <- melt(sh, id.vars = "期")
names(m) <- c("期", "指标", "值")
m$指标 <- factor(m$指标, levels = c("有效规模", "效率", "层级", "约束"))

p10 <- ggplot(m, aes(x = 期, y = 值, group = 指标)) +
  geom_line(colour = "#2f4f6f", linewidth = 0.8) +
  geom_point(colour = "#c0392b", size = 2) +
  geom_text(aes(label = sprintf("%.3f", 值)), vjust = -1.4, size = 3, colour = "grey20") +
  facet_wrap(~ 指标, scales = "free_y", ncol = 2) +
  scale_y_continuous(expand = expansion(mult = c(0.04, 0.16))) +
  labs(x = NULL, y = NULL, title = "澄观结构洞四指标的期别演化") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        axis.text.x = element_text(angle = 20, hjust = 1),
        panel.grid.minor = element_blank())
ggsave(file.path(IMG, "图10_结构洞收益演化.png"), p10,
       width = 8, height = 6.4, dpi = 200)

# ---------------------------------------------------------------- 图13
p2 <- cg[cg$时期 == "P2 转型期", ]; p3 <- cg[cg$时期 == "P3 输出期", ]
# 密度、约束取 fourperiods.csv 的全精度值，避免用舍入后的三位小数派生变化率
a <- c(p2$节点数, p2$边数, fp$density[fp$period == "P2"], p2$澄观度中心性,
       fp$cc_constraint[fp$period == "P2"], fp$deg_var[fp$period == "P2"])
b <- c(p3$节点数, p3$边数, fp$density[fp$period == "P3"], p3$澄观度中心性,
       fp$cc_constraint[fp$period == "P3"], fp$deg_var[fp$period == "P3"])
chg <- (b - a) / a * 100
shock <- data.frame(
  指标 = factor(c("节点数", "边数", "密度", "澄观度", "约束", "中心性方差"),
                levels = rev(c("节点数", "边数", "密度", "澄观度", "约束", "中心性方差"))),
  变化率 = chg
)
p13 <- ggplot(shock, aes(x = 指标, y = 变化率, fill = 变化率 > 0)) +
  geom_col(width = 0.62) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_text(aes(label = sprintf("%+.1f%%", 变化率),
                hjust = ifelse(变化率 > 0, -0.15, 1.15)), size = 3.6) +
  scale_fill_manual(values = c("TRUE" = "#c0392b", "FALSE" = "#2f4f6f"), guide = "none") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0.12, 0.12))) +
  labs(x = NULL, y = "相对 P2 的变化率（%）",
       title = "799 年“清凉国师”赐号冲击效应（P2→P3）") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        panel.grid.minor = element_blank())
ggsave(file.path(IMG, "图13_关键事件冲击效应.png"), p13,
       width = 8, height = 5, dpi = 200)

# ---------------------------------------------------------------- 图14
nd <- read.csv(file.path(OUT, "tbl-sec5-permutation-null.csv"), fileEncoding = "UTF-8")
pv <- read.csv(file.path(OUT, "tbl-sec5-permutation.csv"), fileEncoding = "UTF-8")
obs <- chg[c(1, 3)]  # 节点、密度，单位已是百分数
long <- rbind(
  data.frame(指标 = "节点数变化率", 值 = nd$节点变化率 * 100),
  data.frame(指标 = "密度变化率", 值 = nd$密度变化率 * 100)
)
obs_df <- data.frame(
  指标 = factor(c("节点数变化率", "密度变化率"), levels = c("节点数变化率", "密度变化率")),
  值 = obs,
  p = pv$p双侧,
  标签 = sprintf("实测 %+.1f%%（p=%.2f）", obs, pv$p双侧)
)
long$指标 <- factor(long$指标, levels = c("节点数变化率", "密度变化率"))

p14 <- ggplot(long, aes(x = 值)) +
  geom_histogram(aes(fill = 值 < 0), bins = 12, colour = "white", linewidth = 0.3, show.legend = FALSE) +
  scale_fill_manual(values = c("TRUE" = "#7f8fa6", "FALSE" = "#c0392b")) +
  geom_vline(data = obs_df, aes(xintercept = 值), colour = "#c0392b", linewidth = 1) +
  geom_text(data = obs_df, aes(x = 值, y = Inf, label = 标签),
            vjust = 1.6, hjust = ifelse(obs > 0, 1.06, -0.06), size = 3.1, colour = "#c0392b") +
  facet_wrap(~ 指标, scales = "free", ncol = 1) +
  labs(x = "相对 P2 的变化率（%）", y = "置换次数（共 100 次）",
       title = "置换检验零分布与实测值") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        panel.grid.minor = element_blank())
ggsave(file.path(IMG, "图14_置换检验分布图.png"), p14,
       width = 8, height = 6.4, dpi = 200)

cat("已输出图10 / 图13 / 图14 至", IMG, "\n")
cat("图13 变化率：", sprintf("%s %+.1f%%", c("节点", "边", "密度", "度", "约束", "方差"), chg), "\n")
