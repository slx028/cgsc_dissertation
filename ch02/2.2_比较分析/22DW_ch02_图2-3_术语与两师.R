# ============================================================================
# ch02 第二节 图2、图3
#   图2：三术语记录数与合并去重位置数对比（tbl- 见正文「总量与去重差异」）
#   图3：法藏、澄观著作中帝网（含因陀罗网）记录数与去重位置数对比
# 输出：同目录 图2_三术语对比.png、图3_两师对比.png
# ============================================================================
suppressMessages(library(ggplot2))
windowsFonts(zh = windowsFont("SimSun"))

OUT <- "D:/cgsc_dissertation/_code chapter/ch02/2.2_比较分析"

# ---------------------------------------------------------------- 图2
s2 <- data.frame(
  术语 = c("帝网（含因陀罗网）", "六相", "十玄门"),
  记录数 = c(1308, 1110, 176),
  去重位置数 = c(1135, 1110, 176)
)
l2 <- rbind(
  data.frame(术语 = s2$术语, 系列 = "检索记录数", 值 = s2$记录数),
  data.frame(术语 = s2$术语, 系列 = "合并去重位置数", 值 = s2$去重位置数)
)
l2$系列 <- factor(l2$系列, levels = c("检索记录数", "合并去重位置数"))
l2$术语 <- factor(l2$术语, levels = rev(s2$术语))

p2 <- ggplot(l2, aes(x = 术语, y = 值, fill = 系列)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.5) +
  geom_text(aes(label = 值), position = position_dodge(width = 0.7),
            hjust = -0.14, size = 3, family = "zh", colour = "grey15") +
  coord_flip() +
  scale_fill_manual(values = c("检索记录数" = "#2f4f6f", "合并去重位置数" = "#9fb3c8")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.09))) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_bw(base_size = 11) +
  theme(text = element_text(family = "zh"),
        axis.text = element_text(colour = "grey15"),
        legend.position = "top",
        legend.justification = "left",
        legend.key.size = unit(0.9, "lines"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin = margin(6, 12, 6, 6))

png(file.path(OUT, "图2_三术语对比.png"), width = 6.8, height = 3.2,
    units = "in", res = 200, type = "windows", family = "zh")
print(p2)
dev.off()

# ---------------------------------------------------------------- 图3
s3 <- data.frame(
  师 = c("法藏（15部）", "澄观（15部）"),
  记录数 = c(44, 197),
  去重位置数 = c(30, 154)
)
l3 <- rbind(
  data.frame(师 = s3$师, 系列 = "检索记录数", 值 = s3$记录数),
  data.frame(师 = s3$师, 系列 = "合并去重位置数", 值 = s3$去重位置数)
)
l3$系列 <- factor(l3$系列, levels = c("检索记录数", "合并去重位置数"))
l3$师 <- factor(l3$师, levels = rev(s3$师))

p3 <- ggplot(l3, aes(x = 师, y = 值, fill = 系列)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.5) +
  geom_text(aes(label = 值), position = position_dodge(width = 0.7),
            hjust = -0.14, size = 3, family = "zh", colour = "grey15") +
  coord_flip() +
  scale_fill_manual(values = c("检索记录数" = "#2f4f6f", "合并去重位置数" = "#9fb3c8")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.09))) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_bw(base_size = 11) +
  theme(text = element_text(family = "zh"),
        axis.text = element_text(colour = "grey15"),
        legend.position = "top",
        legend.justification = "left",
        legend.key.size = unit(0.9, "lines"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        plot.margin = margin(6, 12, 6, 6))

png(file.path(OUT, "图3_两师对比.png"), width = 6.2, height = 2.8,
    units = "in", res = 200, type = "windows", family = "zh")
print(p3)
dev.off()
cat("done fig2 fig3\n")
