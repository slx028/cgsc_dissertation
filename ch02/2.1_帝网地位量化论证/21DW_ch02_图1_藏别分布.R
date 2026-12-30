# ============================================================================
# ch02 第一节 图1：帝网（含因陀罗网）各藏别部数与记录数分布
#   数据源：正文表 tbl-tripitaka
#   版式：横向条形，按记录数降序，部数与记录数分两面板（量级差约一个数量级，
#         同轴并列时十位以下的类目不可见），条端标数
# 输出：同目录 图1_藏别分布.png
# ============================================================================
suppressMessages(library(ggplot2))
windowsFonts(zh = windowsFont("SimSun"))

OUT <- "D:/cgsc_dissertation/_code chapter/ch02/2.1_帝网地位量化论证"

tri <- data.frame(
  藏别 = c("X","T","B","J","L","GA","D","TX","P","G","C","YP","U","Y","ZW","LC","K","F","CC","N"),
  部数 = c(249,121,27,50,6,17,10,13,5,3,5,4,1,5,5,1,2,2,1,1),
  记录 = c(610,330,125,64,54,24,22,21,11,9,7,6,5,5,5,3,3,2,1,1)
)

lev <- rev(tri$藏别)   # 记录数降序：第一类在上

long <- rbind(
  data.frame(藏别 = tri$藏别, 系列 = "部数", 值 = tri$部数),
  data.frame(藏别 = tri$藏别, 系列 = "两词合计记录数", 值 = tri$记录)
)
long$系列 <- factor(long$系列, levels = c("部数", "两词合计记录数"))
long$藏别 <- factor(long$藏别, levels = lev)

p <- ggplot(long, aes(x = 藏别, y = 值)) +
  geom_col(width = 0.62, fill = "#2f4f6f") +
  geom_text(aes(label = 值), hjust = -0.14, size = 2.5,
            family = "zh", colour = "grey15") +
  coord_flip() +
  facet_wrap(~ 系列, ncol = 1, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.09))) +
  labs(x = NULL, y = NULL) +
  theme_bw(base_size = 11) +
  theme(text = element_text(family = "zh"),
        axis.text = element_text(colour = "grey15"),
        strip.background = element_rect(fill = "grey94", colour = "grey55"),
        strip.text = element_text(size = 10.5),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.9, "lines"),
        plot.margin = margin(6, 12, 6, 6))

png(file.path(OUT, "图1_藏别分布.png"), width = 7.2, height = 9.4,
    units = "in", res = 200, type = "windows", family = "zh")
print(p)
dev.off()
cat("done fig1\n")
