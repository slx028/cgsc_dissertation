# ============================================================
# DW_CGSC_v1.0_ch03_关系类型方向性构成图（六类口径）
# 数据：nodes85+edges(p1-p4).xlsx / edges_746 与 66->6 映射表
# 输出：D:/cgsc/dissertation-PDF/images/关系类型方向性构成_六类.png
# ============================================================
options(stringsAsFactors = FALSE)
pkgs <- c("readxl", "ggplot2")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

XLSX <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/nodes85+edges(p1-p4).xlsx"
MAP <- "D:/cgsc_dissertation/_code chapter/ch03/_input/ch01_关系类型_66to6_映射.csv"
OUT <- "D:/cgsc/dissertation-PDF/images/关系类型方向性构成_六类.png"

SIX <- c("政治系统", "请法往来", "译场协作", "文本著作", "师承法脉", "同门寺务")

e <- readxl::read_excel(XLSX, sheet = "edges_746")
mp <- read.csv(MAP, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
cat("映射表列名:", paste(names(mp), collapse = " / "), "\n")
type2cat <- setNames(mp[["归入类别"]], mp[["原始关系类型"]])
e$类别 <- type2cat[e$relationship_type]
stopifnot(!any(is.na(e$类别)))
cat("总边数:", nrow(e), "\n"); print(table(e$类别))
print(table(e$类别, e$relationship_dir))

df <- as.data.frame(table(类别 = factor(e$类别, levels = SIX), 方向 = e$relationship_dir))
names(df) <- c("类别", "方向", "边数")
df$方向 <- factor(df$方向, levels = c("Directed", "Undirected"),
                   labels = c("有向", "无向"))
df$类别 <- factor(df$类别, levels = SIX)

tot <- aggregate(边数 ~ 类别, data = df, sum)
tot$标签 <- sprintf("%s\n%d 条", tot$类别, tot$边数)

p <- ggplot(df, aes(x = 类别, y = 边数, fill = 方向)) +
  geom_col(width = 0.66) +
  geom_text(data = tot, aes(x = 类别, y = 边数, label = 标签),
            inherit.aes = FALSE, vjust = -0.35, size = 3.4, lineheight = 0.95) +
  scale_fill_manual(values = c("有向" = "#3C6E9F", "无向" = "#C8A96A")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(x = NULL, y = "关系记录数（条）", fill = "方向性",
       title = "六类关系的方向性构成（85 节点 / 746 条关系记录）") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 11.5),
        plot.title = element_text(size = 13, face = "bold"),
        legend.position = "top")

ggsave(OUT, p, width = 8.6, height = 5.2, dpi = 300)
cat("已写出:", OUT, "\n")

# 备用：CSV
write.csv(df, "D:/cgsc_dissertation/_code chapter/ch03/六类关系方向性构成.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
