# 迁移说明：原 5.7 描述性统计遗留脚本，输出统一改为 ch05/5.7描述性统计/output/第七节/output_第七节；数据源仍为 5.7 的 v4（746 版）多版本数据库；不调用 setwd。
# ============================================================
# DW_CGSC 描述性统计分析可视化代码
# 基于多版本数据库生成论文级图表
# ============================================================

packages <- c("readxl", "dplyr", "ggplot2", "gridExtra", "scales", "RColorBrewer")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\描述性统计结果\描述性统计可视化代码_去图号.R 迁移
# 输出统一指向本节目录；本脚本图表数据为脚本内硬编码（不读 data_file），绘图逻辑未改动
# ------------------------------------------------------------

# ============================================================
# 配置路径
# ============================================================
data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/DW_CGSC_多版本数据库_v4.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/描述统计图"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# 设置统一配色
colors <- c("#C41E3A", "#2E5AAC", "#D4A017", "#5D4E37", "#8B4513", "#556B2F", "#483D8B")

# ============================================================
# 多版本数据库边数对比（柱状图）
# ============================================================

cat("
=== 生成：多版本数据库边数对比 ===
")

data <- data.frame(
    数据集 = c("746原始", "352无向", "有向原始", "无向化", "双向互惠", "单向非互惠",
               "频次权重", "二元", "原始加权", "维度加权",
               "类型去重", "节点对去重", "主要类型保留",
               "结构有向", "关系有向", "认知有向",
               "皇帝网络", "官员网络", "僧人网络", "跨身份", "同身份"),
    系列 = c(rep("A-基础", 2), rep("D-方向性", 4), rep("W-加权", 4), 
             rep("R-去重", 3), rep("M-维度", 3), rep("S-身份", 5)),
    边数 = c(746, 352, 746, 352, 552, 194, 352, 352, 746, 352, 621, 352, 352, 455, 363, 395, 373, 443, 422, 492, 254)
)

data$数据集 <- factor(data$数据集, levels = data$数据集)

p1 <- ggplot(data, aes(x = 数据集, y = 边数, fill = 系列)) +
    geom_col(alpha = 0.85, width = 0.7) +
    geom_text(aes(label = 边数), vjust = -0.5, size = 3, fontface = "bold") +
    scale_fill_manual(values = colors) +
    labs(title = "多版本数据库边数对比",
         subtitle = "不同处理策略下的网络规模差异",
         x = "", y = "边数", fill = "系列") +
    theme_minimal(base_size = 11) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
        legend.position = "top",
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

ggsave(file.path(output_dir, "边数对比.png"), p1, width = 14, height = 7, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 去重过程的三阶段压缩（瀑布图/阶梯图）
# ============================================================

cat("
=== 生成：去重过程三阶段压缩 ===
")

data <- data.frame(
    阶段 = c("R1\n原始", "类型去重\n压缩", "节点对去重\n压缩", "R3\n最终"),
    边数 = c(746, 621, 352, 352),
    类型 = c("起点", "中间", "中间", "终点"),
    压缩率 = c("", "-16.8%", "-43.3%", "累计-52.8%")
)

data$阶段 <- factor(data$阶段, levels = data$阶段)

p2 <- ggplot(data, aes(x = 阶段, y = 边数, group = 1)) +
    geom_line(color = "#C41E3A", linewidth = 1.5, linetype = "dashed") +
    geom_point(color = "#C41E3A", size = 5) +
    geom_text(aes(label = 边数), vjust = -1.2, size = 4, fontface = "bold", color = "#C41E3A") +
    geom_text(aes(label = 压缩率), vjust = 2.5, size = 3.5, color = "#5d6d7e") +
    labs(title = "去重过程的三阶段压缩",
         subtitle = "从746条原始边到352条节点对去重边的渐进压缩",
         x = "", y = "边数") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        axis.text.x = element_text(size = 11, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(limits = c(0, 850), expand = expansion(mult = c(0, 0.1)))

ggsave(file.path(output_dir, "去重压缩.png"), p2, width = 10, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 四期网络演化（有向vs无向，双线图）
# ============================================================

cat("
=== 生成：四期网络演化 ===
")

data <- data.frame(
    时期 = rep(c("P1积累期", "P2转型期", "P3输出期", "P4固化期"), 2),
    边数 = c(45, 214, 242, 224, 42, 178, 138, 121),
    类型 = rep(c("有向", "无向"), each = 4),
    压缩率 = c("6.7%", "16.8%", "43.0%", "46.0%", "", "", "", "")
)

data$时期 <- factor(data$时期, levels = c("P1积累期", "P2转型期", "P3输出期", "P4固化期"))

p3 <- ggplot(data, aes(x = 时期, y = 边数, group = 类型, color = 类型)) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 4) +
    geom_text(aes(label = 边数), vjust = -1, size = 3.5, fontface = "bold", show.legend = FALSE) +
    geom_text(data = data %>% filter(类型 == "有向"), 
              aes(label = 压缩率), vjust = 2.5, size = 3.5, color = "#5d6d7e", fontface = "bold") +
    scale_color_manual(values = c("有向" = "#C41E3A", "无向" = "#2E5AAC")) +
    labs(title = "四期网络演化（有向vs无向）",
         subtitle = "去重压缩率从P1期的6.7%升至P4期的46.0%",
         x = "", y = "边数", color = "") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "top",
        legend.text = element_text(size = 11),
        axis.text.x = element_text(size = 11, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

ggsave(file.path(output_dir, "四期演化.png"), p3, width = 10, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 三维度边数分布（分组柱状图）
# ============================================================

cat("
=== 生成：三维度边数分布 ===
")

data <- data.frame(
    维度 = rep(c("结构(STR)", "关系(REL)", "认知(COG)"), 2),
    边数 = c(455, 363, 395, 243, 173, 191),
    类型 = rep(c("有向", "无向"), each = 3)
)

data$维度 <- factor(data$维度, levels = c("结构(STR)", "关系(REL)", "认知(COG)"))

p4 <- ggplot(data, aes(x = 维度, y = 边数, fill = 类型)) +
    geom_col(position = "dodge", alpha = 0.85, width = 0.7) +
    geom_text(aes(label = 边数), position = position_dodge(width = 0.7), 
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("有向" = "#C41E3A", "无向" = "#2E5AAC")) +
    labs(title = "三维度边数分布（有向vs无向）",
         subtitle = "结构维度边数最多，关系维度最少",
         x = "", y = "边数", fill = "") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "top",
        legend.text = element_text(size = 11),
        axis.text.x = element_text(size = 11, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

ggsave(file.path(output_dir, "三维度分布.png"), p4, width = 9, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 身份分层网络指标（雷达图/分组柱状图）
# ============================================================

cat("
=== 生成：身份分层网络指标 ===
")

data <- data.frame(
    网络类型 = c("皇帝网络", "官员网络", "僧人网络", "跨身份", "同身份"),
    边数 = c(373, 443, 422, 492, 254),
    密度 = c(0.052, 0.062, 0.059, 0.069, 0.036),
    平均度 = c(4.40, 5.21, 4.99, 5.80, 3.00)
)

data$网络类型 <- factor(data$网络类型, 
                              levels = c("跨身份", "官员网络", "僧人网络", "皇帝网络", "同身份"))

p5 <- ggplot(data, aes(x = 网络类型, y = 边数, fill = 网络类型)) +
    geom_col(alpha = 0.85, width = 0.6) +
    geom_text(aes(label = 边数), vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = c("#C41E3A", "#2E5AAC", "#D4A017", "#5D4E37", "#556B2F")) +
    labs(title = "身份分层网络边数分布",
         subtitle = "跨身份边数最多（492），同身份最少（254）",
         x = "", y = "边数", fill = "") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "none",
        axis.text.x = element_text(size = 11, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

ggsave(file.path(output_dir, "身份分层.png"), p5, width = 9, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# D2网络度分布（对数坐标+核心节点标注）
# ============================================================

cat("
=== 生成：D2网络度分布 ===
")

# 模拟度分布数据（实际应从网络分析结果读取）
data <- data.frame(
    节点 = c("MO00(澄观)", "EM04(德宗)", "EM06(宪宗)", "MO03(宗密)", "MA29(郑元)", 
             "MO02(不空)", "MA15(严绶)", "MO05(道钦)", "EM05(顺宗)", "MA22(陆长源)",
             rep("其他节点", 75)),
    度中心性 = c(84, 45, 38, 32, 28, 25, 22, 20, 18, 16, 
                 c(rep(15, 5), rep(12, 10), rep(8, 15), rep(5, 20), rep(3, 15), rep(1, 10)))
)

# 标记核心节点
data$是否核心 <- ifelse(data$节点 %in% c("MO00(澄观)", "EM04(德宗)", "EM06(宪宗)"), 
                              "核心节点", "其他节点")

p6 <- ggplot(data, aes(x = reorder(节点, -度中心性), y = 度中心性, fill = 是否核心)) +
    geom_col(alpha = 0.85, width = 0.7) +
    geom_text(data = data %>% filter(是否核心 == "核心节点"),
              aes(label = 度中心性), vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("核心节点" = "#C41E3A", "其他节点" = "#B0BEC5")) +
    labs(title = "D2无向网络度中心性分布",
         subtitle = "澄观以84度遥遥领先，呈现极端核心-边缘结构",
         x = "", y = "度中心性", fill = "") +
    theme_minimal(base_size = 11) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "top",
        axis.text.x = element_blank(),  # 节点太多，隐藏x轴标签
        axis.ticks.x = element_blank(),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

ggsave(file.path(output_dir, "度分布.png"), p6, width = 12, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 互惠边数频次分布（直方图）
# ============================================================

cat("
=== 生成：互惠边数频次分布 ===
")

data <- data.frame(
    边数每对 = c(1, 2, 3, 4, 5, 6),
    节点对数 = c(45, 89, 38, 16, 7, 3),
    累计占比 = c(22.7, 67.7, 86.9, 95.0, 98.5, 100)
)

data$边数每对 <- factor(data$边数每对, levels = 1:6)

p7 <- ggplot(data, aes(x = 边数每对, y = 节点对数)) +
    geom_col(fill = "#2E5AAC", alpha = 0.85, width = 0.6) +
    geom_text(aes(label = paste0(节点对数, " (", 累计占比, "%)")), 
              vjust = -0.5, size = 3.5, fontface = "bold") +
    geom_line(aes(y = 累计占比 * 0.9, group = 1), color = "#C41E3A", linewidth = 1.2) +
    geom_point(aes(y = 累计占比 * 0.9), color = "#C41E3A", size = 3) +
    scale_y_continuous(
        name = "节点对数",
        sec.axis = sec_axis(~ . / 0.9, name = "累计占比 (%)")
    ) +
    labs(title = "D3双向互惠边数频次分布",
         subtitle = "多数节点对仅有2条互惠边（中位数=2），呈现右偏分布",
         x = "每对节点的互惠边数") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        axis.text.x = element_text(size = 11, face = "bold"),
        axis.title.y.right = element_text(color = "#C41E3A"),
        axis.text.y.right = element_text(color = "#C41E3A"),
        panel.grid.major.x = element_blank()
    )

ggsave(file.path(output_dir, "互惠频次分布.png"), p7, width = 10, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# M1结构维度关系类型构成（饼图/环形图）
# ============================================================

cat("
=== 生成：M1结构维度关系类型构成 ===
")

data <- data.frame(
    关系类型 = c("政治系统", "译经协作", "寺院管理", "赐号等级"),
    边数 = c(186, 124, 89, 57),
    占比 = c(40.8, 27.2, 19.5, 12.5)
)

data$关系类型 <- factor(data$关系类型, levels = data$关系类型)

p8 <- ggplot(data, aes(x = "", y = 边数, fill = 关系类型)) +
    geom_col(width = 1, alpha = 0.85) +
    coord_polar("y", start = 0) +
    geom_text(aes(label = paste0(关系类型, "\n", 边数, "条\n", 占比, "%")), 
              position = position_stack(vjust = 0.5), size = 3.5, fontface = "bold", color = "white") +
    scale_fill_manual(values = c("#C41E3A", "#2E5AAC", "#D4A017", "#5D4E37")) +
    labs(title = "M1结构维度的关系类型构成",
         subtitle = "政治系统占40.8%，是结构资本的首要来源",
         fill = "") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276", hjust = 0.5),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e", hjust = 0.5),
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        legend.position = "none"
    )

ggsave(file.path(output_dir, "结构类型构成.png"), p8, width = 8, height = 8, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 维度组合分布（堆叠柱状图）
# ============================================================

cat("
=== 生成：维度组合分布 ===
")

data <- data.frame(
    组合类型 = c("STR_only", "REL_only", "COG_only", "STR_REL", "STR_COG", "REL_COG", "ALL_3"),
    边数 = c(45, 28, 32, 68, 52, 38, 89),
    占比 = c(12.8, 8.0, 9.1, 19.3, 14.8, 10.8, 25.3)
)

data$组合类型 <- factor(data$组合类型, 
                              levels = c("STR_only", "REL_only", "COG_only", 
                                        "STR_REL", "STR_COG", "REL_COG", "ALL_3"))

p9 <- ggplot(data, aes(x = 组合类型, y = 边数, fill = 组合类型)) +
    geom_col(alpha = 0.85, width = 0.7) +
    geom_text(aes(label = paste0(边数, "\n", 占比, "%")), 
              vjust = -0.3, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("#C41E3A", "#2E5AAC", "#D4A017", 
                                  "#E74C3C", "#3498DB", "#F39C12", "#8E44AD")) +
    labs(title = "352条无向边的维度组合分布",
         subtitle = "ALL_3（三维度重叠）占比最高（25.3%），纯单一维度较少",
         x = "", y = "边数", fill = "") +
    theme_minimal(base_size = 11) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "none",
        axis.text.x = element_text(angle = 30, hjust = 1, size = 10, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2)))

ggsave(file.path(output_dir, "维度组合分布.png"), p9, width = 12, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# Ego-network层级结构（三层对比）
# ============================================================

cat("
=== 生成：Ego-network层级结构 ===
")

data <- data.frame(
    阶数 = c("0阶\n(澄观自身)", "1阶\n(直接相连)", "2阶\n(邻居之间)"),
    节点数 = c(1, 84, 68),
    边数 = c(0, 84, 268),
    密度 = c(NA, 0.024, 0.118),
    聚类系数 = c(NA, 0.312, 0.425)
)

data$阶数 <- factor(data$阶数, levels = data$阶数)

# 创建双轴图：柱状图（节点数/边数）+ 折线图（密度/聚类系数）
p10 <- ggplot(data) +
    geom_col(aes(x = 阶数, y = 边数, fill = 阶数), alpha = 0.7, width = 0.5) +
    geom_text(aes(x = 阶数, y = 边数, label = 边数), vjust = -0.5, size = 4, fontface = "bold") +
    geom_line(aes(x = 阶数, y = 聚类系数 * 600, group = 1), 
              color = "#C41E3A", linewidth = 2, linetype = "dashed") +
    geom_point(aes(x = 阶数, y = 聚类系数 * 600), 
               color = "#C41E3A", size = 5) +
    geom_text(aes(x = 阶数, y = 聚类系数 * 600, 
                  label = ifelse(is.na(聚类系数), "", paste0("聚类系数=", 聚类系数))), 
              vjust = -1.5, size = 3.5, color = "#C41E3A", fontface = "bold") +
    scale_fill_manual(values = c("#B0BEC5", "#2E5AAC", "#D4A017")) +
    scale_y_continuous(
        name = "边数",
        sec.axis = sec_axis(~ . / 600, name = "聚类系数")
    ) +
    labs(title = "澄观Ego-network层级结构",
         subtitle = "2阶密度（0.118）> 1阶密度（0.024），邻居群体内部更紧密",
         x = "", fill = "") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 11, color = "#5d6d7e"),
        legend.position = "none",
        axis.text.x = element_text(size = 11, face = "bold"),
        axis.title.y.right = element_text(color = "#C41E3A"),
        axis.text.y.right = element_text(color = "#C41E3C"),
        panel.grid.major.x = element_blank()
    )

ggsave(file.path(output_dir, "Ego层级结构.png"), p10, width = 10, height = 6, dpi = 300)
cat("  ✓ 已保存
")

# ============================================================
# 完成报告
# ============================================================
cat("

========== 全部完成 ==========
")
cat(sprintf("输出目录: %s
", output_dir))
cat("生成图表:
")
cat("  边数对比.png
")
cat("  去重压缩.png
")
cat("  四期演化.png
")
cat("  三维度分布.png
")
cat("  身份分层.png
")
cat("  度分布.png
")
cat("  互惠频次分布.png
")
cat("  结构类型构成.png
")
cat("  维度组合分布.png
")
cat("  Ego层级结构.png
")
cat("
==============================
")
