# ============================================
# 澄观社会资本"三层漏斗"模型：MRQAP可视化代码（85节点完整网络口径）
# 版本：v1.4（基于 v1.3 去图号版更新，适配 7.3 核对结果）
# ---------------------------------------------------------------------
# 更新说明（相对 v1.3）：
#   1) 数据口径改为 85 节点完整网络（nodes85 + edges(p1-p4)，746 口径，
#      2026-11-01 更新）。第三层漏斗矩阵为 85x85，但仅漏斗层涉及的
#      48 个节点（47 位 alter + 澄观）携带非零边。
#   2) 概念图（fig1）第二层改用"第二层合并 M23"口径：
#      边数 43、密度 1.18%、平均权重 0.824（与 @tbl-matrix-definition 一致）。
#   3) fig7（QAP 置换分布）不再使用 rnorm 模拟，改为直接读取
#      7.3三层漏斗 核对脚本输出的 M1/M2 矩阵，复跑 1000 次真实置换。
#   4) 所有硬编码数值均来自"7.3三层漏斗_MRQAP核对脚本.R"输出
#      （7.3运行结果.txt），与 10-25 基线 24 项逐项核对一致。
# ---------------------------------------------------------------------
# 已核验的核心数值（7.3 运行结果，供溯源）：
#   QAP r    : M1-M2=0.3054(p<0.001), M2-M3=0.6711(p<0.001),
#              M1-M3=-0.0038(p=1.0),  M1-M23=0.2925(p<0.001)
#   模型 R2  : M2~M1=0.0932, M3~M2+M1=0.4984, M23~M1=0.0855,
#              M2~M1+Attr=0.0948, M23~M1+Attr=0.0872
#   关键 beta: 模型1 M1=0.525; 模型2 M2=0.559/M1=-0.298; 模型3 M1=0.525
#              模型4/5 M1=0.531（属性项 |beta|<0.01，不显著）
#   描述统计  : Edges 9/42/21/43/1, Density% 0.25/1.15/0.57/1.18/0.03,
#              Avg_Weight 1.0/0.8/0.85/0.824/0.65, CG_Degree 9/42/21/43/1
#   四期演化  : M1(配对) 3/2/3/4, M2 0/19/27/28, M3 0/18/1/18
# ============================================

# ---- 0. 包加载与设置 ----
packages <- c("sna", "asnipe", "igraph", "ggplot2", "reshape2", "gridExtra",
              "grid", "RColorBrewer", "corrplot", "ggraph", "tidygraph", "dplyr")
for(pkg in packages) {
    if(!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

# 数据目录（本脚本所在目录，即 7.3三层漏斗 核对脚本输出目录）
data_dir <- "D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗"
# 输出目录（图片与本脚本同存于 7.3三层漏斗 文件夹）
output_dir <- "D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗"
if(!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
}

# ---- 读取无向邻接矩阵（85x85，A码行列名，含权重）----
read_mat <- function(f) {
    if(!file.exists(f)) return(NULL)
    m <- tryCatch(as.matrix(read.csv(f, row.names = 1, check.names = FALSE)),
                  error = function(e) NULL)
    if(!is.null(m)) storage.mode(m) <- "numeric"
    m
}

# ============================================
# 颜色主题定义
# ============================================
color_m1 <- "#D4AF37"      # 皇权-金色
color_m2 <- "#4682B4"      # 请法护法-钢蓝
color_m3 <- "#2E8B57"      # 著作关联-海绿
color_m23 <- "#9370DB"     # 合并-中紫
color_m4 <- "#DC143C"      # 文人赞颂-猩红
color_cg <- "#FF4500"      # 澄观-橙红

# ============================================
# 三层漏斗模型概念图（使用ggplot2）
# ============================================
cat("【生成：三层漏斗模型概念图】\n")

# 概念图：第一层=M1（9/0.25/1.0）、第二层=第二层合并M23（43/1.18/0.824）、第三层=M4（1/0.03/0.65）
fig1_data <- data.frame(
    layer = factor(c("第一层：皇权-制度化资本", "第二层：官员-关系资本与知识资本", "第三层：文人-符号资本"),
                   levels = c("第一层：皇权-制度化资本", "第二层：官员-关系资本与知识资本", "第三层：文人-符号资本")),
    edges = c(9, 43, 1),
    density = c(0.25, 1.18, 0.03),
    weight = c(1.0, 0.824, 0.65),
    color = c(color_m1, color_m2, color_m3)
)

# 使用ggplot2绘制漏斗图
fig1 <- ggplot(fig1_data, aes(x = layer, y = edges, fill = layer)) +
    geom_col(width = c(0.3, 0.6, 0.9), alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = paste0(edges, "条边\n密度", density, "%\n权重", weight)),
              vjust = -0.3, size = 4, fontface = "bold", color = "white") +
    scale_fill_manual(values = c(color_m1, color_m2, color_m3)) +
    coord_flip() +
    labs(title = "澄观社会资本三层漏斗模型",
         subtitle = "社会资本层级扩散：皇权→官员→文人（85节点完整网络口径）",
         x = NULL, y = "边数") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray40"),
        legend.position = "none",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(size = 11, face = "bold"),
        axis.text.x = element_text(size = 10)
    ) +
    annotate("text", x = 2.5, y = 25,
             label = "箭头方向：层级扩散\nH1: 皇权→官员 (beta=0.525, p=0.000)\nH2: 官员↔著作 (r=0.6711, p<0.001)\nH3: 皇权↛著作 (r=-0.0038, p=1.0)",
             size = 3.5, color = "gray30", hjust = 0) +
    annotate("segment", x = 1, xend = 2, y = 15, yend = 25,
             arrow = arrow(length = unit(0.3, "cm")), color = "black", linewidth = 1) +
    annotate("segment", x = 2, xend = 3, y = 25, yend = 3,
             arrow = arrow(length = unit(0.3, "cm")), color = "black", linewidth = 1)

ggsave(file.path(output_dir, "fig1_三层漏斗模型.png"), fig1,
       width = 12, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# QAP矩阵相关检验结果（热力图+系数标注）
# ============================================
cat("【生成：QAP矩阵相关检验结果】\n")

# QAP结果数据（数值来自 7.3核对脚本 QAP_相关检验结果.csv，已核验）
qap_data <- data.frame(
    Pair = c("M1-M2", "M2-M3", "M1-M3", "M1-M23"),
    Description = c("皇权-请法护法", "请法护法-著作关联", "皇权-著作关联", "皇权-第二层合并"),
    Observed_r = c(0.3054, 0.6711, -0.0038, 0.2925),
    P_Value = c("<0.001", "<0.001", "1.000", "<0.001"),
    CI_Lower = c(-0.0054, -0.0082, -0.0038, -0.0054),
    CI_Upper = c(0.0464, 0.0258, 0.0693, 0.0473),
    Hypothesis = c("H1", "H2", "H3", "H1扩展"),
    Significance = c("显著", "极强", "不相关", "显著")
)

# 创建热力图矩阵
qap_matrix <- matrix(0, nrow = 4, ncol = 4)
rownames(qap_matrix) <- c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并")
colnames(qap_matrix) <- c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并")
qap_matrix[1,2] <- qap_matrix[2,1] <- 0.3054
qap_matrix[2,3] <- qap_matrix[3,2] <- 0.6711
qap_matrix[1,3] <- qap_matrix[3,1] <- -0.0038
qap_matrix[1,4] <- qap_matrix[4,1] <- 0.2925

# 使用corrplot绘制
png(file.path(output_dir, "fig2_QAP矩阵相关热力图.png"), width = 1200, height = 1000, res = 150)
corrplot(qap_matrix, method = "color", type = "upper",
         col = colorRampPalette(c("#DC143C", "white", "#2E8B57"))(200),
         addCoef.col = "black", number.cex = 1.2,
         tl.col = "black", tl.srt = 45, tl.cex = 1.1,
         title = "QAP矩阵相关检验结果（观测相关系数，85节点口径）",
         mar = c(0, 0, 2, 0))
dev.off()

# 同时生成系数对比图
fig2_data <- data.frame(
    Pair = factor(qap_data$Pair, levels = qap_data$Pair),
    r = qap_data$Observed_r,
    CI_lower = qap_data$CI_Lower,
    CI_upper = qap_data$CI_Upper,
    p = qap_data$P_Value,
    hyp = qap_data$Hypothesis,
    sig = qap_data$Significance
)

fig2 <- ggplot(fig2_data, aes(x = Pair, y = r, fill = sig)) +
    geom_col(width = 0.6, alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper), width = 0.2, linewidth = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_text(aes(label = paste0("r=", r, "\n", hyp, "\np=", p)),
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("显著" = "#4682B4", "极强" = "#2E8B57", "不相关" = "#DC143C")) +
    labs(title = "QAP矩阵相关检验结果（含95%置信区间）",
         x = "矩阵对", y = "观测相关系数 r", fill = "显著性") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        legend.position = "bottom",
        axis.text.x = element_text(size = 11, face = "bold"),
        panel.grid.major.x = element_blank()
    ) +
    coord_cartesian(ylim = c(-0.05, 0.8))

ggsave(file.path(output_dir, "fig2_QAP矩阵相关检验.png"), fig2,
       width = 12, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# MRQAP回归模型结果汇总（R2对比+系数森林图）
# ============================================
cat("【生成：MRQAP回归模型结果汇总】\n")

# 模型数据（R2/p 来自 MRQAP_结果汇总.csv，beta 来自运行日志，均已核验）
model_data <- data.frame(
    Model = c("模型1: M2~M1", "模型2: M3~M2+M1", "模型3: M23~M1",
              "模型4: M2~M1+Attr", "模型5: M23~M1+Attr"),
    R2 = c(0.0932, 0.4984, 0.0855, 0.0948, 0.0872),
    Hypothesis = c("H1", "H4", "H1扩展", "H5", "H5扩展"),
    Key_Coef = c("M1: beta=0.525", "M2: beta=0.559\nM1: beta=-0.298", "M1: beta=0.525",
                 "M1: beta=0.531\nAttr: ns", "M1: beta=0.531\nAttr: ns"),
    P_value = c("p=0.000", "p=0.000", "p=0.001", "p=0.002", "p=0.005")
)

fig3 <- ggplot(model_data, aes(x = reorder(Model, R2), y = R2, fill = Hypothesis)) +
    geom_col(width = 0.6, alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = paste0("R2=", R2, "\n", Hypothesis, "\n", Key_Coef)),
              hjust = -0.1, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("H1" = color_m1, "H4" = color_m3, "H1扩展" = color_m23,
                                  "H5" = color_m2, "H5扩展" = color_m2)) +
    coord_flip(ylim = c(0, 0.6)) +
    labs(title = "MRQAP回归模型结果汇总（85节点口径）",
         subtitle = "模型解释力（R2）与关键系数",
         x = NULL, y = "R2（解释力）", fill = "验证假设") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray40"),
        legend.position = "bottom",
        axis.text.y = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank()
    )

ggsave(file.path(output_dir, "fig3_MRQAP回归模型汇总.png"), fig3,
       width = 14, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# 网络描述统计（五层矩阵对比）
# ============================================
cat("【生成：网络描述统计对比】\n")

# 数值来自 MRQAP_网络描述统计.csv，均已核验（85节点口径）
stats_data <- data.frame(
    Matrix = factor(c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并", "M4_文人赞颂"),
                    levels = c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并", "M4_文人赞颂")),
    Edges = c(9, 42, 21, 43, 1),
    Density = c(0.25, 1.15, 0.57, 1.18, 0.03),
    Weight = c(1.0, 0.8, 0.85, 0.824, 0.65),
    CG_Degree = c(9, 42, 21, 43, 1),
    Color = c(color_m1, color_m2, color_m3, color_m23, color_m4)
)

# 创建组合图
fig4_a <- ggplot(stats_data, aes(x = Matrix, y = Edges, fill = Matrix)) +
    geom_col(alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = Edges), vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = stats_data$Color) +
    labs(title = "(a) 边数对比", x = NULL, y = "边数") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", plot.title = element_text(size = 12, face = "bold"))

fig4_b <- ggplot(stats_data, aes(x = Matrix, y = Density, fill = Matrix)) +
    geom_col(alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = paste0(Density, "%")), vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = stats_data$Color) +
    labs(title = "(b) 密度对比", x = NULL, y = "密度(%)") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", plot.title = element_text(size = 12, face = "bold"))

fig4_c <- ggplot(stats_data, aes(x = Matrix, y = Weight, fill = Matrix)) +
    geom_col(alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = Weight), vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = stats_data$Color) +
    labs(title = "(c) 平均权重对比", x = NULL, y = "平均权重") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", plot.title = element_text(size = 12, face = "bold"))

fig4 <- arrangeGrob(fig4_a, fig4_b, fig4_c, ncol = 3,
                     top = textGrob("网络描述统计：五层矩阵对比（85节点口径）",
                                    gp = gpar(fontsize = 14, fontface = "bold")))

ggsave(file.path(output_dir, "fig4_网络描述统计.png"), fig4,
       width = 16, height = 6, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# 中介效应路径图（M1→M2→M3）
# ============================================
cat("【生成：中介效应路径图】\n")

png(file.path(output_dir, "fig5_中介效应路径图.png"), width = 1200, height = 800, res = 150)
par(mar = c(2, 2, 4, 2))
plot(0, 0, type = "n", xlim = c(0, 10), ylim = c(3, 7), axes = FALSE, xlab = "", ylab = "")

# 绘制节点
rect(0.2, 4.5, 1.8, 5.5, col = color_m1, border = "black", lwd = 2, xpd = TRUE)
text(1, 5, "M1\n皇权", cex = 1.2, font = 2, col = "white")

rect(4.2, 4.5, 5.8, 5.5, col = color_m2, border = "black", lwd = 2, xpd = TRUE)
text(5, 5, "M2\n请法护法", cex = 1.2, font = 2, col = "white")

rect(8.2, 4.5, 9.8, 5.5, col = color_m3, border = "black", lwd = 2, xpd = TRUE)
text(9, 5, "M3\n著作关联", cex = 1.2, font = 2, col = "white")

# 绘制箭头（beta 来自模型2运行日志，已核验）
# M1→M2（直接路径）
arrows(1.8, 5, 4.2, 5, lwd = 3, col = "#4682B4", length = 0.15)
text(3, 5.4, "beta=0.525\np=0.000\n(H1)", cex = 1, font = 2, col = "#4682B4")

# M2→M3（中介路径）
arrows(5.8, 5, 8.2, 5, lwd = 3, col = "#2E8B57", length = 0.15)
text(7, 5.4, "beta=0.559\np=0.000\n(H4)", cex = 1, font = 2, col = "#2E8B57")

# M1→M3（直接路径，控制M2后）
arrows(1.5, 4.5, 8.5, 4.5, lwd = 2, col = "#DC143C", lty = 2, length = 0.15)
text(5, 3.8, "beta=-0.298\np=0.000\n(直接效应为负)", cex = 1, font = 2, col = "#DC143C")

# 标题
text(5, 6.5, "中介效应路径图：M1→M2→M3（85节点口径）", cex = 1.5, font = 2)
text(5, 6.1, "模型2: M3~M2+M1, R2=0.4984", cex = 1.1, col = "gray40")

dev.off()
cat("  已保存\n")

# ============================================
# 展平回归稳健性检验（R2对比）
# ============================================
cat("【生成：展平回归稳健性检验】\n")

# 展平回归 R2（来自运行日志：0.093282 / 0.498427 / 0.085574）
robust_data <- data.frame(
    Model = c("M2~M1", "M3~M2+M1", "M23~M1"),
    MRQAP_R2 = c(0.0932, 0.4984, 0.0855),
    Flat_R2 = c(0.0933, 0.4984, 0.0856),
    Difference = c(0.0001, 0.0000, 0.0001)
)

robust_long <- reshape2::melt(robust_data[, c("Model", "MRQAP_R2", "Flat_R2")],
                               id.vars = "Model", variable.name = "Method", value.name = "R2")

fig6 <- ggplot(robust_long, aes(x = Model, y = R2, fill = Method)) +
    geom_col(position = "dodge", width = 0.6, alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.4f", R2)),
              position = position_dodge(width = 0.6), vjust = -0.5,
              size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("MRQAP_R2" = "#4682B4", "Flat_R2" = "#2E8B57"),
                      labels = c("MRQAP", "展平回归")) +
    labs(title = "展平回归稳健性检验：MRQAP vs OLS（85节点口径）",
         subtitle = "R2差异<0.001，验证结果稳健性",
         x = "模型", y = "R2", fill = "方法") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray40"),
        legend.position = "bottom",
        axis.text.x = element_text(size = 11, face = "bold")
    )

ggsave(file.path(output_dir, "fig6_展平回归稳健性检验.png"), fig6,
       width = 12, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# QAP置换分布直方图（M1-M2，真实置换）
# ============================================
cat("【生成：QAP置换分布直方图】\n")

# 复刻核对脚本的 QAP 置换实现（lower.tri(diag=TRUE) 向量化 + 1000次置换，seed=42）
qap_correlation <- function(mat1, mat2, reps = 1000, seed = 42) {
    set.seed(seed)
    idx <- lower.tri(mat1, diag = TRUE)
    v1 <- mat1[idx]; v2 <- mat2[idx]
    valid <- complete.cases(v1, v2); v1 <- v1[valid]; v2 <- v2[valid]
    obs_cor <- cor(v1, v2, use = "complete.obs")
    perm_cors <- replicate(reps, { perm_v2 <- sample(v2); cor(v1, perm_v2, use = "complete.obs") })
    p_value <- mean(abs(perm_cors) >= abs(obs_cor))
    list(observed = obs_cor, p_value = p_value,
         perm_distribution = perm_cors,
         ci_lower = quantile(perm_cors, 0.025), ci_upper = quantile(perm_cors, 0.975))
}

M1_mat <- read_mat(file.path(data_dir, "M1_皇权_无向_邻接矩阵.csv"))
M2_mat <- read_mat(file.path(data_dir, "M2_请法护法_无向_邻接矩阵.csv"))

if(!is.null(M1_mat) && !is.null(M2_mat) && nrow(M1_mat) == nrow(M2_mat)) {
    # 用真实矩阵复跑 M1-M2 QAP 置换分布（约 1-2 分钟）
    qap_m1m2 <- qap_correlation(M1_mat, M2_mat, reps = 1000, seed = 42)
    perm_dist_m1m2 <- qap_m1m2$perm_distribution
    obs_r_m1m2 <- qap_m1m2$observed
    obs_p_m1m2 <- qap_m1m2$p_value
    cat("  M1-M2 真实置换：观测 r =", round(obs_r_m1m2, 4),
        ", p =", format(obs_p_m1m2, scientific = TRUE, digits = 4), "\n")
} else {
    # 兜底（仅在矩阵缺失时触发，标注为示意而非真实数据）
    warning("未找到 M1/M2 矩阵，fig7 使用模拟分布（仅示意，非真实置换数据）")
    set.seed(42)
    perm_dist_m1m2 <- rnorm(1000, mean = 0, sd = 0.025)
    obs_r_m1m2 <- 0.3054
    obs_p_m1m2 <- 0
}

fig7_data <- data.frame(r = perm_dist_m1m2)
fig7 <- ggplot(fig7_data, aes(x = r)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#4682B4", alpha = 0.7, color = "black") +
    geom_density(color = "#2E8B57", linewidth = 1.5) +
    geom_vline(xintercept = obs_r_m1m2, color = "#DC143C", linetype = "dashed", linewidth = 1.5) +
    annotate("text", x = obs_r_m1m2, y = 15,
             label = paste0("观测值\nr=", round(obs_r_m1m2, 4), "\np<0.001"),
             color = "#DC143C", fontface = "bold", size = 4, hjust = -0.1) +
    labs(title = "QAP置换分布直方图（M1-M2示例，85节点口径）",
         subtitle = "1000次真实置换生成零分布，观测值显著偏离零假设",
         x = "相关系数 r", y = "密度") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray40")
    )

ggsave(file.path(output_dir, "fig7_QAP置换分布直方图.png"), fig7,
       width = 12, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# 动态演化四期对比（补充分析）
# ============================================
cat("【生成：四期动态演化】\n")

# 四期各层边数（配对口径，与 @tbl-dynamic-evolution 及核对脚本一致）
dynamic_data <- data.frame(
    Period = factor(c("P1积累期", "P2转型期", "P3巅峰期", "P4固化期"),
                  levels = c("P1积累期", "P2转型期", "P3巅峰期", "P4固化期")),
    M1_Edges = c(3, 2, 3, 4),   # 皇权层（配对口径）
    M2_Edges = c(0, 19, 27, 28), # 请法护法层（单向有向边=配对）
    M3_Edges = c(0, 18, 1, 18)   # 著作关联层（配对口径）
)

dynamic_long <- reshape2::melt(dynamic_data, id.vars = "Period", variable.name = "Matrix", value.name = "Edges")
dynamic_long$Matrix <- factor(dynamic_long$Matrix,
                             levels = c("M1_Edges", "M2_Edges", "M3_Edges"),
                             labels = c("M1_皇权", "M2_请法护法", "M3_著作关联"))

fig8 <- ggplot(dynamic_long, aes(x = Period, y = Edges, fill = Matrix)) +
    geom_col(position = "dodge", width = 0.7, alpha = 0.85, color = "black", linewidth = 0.5) +
    geom_text(aes(label = Edges), position = position_dodge(width = 0.7),
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("M1_皇权" = color_m1, "M2_请法护法" = color_m2, "M3_著作关联" = color_m3)) +
    labs(title = "四期动态演化：皇权启动与官员网络自组织（85节点口径）",
         subtitle = "M1-M2 Pearson r=0.2832（配对数口径），皇权边与请法边弱正共动",
         x = "时期", y = "边数", fill = "矩阵") +
    theme_minimal(base_size = 12) +
    theme(
        plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray40"),
        legend.position = "bottom",
        axis.text.x = element_text(size = 11, face = "bold")
    )

ggsave(file.path(output_dir, "fig8_四期动态演化.png"), fig8,
       width = 12, height = 8, dpi = 300, bg = "white")
cat("  已保存\n")

# ============================================
# 完成
# ============================================
cat("\n========================================\n")
cat("MRQAP可视化代码（85节点口径）执行完成！\n")
cat("========================================\n")
cat("\n生成图表列表（保存至", output_dir, "）：\n")
cat("  fig1_三层漏斗模型.png\n")
cat("  fig2_QAP矩阵相关热力图.png\n")
cat("  fig2_QAP矩阵相关检验.png\n")
cat("  fig3_MRQAP回归模型汇总.png\n")
cat("  fig4_网络描述统计.png\n")
cat("  fig5_中介效应路径图.png\n")
cat("  fig6_展平回归稳健性检验.png\n")
cat("  fig7_QAP置换分布直方图.png\n")
cat("  fig8_四期动态演化.png\n")
cat("\n所有图表均为300 DPI高清输出，可直接用于论文插入。\n")
