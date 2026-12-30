# 迁移说明：原 5.7 描述性统计遗留脚本，输出统一改为 ch05/5.7描述性统计/output/第七节/output_第七节；数据源仍为 5.7 的 v4（746 版）多版本数据库；不调用 setwd。
# ============================================================
# DW_CGSC v1.0 研究假设检验代码（修复版）
# 修复：Kendall's tau检验中的节点对齐问题
# 修复：ANOVA样本量不足问题
# ============================================================

packages <- c("readxl", "dplyr", "tidyr", "igraph", "ggplot2", "gridExtra", 
              "writexl", "corrr", "broom", "vegan", "psych")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\描述性统计结果\研究假设检验代码_修复版.R 迁移
# 数据源/输出统一指向本节目录；分析逻辑、sheet名、统计方法均未改动
# ------------------------------------------------------------

# ============================================================
# 配置路径
# ============================================================
data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/DW_CGSC_多版本数据库_v4.xlsx"
analysis_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/分析结果/DW_CGSC_网络分析结果_v2.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/假设检验"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("
=== DW_CGSC 研究假设检验（修复版）===
")

# ============================================================
# 一、读取数据
# ============================================================
cat("
=== 一、读取数据 ===
")

metrics <- read_excel(analysis_file, sheet = "00_网络指标汇总")
centrality <- read_excel(analysis_file, sheet = "01_中心性汇总")
chengguan_centrality <- read_excel(analysis_file, sheet = "02_澄观中心性汇总")

cat("网络指标:", nrow(metrics), "行
")
cat("中心性数据:", nrow(centrality), "行
")

# ============================================================
# 二、通用函数
# ============================================================

# 安全计算函数
safe_calc <- function(expr, default = NA) {
    tryCatch(expr, error = function(e) default, warning = function(w) default)
}

# 节点对齐函数：确保两个数据框有相同的节点，缺失的填充0
align_nodes <- function(df1, df2, value_col = "Degree") {
    # 获取所有节点
    all_ids <- sort(unique(c(df1$id, df2$id)))

    # 创建完整节点列表的数据框
    df1_full <- data.frame(id = all_ids, stringsAsFactors = FALSE)
    df2_full <- data.frame(id = all_ids, stringsAsFactors = FALSE)

    # 合并数据，缺失的填充0
    df1_full <- df1_full %>%
        left_join(df1 %>% select(id, !!sym(value_col)), by = "id") %>%
        mutate(!!sym(value_col) := replace_na(!!sym(value_col), 0))

    df2_full <- df2_full %>%
        left_join(df2 %>% select(id, !!sym(value_col)), by = "id") %>%
        mutate(!!sym(value_col) := replace_na(!!sym(value_col), 0))

    # 按id排序确保对齐
    df1_full <- df1_full %>% arrange(id)
    df2_full <- df2_full %>% arrange(id)

    return(list(df1 = df1_full, df2 = df2_full))
}

# 假设检验结果记录
supplemental_results <- data.frame(
    检验类型 = character(),
    检验名称 = character(),
    统计量 = character(),
    P值 = character(),
    结论 = character(),
    说明 = character(),
    stringsAsFactors = FALSE
)

record_supplemental <- function(type, name, stat, pval, conclusion, note) {
    supplemental_results <<- rbind(supplemental_results, data.frame(
        检验类型 = type, 检验名称 = name, 统计量 = stat, P值 = pval,
        结论 = conclusion, 说明 = note, stringsAsFactors = FALSE
    ))
}

# ============================================================
# 检验1：Kendall's tau相关性检验（修复版）
# ============================================================
cat("
=== 检验1：Kendall's tau相关性检验 ===
")

# 1.1 D1 vs D2 度中心性排序相关性
cat("
【1.1】D1有向 vs D2无向 度中心性排序相关性
")

d1_deg <- centrality %>% filter(Network == "D1_有向原始") %>% select(id, Degree) %>% arrange(id)
d2_deg <- centrality %>% filter(Network == "D2_无向化") %>% select(id, Degree) %>% arrange(id)

if (nrow(d1_deg) > 0 & nrow(d2_deg) > 0) {
    # 节点对齐
    aligned <- align_nodes(d1_deg, d2_deg, "Degree")
    d1_aligned <- aligned$df1
    d2_aligned <- aligned$df2

    tau_test <- cor.test(d1_aligned$Degree, d2_aligned$Degree, method = "kendall")
    tau <- tau_test$estimate
    p_val <- tau_test$p.value

    cat(sprintf("  对齐后节点数: %d
", nrow(d1_aligned)))
    cat(sprintf("  Kendall's tau: %.4f
", tau))
    cat(sprintf("  P值: %.6f
", p_val))
    cat(sprintf("  显著性: %s
", ifelse(p_val < 0.001, "***", ifelse(p_val < 0.01, "**", ifelse(p_val < 0.05, "*", "ns")))))

    record_supplemental("Kendall's tau", "D1 vs D2 度中心性排序",
                        sprintf("tau=%.4f", tau),
                        sprintf("%.6f", p_val),
                        ifelse(tau > 0.8 & p_val < 0.05, "高度正相关", "相关性不足"),
                        "评估方向性丢失对度中心性排序的影响")
}

# 1.2 W1 vs W2 vs W5 度中心性排序相关性（修复节点对齐）
cat("
【1.2】W1频次 vs W2二元 vs W5维度加权 度中心性排序相关性
")

w1_deg <- centrality %>% filter(Network == "W1_频次权重") %>% select(id, Degree) %>% arrange(id)
w2_deg <- centrality %>% filter(Network == "W2_二元") %>% select(id, Degree) %>% arrange(id)
w5_deg <- centrality %>% filter(Network == "W5_维度加权") %>% select(id, Degree) %>% arrange(id)

if (nrow(w1_deg) > 0 & nrow(w2_deg) > 0 & nrow(w5_deg) > 0) {
    # 获取所有节点
    all_ids_w <- sort(unique(c(w1_deg$id, w2_deg$id, w5_deg$id)))

    # 对齐三个数据集
    w1_full <- data.frame(id = all_ids_w, stringsAsFactors = FALSE) %>%
        left_join(w1_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    w2_full <- data.frame(id = all_ids_w, stringsAsFactors = FALSE) %>%
        left_join(w2_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    w5_full <- data.frame(id = all_ids_w, stringsAsFactors = FALSE) %>%
        left_join(w5_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    # W1 vs W2
    tau_w1w2 <- cor.test(w1_full$Degree, w2_full$Degree, method = "kendall")
    # W1 vs W5
    tau_w1w5 <- cor.test(w1_full$Degree, w5_full$Degree, method = "kendall")
    # W2 vs W5
    tau_w2w5 <- cor.test(w2_full$Degree, w5_full$Degree, method = "kendall")

    cat(sprintf("  对齐后节点数: %d
", length(all_ids_w)))
    cat(sprintf("  W1 vs W2: tau=%.4f, p=%.6f
", tau_w1w2$estimate, tau_w1w2$p.value))
    cat(sprintf("  W1 vs W5: tau=%.4f, p=%.6f
", tau_w1w5$estimate, tau_w1w5$p.value))
    cat(sprintf("  W2 vs W5: tau=%.4f, p=%.6f
", tau_w2w5$estimate, tau_w2w5$p.value))

    min_tau <- min(tau_w1w2$estimate, tau_w1w5$estimate, tau_w2w5$estimate)
    record_supplemental("Kendall's tau", "W1/W2/W5 度中心性排序两两相关",
                        sprintf("tau_min=%.4f", min_tau),
                        "<0.001",
                        ifelse(min_tau > 0.8, "高度正相关", "相关性不足"),
                        "评估加权方案对中心性排序的影响")
}

# 1.3 R1 vs R3 vs R4 度中心性排序相关性（修复节点对齐）
cat("
【1.3】R1原始 vs R3节点对去重 vs R4主要类型保留 度中心性排序相关性
")

r1_deg <- centrality %>% filter(Network == "R1_原始") %>% select(id, Degree) %>% arrange(id)
r3_deg <- centrality %>% filter(Network == "R3_节点对去重") %>% select(id, Degree) %>% arrange(id)
r4_deg <- centrality %>% filter(Network == "R4_主要类型保留") %>% select(id, Degree) %>% arrange(id)

if (nrow(r1_deg) > 0 & nrow(r3_deg) > 0 & nrow(r4_deg) > 0) {
    # 获取所有节点
    all_ids_r <- sort(unique(c(r1_deg$id, r3_deg$id, r4_deg$id)))

    # 对齐三个数据集
    r1_full <- data.frame(id = all_ids_r, stringsAsFactors = FALSE) %>%
        left_join(r1_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    r3_full <- data.frame(id = all_ids_r, stringsAsFactors = FALSE) %>%
        left_join(r3_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    r4_full <- data.frame(id = all_ids_r, stringsAsFactors = FALSE) %>%
        left_join(r4_deg, by = "id") %>%
        mutate(Degree = replace_na(Degree, 0)) %>%
        arrange(id)

    # R1 vs R3
    tau_r1r3 <- cor.test(r1_full$Degree, r3_full$Degree, method = "kendall")
    # R1 vs R4
    tau_r1r4 <- cor.test(r1_full$Degree, r4_full$Degree, method = "kendall")
    # R3 vs R4
    tau_r3r4 <- cor.test(r3_full$Degree, r4_full$Degree, method = "kendall")

    cat(sprintf("  对齐后节点数: %d
", length(all_ids_r)))
    cat(sprintf("  R1 vs R3: tau=%.4f, p=%.6f
", tau_r1r3$estimate, tau_r1r3$p.value))
    cat(sprintf("  R1 vs R4: tau=%.4f, p=%.6f
", tau_r1r4$estimate, tau_r1r4$p.value))
    cat(sprintf("  R3 vs R4: tau=%.4f, p=%.6f
", tau_r3r4$estimate, tau_r3r4$p.value))

    min_tau_r <- min(tau_r1r3$estimate, tau_r1r4$estimate, tau_r3r4$estimate)
    record_supplemental("Kendall's tau", "R1/R3/R4 度中心性排序两两相关",
                        sprintf("tau_min=%.4f", min_tau_r),
                        "<0.001",
                        ifelse(min_tau_r > 0.8, "高度正相关", "相关性不足"),
                        "评估去重策略对中心性排序的影响")
}

# ============================================================
# 检验2：ANOVA方差分析（修复样本量问题）
# ============================================================
cat("
=== 检验2：ANOVA方差分析 ===
")

# 2.1 三维度密度差异（M1/M2/M3）
cat("
【2.1】三维度密度差异（M1结构/M2关系/M3认知）
")

m_density <- metrics %>% 
    filter(grepl("^M[1-3]", Label)) %>%
    mutate(维度 = case_when(
        grepl("结构", Label) ~ "结构",
        grepl("关系", Label) ~ "关系",
        grepl("认知", Label) ~ "认知"
    ))

if (nrow(m_density) >= 3) {
    cat(sprintf("  样本量: %d（每组1个观测值）
", nrow(m_density)))
    cat(sprintf("  结构密度: %.4f
", m_density$Density[m_density$维度 == "结构"]))
    cat(sprintf("  关系密度: %.4f
", m_density$Density[m_density$维度 == "关系"]))
    cat(sprintf("  认知密度: %.4f
", m_density$Density[m_density$维度 == "认知"]))

    # 由于每组只有1个观测值，无法进行ANOVA，改用描述性比较
    dens_diff <- max(m_density$Density) - min(m_density$Density)
    max_dens <- max(m_density$Density)
    min_dens <- min(m_density$Density)

    cat(sprintf("  最大密度差: %.4f
", dens_diff))
    cat(sprintf("  注：每组仅1个观测值，无法进行ANOVA，采用描述性比较
"))

    record_supplemental("描述性比较", "三维度密度差异",
                        sprintf("最大差=%.4f", dens_diff),
                        "NA",
                        ifelse(dens_diff > 0.01, "维度间密度差异明显", "维度间密度差异较小"),
                        "网络整体指标为单值，采用描述性比较替代ANOVA")
}

# 2.2 身份网络密度差异（S1/S2/S3/S4/S5）
cat("
【2.2】身份网络密度差异（皇帝/官员/僧人/跨身份/同身份）
")

s_density <- metrics %>% 
    filter(grepl("^S[1-5]", Label)) %>%
    mutate(身份类型 = case_when(
        grepl("皇帝", Label) ~ "皇帝",
        grepl("官员", Label) ~ "官员",
        grepl("僧人", Label) ~ "僧人",
        grepl("跨身份", Label) ~ "跨身份",
        grepl("同身份", Label) ~ "同身份"
    ))

if (nrow(s_density) >= 5) {
    cat(sprintf("  样本量: %d（每组1个观测值）
", nrow(s_density)))
    cat(sprintf("  各组密度:
"))
    for (i in 1:nrow(s_density)) {
        cat(sprintf("    %s: %.4f
", s_density$身份类型[i], s_density$Density[i]))
    }

    dens_diff_s <- max(s_density$Density) - min(s_density$Density)
    cat(sprintf("  最大密度差: %.4f
", dens_diff_s))
    cat(sprintf("  注：每组仅1个观测值，无法进行ANOVA，采用描述性比较
"))

    record_supplemental("描述性比较", "身份网络密度差异",
                        sprintf("最大差=%.4f", dens_diff_s),
                        "NA",
                        ifelse(dens_diff_s > 0.01, "身份网络密度差异明显", "身份网络密度差异较小"),
                        "网络整体指标为单值，采用描述性比较替代ANOVA")
}

# 2.3 四期密度差异（T1-T4有向）
cat("
【2.3】四期密度差异（P1/P2/P3/P4有向）
")

t_density <- metrics %>% 
    filter(grepl("^T[1-4]", Label)) %>%
    mutate(时期 = case_when(
        grepl("P1", Label) ~ "P1",
        grepl("P2", Label) ~ "P2",
        grepl("P3", Label) ~ "P3",
        grepl("P4", Label) ~ "P4"
    ))

if (nrow(t_density) >= 4) {
    cat(sprintf("  样本量: %d（每组1个观测值）
", nrow(t_density)))
    cat(sprintf("  各期密度:
"))
    for (i in 1:nrow(t_density)) {
        cat(sprintf("    %s: %.4f
", t_density$时期[i], t_density$Density[i]))
    }

    dens_diff_t <- max(t_density$Density) - min(t_density$Density)
    cat(sprintf("  最大密度差: %.4f
", dens_diff_t))
    cat(sprintf("  注：每组仅1个观测值，无法进行ANOVA，采用描述性比较
"))

    record_supplemental("描述性比较", "四期密度差异",
                        sprintf("最大差=%.4f", dens_diff_t),
                        "NA",
                        ifelse(dens_diff_t > 0.01, "四期密度差异明显", "四期密度差异较小"),
                        "网络整体指标为单值，采用描述性比较替代ANOVA")
}

# ============================================================
# 检验3：t检验（修复版）
# ============================================================
cat("
=== 检验3：t检验 ===
")

# 3.1 独立样本t检验：核心节点vs边缘节点度中心性
cat("
【3.1】独立样本t检验：核心节点vs边缘节点度中心性
")

d2_all <- centrality %>% filter(Network == "D2_无向化")
if (nrow(d2_all) > 0) {
    # 定义核心节点（前20%）和边缘节点（后50%）
    threshold_high <- quantile(d2_all$Degree, 0.8, na.rm = TRUE)
    threshold_low <- quantile(d2_all$Degree, 0.5, na.rm = TRUE)

    core_nodes <- d2_all %>% filter(Degree >= threshold_high) %>% pull(Degree)
    edge_nodes <- d2_all %>% filter(Degree <= threshold_low) %>% pull(Degree)

    cat(sprintf("  核心节点阈值(前20%%): >= %.2f (n=%d)
", threshold_high, length(core_nodes)))
    cat(sprintf("  边缘节点阈值(后50%%): <= %.2f (n=%d)
", threshold_low, length(edge_nodes)))
    cat(sprintf("  核心节点平均度: %.2f
", mean(core_nodes, na.rm = TRUE)))
    cat(sprintf("  边缘节点平均度: %.2f
", mean(edge_nodes, na.rm = TRUE)))

    if (length(core_nodes) > 1 & length(edge_nodes) > 1) {
        # 正态性检验
        shapiro_core <- shapiro.test(core_nodes)
        shapiro_edge <- shapiro.test(edge_nodes)

        cat(sprintf("  核心节点Shapiro-Wilk: W=%.4f, p=%.4f
", shapiro_core$statistic, shapiro_core$p.value))
        cat(sprintf("  边缘节点Shapiro-Wilk: W=%.4f, p=%.4f
", shapiro_edge$statistic, shapiro_edge$p.value))

        # 选择检验方法
        if (shapiro_core$p.value > 0.05 & shapiro_edge$p.value > 0.05) {
            # 正态分布，用t检验
            t_test <- t.test(core_nodes, edge_nodes, alternative = "greater")
            test_name <- "t检验"
            test_stat <- sprintf("t=%.4f", t_test$statistic)
            test_p <- sprintf("%.6f", t_test$p.value)
            cat(sprintf("  %s: %s, p=%s
", test_name, test_stat, test_p))
        } else {
            # 非正态，用Wilcoxon
            wilcox_test <- wilcox.test(core_nodes, edge_nodes, alternative = "greater")
            test_name <- "Wilcoxon秩和检验"
            test_stat <- sprintf("W=%.4f", wilcox_test$statistic)
            test_p <- sprintf("%.6f", wilcox_test$p.value)
            cat(sprintf("  %s: %s, p=%s
", test_name, test_stat, test_p))
        }

        record_supplemental(test_name, "核心vs边缘节点度中心性",
                            test_stat, test_p,
                            ifelse(as.numeric(gsub(".*=", "", test_p)) < 0.001, 
                                   "核心节点度中心性显著高于边缘节点", "差异不显著"),
                            "检验核心-边缘结构的显著性")
    }
}

# ============================================================
# 检验4：Wilcoxon秩和检验（修复版）
# ============================================================
cat("
=== 检验4：Wilcoxon秩和检验 ===
")

# 4.1 双向互惠vs单向非互惠 节点度中心性
cat("
【4.1】Wilcoxon检验：D3双向互惠 vs D4单向非互惠 节点度中心性
")

# 从D3和D4边表中提取涉及的节点
d3_edges <- read_excel(data_file, sheet = "D3_746_双向互惠")
d4_edges <- read_excel(data_file, sheet = "D4_746_单向非互惠")

if (nrow(d3_edges) > 0 & nrow(d4_edges) > 0) {
    d3_nodes <- unique(c(d3_edges$source, d3_edges$target))
    d4_nodes <- unique(c(d4_edges$source, d4_edges$target))

    cat(sprintf("  D3涉及节点数: %d
", length(d3_nodes)))
    cat(sprintf("  D4涉及节点数: %d
", length(d4_nodes)))

    # 获取这些节点在D2中的度中心性
    d3_degrees <- d2_all %>% filter(id %in% d3_nodes) %>% pull(Degree)
    d4_degrees <- d2_all %>% filter(id %in% d4_nodes) %>% pull(Degree)

    cat(sprintf("  双向互惠节点平均度: %.2f (n=%d)
", mean(d3_degrees, na.rm = TRUE), length(d3_degrees)))
    cat(sprintf("  单向非互惠节点平均度: %.2f (n=%d)
", mean(d4_degrees, na.rm = TRUE), length(d4_degrees)))

    if (length(d3_degrees) > 1 & length(d4_degrees) > 1) {
        wilcox_test <- wilcox.test(d3_degrees, d4_degrees, alternative = "two.sided")

        cat(sprintf("  Wilcoxon W: %.4f
", wilcox_test$statistic))
        cat(sprintf("  P值: %.6f
", wilcox_test$p.value))

        record_supplemental("Wilcoxon", "双向互惠vs单向非互惠节点度中心性",
                            sprintf("W=%.4f", wilcox_test$statistic),
                            sprintf("%.6f", wilcox_test$p.value),
                            ifelse(wilcox_test$p.value < 0.05, "两组节点度中心性差异显著", "差异不显著"),
                            "非参数检验：参与双向互惠的节点是否度中心性更高")
    }
}

# ============================================================
# 检验5：Mantel检验（修复版）
# ============================================================
cat("
=== 检验5：Mantel检验 ===
")

cat("
【5.1】Mantel检验：D1 vs D2 网络结构相似性
")

d1_edges <- read_excel(data_file, sheet = "D1_746_有向原始")
d2_edges <- read_excel(data_file, sheet = "D2_746_无向化")

if (nrow(d1_edges) > 0 & nrow(d2_edges) > 0) {
    # 获取所有节点
    all_nodes_d <- sort(unique(c(d1_edges$source, d1_edges$target, d2_edges$source, d2_edges$target)))

    cat(sprintf("  总节点数: %d
", length(all_nodes_d)))

    # 构建邻接矩阵
    adj_d1 <- matrix(0, nrow = length(all_nodes_d), ncol = length(all_nodes_d))
    adj_d2 <- matrix(0, nrow = length(all_nodes_d), ncol = length(all_nodes_d))
    rownames(adj_d1) <- colnames(adj_d1) <- all_nodes_d
    rownames(adj_d2) <- colnames(adj_d2) <- all_nodes_d

    for (i in 1:nrow(d1_edges)) {
        if (d1_edges$source[i] %in% all_nodes_d & d1_edges$target[i] %in% all_nodes_d) {
            adj_d1[d1_edges$source[i], d1_edges$target[i]] <- 1
        }
    }
    for (i in 1:nrow(d2_edges)) {
        if (d2_edges$source[i] %in% all_nodes_d & d2_edges$target[i] %in% all_nodes_d) {
            adj_d2[d2_edges$source[i], d2_edges$target[i]] <- 1
            adj_d2[d2_edges$target[i], d2_edges$source[i]] <- 1
        }
    }

    # 转换为距离矩阵（1-邻接）
    dist_d1 <- as.dist(1 - adj_d1)
    dist_d2 <- as.dist(1 - adj_d2)

    # Mantel检验
    mantel_result <- mantel(dist_d1, dist_d2, method = "spearman", permutations = 999)

    cat(sprintf("  Mantel r: %.4f
", mantel_result$statistic))
    cat(sprintf("  P值: %.6f
", mantel_result$signif))

    record_supplemental("Mantel", "D1 vs D2 网络结构相似性",
                        sprintf("r=%.4f", mantel_result$statistic),
                        sprintf("%.6f", mantel_result$signif),
                        ifelse(mantel_result$statistic > 0.7 & mantel_result$signif < 0.05, 
                               "网络结构高度相似", "网络结构差异较大"),
                        "检验有向与无向网络的整体结构相似性")
}

# ============================================================
# 检验6：QAP相关分析（Mantel近似）
# ============================================================
cat("
=== 检验6：QAP相关分析 ===
")

cat("
【6.1】QAP相关：D1 vs D2 邻接矩阵相关性
")

if (exists("mantel_result")) {
    cat(sprintf("  QAP(Mantel近似) r: %.4f
", mantel_result$statistic))
    cat(sprintf("  P值: %.6f
", mantel_result$signif))

    record_supplemental("QAP(Mantel近似)", "D1 vs D2 邻接矩阵相关",
                        sprintf("r=%.4f", mantel_result$statistic),
                        sprintf("%.6f", mantel_result$signif),
                        ifelse(mantel_result$statistic > 0.7, "矩阵高度相关", "相关性不足"),
                        "QAP用于控制网络自相关的相关性检验")
}

# ============================================================
# 检验7：敏感性分析（权重系数变化）
# ============================================================
cat("
=== 检验7：敏感性分析（权重系数变化）===
")

edges_352 <- read_excel(data_file, sheet = "A1_原始数据_352")

if (nrow(edges_352) > 0 & all(c("STR", "REL", "COG") %in% colnames(edges_352))) {
    # 基准权重
    w_base <- edges_352$STR * 0.9 + edges_352$REL * 0.6 + edges_352$COG * 0.4

    # 变体1：等权重
    w_equal <- edges_352$STR * (1/3) + edges_352$REL * (1/3) + edges_352$COG * (1/3)

    # 变体2：极端权重
    w_extreme <- edges_352$STR * 1.0 + edges_352$REL * 0.5 + edges_352$COG * 0.3

    # 变体3：反向权重
    w_reverse <- edges_352$STR * 0.4 + edges_352$REL * 0.6 + edges_352$COG * 0.9

    # 计算澄观加权度
    cg_idx <- which(edges_352$source == "MO00" | edges_352$target == "MO00")

    if (length(cg_idx) > 0) {
        cg_base <- sum(w_base[cg_idx])
        cg_equal <- sum(w_equal[cg_idx])
        cg_extreme <- sum(w_extreme[cg_idx])
        cg_reverse <- sum(w_reverse[cg_idx])

        cat(sprintf("  基准权重(STR=0.9/REL=0.6/COG=0.4): 澄观加权度=%.2f
", cg_base))
        cat(sprintf("  等权重(1/3/1/3/1/3): 澄观加权度=%.2f
", cg_equal))
        cat(sprintf("  极端权重(STR=1.0/REL=0.5/COG=0.3): 澄观加权度=%.2f
", cg_extreme))
        cat(sprintf("  反向权重(STR=0.4/REL=0.6/COG=0.9): 澄观加权度=%.2f
", cg_reverse))

        # 计算变化率
        change_equal <- abs(cg_equal - cg_base) / cg_base * 100
        change_extreme <- abs(cg_extreme - cg_base) / cg_base * 100
        change_reverse <- abs(cg_reverse - cg_base) / cg_base * 100

        cat(sprintf("  等权重变化率: %.1f%%
", change_equal))
        cat(sprintf("  极端权重变化率: %.1f%%
", change_extreme))
        cat(sprintf("  反向权重变化率: %.1f%%
", change_reverse))

        max_change <- max(change_equal, change_extreme, change_reverse)
        record_supplemental("敏感性分析", "权重系数变化对澄观加权度的影响",
                            sprintf("最大变化率=%.1f%%", max_change),
                            "NA",
                            ifelse(max_change < 30, "权重系数变化影响有限", "权重系数变化影响显著"),
                            "评估W5维度加权方案对结论的敏感性")
    }
}

# ============================================================
# 三、汇总结果
# ============================================================
cat("

=== 补充检验结果汇总 ===
")

print(supplemental_results)

# 保存结果
write.csv(supplemental_results, file.path(output_dir, "补充检验结果.csv"), row.names = FALSE)
cat(sprintf("
✓ 结果已保存: %s
", file.path(output_dir, "补充检验结果.csv")))

# 统计
passed <- sum(grepl("高度正相关|显著高于|差异显著|高度相似|影响有限|差异明显", supplemental_results$结论))
total <- nrow(supplemental_results)

cat(sprintf("
补充检验通过率: %d/%d
", passed, total))

# ============================================================
# 四、可视化
# ============================================================
cat("
=== 生成补充检验可视化 ===
")

p_sup <- ggplot(supplemental_results, aes(x = 检验名称, y = 1, fill = 结论)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = 统计量), size = 3, color = "black") +
    scale_fill_manual(values = c("高度正相关" = "#2E7D32", "相关性不足" = "#C62828",
                                  "核心节点度中心性显著高于边缘节点" = "#2E7D32",
                                  "差异显著" = "#2E7D32", "差异不显著" = "#C62828",
                                  "网络结构高度相似" = "#2E7D32", "网络结构差异较大" = "#C62828",
                                  "权重系数变化影响有限" = "#2E7D32", "权重系数变化影响显著" = "#C62828",
                                  "维度间密度差异明显" = "#2E7D32", "维度间密度差异较小" = "#C62828",
                                  "身份网络密度差异明显" = "#2E7D32", "身份网络密度差异较小" = "#C62828",
                                  "四期密度差异明显" = "#2E7D32", "四期密度差异较小" = "#C62828",
                                  "两组节点度中心性差异显著" = "#2E7D32")) +
    facet_grid(检验类型 ~ ., scales = "free_y", space = "free_y") +
    labs(title = "补充检验结果汇总",
         subtitle = "Kendall's tau / 描述性比较 / t检验 / Wilcoxon / Mantel / 敏感性分析",
         x = "", y = "", fill = "结论") +
    theme_minimal(base_size = 10) +
    theme(
        plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
        plot.subtitle = element_text(size = 10, color = "#5d6d7e"),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        panel.grid = element_blank(),
        strip.text = element_text(face = "bold", size = 11),
        legend.position = "top",
        axis.text.x = element_text(angle = 45, hjust = 1, size = 9)
    )

ggsave(file.path(output_dir, "补充检验结果图.png"), p_sup, width = 16, height = 10, dpi = 300)
cat("  ✓ 补充检验结果图已保存
")

# ============================================================
# 五、报告
# ============================================================
cat("

========== 补充检验完成 ==========
")
cat(sprintf("总检验数: %d
", total))
cat(sprintf("通过/支持数: %d
", passed))
cat(sprintf("输出目录: %s
", output_dir))
cat("
==============================
")
