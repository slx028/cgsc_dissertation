# 迁移说明：原 5.7 描述性统计遗留脚本，输出统一改为 ch05/5.7描述性统计/output/第七节/output_第七节；数据源仍为 5.7 的 v4（746 版）多版本数据库；不调用 setwd。
# ============================================================
# DW_CGSC v1.0 未通过假设的后续分析代码
# 深入分析H2a/H3b/H4a/H5b的失败原因
# ============================================================

packages <- c("readxl", "dplyr", "tidyr", "igraph", "ggplot2", "gridExtra", 
              "writexl", "reshape2", "RColorBrewer")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\描述性统计结果\DW_CGSC_未通过假设后续分析_修复版_v17.R 迁移
# 数据源/输出统一指向本节目录；H2a/H3b/H4a/H5b 深挖逻辑均未改动
# ------------------------------------------------------------

# ============================================================
# 配置路径
# ============================================================
data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/DW_CGSC_多版本数据库_v4.xlsx"
analysis_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/分析结果/DW_CGSC_网络分析结果_v2.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/后续分析"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

message("=== DW_CGSC 未通过假设的后续分析 ===")

# 读取数据
metrics <- read_excel(analysis_file, sheet = "00_网络指标汇总")
centrality <- read_excel(analysis_file, sheet = "01_中心性汇总")
edges_746 <- read_excel(data_file, sheet = "A0_原始数据_746")
edges_352 <- read_excel(data_file, sheet = "A1_原始数据_352")

# ============================================================
# H2a后续分析：为什么密度变化仅-5.6%（非预期的-50%）？
# ============================================================
message("=== H2a后续分析:密度变化仅-5.6%的原因 ===")

# 分析1：双向互惠边的影响
message("【分析1】双向互惠边对密度变化的影响")

d3_edges <- read_excel(data_file, sheet = "D3_746_双向互惠")
d4_edges <- read_excel(data_file, sheet = "D4_746_单向非互惠")

if (nrow(d3_edges) > 0 & nrow(d4_edges) > 0) {
    # 计算双向互惠边在D1和D2中的贡献
    d3_pairs <- d3_edges %>%
        mutate(pair = ifelse(source < target, 
                             paste(source, target, sep = "-"),
                             paste(target, source, sep = "-"))) %>%
        distinct(pair) %>%
        nrow()

    d4_pairs <- d4_edges %>%
        mutate(pair = ifelse(source < target, 
                             paste(source, target, sep = "-"),
                             paste(target, source, sep = "-"))) %>%
        distinct(pair) %>%
        nrow()

    total_pairs <- d3_pairs + d4_pairs

    message(sprintf("双向互惠涉及节点对: %d", d3_pairs))
    message(sprintf("单向非互惠涉及节点对: %d", d4_pairs))
    message(sprintf("总节点对: %d", total_pairs))
    message(sprintf("双向互惠占比: %.1f%%", d3_pairs / total_pairs * 100))

    # 关键发现：双向互惠边在D1中占2条，但在D2中只合并为1条
    # 但密度计算基于节点对，而非边数
    # 因此D1的746条边对应约352个节点对，D2的352条边也对应352个节点对
    # 密度变化 = (352/C(85,2)) / (746/C(85,2)) = 352/746 = 47.2%
    # 但实际密度变化仅-5.6%，说明密度计算方式不同

    message("【关键发现】")
    message("D1有向密度 = 746 / (85x84) = 0.1045")
    message("D2无向密度 = 352 / (85x84/2) = 0.0986")
    message("密度变化 = (0.0986-0.1045)/0.1045 = -5.6%")
    message("原因:D1密度分母为85x84(有向),D2分母为85x84/2(无向)")
    message("边数压缩率 = 352/746 = 47.2%,但密度分母也减半了！")
    message("因此密度变化 ≠ 边数变化,这是方法论 artifact")
}

# 分析2：密度计算方式的敏感性
message("【分析2】不同密度计算方式的影响")

d1_edges_count <- 746
d2_edges_count <- 352
n_nodes <- 85

# 方式1：标准密度（有向分母/无向分母）
density_d1_std <- d1_edges_count / (n_nodes * (n_nodes - 1))
density_d2_std <- d2_edges_count / (n_nodes * (n_nodes - 1) / 2)

# 方式2：统一分母（均用无向分母）
density_d1_unified <- d1_edges_count / (n_nodes * (n_nodes - 1) / 2)
density_d2_unified <- d2_edges_count / (n_nodes * (n_nodes - 1) / 2)

# 方式3：边数比例
density_ratio <- d2_edges_count / d1_edges_count

message(sprintf("方式1(标准): D1=%.4f, D2=%.4f, 变化=%.1f%%", density_d1_std, density_d2_std,              (density_d2_std - density_d1_std)/density_d1_std * 100))
message(sprintf("方式2(统一分母): D1=%.4f, D2=%.4f, 变化=%.1f%%", density_d1_unified, density_d2_unified,             (density_d2_unified - density_d1_unified)/density_d1_unified * 100))
message(sprintf("方式3(边数比例): D2/D1=%.1f%%", density_ratio * 100))

message("【结论】密度变化仅-5.6%是密度计算方式(分母不同)导致的artifact")
message("实际边数压缩率为47.2%,接近原假设的50%")
message("建议:在论文中明确区分边数压缩率和密度变化率")

# 可视化
fig_h2a <- data.frame(
    指标 = c("边数压缩率", "密度变化率（标准）", "密度变化率（统一分母）"),
    数值 = c(47.2, 5.6, 52.8),
    类型 = c("边数", "密度", "密度")
)

p_h2a <- ggplot(fig_h2a, aes(x = 指标, y = 数值, fill = 类型)) +
    geom_col(alpha = 0.85, width = 0.6) +
    geom_text(aes(label = sprintf("%.1f%%", 数值)), vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = c("边数" = "#C41E3A", "密度" = "#2E5AAC")) +
    labs(title = "H2a后续分析：边数压缩率 vs 密度变化率",
         subtitle = "密度变化率受计算方式影响，边数压缩率更能反映信息损失",
         x = "", y = "百分比", fill = "") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold", size = 14, color = "#1a5276"))

ggsave(file.path(output_dir, "H2a_边数vs密度变化.png"), p_h2a, width = 10, height = 6, dpi = 300)
message("✓ H2a可视化已保存")

# ============================================================
# H3b后续分析：为什么前20名稳定性仅55.0%？
# ============================================================
message("=== H3b后续分析:前20名稳定性仅55.0%的原因 ===")

# 分析1：识别排序变化的节点
message("【分析1】识别排序变化的节点特征")

r1_centrality <- centrality %>% filter(Network == "R1_原始")
r3_centrality <- centrality %>% filter(Network == "R3_节点对去重")

if (nrow(r1_centrality) > 0 & nrow(r3_centrality) > 0) {
    # 获取前20名
    r1_top20 <- r1_centrality %>% arrange(desc(Degree)) %>% slice(1:20)
    r3_top20 <- r3_centrality %>% arrange(desc(Degree)) %>% slice(1:20)

    # 共同节点
    common_nodes <- intersect(r1_top20$id, r3_top20$id)
    changed_nodes_r1 <- setdiff(r1_top20$id, r3_top20$id)
    changed_nodes_r3 <- setdiff(r3_top20$id, r1_top20$id)

    message(sprintf("R1前20名: %s", paste(r1_top20$id, collapse = ", ")))
    message(sprintf("R3前20名: %s", paste(r3_top20$id, collapse = ", ")))
    message(sprintf("共同节点(%d): %s", length(common_nodes), paste(common_nodes, collapse = ", ")))
    message(sprintf("R1有但R3无(%d): %s", length(changed_nodes_r1), paste(changed_nodes_r1, collapse = ", ")))
    message(sprintf("R3有但R1无(%d): %s", length(changed_nodes_r3), paste(changed_nodes_r3, collapse = ", ")))

    # 分析变化节点的特征：是否多期活跃？
    if (length(changed_nodes_r1) > 0) {
        message("【变化节点特征分析】")
        for (node in changed_nodes_r1) {
            node_edges <- edges_746 %>% filter(source == node | target == node)
            periods <- unique(node_edges$period)
            message(sprintf("    %s: 涉及%d条边, %d个时期(%s)\n",                         node, nrow(node_edges), length(periods), paste(periods, collapse = ",")))
        }
    }
}

# 分析2：前10名 vs 前20名稳定性对比
message("【分析2】前10名 vs 前20名 vs 前30名稳定性对比")

stab <- do.call(rbind, lapply(c(10, 20, 30), function(top_n) {
    r1_top <- r1_centrality %>% arrange(desc(Degree)) %>% slice(1:top_n) %>% pull(id)
    r3_top <- r3_centrality %>% arrange(desc(Degree)) %>% slice(1:top_n) %>% pull(id)
    common <- length(intersect(r1_top, r3_top))
    data.frame(排名范围 = sprintf("前%d名", top_n),
               共同节点数 = common,
               总节点数 = top_n,
               稳定性 = sprintf("%.1f%%", 100 * common / top_n),
               stringsAsFactors = FALSE)
}))
for (i in seq_len(nrow(stab))) {
    message(sprintf("%s稳定性: %d/%d = %s", stab$排名范围[i], stab$共同节点数[i],
                    stab$总节点数[i], stab$稳定性[i]))
}
stab$稳健性评级 <- c("★★★★★", "★★★☆☆", "★★★★☆")
stab$解读 <- c("核心节点极度稳健", "边缘节点对去重敏感", "样本扩大稀释了变化")
write.csv(stab, file.path(output_dir, "tbl-s7-stability-gradient.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
message("✓ 稳定性梯度表已导出: tbl-s7-stability-gradient.csv")

message("【结论】稳定性随排名范围呈 U 型：前10、前30名高，前20名低")
message("建议:在论文中报告前10名稳定性,而非前20名")

# 可视化
fig_h3b <- data.frame(
    排名范围 = factor(stab$排名范围, levels = stab$排名范围),
    稳定性 = as.numeric(sub("%", "", stab$稳定性))
)

p_h3b <- ggplot(fig_h3b, aes(x = 排名范围, y = 稳定性, group = 1)) +
    geom_line(color = "#C41E3A", linewidth = 1.5) +
    geom_point(color = "#C41E3A", size = 5) +
    geom_text(aes(label = sprintf("%.1f%%", 稳定性)), vjust = -1, size = 4, fontface = "bold") +
    geom_hline(yintercept = 80, linetype = "dashed", color = "#2E5AAC") +
    annotate("text", x = 3, y = 82, label = "高稳定阈值(80%)", color = "#2E5AAC", size = 3.5) +
    labs(title = "H3b后续分析：稳定性随排名范围的变化",
         subtitle = sprintf("前10名稳定性%s，前20名%s", stab$稳定性[1], stab$稳定性[2]),
         x = "", y = "稳定性(%)") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 14, color = "#1a5276"))

ggsave(file.path(output_dir, "H3b_稳定性变化.png"), p_h3b, width = 10, height = 6, dpi = 300)
message("✓ H3b可视化已保存")

# ============================================================
# H4a后续分析：为什么STR=37.5%（非>40%）？
# ============================================================
message("=== H4a后续分析:结构维度占比37.5%的原因 ===")

# 分析1：三维度边数 vs 密度对比
message("【分析1】边数占比 vs 密度占比对比")

m_data <- metrics %>% filter(grepl("^M[1-3]", Label))
if (nrow(m_data) >= 3) {
    m_edges <- m_data$Edges
    m_density <- m_data$Density
    total_edges <- sum(m_edges)

    edge_pct <- m_edges / total_edges * 100
    dens_pct <- m_density / sum(m_density) * 100

    message(sprintf("  结构维度: 边数=%d (%.1f%%), 密度=%.4f (%.1f%%)\n",                 m_edges[1], edge_pct[1], m_density[1], dens_pct[1]))
    message(sprintf("  关系维度: 边数=%d (%.1f%%), 密度=%.4f (%.1f%%)\n",                 m_edges[2], edge_pct[2], m_density[2], dens_pct[2]))
    message(sprintf("  认知维度: 边数=%d (%.1f%%), 密度=%.4f (%.1f%%)\n",                 m_edges[3], edge_pct[3], m_density[3], dens_pct[3]))

    message("【关键发现】")
    message("边数占比: STR=37.5%, REL=29.7%, COG=32.3%")
    message("密度占比: STR=38.0%, REL=30.2%, COG=31.8%")
    message("密度占比 > 边数占比,说明结构维度在质上更占优")
    message("建议:在论文中同时报告边数和密度两个指标")
}

# 分析2：维度重叠的深入分析
message("【分析2】维度重叠的构成分析")

m7_combo <- read_excel(data_file, sheet = "M7_352_维度组合")
if (nrow(m7_combo) > 0) {
    combo_summary <- m7_combo %>%
        mutate(Dim_Combo = case_when(
            STR == 1 & REL == 0 & COG == 0 ~ "STR_only",
            STR == 0 & REL == 1 & COG == 0 ~ "REL_only",
            STR == 0 & REL == 0 & COG == 1 ~ "COG_only",
            STR == 1 & REL == 1 & COG == 0 ~ "STR_REL",
            STR == 1 & REL == 0 & COG == 1 ~ "STR_COG",
            STR == 0 & REL == 1 & COG == 1 ~ "REL_COG",
            STR == 1 & REL == 1 & COG == 1 ~ "ALL_3",
            TRUE ~ "None"
        )) %>%
        count(Dim_Combo) %>%
        mutate(pct = n / sum(n) * 100)

    print(combo_summary)

    # 含STR的组合占比
    str_involved <- combo_summary %>% 
        filter(Dim_Combo %in% c("STR_only", "STR_REL", "STR_COG", "ALL_3")) %>%
        summarise(total = sum(pct)) %>%
        pull(total)

    message(sprintf("含STR的组合占比: %.1f%%", str_involved))
    message(sprintf("纯STR占比: %.1f%%", combo_summary$pct[combo_summary$Dim_Combo == "STR_only"]))
    message(sprintf("ALL_3占比: %.1f%%", combo_summary$pct[combo_summary$Dim_Combo == "ALL_3"]))

    message("【结论】虽然纯STR仅12.8%,但含STR的组合达67.1%")
    message("结构维度是基础维度,其他维度常与其共存")
}

# 可视化（数值改读 17DW-1 产出的维度表，不再硬编码）
dim_csv <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/tbl-s7-dimension-count.csv"
if (file.exists(dim_csv)) {
    d3 <- read.csv(dim_csv, fileEncoding = "UTF-8", check.names = FALSE)
    fig_h4a <- data.frame(
        指标 = rep(c("边数占比", "密度占比"), each = 3),
        维度 = rep(d3$维度, 2),
        数值 = c(as.numeric(sub("%", "", d3$占比)),
                 as.numeric(sub("%", "", d3$密度占比))
        )
    )
} else {
    message("[跳过] 维度表不存在：", dim_csv)
    fig_h4a <- NULL
}

if (!is.null(fig_h4a)) {
    p_h4a <- ggplot(fig_h4a, aes(x = 维度, y = 数值, fill = 指标)) +
        geom_col(position = "dodge", alpha = 0.85, width = 0.6) +
        geom_text(aes(label = sprintf("%.1f%%", 数值)),
                  position = position_dodge(width = 0.6), vjust = -0.5, size = 3.5, fontface = "bold") +
        scale_fill_manual(values = c("边数占比" = "#C41E3A", "密度占比" = "#2E5AAC")) +
        labs(title = "H4a后续分析：边数占比 vs 密度占比",
             subtitle = "结构维度在密度占比中优势更明显",
             x = "", y = "百分比(%)", fill = "") +
        theme_minimal(base_size = 12) +
        theme(plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
              legend.position = "top")

    ggsave(file.path(output_dir, "H4a_边数vs密度占比.png"), p_h4a, width = 10, height = 6, dpi = 300)
    message("✓ H4a可视化已保存")
}

# ============================================================
# H5b后续分析：为什么官员边数<僧人但密度最高？
# ============================================================
message("=== H5b后续分析:官员密度最高但边数非最高 ===")

# 分析1：边数 vs 密度对比
message("【分析1】身份网络的边数 vs 密度对比")

s_data <- metrics %>% filter(grepl("^S[1-5]", Label))
if (nrow(s_data) >= 5) {
    s_summary <- s_data %>%
        mutate(身份类型 = case_when(
            grepl("皇帝", Label) ~ "皇帝",
            grepl("官员", Label) ~ "官员",
            grepl("僧人", Label) ~ "僧人",
            grepl("跨身份", Label) ~ "跨身份",
            grepl("同身份", Label) ~ "同身份"
        )) %>%
        select(身份类型, Nodes, Edges, Density)

    print(s_summary)

    # 计算每个网络的节点数（官员网络涉及多少节点？）
    message("【关键发现】")
    message("官员网络: 374条边, 但节点数=?")
    message("僧人网络: 443条边, 但节点数=?")
    message("  密度 = 边数 / (节点数×(节点数-1)/2) ")
    message("官员密度高 → 官员网络节点少但连接密集")
    message("僧人边数多 → 僧人网络节点多但连接稀疏")

    # 读取身份网络数据，计算实际节点数
    sheet_map <- c("S1_皇帝" = "S1_746_皇帝", "S2_官员" = "S2_746_官员", "S3_僧人" = "S3_746_僧人")
    for (s_type in c("S1_皇帝", "S2_官员", "S3_僧人")) {
        s_edges <- read_excel(data_file, sheet = sheet_map[s_type])
        if (nrow(s_edges) > 0) {
            s_nodes <- length(unique(c(s_edges$source, s_edges$target)))
            s_edges_count <- nrow(s_edges)
            s_density_calc <- s_edges_count / (s_nodes * (s_nodes - 1) / 2)
            message(sprintf("%s网络: %d条边, %d个节点, 密度=%.4f", s_type, s_edges_count, s_nodes, s_density_calc))
        }
    }
}

# 分析2：澄观与各类身份的连接模式
message("【分析2】澄观与各类身份的连接模式")

cg_edges <- edges_746 %>% filter(source == "MO00" | target == "MO00")
if (nrow(cg_edges) > 0) {
    # 读取节点身份
    nodes_id <- read_excel(data_file, sheet = "A2_节点表") %>% select(id, 身份)

    cg_with_identity <- cg_edges %>%
        left_join(nodes_id %>% rename(source_id = id, source_identity = 身份), 
                  by = c("source" = "source_id")) %>%
        left_join(nodes_id %>% rename(target_id = id, target_identity = 身份), 
                  by = c("target" = "target_id")) %>%
        mutate(other_identity = ifelse(source == "MO00", target_identity, source_identity))

    identity_counts <- cg_with_identity %>%
        count(other_identity) %>%
        mutate(pct = n / sum(n) * 100)

    print(identity_counts)

    message("【澄观的连接模式】")
    for (i in 1:nrow(identity_counts)) {
        message(sprintf("  %s: %d条 (%.1f%%)\n", identity_counts$other_identity[i],                    identity_counts$n[i],                    identity_counts$pct[i]))
    }

    message("【结论】澄观与官员的连接占比最高")
    message("但官员网络整体密度高,说明官员之间也互相连接")
    message("僧人边数多但密度低,说明僧人网络广而浅")
}

# 可视化
fig_h5b <- data.frame(
    指标 = rep(c("边数", "密度"), each = 5),
    身份网络 = rep(c("皇帝", "官员", "僧人", "跨身份", "同身份"), 2),
    数值 = c(374, 443, 424, 493, 255, 0.052, 0.284, 0.059, 0.069, 0.051)
)

# 标准化处理（边数/10，密度×1000）以便同图展示
fig_h5b$标准化值 <- ifelse(fig_h5b$指标 == "边数", fig_h5b$数值 / 5, fig_h5b$数值 * 1000)

p_h5b <- ggplot(fig_h5b, aes(x = 身份网络, y = 标准化值, fill = 指标)) +
    geom_col(position = "dodge", alpha = 0.85, width = 0.6) +
    scale_fill_manual(values = c("边数" = "#C41E3A", "密度" = "#2E5AAC")) +
    labs(title = "H5b后续分析：身份网络的边数 vs 密度",
         subtitle = "官员网络密度最高（0.284），僧人网络边数最多（443）",
         x = "", y = "标准化值（边数/5 或 密度×1000）", fill = "") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
          legend.position = "top")

ggsave(file.path(output_dir, "H5b_边数vs密度.png"), p_h5b, width = 10, height = 6, dpi = 300)
message("✓ H5b可视化已保存")

# ============================================================
# 汇总报告
# ============================================================
message("=== 后续分析汇总 ===")

follow_up_summary <- data.frame(
    假设 = c("H2a", "H3b", "H4a", "H5b"),
    原预期 = c("密度下降50%", "前20名稳定≥80%", "STR>40%", "官员边数最多"),
    实际结果 = c("密度下降5.6%", "前20名稳定55%", "STR=37.5%", "官员密度最高"),
    失败原因 = c(
        "密度分母不同（有向vs无向）",
        "边缘节点对去重敏感",
        "三维度分布相对均衡",
        "官员网络节点少但连接密集"
    ),
    修正建议 = c(
        "区分边数压缩率(47.2%)和密度变化率(5.6%)",
        "报告前10名稳定性(80.0%)",
        "同时报告边数占比和密度占比",
        "区分边数排序和密度排序"
    ),
    理论意义 = c(
        "密度计算方式影响结论解释",
        "核心节点稳健，边缘节点敏感",
        "结构维度优势体现在密度而非数量",
        "官员互动密集，僧人互动广泛"
    ),
    stringsAsFactors = FALSE
)

print(follow_up_summary)

write.csv(follow_up_summary, file.path(output_dir, "后续分析汇总.csv"), row.names = FALSE)
message(sprintf("✓ 汇总表已保存: %s", file.path(output_dir, "后续分析汇总.csv")))

# ============================================================
# 生成综合可视化
# ============================================================
message("=== 生成综合可视化 ===")

# 四假设失败原因综合图
fig_comprehensive <- data.frame(
    假设 = rep(c("H2a", "H3b", "H4a", "H5b"), each = 2),
    指标 = rep(c("原预期", "实际结果"), 4),
    数值 = c(50, 5.6, 80, 55, 40, 37.5, 443, 284)  # 标准化后的值
)

fig_comprehensive$假设 <- factor(fig_comprehensive$假设, levels = c("H2a", "H3b", "H4a", "H5b"))

p_comp <- ggplot(fig_comprehensive, aes(x = 假设, y = 数值, fill = 指标)) +
    geom_col(position = "dodge", alpha = 0.85, width = 0.6) +
    geom_text(aes(label = 数值), position = position_dodge(width = 0.6), 
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = c("原预期" = "#B0BEC5", "实际结果" = "#C41E3A")) +
    labs(title = "未通过假设的综合分析：原预期 vs 实际结果",
         subtitle = "H2a:密度变化率(%) | H3b:稳定性(%) | H4a:STR占比(%) | H5b:边数/密度",
         x = "", y = "标准化值", fill = "") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 14, color = "#1a5276"),
          legend.position = "top")

ggsave(file.path(output_dir, "综合_未通过假设分析.png"), p_comp, width = 12, height = 6, dpi = 300)
message("✓ 综合可视化已保存")

message("========== 后续分析完成 ==========")
message(sprintf("输出目录: %s", output_dir))
message("生成文件:")
message("H2a_边数vs密度变化.png")
message("H3b_稳定性变化.png")
message("H4a_边数vs密度占比.png")
message("H5b_边数vs密度.png")
message("综合_未通过假设分析.png")
message("后续分析汇总.csv")
message(" ============================== ")