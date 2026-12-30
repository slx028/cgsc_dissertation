# ============================================================================
# 澄观社会资本多层网络分析 - 三维度版本（认知/关系/结构）
# 数据源：DW_CGSC_多版本数据库_v5_745.xlsx（权威数据源，746）
#   - A0_原始数据_745（746 条有向原始边，多维度归属 STR/REL/COG）
#   - 三维度、四期均由 A0 派生（STR==1 / REL==1 / COG==1，按 period 切分）
# 口径：统一纯有向（A0 不按 relationship_dir 做无向对称），澄观全期总度=141。
#   此前 v2=149 vs 第三节=141 的差异根源是 A0 含 115 条 Undirected 边被对称填充；
#   已去掉对称填充，与 6.3 第三节脚本口径一致。
# 修复：igraph 2.0+ delete_vertices, ggplot2 linewidth
# ============================================================================

rm(list = ls())
out_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1/chengguan_multilayer_dimensions_v2"
if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(out_dir)

# 加载必要的包
packages <- c("igraph", "ggplot2", "dplyr", "tidyr", "RColorBrewer", "Matrix", "readxl")
for(pkg in packages) {
    if(!require(pkg, character.only = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

# ============================================================================
# 第一步：从Excel读取数据并构建邻接矩阵
# ============================================================================

cat("正在从Excel读取数据...\n")

excel_path <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"

# 读取全期总边表（权威 A0：746 条有向原始，提供所有节点信息）
all_edges <- as.data.frame(read_excel(excel_path, sheet = "A0_原始数据_745"))

# 获取所有唯一节点
all_nodes <- unique(c(all_edges$source, all_edges$target))
n_nodes <- length(all_nodes)
cat("节点数量:", n_nodes, "\n")

# 创建节点ID到索引的映射
node_index <- setNames(1:n_nodes, all_nodes)

# 找到澄观的索引
chengguan_id <- "MO00"
chengguan_index <- node_index[chengguan_id]
cat("澄观节点ID:", chengguan_id, ", 索引:", chengguan_index, "\n")

# 构建邻接矩阵的辅助函数
build_matrix_from_edges <- function(edges_df, node_index, n_nodes, weight_col = NULL) {
    # 创建空矩阵
    mat <- matrix(0, nrow = n_nodes, ncol = n_nodes)
    rownames(mat) <- names(node_index)
    colnames(mat) <- names(node_index)

    # 填充矩阵
    for(i in 1:nrow(edges_df)) {
        src <- as.character(edges_df$source[i])
        tgt <- as.character(edges_df$target[i])

        if(src %in% names(node_index) && tgt %in% names(node_index)) {
            idx_src <- node_index[src]
            idx_tgt <- node_index[tgt]

            # 确定权重
            if(!is.null(weight_col) && weight_col %in% colnames(edges_df)) {
                w <- as.numeric(edges_df[[weight_col]][i])
                if(is.na(w)) w <- 1
            } else {
                w <- 1
            }

            # 统一纯有向口径：A0 全部按有向单向处理，不按 relationship_dir 做无向对称填充。
            # 与第三节脚本（6.3 中介效应）一致，保证同章澄观度数统一（141）。
            mat[idx_src, idx_tgt] <- w
        }
    }

    return(mat)
}

# 读取全期各维度数据并构建矩阵
cat("\n=== 构建全期维度矩阵 ===\n")

# 各维度从 A0 权威派生（该维度归属=1 的子集，含 NA 保护）
str_edges <- all_edges[!is.na(all_edges$STR) & all_edges$STR == 1, , drop = FALSE]
rel_edges <- all_edges[!is.na(all_edges$REL) & all_edges$REL == 1, , drop = FALSE]
cog_edges <- all_edges[!is.na(all_edges$COG) & all_edges$COG == 1, , drop = FALSE]
cat("STR==1 有向边:", nrow(str_edges), "| REL==1:", nrow(rel_edges), "| COG==1:", nrow(cog_edges), "\n")

# 构建三个维度的邻接矩阵（使用STR/REL/COG列作为权重）
mat_structural <- build_matrix_from_edges(str_edges, node_index, n_nodes, "STR")
mat_relational <- build_matrix_from_edges(rel_edges, node_index, n_nodes, "REL")
mat_cognitive <- build_matrix_from_edges(cog_edges, node_index, n_nodes, "COG")

# 构建总体网络矩阵（三个维度取并集，有边即记为1）
mat_overall <- sign(mat_structural + mat_relational + mat_cognitive)

cat("结构维度矩阵：非零元素", sum(mat_structural != 0), "\n")
cat("关系维度矩阵：非零元素", sum(mat_relational != 0), "\n")
cat("认知维度矩阵：非零元素", sum(mat_cognitive != 0), "\n")
cat("总体网络矩阵：非零元素", sum(mat_overall != 0), "\n")

# ============================================================================
# 第二步：构建维度多层网络（4层：认知/关系/结构/总体）
# ============================================================================

cat("\n=== 构建维度多层网络 ===\n")

# 创建维度列表
dimensions <- list(
    认知 = mat_cognitive,
    关系 = mat_relational,
    结构 = mat_structural,
    总体 = mat_overall
)

dim_names <- names(dimensions)

# 计算各维度网络指标
dim_analysis <- list()

for(i in 1:4) {
    dim_name <- dim_names[i]
    mat <- dimensions[[i]]

    # 创建igraph对象
    g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)

    # 移除孤立节点（igraph 2.0+使用delete_vertices）
    g <- delete_vertices(g, which(degree(g) == 0))

    analysis <- list(
        name = dim_name,
        n_nodes = vcount(g),
        n_edges = ecount(g),
        density = edge_density(g),
        reciprocity = reciprocity(g),
        transitivity = transitivity(g, type = "global"),

        # 澄观的中心性
        degree = degree(g, v = chengguan_id, mode = "all"),
        in_degree = degree(g, v = chengguan_id, mode = "in"),
        out_degree = degree(g, v = chengguan_id, mode = "out"),
        betweenness = betweenness(g, v = chengguan_id, directed = TRUE),
        closeness = closeness(g, v = chengguan_id, mode = "all"),
        eigenvector = eigen_centrality(g)$vector[chengguan_id]
    )

    dim_analysis[[dim_name]] <- analysis

    cat("\n", dim_name, "维度:", "\n")
    cat("  活跃节点:", analysis$n_nodes, " 边数:", analysis$n_edges, "\n")
    cat("  密度:", round(analysis$density, 4), " 传递性:", round(analysis$transitivity, 4), "\n")
    cat("  澄观度数:", analysis$degree, " 中介中心性:", round(analysis$betweenness, 2), "\n")
}

# 创建维度对比表
dim_comparison <- data.frame(
    维度 = dim_names,
    活跃节点数 = sapply(dim_analysis, function(x) x$n_nodes),
    边数 = sapply(dim_analysis, function(x) x$n_edges),
    密度 = round(sapply(dim_analysis, function(x) x$density), 4),
    传递性 = round(sapply(dim_analysis, function(x) x$transitivity), 4),
    澄观总度数 = sapply(dim_analysis, function(x) x$degree),
    澄观入度 = sapply(dim_analysis, function(x) x$in_degree),
    澄观出度 = sapply(dim_analysis, function(x) x$out_degree),
    澄观中介中心性 = round(sapply(dim_analysis, function(x) x$betweenness), 2)
)

print(dim_comparison)
write.csv(dim_comparison, "dimension_comparison.csv", row.names = FALSE)

# ============================================================================
# 第三步：维度间关系分析（层间分析）
# ============================================================================

cat("\n=== 维度间关系分析 ===\n")

# 计算维度间的矩阵相关性（QAP相关）
qap_results <- data.frame(
    维度对 = character(),
    相关系数 = numeric(),
    含义 = character()
)

pairs <- list(
    c("认知", "关系"),
    c("认知", "结构"),
    c("关系", "结构"),
    c("认知", "总体"),
    c("关系", "总体"),
    c("结构", "总体")
)

for(pair in pairs) {
    mat1 <- dimensions[[pair[1]]]
    mat2 <- dimensions[[pair[2]]]

    # 向量化并计算相关
    vec1 <- as.vector(mat1)
    vec2 <- as.vector(mat2)
    cor_coef <- cor(vec1, vec2, use = "complete.obs")

    # 解读
    meaning <- ifelse(cor_coef > 0.5, "强相关",
                     ifelse(cor_coef > 0.3, "中等相关",
                            ifelse(cor_coef > 0.1, "弱相关", "几乎无关")))

    qap_results <- rbind(qap_results, data.frame(
        维度对 = paste(pair[1], "-", pair[2]),
        相关系数 = round(cor_coef, 4),
        含义 = meaning
    ))

    cat(pair[1], "-", pair[2], " 相关系数:", round(cor_coef, 4), "(", meaning, ")\n")
}

write.csv(qap_results, "dimension_correlations.csv", row.names = FALSE)

# ============================================================================
# 第四步：可视化
# ============================================================================

cat("\n=== 生成可视化 ===\n")

# 1. 各维度网络密度对比图
p1 <- ggplot(dim_comparison, aes(x = 维度, y = 密度, fill = 维度)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = round(密度, 3)), vjust = -0.5) +
    theme_minimal() +
    labs(title = "澄观社会资本四个维度网络密度对比",
         subtitle = "认知/关系/结构/总体四维度",
         y = "网络密度") +
    theme(legend.position = "none")

ggsave("dimension_density_comparison.png", p1, width = 8, height = 6, dpi = 300)

# 2. 澄观在各维度的中心性雷达图数据
centrality_df <- data.frame(
    维度 = rep(dim_names, each = 3),
    指标 = rep(c("总度数", "入度", "出度"), 4),
    值 = c(
        sapply(dim_analysis, function(x) x$degree),
        sapply(dim_analysis, function(x) x$in_degree),
        sapply(dim_analysis, function(x) x$out_degree)
    )
)

p2 <- ggplot(centrality_df, aes(x = 维度, y = 值, fill = 指标)) +
    geom_bar(stat = "identity", position = "dodge") +
    theme_minimal() +
    labs(title = "澄观在各维度的入度、出度与总度数",
         subtitle = paste("节点:", chengguan_id),
         y = "度数") +
    scale_fill_brewer(palette = "Set1")

ggsave("chengguan_degree_by_dimension.png", p2, width = 8, height = 6, dpi = 300)

# 3. 维度间相关性热力图
cor_matrix <- matrix(0, nrow = 4, ncol = 4)
rownames(cor_matrix) <- dim_names
colnames(cor_matrix) <- dim_names

for(pair in pairs) {
    i <- which(dim_names == pair[1])
    j <- which(dim_names == pair[2])
    cor_val <- cor(as.vector(dimensions[[pair[1]]]), as.vector(dimensions[[pair[2]]]), use = "complete.obs")
    cor_matrix[i, j] <- cor_val
    cor_matrix[j, i] <- cor_val
}

cor_df <- as.data.frame(cor_matrix)
cor_df$维度1 <- rownames(cor_df)
cor_long <- cor_df %>%
    pivot_longer(cols = -维度1, names_to = "维度2", values_to = "相关性")

p3 <- ggplot(cor_long, aes(x = 维度1, y = 维度2, fill = 相关性)) +
    geom_tile() +
    geom_text(aes(label = round(相关性, 2))) +
    scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
    theme_minimal() +
    labs(title = "四个维度网络间的相关性")

ggsave("dimension_correlation_heatmap.png", p3, width = 7, height = 6, dpi = 300)

# 4. 四维度网络结构对比（2x2布局）
png("four_dimensions_network.png", width = 1600, height = 1200)
par(mfrow = c(2, 2))

for(i in 1:4) {
    dim_name <- dim_names[i]
    mat <- dimensions[[i]]
    g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)
    g <- delete_vertices(g, which(degree(g) == 0))

    # 设置节点颜色
    V(g)$color <- ifelse(V(g)$name == chengguan_id, "red", "lightblue")
    V(g)$size <- ifelse(V(g)$name == chengguan_id, 12, 6)

    plot(g,
         main = paste(dim_name, "维度\n节点:", vcount(g), " 边:", ecount(g)),
         vertex.label = NA,
         edge.arrow.size = 0.3,
         layout = layout_with_fr(g))
}
dev.off()

cat("\n可视化图表已保存！\n")

# ============================================================================
# 第五步：四期数据处理
# ============================================================================

cat("\n=== 四期数据处理 ===\n")

# 读取四期各维度数据
# 四期期名（各期维度边表由 A0 按 period + 维度归属派生）
period_sheets <- list(P1 = TRUE, P2 = TRUE, P3 = TRUE, P4 = TRUE)

period_names <- c("P1(738-768)", "P2(769-799)", "P3(800-810)", "P4(811-839)")
period_analysis <- list()

for(i in 1:4) {
    p_name <- names(period_sheets)[i]

    cat("\n处理", p_name, "...\n")

    # 各期各维度从 A0 派生（period + 维度归属=1，含 NA 保护）
    str_p <- all_edges[!is.na(all_edges$period) & all_edges$period == p_name & !is.na(all_edges$STR) & all_edges$STR == 1, , drop = FALSE]
    rel_p <- all_edges[!is.na(all_edges$period) & all_edges$period == p_name & !is.na(all_edges$REL) & all_edges$REL == 1, , drop = FALSE]
    cog_p <- all_edges[!is.na(all_edges$period) & all_edges$period == p_name & !is.na(all_edges$COG) & all_edges$COG == 1, , drop = FALSE]

    # 构建四期矩阵
    mat_str_p <- build_matrix_from_edges(str_p, node_index, n_nodes, "STR")
    mat_rel_p <- build_matrix_from_edges(rel_p, node_index, n_nodes, "REL")
    mat_cog_p <- build_matrix_from_edges(cog_p, node_index, n_nodes, "COG")
    mat_overall_p <- sign(mat_str_p + mat_rel_p + mat_cog_p)

    # 创建总体网络igraph
    g_p <- graph_from_adjacency_matrix(mat_overall_p, mode = "directed", weighted = TRUE)

    # 获取澄观度数
    cg_degree <- degree(g_p, v = chengguan_id, mode = "all")
    if(is.na(cg_degree)) cg_degree <- 0

    analysis <- list(
        n_nodes = vcount(g_p),
        n_edges = ecount(g_p),
        density = edge_density(g_p),
        chengguan_degree = cg_degree,
        str_edges = sum(str_p$STR, na.rm = TRUE),
        rel_edges = sum(rel_p$REL, na.rm = TRUE),
        cog_edges = sum(cog_p$COG, na.rm = TRUE)
    )

    period_analysis[[period_names[i]]] <- analysis

    cat("  节点:", analysis$n_nodes, " 边:", analysis$n_edges, 
        " 密度:", round(analysis$density, 4), 
        " 澄观度数:", analysis$chengguan_degree, "\n")
}

# 四期对比表
period_df <- data.frame(
    时期 = period_names,
    节点数 = sapply(period_analysis, function(x) x$n_nodes),
    边数 = sapply(period_analysis, function(x) x$n_edges),
    密度 = round(sapply(period_analysis, function(x) x$density), 4),
    澄观度数 = sapply(period_analysis, function(x) x$chengguan_degree),
    结构边数 = sapply(period_analysis, function(x) x$str_edges),
    关系边数 = sapply(period_analysis, function(x) x$rel_edges),
    认知边数 = sapply(period_analysis, function(x) x$cog_edges)
)

print(period_df)
write.csv(period_df, "four_periods_comparison.csv", row.names = FALSE)

# 四期演化图（ggplot2 3.4.0+使用linewidth替代size）
p4 <- ggplot(period_df, aes(x = 时期, y = 密度, group = 1)) +
    geom_line(linewidth = 1.2, color = "blue") +
    geom_point(size = 4, color = "blue") +
    geom_line(aes(y = 澄观度数/max(澄观度数)*max(密度), group = 1), 
              linewidth = 1.2, color = "red", linetype = "dashed") +
    geom_point(aes(y = 澄观度数/max(澄观度数)*max(密度)), 
               size = 4, color = "red") +
    scale_y_continuous(
        name = "网络密度",
        sec.axis = sec_axis(~ . * max(period_df$澄观度数) / max(period_df$密度), name = "澄观度数")
    ) +
    theme_minimal() +
    labs(title = "澄观社会资本四期演化：网络密度与澄观度数")

ggsave("four_periods_evolution.png", p4, width = 10, height = 6, dpi = 300)

# 四期各维度边数演化图
period_long <- period_df %>%
    select(时期, 结构边数, 关系边数, 认知边数) %>%
    pivot_longer(cols = -时期, names_to = "维度", values_to = "边数")

p5 <- ggplot(period_long, aes(x = 时期, y = 边数, fill = 维度)) +
    geom_bar(stat = "identity", position = "dodge") +
    theme_minimal() +
    labs(title = "澄观社会资本四期各维度边数演化",
         y = "边数") +
    scale_fill_brewer(palette = "Set2")

ggsave("four_periods_dimension_edges.png", p5, width = 10, height = 6, dpi = 300)

cat("\n四期分析完成！\n")

# ============================================================================
# 第六步：生成总结报告
# ============================================================================

cat("\n=== 生成总结报告 ===\n")

sink("analysis_report.txt")
cat("=============================================================\n")
cat("澄观社会资本多层网络分析总结报告\n")
cat("=============================================================\n\n")

cat("一、数据概况\n")
cat("------------------------------------------------------------\n")
cat(paste("节点总数：", n_nodes, " 位历史人物\n"))
cat("网络维度：3 个（认知、关系、结构）+ 1 总体\n")
cat("数据来源：DW_CGSC_多版本数据库_v5_745.xlsx\n\n")

cat("二、各维度网络特征\n")
cat("------------------------------------------------------------\n")
print(dim_comparison)
cat("\n")

cat("三、维度间相关性\n")
cat("------------------------------------------------------------\n")
print(qap_results)
cat("\n")

cat("四、澄观在各维度的地位\n")
cat("------------------------------------------------------------\n")
cat(paste("澄观节点：", chengguan_id, "\n"))
cat(paste("认知维度：", dim_analysis[["认知"]]$degree, " 度\n"))
cat(paste("关系维度：", dim_analysis[["关系"]]$degree, " 度\n"))
cat(paste("结构维度：", dim_analysis[["结构"]]$degree, " 度\n"))
cat(paste("总体网络：", dim_analysis[["总体"]]$degree, " 度\n\n"))

cat("五、四期演化\n")
cat("------------------------------------------------------------\n")
print(period_df)
cat("\n")

cat("六、输出文件清单\n")
cat("------------------------------------------------------------\n")
cat("数据文件：\n")
cat("  - dimension_comparison.csv：四维度对比表\n")
cat("  - dimension_correlations.csv：维度间相关性\n")
cat("  - four_periods_comparison.csv：四期对比\n")
cat("图表文件：\n")
cat("  - dimension_density_comparison.png：密度对比\n")
cat("  - chengguan_degree_by_dimension.png：澄观中心性\n")
cat("  - dimension_correlation_heatmap.png：相关性热力图\n")
cat("  - four_dimensions_network.png：四维度网络结构\n")
cat("  - four_periods_evolution.png：四期演化图\n")
cat("  - four_periods_dimension_edges.png：四期各维度边数演化\n")

cat("\n=============================================================\n")
sink()

cat("\n\n✓ 分析完成！所有结果已保存到 ", out_dir, "/\n", sep = "")

# 保存全部工作空间为 .RData（含 ERGM 模型、比较表等所有运行结果）
save.image(file.path(out_dir, "chengguan_multilayer_dimensions_v2_results.RData"))
