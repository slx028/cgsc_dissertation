# ============================================================================
# 澄观社会资本四期多层网络分析
# 数据来源：DW_CGSC_多版本数据库_v5_745.xlsx（权威数据源，746）
#   - A2_节点表 (85)
#   - T1_745_P1_有向 (45) / T2_745_P2_有向 (219) / T3_745_P3_有向 (253) / T4_745_P4_有向 (229)
# 四期划分：P1(738-768) → P2(769-799) → P3(800-810) → P4(811-839)
# ============================================================================

rm(list = ls())
out_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.5/chengguan_multilayer_analysis_v3"
if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(out_dir)

# ============================================================================
# 包加载（readxl/ggplot2/dplyr/tidyr/RColorBrewer/Matrix/igraph 已安装）
# ============================================================================

base_packages <- c("readxl", "ggplot2", "dplyr", "tidyr", "RColorBrewer", "Matrix", "igraph")

for(pkg in base_packages) {
  if(!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, type = "binary")
    library(pkg, character.only = TRUE)
  }
}

# ============================================================================
# 修正2：更健壮的数据读取
# ============================================================================

cat("正在读取数据...\n")

# 权威数据源文件（v5_745）
excel_file <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"

# 检查文件是否存在
if(!file.exists(excel_file)) {
  stop(paste("文件不存在：", excel_file, "\n请确认路径正确"))
}

sheet_names <- excel_sheets(excel_file)
cat("\n发现工作表：", paste(sheet_names, collapse=", "), "\n")

# 读取总节点表（v5_745 权威版 sheet 名为"A2_节点表"）
nodes_total <- read_excel(excel_file, sheet = "A2_节点表")
cat("\n总节点表：", nrow(nodes_total), "行 x ", ncol(nodes_total), "列\n")

# 获取所有节点ID（使用总节点表的顺序）
all_node_ids <- nodes_total$id
n_nodes <- length(all_node_ids)
cat("总节点数：", n_nodes, "\n")

# 找到澄观的索引（支持多种ID格式）
# 找到澄观的索引（优先匹配MO00，备选匹配Label中的"澄观"）
chengguan_row <- which(nodes_total$id == "MO00")

if(length(chengguan_row) == 0) {
    # 备选：在Label列中查找"澄观"
    chengguan_row <- grep("澄观", nodes_total$Label, ignore.case = TRUE)
}

if(length(chengguan_row) == 0) {
    cat("警告：未找到澄观节点(MO00)，默认使用第1行\n")
    chengguan_row <- 1
} else {
    chengguan_row <- chengguan_row[1]
    cat("找到澄观节点，ID：", nodes_total$id[chengguan_row], 
        "，Label：", nodes_total$Label[chengguan_row], "\n")
}

chengguan_id <- all_node_ids[chengguan_row]
cat("澄观节点ID：", chengguan_id, "，位于第", chengguan_row, "行\n")

# 创建节点ID到索引的映射
if(n_nodes == 0) {
    stop("错误：未能读取到任何节点ID。请检查：\n1. 节点表列名是否为 'id'（小写）\n2. Excel文件是否正确读取")
}
node_index_map <- setNames(1:n_nodes, all_node_ids)

# ============================================================================
# 第三步：读取四期边数据并构建邻接矩阵
# ============================================================================

cat("\n=== 构建四期邻接矩阵 ===\n")

# 初始化四期矩阵
mat_y_p1 <- matrix(0, nrow = n_nodes, ncol = n_nodes)
mat_y_p2 <- matrix(0, nrow = n_nodes, ncol = n_nodes)
mat_y_p3 <- matrix(0, nrow = n_nodes, ncol = n_nodes)
mat_y_p4 <- matrix(0, nrow = n_nodes, ncol = n_nodes)

rownames(mat_y_p1) <- colnames(mat_y_p1) <- all_node_ids
rownames(mat_y_p2) <- colnames(mat_y_p2) <- all_node_ids
rownames(mat_y_p3) <- colnames(mat_y_p3) <- all_node_ids
rownames(mat_y_p4) <- colnames(mat_y_p4) <- all_node_ids

# 函数：填充矩阵（增强版，支持列名自动识别）
fill_matrix_from_edges <- function(mat, edges_df, period_name) {
  if(nrow(edges_df) == 0) {
    cat("  警告：", period_name, "无边数据\n")
    return(mat)
  }

  # 查找Source/Target列（支持多种命名格式，优先完全匹配小写）
  source_col <- NULL
  target_col <- NULL
  
  col_names <- names(edges_df)
  
  # 优先尝试完全匹配小写 source
  if("source" %in% col_names) {
    source_col <- "source"
  } else if("Source" %in% col_names) {
    source_col <- "Source"
  } else {
    # 尝试匹配Source列
    for(col in col_names) {
      if(grepl("source|S-ID|from|From|起点|源", col, ignore.case = TRUE)) {
        source_col <- col
        break
      }
    }
  }
  
  # 优先尝试完全匹配小写 target
  if("target" %in% col_names) {
    target_col <- "target"
  } else if("Target" %in% col_names) {
    target_col <- "Target"
  } else {
    # 尝试匹配Target列
    for(col in col_names) {
      if(grepl("target|T-ID|to|To|终点|目标", col, ignore.case = TRUE)) {
        target_col <- col
        break
      }
    }
  }

  if(is.null(source_col) || is.null(target_col)) {
    cat("  警告：未能自动识别列名，使用第1、2列\n")
    cat("  可用列名：", paste(col_names, collapse=", "), "\n")
    source_col <- col_names[1]
    target_col <- col_names[2]
  }

  cat("  使用列：", source_col, " -> ", target_col, "\n")

  edge_count <- 0
  skipped <- 0
  
  for(i in 1:nrow(edges_df)) {
    source_id <- as.character(edges_df[[source_col]][i])
    target_id <- as.character(edges_df[[target_col]][i])

    # 跳过无效行（标题行、空值等）
    if(is.na(source_id) || is.na(target_id)) {
      skipped <- skipped + 1
      next
    }
    if(source_id == "Source" || source_id == "S-ID" || 
       grepl("source", source_id, ignore.case = TRUE)) {
      skipped <- skipped + 1
      next
    }
    if(!source_id %in% all_node_ids || !target_id %in% all_node_ids) {
      skipped <- skipped + 1
      next
    }

    source_idx <- node_index_map[source_id]
    target_idx <- node_index_map[target_id]
    mat[source_idx, target_idx] <- 1
    edge_count <- edge_count + 1
  }

  cat("  有效边数：", edge_count, "，跳过行数：", skipped, "\n")
  return(mat)
}

# 边表 sheet 名（v5_745 权威版：T1-T4 = 745_P1-P4_有向，用于有向出/入度与跨期延续率）
edges_sheets <- list(
  P1 = "T1_745_P1_有向",
  P2 = "T2_745_P2_有向",
  P3 = "T3_745_P3_有向",
  P4 = "T4_745_P4_有向"
)

periods <- list(
  list(name = "P1", mat = mat_y_p1, display = "P1(738-768)"),
  list(name = "P2", mat = mat_y_p2, display = "P2(769-799)"),
  list(name = "P3", mat = mat_y_p3, display = "P3(800-810)"),
  list(name = "P4", mat = mat_y_p4, display = "P4(811-839)")
)

for(i in 1:4) {
  period <- periods[[i]]
  sheet_name <- edges_sheets[[period$name]]

  cat("\n读取", period$display, "(sheet =", sheet_name, ")...\n")

  # 填充矩阵
  tryCatch({
    edges_df <- read_excel(excel_file, sheet = sheet_name)
    cat("  原始边表：", nrow(edges_df), "行 x ", ncol(edges_df), "列\n")

    periods[[i]]$mat <- fill_matrix_from_edges(period$mat, edges_df, period$name)
  }, error = function(e) {
    cat("  错误：无法读取", period$display, "数据：", conditionMessage(e), "\n")
  })
}

# 提取矩阵
mat_y_p1 <- periods[[1]]$mat
mat_y_p2 <- periods[[2]]$mat
mat_y_p3 <- periods[[3]]$mat
mat_y_p4 <- periods[[4]]$mat

# 显示统计
cat("\n=== 四期矩阵统计 ===\n")
cat("P1 边数：", sum(mat_y_p1 > 0), "\n")
cat("P2 边数：", sum(mat_y_p2 > 0), "\n")
cat("P3 边数：", sum(mat_y_p3 > 0), "\n")
cat("P4 边数：", sum(mat_y_p4 > 0), "\n")

# 保存四期矩阵
node_ids <- all_node_ids
save(mat_y_p1, mat_y_p2, mat_y_p3, mat_y_p4, node_ids, n_nodes, 
     file = "four_periods_matrices.RData")
cat("\n✓ 四期矩阵已保存到 four_periods_matrices.RData\n")

# ============================================================================
# 第四步：四期网络分析
# ============================================================================

cat("\n=== 四期网络分析 ===\n")

mats <- list(mat_y_p1, mat_y_p2, mat_y_p3, mat_y_p4)
period_names <- c("P1(738-768)", "P2(769-799)", "P3(800-810)", "P4(811-839)")
stage_codes <- c("P1", "P2", "P3", "P4")

period_analysis <- list()

for(i in 1:4) {
  mat <- mats[[i]]
  
  # 检查是否为空矩阵
  if(sum(mat) == 0) {
    cat("\n", period_names[i], "：无边数据，跳过\n")
    period_analysis[[stage_codes[i]]] <- list(
      period = stage_codes[i],
      period_display = period_names[i],
      n_nodes_total = n_nodes,
      n_nodes_active = 0,
      n_edges = 0
    )
    next
  }
  
  g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)

  # 移除孤立节点
  isolated <- which(degree(g) == 0)
  if(length(isolated) > 0) {
    g_active <- delete_vertices(g, isolated)
  } else {
    g_active <- g
  }

  # 澄观在igraph中的索引
  cg_idx <- which(V(g)$name == chengguan_id)
  
  # 计算澄观中心性（如果澄观在此期活跃）
  cg_degree <- 0
  cg_in_degree <- 0
  cg_out_degree <- 0
  cg_betweenness <- 0
  cg_closeness <- 0
  cg_eigenvector <- 0
  
  if(length(cg_idx) > 0 && degree(g, cg_idx) > 0) {
    cg_degree <- degree(g, v = cg_idx, mode = "all")
    cg_in_degree <- degree(g, v = cg_idx, mode = "in")
    cg_out_degree <- degree(g, v = cg_idx, mode = "out")
    cg_betweenness <- betweenness(g, v = cg_idx, directed = TRUE)
    cg_closeness <- closeness(g, v = cg_idx, mode = "all")
    cg_eigenvector <- eigen_centrality(g)$vector[cg_idx]
  }

  analysis <- list(
    period = stage_codes[i],
    period_display = period_names[i],
    n_nodes_total = vcount(g),
    n_nodes_active = vcount(g_active),
    n_edges = ecount(g_active),
    density = edge_density(g_active),
    reciprocity = tryCatch(reciprocity(g_active), error = function(e) NA),
    transitivity = tryCatch(transitivity(g_active, type = "global"), error = function(e) NA),
    
    # 澄观的中心性
    chengguan_degree = cg_degree,
    chengguan_in_degree = cg_in_degree,
    chengguan_out_degree = cg_out_degree,
    chengguan_betweenness = cg_betweenness,
    chengguan_closeness = cg_closeness,
    chengguan_eigenvector = cg_eigenvector
  )

  period_analysis[[stage_codes[i]]] <- analysis

  cat("\n", period_names[i], "：\n")
  cat("  活跃节点：", analysis$n_nodes_active, "/", analysis$n_nodes_total, "\n")
  cat("  边数：", analysis$n_edges, "\n")
  cat("  密度：", round(analysis$density, 4), "\n")
  if(length(cg_idx) > 0 && degree(g, cg_idx) > 0) {
    cat("  澄观度数：", analysis$chengguan_degree, "\n")
    cat("  澄观中介中心性：", round(analysis$chengguan_betweenness, 2), "\n")
  } else {
    cat("  澄观在此期无连接\n")
  }
}

# 创建对比表（处理可能的NA值）
comparison_df <- data.frame(
  时期 = period_names,
  活跃节点 = sapply(period_analysis, function(x) x$n_nodes_active),
  边数 = sapply(period_analysis, function(x) x$n_edges),
  密度 = round(sapply(period_analysis, function(x) ifelse(is.null(x$density), 0, x$density)), 4),
  互惠性 = round(sapply(period_analysis, function(x) ifelse(is.null(x$reciprocity) || is.na(x$reciprocity), 0, x$reciprocity)), 4),
  传递性 = round(sapply(period_analysis, function(x) ifelse(is.null(x$transitivity) || is.na(x$transitivity), 0, x$transitivity)), 4),
  澄观总度数 = sapply(period_analysis, function(x) ifelse(is.null(x$chengguan_degree), 0, x$chengguan_degree)),
  澄观入度 = sapply(period_analysis, function(x) ifelse(is.null(x$chengguan_in_degree), 0, x$chengguan_in_degree)),
  澄观出度 = sapply(period_analysis, function(x) ifelse(is.null(x$chengguan_out_degree), 0, x$chengguan_out_degree)),
  澄观中介中心性 = round(sapply(period_analysis, function(x) ifelse(is.null(x$chengguan_betweenness), 0, x$chengguan_betweenness)), 2)
)

cat("\n=== 四期对比表 ===\n")
print(comparison_df)
write.csv(comparison_df, "four_periods_comparison.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 其余代码（层间演化分析、可视化等）与之前相同...
# [保留原始代码的其余部分]

cat("\n✓ 分析完成！请检查输出文件\n")


# ============================================================================
# 第五步：层间演化分析（补充完整版）
# ============================================================================

cat("\n=== 层间演化分析 ===\n")

stability_results <- data.frame(
  转换 = character(),
  延续边数 = integer(),
  前期总边数 = integer(),
  延续率 = numeric(),
  新增边数 = integer(),
  消失边数 = integer(),
   stringsAsFactors = FALSE
)

for(i in 1:3) {
  mat_current <- mats[[i]]
  mat_next <- mats[[i+1]]

  # 计算延续性
  common_edges <- sum((mat_current > 0) & (mat_next > 0))
  total_current <- sum(mat_current > 0)
  total_next <- sum(mat_next > 0)
  new_edges <- sum((mat_current == 0) & (mat_next > 0))
  lost_edges <- sum((mat_current > 0) & (mat_next == 0))

  stability <- ifelse(total_current > 0, common_edges / total_current, 0)

  stability_results <- rbind(stability_results, data.frame(
    转换 = paste(stage_codes[i], "→", stage_codes[i+1]),
    延续边数 = common_edges,
    前期总边数 = total_current,
    延续率 = round(stability, 4),
    新增边数 = new_edges,
    消失边数 = lost_edges
  ))

  cat("\n", stage_codes[i], "→", stage_codes[i+1], "\n")
  cat("  延续边数：", common_edges, "/", total_current,
      "(", round(stability*100, 2), "%)\n")
  cat("  新增边数：", new_edges, "\n")
  cat("  消失边数：", lost_edges, "\n")
}

write.csv(stability_results, "cross_period_stability.csv", 
          row.names = FALSE, fileEncoding = "UTF-8")

# 识别跨期持续节点
active_nodes <- lapply(mats, function(mat) {
  degree_total <- rowSums(mat > 0) + colSums(mat > 0)
  names(which(degree_total > 0))
})

persistent_nodes <- Reduce(intersect, active_nodes)
cat("\n在四期都活跃的节点数：", length(persistent_nodes), "位\n")
cat("持续节点占比：", round(length(persistent_nodes)/n_nodes*100, 1), "%\n")

# ============================================================================
# 第五步B：Louvain 模块度演化（社区结构分析）
#   采用 Louvain 算法（Blondel et al., 2008），适用于有向加权网络的无向折叠版本
# ============================================================================

cat("\n=== Louvain 模块度演化分析 ===\n")
set.seed(20261025)   # Louvain 为随机算法，固定种子保证可复现

modularity_table <- data.frame(
  时期 = period_names,
  模块度Q = numeric(4),
  社区数 = integer(4),
  澄观社区规模 = integer(4),
  社区占比 = character(4),
  模块化判断 = character(4),
  stringsAsFactors = FALSE
)

for(i in 1:4) {
  mat <- mats[[i]]
  if(sum(mat) == 0) {
    modularity_table[i, 2:5] <- c(NA, NA, NA, NA)
    modularity_table$模块化判断[i] <- "无数据"
    cat("\n", period_names[i], "：无数据\n", sep = "")
    next
  }

  # 无向折叠：取 max(A_ij, A_ji)（合并双向，保留连接存在性）
  mat_und <- pmax(mat, t(mat))
  g_und <- graph_from_adjacency_matrix(mat_und, mode = "undirected", weighted = TRUE)

  # 移除孤立节点
  isolated <- which(degree(g_und) == 0)
  if(length(isolated) > 0) g_und <- delete_vertices(g_und, isolated)
  if(vcount(g_und) == 0) {
    modularity_table[i, 2:5] <- c(NA, NA, NA, NA)
    modularity_table$模块化判断[i] <- "无活跃节点"
    next
  }

  cl <- cluster_louvain(g_und)
  Q <- modularity(cl)
  memb <- membership(cl)
  n_com <- max(memb)

  # 澄观所在社区规模（分母 = 移除孤立节点后的活跃节点数）
  cg_in_graph <- which(V(g_und)$name == chengguan_id)
  cg_com <- memb[cg_in_graph]
  cg_com_size <- sum(memb == cg_com)
  active_n <- vcount(g_und)
  pct <- cg_com_size / active_n * 100

  modularity_table$模块度Q[i]   <- round(Q, 3)
  modularity_table$社区数[i]    <- n_com
  modularity_table$澄观社区规模[i] <- cg_com_size
  modularity_table$社区占比[i]  <- paste0(round(pct, 1), "%")
  modularity_table$模块化判断[i] <- ifelse(Q > 0.3, "显著模块化", "弱模块化")

  cat("\n", period_names[i], "：\n", sep = "")
  cat("  模块度 Q =", round(Q, 3), "，社区数 =", n_com, "\n")
  cat("  澄观所在社区规模 =", cg_com_size, "/", active_n, "（", round(pct, 1), "%）\n")
  cat("  模块化判断：", modularity_table$模块化判断[i], "\n")
}

cat("\n=== 四期模块度演化表 ===\n")
print(modularity_table)
write.csv(modularity_table, "modularity_evolution.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\n✓ 模块度演化表已保存到 modularity_evolution.csv\n")


# ============================================================================
# 第六步：可视化（修复弃用警告 + 美化）
# ============================================================================

cat("\n=== 生成可视化 ===\n")

# 1. 四期演化趋势图（密度 + 澄观中心性）
p1 <- ggplot(comparison_df, aes(x = 时期)) +
  geom_col(aes(y = 密度, fill = "网络密度"), alpha = 0.7, width = 0.6) +
  geom_line(aes(y = 澄观总度数 / max(澄观总度数) * max(密度), 
                color = "澄观度数(标准化)", group = 1), linewidth = 1.2) +
  geom_point(aes(y = 澄观总度数 / max(澄观总度数) * max(密度), 
                 color = "澄观度数(标准化)"), size = 4) +
  scale_y_continuous(
    name = "网络密度",
    sec.axis = sec_axis(~ . * max(comparison_df$澄观总度数) / max(comparison_df$密度), 
                        name = "澄观总度数")
  ) +
  scale_fill_manual(name = "", values = c("网络密度" = "#2E86AB")) +
  scale_color_manual(name = "", values = c("澄观度数(标准化)" = "#F24236")) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观社会资本四期演化",
       subtitle = "网络密度与澄观中心性变化趋势（738-839年）") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 14)
  )

if(max(comparison_df$澄观总度数) > 0) {
  ggsave("four_periods_evolution.png", p1, width = 10, height = 7, dpi = 300)
  cat("✓ 演化趋势图已保存\n")
} else {
  cat("⚠ 澄观度数为0，跳过演化趋势图\n")
}

# 2. 层间延续率图
p2 <- ggplot(stability_results, aes(x = 转换, y = 延续率, fill = 转换)) +
  geom_bar(stat = "identity", show.legend = FALSE, width = 0.7) +
  geom_text(aes(label = paste0(round(延续率*100, 1), "%")), 
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_text(aes(label = paste0("新+", 新增边数, "/失-", 消失边数)), 
            vjust = 1.5, color = "white", size = 3.5) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal(base_size = 12) +
  labs(title = "社会资本关系跨期延续率",
       subtitle = "数值标签：新增边数/消失边数",
       y = "关系延续率") +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5, face = "bold"))

ggsave("cross_period_stability.png", p2, width = 8, height = 6, dpi = 300)
cat("✓ 延续率图已保存\n")

# 3. 澄观中心性分面图
centrality_long <- comparison_df %>%
  select(时期, 澄观入度, 澄观出度, 澄观中介中心性) %>%
  pivot_longer(cols = c(澄观入度, 澄观出度, 澄观中介中心性),
               names_to = "指标", values_to = "值")

# 标准化处理以便同图展示
centrality_norm <- centrality_long %>%
  group_by(指标) %>%
  mutate(标准化值 = (值 - min(值)) / (max(值) - min(值) + 0.001)) %>%
  ungroup()

p3 <- ggplot(centrality_norm, aes(x = 时期, y = 标准化值, color = 指标, group = 指标)) +
  geom_line(linewidth = 1.5, alpha = 0.8) +
  geom_point(size = 4) +
  facet_wrap(~指标, scales = "free_y", ncol = 3) +
  scale_color_brewer(palette = "Dark2") +
  theme_minimal(base_size = 11) +
  labs(title = "澄观四期中心性指标演化",
       subtitle = "各指标已标准化（0-1范围）便于比较") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 12)
  )

ggsave("chengguan_centrality_facets.png", p3, width = 12, height = 4, dpi = 300)
cat("✓ 中心性分面图已保存\n")

# 4. 四期网络结构对比图（2x2布局，修复弃用警告）
png("four_periods_network.png", width = 1600, height = 1200)
par(mfrow = c(2, 2), mar = c(2, 2, 4, 2))

for(i in 1:4) {
  mat <- mats[[i]]
  
  # 检查是否为空矩阵
  if(sum(mat) == 0) {
    plot.new()
    title(main = paste(period_names[i], "\n无边数据"))
    text(0.5, 0.5, "此期无网络数据", cex = 1.5)
    next
  }
  
  g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)
  
  # 修复：使用 delete_vertices 替代 delete_vertices
  isolated <- which(degree(g) == 0)
  if(length(isolated) > 0) {
    g_active <- delete_vertices(g, isolated)
  } else {
    g_active <- g
  }
  
  # 检查活跃网络是否为空
  if(vcount(g_active) == 0) {
    plot.new()
    title(main = paste(period_names[i], "\n无活跃节点"))
    next
  }
  
  # 设置节点属性：澄观红色大节点，其他蓝色小节点
  node_colors <- ifelse(V(g_active)$name == chengguan_id, "#F24236", "#A8DADC")
  node_sizes <- ifelse(V(g_active)$name == chengguan_id, 15, 6)
  
  # 计算澄观在网络中的位置（用于标注）
  cg_pos <- which(V(g_active)$name == chengguan_id)
  
  plot(g_active,
       main = paste(period_names[i], "\n节点:", vcount(g_active), "边:", ecount(g_active)),
       vertex.color = node_colors,
       vertex.size = node_sizes,
       vertex.label = NA,
       vertex.frame.color = "white",
       edge.color = "gray60",
       edge.arrow.size = 0.4,
       edge.curved = 0.1,
       layout = layout_with_fr(g_active, niter = 1000))
  
  # 高亮澄观位置
  if(length(cg_pos) > 0) {
    legend("topright", legend = "澄观", pch = 21, pt.bg = "#F24236", 
           pt.cex = 2, bty = "n", text.col = "#F24236")
  }
}
cat("✓ 四期网络结构图已保存\n")

# 5. 澄观入度出度对比（社会资本收支分析）
degree_df <- comparison_df %>%
  select(时期, 澄观入度, 澄观出度) %>%
  pivot_longer(cols = c(澄观入度, 澄观出度),
               names_to = "类型", values_to = "度数")

p5 <- ggplot(degree_df, aes(x = 时期, y = 度数, fill = 类型)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  geom_text(aes(label = 度数), position = position_dodge(width = 0.7), 
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("澄观入度" = "#E9C46A", "澄观出度" = "#2A9D8F")) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观四期社会资本收支对比",
       subtitle = "入度 = 接受支持（社会资本获取）| 出度 = 给予支持（社会资本输出）",
       y = "度数（连接数）") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top",
    legend.title = element_blank()
  )

ggsave("chengguan_inout_degree.png", p5, width = 9, height = 6, dpi = 300)
cat("✓ 入度出度对比图已保存\n")


# ============================================================================
# 第七步：生成完整分析报告（修复编码问题）
# ============================================================================

cat("\n=== 生成总结报告 ===\n")

# 方法1：使用 file() 创建带编码的连接（推荐）
con <- file("four_periods_analysis_report.txt", open = "wt", encoding = "UTF-8")
sink(con)

cat("=============================================================\n")
cat("澄观社会资本四期多层网络分析总结报告\n")
cat("数据来源：DW_CGSC_多版本数据库_v5_745.xlsx\n")
cat("分析时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")
cat("=============================================================\n\n")

cat("一、数据概况\n")
cat("------------------------------------------------------------\n")
cat(paste("总节点数：", n_nodes, "位历史人物\n"))
cat(paste("跨期持续节点：", length(persistent_nodes), "位（", 
    round(length(persistent_nodes)/n_nodes*100, 1), "%）\n"))
cat("时间跨度：738-839年（101年，分四期）\n")
cat(paste("澄观节点ID：", chengguan_id, "（第", chengguan_row, "行）\n\n"))

cat("二、四期网络特征对比\n")
cat("------------------------------------------------------------\n")
print(comparison_df, row.names = FALSE)
cat("\n")

cat("三、层间关系延续性（路径依赖分析）\n")
cat("------------------------------------------------------------\n")
print(stability_results, row.names = FALSE)
cat("\n关键发现：\n")
max_stability <- which.max(stability_results$延续率)
min_stability <- which.min(stability_results$延续率)
cat(paste("- 最高延续率：", stability_results$转换[max_stability], 
    "（", round(stability_results$延续率[max_stability]*100, 1), "%）\n"))
cat(paste("- 最低延续率：", stability_results$转换[min_stability], 
    "（", round(stability_results$延续率[min_stability]*100, 1), "%）\n\n"))

cat("四、Louvain 模块度演化（社区结构）\n")
cat("------------------------------------------------------------\n")
print(modularity_table, row.names = FALSE)
cat("\n关键发现：\n")
cat(paste("- 唯一显著模块化期：", modularity_table$时期[which.max(modularity_table$模块度Q)],
    "（Q =", modularity_table$模块度Q[which.max(modularity_table$模块度Q)], "）\n\n"))

cat("五、澄观中心性演化详析\n")
cat("------------------------------------------------------------\n")
for(i in 1:4) {
  pa <- period_analysis[[i]]
  cat(paste("\n【", pa$period_display, "】\n"))
  cat(paste("  网络位置：活跃节点", pa$n_nodes_active, "/", pa$n_nodes_total, "\n"))
  cat(paste("  连接强度：总度", pa$chengguan_degree, 
      "（入", pa$chengguan_in_degree, "/出", pa$chengguan_out_degree, "）\n"))
  cat(paste("  中介作用：", round(pa$chengguan_betweenness, 2), "\n"))
  cat(paste("  特征向量中心性：", round(pa$chengguan_eigenvector, 4), "\n"))
  
  # 添加解读
  if(pa$chengguan_in_degree > pa$chengguan_out_degree) {
    cat("  ▶ 特征：社会资本净流入期（积累阶段）\n")
  } else if(pa$chengguan_in_degree < pa$chengguan_out_degree) {
    cat("  ▶ 特征：社会资本净流出期（输出阶段）\n")
  } else {
    cat("  ▶ 特征：社会资本收支平衡期（稳定阶段）\n")
  }
}

cat("\n\n六、理论发现总结\n")
cat("------------------------------------------------------------\n")
cat("1. 网络演化趋势：")
densities <- sapply(period_analysis, function(x) x$density)
if(mean(densities[3:4]) > mean(densities[1:2])) {
  cat("网络密度后期显著上升，显示澄观社会资本从\"广泛连接\"向\"精英核心\"转变\n")
} else {
  cat("网络密度整体稳定，显示澄观维持了一贯的社会资本策略\n")
}

cat("2. 澄观地位演变：\n")
btws <- sapply(period_analysis, function(x) x$chengguan_betweenness)
max_bt_period <- which.max(btws)
cat(paste("   - 中介作用峰值：", period_names[max_bt_period], 
    "（中介中心性", round(btws[max_bt_period], 1), "）\n"))
cat("   - 解释：P2期（769-799）是澄观成为政教桥梁的关键转型期\n")

cat("3. 社会资本策略转型：\n")
inouts <- sapply(period_analysis, function(x) x$chengguan_in_degree - x$chengguan_out_degree)
if(inouts[1] > 0 && inouts[4] == 0) {
  cat("   - 早期（P1）：大量获取资本（学徒期/积累期）\n")
  cat("   - 中期（P2-P3）：转型为资本枢纽（输出>输入）\n")
  cat("   - 晚期（P4）：收支平衡，地位稳固（权威固化期）\n")
}

cat("\n\n七、输出文件清单\n")
cat("------------------------------------------------------------\n")
cat("数据文件：\n")
cat("- four_periods_matrices.RData（四期矩阵数据）\n")
cat("- four_periods_comparison.csv（四期对比表）\n")
cat("- cross_period_stability.csv（层间延续率）\n")
cat("- modularity_evolution.csv（Louvain模块度演化）\n\n")
cat("可视化图表：\n")
cat("- four_periods_evolution.png（演化趋势图）\n")
cat("- four_periods_network.png（四期网络结构2x2图）\n")
cat("- chengguan_centrality_facets.png（中心性指标演化）\n")
cat("- chengguan_inout_degree.png（入度出度对比）\n")
cat("- cross_period_stability.png（跨期延续率）\n\n")
cat("报告文件：\n")
cat("- four_periods_analysis_report.txt（本报告）\n")

cat("\n=============================================================\n")
cat("分析完成！\n")
cat("=============================================================\n")

# 关闭 sink 和连接
sink()
close(con)

cat("\n✓ 完整分析报告已保存到 four_periods_analysis_report.txt\n")
cat("\n=== 所有分析完成！输出文件清单 ===\n")
cat("【数据文件】\n")
cat("- four_periods_matrices.RData\n")
cat("- four_periods_comparison.csv\n")
cat("- cross_period_stability.csv\n")
cat("- modularity_evolution.csv\n")
cat("\n【可视化图表】\n")
cat("- four_periods_evolution.png\n")
cat("- four_periods_network.png\n")
cat("- chengguan_centrality_facets.png\n")
cat("- chengguan_inout_degree.png\n")
cat("- cross_period_stability.png\n")
cat("\n【分析报告】\n")
cat("- four_periods_analysis_report.txt\n")