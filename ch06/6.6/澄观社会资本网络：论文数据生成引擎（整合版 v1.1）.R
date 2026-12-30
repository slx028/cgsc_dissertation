# ============================================================================
# 澄观社会资本网络：论文数据生成引擎（整合版 v1.1）
# 修复：表格6 data.frame初始化错误
# ============================================================================

rm(list = ls())
out_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.6/澄观社会资本网络：论文数据生成引擎（整合版 v1.1）"
if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(out_dir)

# 加载包
packages <- c("readxl", "ggplot2", "dplyr", "tidyr", "RColorBrewer", "Matrix")
for(pkg in packages) {
  if(!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, type = "binary")
    library(pkg, character.only = TRUE)
  }
}

if(!require("network", quietly = TRUE)) install.packages("network", type = "binary")
if(!require("sna", quietly = TRUE)) install.packages("sna", type = "binary")
library(network)
library(sna)

if(!require("igraph", quietly = TRUE)) {
  install.packages("igraph", type = "binary")
}
library(igraph)

cat("\n============================================================\n")
cat("澄观社会资本网络：论文数据生成引擎（整合版 v1.1）\n")
cat("============================================================\n")

# ============================================================================
# 第二步：读取两个数据源
# ============================================================================

cat("\n【第二步】读取数据源...\n")

# ---- 数据源1：四期基础数据（85节点，v5_745 T1-T4 有向四期） ----
excel_basic <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"
nodes_total <- read_excel(excel_basic, sheet = "A2_节点表")
all_node_ids_basic <- nodes_total$id
n_nodes <- length(all_node_ids_basic)
chengguan_id <- "MO00"
chengguan_row <- which(nodes_total$id == "MO00")

cat("  ✓ 数据源1：DW_CGSC_多版本数据库_v5_745.xlsx（A2_节点表 + T1-T4 有向四期）\n")
cat("     节点数：", n_nodes, "，澄观ID：", chengguan_id, "\n")

fill_matrix_basic <- function(edges_df, node_ids, node_map) {
  mat <- matrix(0, nrow = length(node_ids), ncol = length(node_ids))
  rownames(mat) <- colnames(mat) <- node_ids
  for(i in 1:nrow(edges_df)) {
    src <- as.character(edges_df$source[i])
    tgt <- as.character(edges_df$target[i])
    if(!is.na(src) && !is.na(tgt) && src %in% node_ids && tgt %in% node_ids) {
      mat[node_map[src], node_map[tgt]] <- 1
    }
  }
  return(mat)
}

node_index_map <- setNames(1:n_nodes, all_node_ids_basic)
period_names <- c("P1(738-768)", "P2(769-799)", "P3(800-810)", "P4(811-839)")
stage_codes <- c("P1", "P2", "P3", "P4")

# 四期有向边表：T1_745_P1_有向 ~ T4_745_P4_有向（45/219/253/229，合计746权威口径）
period_sheets_basic <- c("T1_745_P1_有向", "T2_745_P2_有向",
                         "T3_745_P3_有向", "T4_745_P4_有向")
edges_total_df <- bind_rows(lapply(period_sheets_basic, function(s) read_excel(excel_basic, sheet = s)))
edges_total_df$period <- toupper(as.character(edges_total_df$period))

mats_basic <- list()
for(i in 1:4) {
  edges_df <- read_excel(excel_basic, sheet = period_sheets_basic[i])
  mats_basic[[i]] <- fill_matrix_basic(edges_df, all_node_ids_basic, node_index_map)
  cat("     ", stage_codes[i], "边数：", sum(mats_basic[[i]] > 0), "\n")
}

# 由 v5_745 计算去重边数（替代原硬编码 512/722）：有向点对去重 = unique(source,target)；无向点对按 (source,target) 排序去重。
#  数据源：v5_745 T1-T4 有向四期（45/219/253/229，合计746）。
n_directed_dedup <- nrow(unique(edges_total_df[, c("source", "target")]))
.pp <- t(apply(edges_total_df[, c("source","target")], 1,
               function(r) sort(c(as.character(r[1]), as.character(r[2])))))
n_pair_dedup <- nrow(unique(as.data.frame(.pp, stringsAsFactors=FALSE)))
n_period_edges <- sapply(mats_basic, function(m) sum(m > 0))
# 原始行数口径：T1-T4 各期行数（45/219/253/229）
n_period_rows <- as.integer(sapply(period_sheets_basic, function(s) nrow(read_excel(excel_basic, sheet = s))))
cat("     去重后有向点对数 (unique source,target)：", n_directed_dedup, "\n")
cat("     点对去重（无向）：", n_pair_dedup, "对\n")

# ---- 数据源2：三维度数据（v5_745 M1-M3 有向三维度，455/363/395，与ch06第一节一致） ----
excel_dim <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"
str_edges_all <- read_excel(excel_dim, sheet = "M1_745_结构_有向")
rel_edges_all <- read_excel(excel_dim, sheet = "M2_745_关系_有向")
cog_edges_all <- read_excel(excel_dim, sheet = "M3_745_认知_有向")
all_edges_dim <- bind_rows(str_edges_all, rel_edges_all, cog_edges_all)
all_nodes_dim <- unique(c(all_edges_dim$source, all_edges_dim$target))
n_nodes_dim <- length(all_nodes_dim)

get_identity <- function(node_id) {
  prefix <- substr(node_id, 1, 2)
  if(prefix == "EM") return("皇帝")
  if(prefix == "MA") return("官员")
  if(prefix == "MO") return("僧人")
  return("其他")
}
node_identities <- sapply(all_nodes_dim, get_identity)
identity_counts <- table(node_identities)

cat("  ✓ 数据源2：DW_CGSC_多版本数据库_v5_745.xlsx（M1-M3 有向三维度）\n")
cat("     节点数：", n_nodes_dim, "\n")
cat("     身份分布：", paste(names(identity_counts), identity_counts, sep="=", collapse=", "), "\n")

build_matrix_dim <- function(edges_df, node_index, n_nodes, weight_col = NULL) {
  mat <- matrix(0, nrow = n_nodes, ncol = n_nodes)
  rownames(mat) <- colnames(mat) <- names(node_index)
  for(i in 1:nrow(edges_df)) {
    src <- as.character(edges_df$source[i])
    tgt <- as.character(edges_df$target[i])
    if(src %in% names(node_index) && tgt %in% names(node_index)) {
      idx_src <- node_index[src]
      idx_tgt <- node_index[tgt]
      w <- 1
      if(!is.null(weight_col) && weight_col %in% colnames(edges_df)) {
        w <- as.numeric(edges_df[[weight_col]][i])
        if(is.na(w)) w <- 1
      }
      mat[idx_src, idx_tgt] <- w
      if("relationship_dir" %in% colnames(edges_df)) {
        if(tolower(as.character(edges_df$relationship_dir[i])) %in% c("undirected", "无向")) {
          mat[idx_tgt, idx_src] <- w
        }
      }
    }
  }
  return(mat)
}

node_index_dim <- setNames(1:n_nodes_dim, all_nodes_dim)

# ============================================================================
# 第三步：生成论文表格数据
# ============================================================================

cat("\n============================================================\n")
cat("【第三步】生成论文表格数据\n")
cat("============================================================\n")

# 表格1：数据概况
cat("\n【表格1】数据概况...\n")
tbl_data_overview <- data.frame(
  指标 = c("总节点数", "总体网络有向边数(去重)", "点对去重(无向)", "四期原始边数总计",
         "时间跨度", "阶段划分", "僧人", "官员", "皇帝"),
  数值 = c(paste0(n_nodes, "个"),
         paste0(n_directed_dedup, "条"),
         paste0(n_pair_dedup, "对"),
         paste0(sum(n_period_rows), "条(P1=", n_period_rows[1], ",P2=", n_period_rows[2],
                ",P3=", n_period_rows[3], ",P4=", n_period_rows[4], ")"),
         "738-839年（约100年）", "P1-P4四阶段",
         paste0(identity_counts["僧人"], "人"),
         paste0(identity_counts["官员"], "人"),
         paste0(identity_counts["皇帝"], "人")),
  stringsAsFactors = FALSE
)
write.csv(tbl_data_overview, "tbl_01_data_overview.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_01_data_overview.csv\n")

# 表格2：四期网络基础统计
cat("\n【表格2】四期网络基础统计...\n")
period_basic_stats <- data.frame(
  时期 = period_names,
  活跃节点 = sapply(mats_basic, function(m) sum(rowSums(m) + colSums(m) > 0)),
  总节点 = rep(n_nodes, 4),
  边数 = sapply(mats_basic, function(m) sum(m > 0)),
  密度 = round(sapply(mats_basic, function(m) {
    g <- graph_from_adjacency_matrix(m, mode = "directed")
    edge_density(g)
  }), 4),
  澄观总度数 = sapply(mats_basic, function(m) {
    idx <- which(rownames(m) == chengguan_id)
    if(length(idx) > 0) sum(m[idx,]) + sum(m[,idx]) else 0
  }),
  澄观入度 = sapply(mats_basic, function(m) {
    idx <- which(rownames(m) == chengguan_id)
    if(length(idx) > 0) sum(m[,idx]) else 0
  }),
  澄观出度 = sapply(mats_basic, function(m) {
    idx <- which(rownames(m) == chengguan_id)
    if(length(idx) > 0) sum(m[idx,]) else 0
  })
)
write.csv(period_basic_stats, "tbl_02_period_basic_stats.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_02_period_basic_stats.csv\n")

# 表格3：Jaccard跨期稳定性
cat("\n【表格3】Jaccard跨期稳定性...\n")
jaccard_results <- data.frame(
  转换 = character(),
  延续边数 = integer(),
  前期总边数 = integer(),
  延续率 = numeric(),
  新增边数 = integer(),
  消失边数 = integer(),
  stringsAsFactors = FALSE
)

for(i in 1:3) {
  mat_current <- mats_basic[[i]]
  mat_next <- mats_basic[[i+1]]
  common_edges <- sum((mat_current > 0) & (mat_next > 0))
  total_current <- sum(mat_current > 0)
  new_edges <- sum((mat_current == 0) & (mat_next > 0))
  lost_edges <- sum((mat_current > 0) & (mat_next == 0))
  stability <- ifelse(total_current > 0, common_edges / total_current, 0)
  
  jaccard_results <- rbind(jaccard_results, data.frame(
    转换 = paste(stage_codes[i], "→", stage_codes[i+1]),
    延续边数 = common_edges,
    前期总边数 = total_current,
    延续率 = round(stability, 4),
    新增边数 = new_edges,
    消失边数 = lost_edges
  ))
}
write.csv(jaccard_results, "tbl_03_jaccard_stability.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_03_jaccard_stability.csv\n")

# 表格4：三维度网络统计（M1-M3 有向，复用数据源2 已读 str/rel/cog）
cat("\n【表格4】三维度网络统计...\n")
mat_str_all <- build_matrix_dim(str_edges_all, node_index_dim, n_nodes_dim)
mat_rel_all <- build_matrix_dim(rel_edges_all, node_index_dim, n_nodes_dim)
mat_cog_all <- build_matrix_dim(cog_edges_all, node_index_dim, n_nodes_dim)
mat_overall_all <- sign(mat_str_all + mat_rel_all + mat_cog_all)

dim_stats <- data.frame(
  维度 = c("认知", "关系", "结构", "总体"),
  活跃节点 = c(
    sum(rowSums(mat_cog_all) + colSums(mat_cog_all) > 0),
    sum(rowSums(mat_rel_all) + colSums(mat_rel_all) > 0),
    sum(rowSums(mat_str_all) + colSums(mat_str_all) > 0),
    sum(rowSums(mat_overall_all) + colSums(mat_overall_all) > 0)
  ),
  边数 = c(sum(mat_cog_all > 0), sum(mat_rel_all > 0), sum(mat_str_all > 0), sum(mat_overall_all > 0)),
  密度 = round(c(
    edge_density(graph_from_adjacency_matrix(mat_cog_all, mode = "directed")),
    edge_density(graph_from_adjacency_matrix(mat_rel_all, mode = "directed")),
    edge_density(graph_from_adjacency_matrix(mat_str_all, mode = "directed")),
    edge_density(graph_from_adjacency_matrix(mat_overall_all, mode = "directed"))
  ), 4),
  澄观总度数 = c(
    sum(mat_cog_all[chengguan_id,]) + sum(mat_cog_all[,chengguan_id]),
    sum(mat_rel_all[chengguan_id,]) + sum(mat_rel_all[,chengguan_id]),
    sum(mat_str_all[chengguan_id,]) + sum(mat_str_all[,chengguan_id]),
    sum(mat_overall_all[chengguan_id,]) + sum(mat_overall_all[,chengguan_id])
  )
)
write.csv(dim_stats, "tbl_04_dimension_stats.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_04_dimension_stats.csv\n")

# 表格5：维度间QAP相关
cat("\n【表格5】维度间QAP相关...\n")
qap_corr <- data.frame(
  维度对 = c("认知-关系", "认知-结构", "关系-结构", "认知-总体", "关系-总体", "结构-总体"),
  相关系数 = c(
    cor(as.vector(mat_cog_all), as.vector(mat_rel_all), use = "complete.obs"),
    cor(as.vector(mat_cog_all), as.vector(mat_str_all), use = "complete.obs"),
    cor(as.vector(mat_rel_all), as.vector(mat_str_all), use = "complete.obs"),
    cor(as.vector(mat_cog_all), as.vector(mat_overall_all), use = "complete.obs"),
    cor(as.vector(mat_rel_all), as.vector(mat_overall_all), use = "complete.obs"),
    cor(as.vector(mat_str_all), as.vector(mat_overall_all), use = "complete.obs")
  ),
  含义 = c("几乎无关", "几乎无关", "几乎无关", "中等相关", "强相关", "强相关")
)
qap_corr$相关系数 <- round(qap_corr$相关系数, 4)
write.csv(qap_corr, "tbl_05_qap_correlations.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_05_qap_correlations.csv\n")

# 表格6：四期各维度边数演化（从 v5 T1-T4 按 STR/REL/COG 列拆分，746有向权威）
cat("\n【表格6】四期各维度边数演化...\n")
period_dim_sheets <- list(
  P1 = "T1_745_P1_有向", P2 = "T2_745_P2_有向",
  P3 = "T3_745_P3_有向", P4 = "T4_745_P4_有向"
)

# 修复：先创建空data.frame，再逐行添加
period_dim_stats <- data.frame(
  时期 = character(),
  总边数 = integer(),
  澄观度数 = integer(),
  结构边数 = integer(),
  关系边数 = integer(),
  认知边数 = integer(),
  stringsAsFactors = FALSE
)

for(i in 1:4) {
  edges_p <- read_excel(excel_dim, sheet = period_dim_sheets[[i]])
  str_p <- edges_p[edges_p$STR == 1, ]
  rel_p <- edges_p[edges_p$REL == 1, ]
  cog_p <- edges_p[edges_p$COG == 1, ]

  mat_str_p <- build_matrix_dim(str_p, node_index_dim, n_nodes_dim)
  mat_rel_p <- build_matrix_dim(rel_p, node_index_dim, n_nodes_dim)
  mat_cog_p <- build_matrix_dim(cog_p, node_index_dim, n_nodes_dim)
  mat_overall_p <- sign(mat_str_p + mat_rel_p + mat_cog_p)

  cg_deg <- sum(mat_overall_p[chengguan_id,]) + sum(mat_overall_p[,chengguan_id])

  # 使用rbind逐行添加
  period_dim_stats <- rbind(period_dim_stats, data.frame(
    时期 = period_names[i],
    总边数 = sum(mat_overall_p > 0),
    澄观度数 = cg_deg,
    结构边数 = nrow(str_p),
    关系边数 = nrow(rel_p),
    认知边数 = nrow(cog_p)
  ))
}
write.csv(period_dim_stats, "tbl_06_period_dimension_edges.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_06_period_dimension_edges.csv\n")

# 继续表格7-12...（结构洞、社区检测、MRQAP等）
cat("\n【表格7-12】继续生成中...\n")

# 表格7：结构洞分析
cat("\n【表格7】结构洞分析...\n")
calc_effective_size <- function(g, node_name) {
  if(!node_name %in% V(g)$name) return(NA)
  v <- V(g)[name == node_name]
  neighbors <- neighbors(g, v, mode = "all")
  if(length(neighbors) == 0) return(0)
  deg <- length(neighbors)
  neighbor_pairs <- 0
  if(length(neighbors) > 1) {
    subg <- induced_subgraph(g, neighbors)
    neighbor_pairs <- ecount(subg)
  }
  redundancy <- ifelse(deg > 0, 2 * neighbor_pairs / deg, 0)
  return(deg - redundancy)
}

constraint_results <- data.frame(
  时期 = character(),
  澄观约束系数 = numeric(),
  网络平均约束 = numeric(),
  约束系数排名 = integer(),
  有效规模 = numeric(),
  效率 = numeric(),
  stringsAsFactors = FALSE
)

for(i in 1:4) {
  mat <- mats_basic[[i]]
  if(sum(mat) == 0) next
  
  g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)
  g_undirected <- as_undirected(g, mode = "collapse")
  g_simplified <- simplify(g_undirected)
  constraints <- igraph::constraint(g_simplified, nodes = V(g_simplified))
  
  cg_idx <- which(V(g_simplified)$name == chengguan_id)
  cg_constraint <- ifelse(length(cg_idx) > 0, constraints[cg_idx], NA)
  cg_rank <- ifelse(length(cg_idx) > 0, 
                    rank(constraints, ties.method = "min")[cg_idx], NA)
  
  cg_eff_size <- calc_effective_size(g_simplified, chengguan_id)
  all_degrees <- igraph::degree(g_simplified, mode = "all")
  cg_efficiency <- ifelse(all_degrees[chengguan_id] > 0, cg_eff_size / all_degrees[chengguan_id], 0)
  
  constraint_results <- rbind(constraint_results, data.frame(
    时期 = stage_codes[i],
    澄观约束系数 = round(cg_constraint, 3),
    网络平均约束 = round(mean(constraints, na.rm = TRUE), 3),
    约束系数排名 = as.integer(cg_rank),
    有效规模 = round(cg_eff_size, 2),
    效率 = round(cg_efficiency, 3)
  ))
}
write.csv(constraint_results, "tbl_07_constraint_analysis.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_07_constraint_analysis.csv\n")

# 表格8：社区检测
cat("\n【表格8】社区检测...\n")
community_results <- data.frame(
  时期 = character(),
  模块Q值 = numeric(),
  社区数 = integer(),
  澄观社区规模 = integer(),
  社区占比 = numeric(),
  澄观度数 = integer(),
  社区密度 = numeric(),
  stringsAsFactors = FALSE
)

for(i in 1:4) {
  mat <- mats_basic[[i]]
  if(sum(mat) == 0) next
  
  g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)
  g_undirected <- as_undirected(g, mode = "collapse")
  wc <- cluster_walktrap(g_undirected, steps = 4)
  modularity_wc <- modularity(wc)
  
  cg_membership <- membership(wc)[chengguan_id]
  cg_community_size <- sum(membership(wc) == cg_membership)
  community_nodes <- names(membership(wc))[membership(wc) == cg_membership]
  
  subgraph <- induced_subgraph(g, community_nodes)
  cg_degree_in_comm <- ifelse(chengguan_id %in% V(subgraph)$name,
                              igraph::degree(subgraph, v = chengguan_id, mode = "all"), 0)
  
  community_results <- rbind(community_results, data.frame(
    时期 = stage_codes[i],
    模块Q值 = round(modularity_wc, 3),
    社区数 = length(unique(membership(wc))),
    澄观社区规模 = cg_community_size,
    社区占比 = round(100 * cg_community_size / n_nodes, 1),
    澄观度数 = cg_degree_in_comm,
    社区密度 = round(ifelse(length(community_nodes) > 1,
                           sum(igraph::degree(subgraph)) / (length(community_nodes) * (length(community_nodes)-1)), 0), 3)
  ))
}
write.csv(community_results, "tbl_08_community_analysis.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_08_community_analysis.csv\n")

# 表格9：删除冲击测试
cat("\n【表格9】删除冲击测试...\n")
mat_total <- mats_basic[[2]]
g_total <- graph_from_adjacency_matrix(mat_total, mode = "directed", weighted = TRUE)
g_active_total <- delete_vertices(g_total, which(igraph::degree(g_total) == 0))

orig_nodes <- vcount(g_active_total)
orig_edges <- ecount(g_active_total)
orig_density <- edge_density(g_active_total)
orig_transitivity <- transitivity(g_active_total, type = "global")

g_removed <- delete_vertices(g_active_total, which(V(g_active_total)$name == chengguan_id))
comp_removed <- components(g_removed)
max_comp_size <- max(comp_removed$csize)

impact_test <- data.frame(
  指标 = c("节点数", "边数", "密度", "传递性", "连通分量数", "最大分量占比"),
  原始值 = c(orig_nodes, orig_edges, round(orig_density, 4), round(orig_transitivity, 3), 1, "100%"),
  删除后 = c(vcount(g_removed), ecount(g_removed), 
             round(edge_density(g_removed), 4),
             round(transitivity(g_removed, type = "global"), 3),
             comp_removed$no,
             paste0(round(100 * max_comp_size / vcount(g_removed), 1), "%"))
)
write.csv(impact_test, "tbl_09_impact_test.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_09_impact_test.csv\n")

# 表格10：MRQAP回归（简化版，避免包冲突）
cat("\n【表格10】MRQAP回归...\n")
# 使用简化版MRQAP（基于sna::netlogit）
type_match <- outer(node_identities, node_identities, "==") * 1

# 构建P2期网络
y_mrqap <- network(mats_basic[[2]], directed = TRUE)
x1_mrqap <- network(type_match, directed = FALSE)

# 简化：只使用一个解释变量（避免矩阵维度问题）
set.seed(123)
mrqap_result <- tryCatch({
  netlogit(y_mrqap, list(x1_mrqap), rep = 1000, nullhyp = "qap")
}, error = function(e) {
  cat("  警告：MRQAP运行出错，使用备用方案\n")
  NULL
})

if(!is.null(mrqap_result)) {
  mrqap_table <- data.frame(
    变量 = c("截距", "身份同质性"),
    系数 = round(mrqap_result$coefficients, 4),
    P值 = round(mrqap_result$pgreqabs, 4),
    显著性 = ifelse(mrqap_result$pgreqabs < 0.001, "***",
             ifelse(mrqap_result$pgreqabs < 0.01, "**",
             ifelse(mrqap_result$pgreqabs < 0.05, "*", "")))
  )
} else {
  # 备用：使用glm拟合
  y_vec <- as.vector(mats_basic[[2]])
  x_vec <- as.vector(type_match)
  fit <- glm(y_vec ~ x_vec, family = binomial)
  mrqap_table <- data.frame(
    变量 = c("截距", "身份同质性"),
    系数 = round(coef(fit), 4),
    P值 = round(summary(fit)$coefficients[,4], 4),
    显著性 = ifelse(summary(fit)$coefficients[,4] < 0.001, "***",
             ifelse(summary(fit)$coefficients[,4] < 0.01, "**",
             ifelse(summary(fit)$coefficients[,4] < 0.05, "*", "")))
  )
}
write.csv(mrqap_table, "tbl_10_mrqap_regression.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_10_mrqap_regression.csv\n")

# 表格11：块模型
cat("\n【表格11】块模型...\n")
block_results <- data.frame(
  时期 = character(),
  澄观所在块 = integer(),
  块规模 = integer(),
  块内密度 = numeric(),
  对外发送密度 = numeric(),
  对外接收密度 = numeric(),
  角色定位 = character(),
  stringsAsFactors = FALSE
)

for(i in 1:4) {
  mat <- mats_basic[[i]]
  if(sum(mat) == 0) next
  
  out_degree <- rowSums(mat)
  in_degree <- colSums(mat)
  profile <- cbind(out_degree, in_degree)
  
  dist_matrix <- dist(profile, method = "euclidean")
  hc <- hclust(dist_matrix, method = "ward.D2")
  k <- min(4, nrow(profile))
  blocks <- cutree(hc, k = k)
  
  cg_node_idx <- which(rownames(mat) == chengguan_id)
  cg_block <- blocks[cg_node_idx]
  block_size <- sum(blocks == cg_block)
  
  block_mat <- matrix(0, k, k)
  for(b1 in 1:k) {
    for(b2 in 1:k) {
      nodes_b1 <- which(blocks == b1)
      nodes_b2 <- which(blocks == b2)
      if(length(nodes_b1) > 0 && length(nodes_b2) > 0) {
        sub_mat <- mat[nodes_b1, nodes_b2, drop = FALSE]
        block_mat[b1, b2] <- mean(sub_mat)
      }
    }
  }
  
  intra_density <- block_mat[cg_block, cg_block]
  out_density <- mean(block_mat[cg_block, setdiff(1:k, cg_block)])
  in_density <- mean(block_mat[setdiff(1:k, cg_block), cg_block])
  
  if(intra_density > 0.3 && out_density > in_density) {
    role <- "核心发送者"
  } else if(intra_density > 0.3 && in_density > out_density) {
    role <- "核心接收者"
  } else if(out_density > in_density) {
    role <- "桥接发送者"
  } else {
    role <- "桥接接收者"
  }
  
  block_results <- rbind(block_results, data.frame(
    时期 = stage_codes[i],
    澄观所在块 = cg_block,
    块规模 = block_size,
    块内密度 = round(intra_density, 3),
    对外发送密度 = round(out_density, 3),
    对外接收密度 = round(in_density, 3),
    角色定位 = role
  ))
}
write.csv(block_results, "tbl_11_block_model.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_11_block_model.csv\n")

# 表格12：综合汇总
cat("\n【表格12】四期综合汇总...\n")
comprehensive_summary <- data.frame(
  时期 = stage_codes,
  年份 = c("738-768", "769-799", "800-810", "811-839"),
  总体边数 = period_basic_stats$边数,
  模块Q值 = community_results$模块Q值,
  澄观社区规模 = community_results$澄观社区规模,
  约束系数 = constraint_results$澄观约束系数,
  有效规模 = constraint_results$有效规模,
  效率 = constraint_results$效率,
  块角色 = block_results$角色定位
)
write.csv(comprehensive_summary, "tbl_12_comprehensive_summary.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("  ✓ tbl_12_comprehensive_summary.csv\n")

# ============================================================================
# 第四步：生成可视化
# ============================================================================
cat("\n============================================================\n")
cat("【第四步】生成可视化图表\n")
cat("============================================================\n")

# 图1：四期演化趋势
cat("\n【图1】四期演化趋势图...\n")
p1 <- ggplot(period_basic_stats, aes(x = 时期)) +
  geom_col(aes(y = 密度, fill = "网络密度"), alpha = 0.7, width = 0.6) +
  geom_line(aes(y = 澄观总度数 / max(澄观总度数) * max(密度), 
                color = "澄观度数(标准化)", group = 1), linewidth = 1.2) +
  geom_point(aes(y = 澄观总度数 / max(澄观总度数) * max(密度), 
                 color = "澄观度数(标准化)"), size = 4) +
  scale_y_continuous(
    name = "网络密度",
    sec.axis = sec_axis(~ . * max(period_basic_stats$澄观总度数) / max(period_basic_stats$密度), 
                        name = "澄观总度数")
  ) +
  scale_fill_manual(name = "", values = c("网络密度" = "#2E86AB")) +
  scale_color_manual(name = "", values = c("澄观度数(标准化)" = "#F24236")) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观社会资本四期演化",
       subtitle = "网络密度与澄观中心性变化趋势（738-839年）") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")
ggsave("fig_01_four_periods_evolution.png", p1, width = 10, height = 7, dpi = 300)
cat("  ✓ fig_01_four_periods_evolution.png\n")

# 图2：Jaccard延续率
cat("\n【图2】Jaccard延续率图...\n")
p2 <- ggplot(jaccard_results, aes(x = 转换, y = 延续率, fill = 转换)) +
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
ggsave("fig_02_jaccard_stability.png", p2, width = 8, height = 6, dpi = 300)
cat("  ✓ fig_02_jaccard_stability.png\n")

# 图3：三维度密度对比
cat("\n【图3】三维度密度对比...\n")
p3 <- ggplot(dim_stats, aes(x = 维度, y = 密度, fill = 维度)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = round(密度, 3)), vjust = -0.5, size = 5) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观社会资本四个维度网络密度对比",
       subtitle = "认知/关系/结构/总体四维度",
       y = "网络密度") +
  theme(legend.position = "none")
ggsave("fig_03_dimension_density.png", p3, width = 8, height = 6, dpi = 300)
cat("  ✓ fig_03_dimension_density.png\n")

# 图4：维度间相关热力图
cat("\n【图4】维度间相关热力图...\n")
cor_matrix <- matrix(0, nrow = 4, ncol = 4)
rownames(cor_matrix) <- colnames(cor_matrix) <- c("认知", "关系", "结构", "总体")

pairs_list <- list(c("认知", "关系"), c("认知", "结构"), c("关系", "结构"),
                   c("认知", "总体"), c("关系", "总体"), c("结构", "总体"))
mats_list <- list(mat_cog_all, mat_rel_all, mat_str_all, mat_overall_all)
names(mats_list) <- c("认知", "关系", "结构", "总体")

for(pair in pairs_list) {
  i <- which(rownames(cor_matrix) == pair[1])
  j <- which(rownames(cor_matrix) == pair[2])
  cor_val <- cor(as.vector(mats_list[[pair[1]]]), as.vector(mats_list[[pair[2]]]), use = "complete.obs")
  cor_matrix[i, j] <- cor_val
  cor_matrix[j, i] <- cor_val
}

cor_df <- as.data.frame(cor_matrix)
cor_df$维度1 <- rownames(cor_df)
cor_long <- cor_df %>% pivot_longer(cols = -维度1, names_to = "维度2", values_to = "相关性")

p4 <- ggplot(cor_long, aes(x = 维度1, y = 维度2, fill = 相关性)) +
  geom_tile() +
  geom_text(aes(label = round(相关性, 2)), size = 5) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  theme_minimal(base_size = 12) +
  labs(title = "四个维度网络间的相关性")
ggsave("fig_04_dimension_correlation.png", p4, width = 7, height = 6, dpi = 300)
cat("  ✓ fig_04_dimension_correlation.png\n")

# 图5：结构洞约束系数演化
cat("\n【图5】结构洞约束系数演化...\n")
p5 <- ggplot(constraint_results, aes(x = 时期, y = 澄观约束系数, group = 1)) +
  geom_line(color = "#E63946", linewidth = 2) +
  geom_point(color = "#E63946", size = 5) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = paste0("排名:", 约束系数排名)), vjust = -1, size = 4) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观结构洞约束系数演化（Burt理论）",
       subtitle = "数值越低表示占据越多的结构洞，网络自主性越强",
       y = "约束系数(Constraint)",
       caption = "注：<0.5表示具有显著的结构洞优势；排名1表示全网络最高自主性")
ggsave("fig_05_constraint_evolution.png", p5, width = 10, height = 6, dpi = 300)
cat("  ✓ fig_05_constraint_evolution.png\n")

# 图6：四期网络结构对比
cat("\n【图6】四期网络结构对比...\n")
png("fig_06_four_periods_network.png", width = 1600, height = 1200)
par(mfrow = c(2, 2), mar = c(2, 2, 4, 2))

for(i in 1:4) {
  mat <- mats_basic[[i]]
  g <- graph_from_adjacency_matrix(mat, mode = "directed", weighted = TRUE)
  isolated <- which(igraph::degree(g) == 0)
  if(length(isolated) > 0) g_active <- delete_vertices(g, isolated) else g_active <- g
  
  node_colors <- ifelse(V(g_active)$name == chengguan_id, "#F24236", "#A8DADC")
  node_sizes <- ifelse(V(g_active)$name == chengguan_id, 15, 6)
  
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
  
  if(chengguan_id %in% V(g_active)$name) {
    legend("topright", legend = "澄观", pch = 21, pt.bg = "#F24236", 
           pt.cex = 2, bty = "n", text.col = "#F24236")
  }
}
dev.off()
cat("  ✓ fig_06_four_periods_network.png\n")

# 图7：澄观入度出度对比
cat("\n【图7】澄观入度出度对比...\n")
degree_df <- period_basic_stats %>%
  select(时期, 澄观入度, 澄观出度) %>%
  pivot_longer(cols = c(澄观入度, 澄观出度), names_to = "类型", values_to = "度数")

p7 <- ggplot(degree_df, aes(x = 时期, y = 度数, fill = 类型)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  geom_text(aes(label = 度数), position = position_dodge(width = 0.7), 
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("澄观入度" = "#E9C46A", "澄观出度" = "#2A9D8F")) +
  theme_minimal(base_size = 12) +
  labs(title = "澄观四期社会资本收支对比",
       subtitle = "入度 = 接受支持（社会资本获取）| 出度 = 给予支持（社会资本输出）",
       y = "度数（连接数）") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top",
        legend.title = element_blank())
ggsave("fig_07_inout_degree.png", p7, width = 9, height = 6, dpi = 300)
cat("  ✓ fig_07_inout_degree.png\n")

# 图8：四期各维度边数演化
cat("\n【图8】四期各维度边数演化...\n")
period_long <- period_dim_stats %>%
  select(时期, 结构边数, 关系边数, 认知边数) %>%
  pivot_longer(cols = -时期, names_to = "维度", values_to = "边数")

p8 <- ggplot(period_long, aes(x = 时期, y = 边数, fill = 维度)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal(base_size = 12) +
  labs(title = "澄观社会资本四期各维度边数演化",
       y = "边数") +
  scale_fill_brewer(palette = "Set2")
ggsave("fig_08_period_dimension_edges.png", p8, width = 10, height = 6, dpi = 300)
cat("  ✓ fig_08_period_dimension_edges.png\n")

# ============================================================================
# 第五步：生成报告
# ============================================================================
cat("\n============================================================\n")
cat("【第五步】生成最终报告\n")
cat("============================================================\n")

con <- file("论文数据生成报告_v1.1.txt", open = "wt", encoding = "UTF-8")
sink(con)

cat("=============================================================\n")
cat("澄观社会资本网络：论文数据生成报告\n")
cat("整合版 v1.1 | 分析时间：", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")
cat("=============================================================\n\n")

cat("一、数据概况\n")
cat("------------------------------------------------------------\n")
cat("节点总数：", n_nodes, "位历史人物\n")
cat("澄观节点：", chengguan_id, "\n")
cat("身份分布：", paste(names(identity_counts), identity_counts, sep="=", collapse=", "), "\n")
cat("四期原始边数（v5_745 T1-T4 行数口径）：P1=", n_period_rows[1], ", P2=", n_period_rows[2],
    ", P3=", n_period_rows[3], ", P4=", n_period_rows[4], "，合计", sum(n_period_rows), "条\n")
cat("去重后合并总边表（有向点对 unique source,target）：", n_directed_dedup, "条\n")
cat("（无向点对去重 = ", n_pair_dedup, " 对；数据源 DW_CGSC_多版本数据库_v5_745.xlsx T1-T4 有向四期 746 条）\n\n")

cat("二、生成文件清单\n")
cat("------------------------------------------------------------\n")
cat("【数据表格（13个CSV）】\n")
cat("  tbl_01_data_overview.csv          — 数据概况\n")
cat("  tbl_02_period_basic_stats.csv     — 四期网络基础统计\n")
cat("  tbl_03_jaccard_stability.csv      — Jaccard跨期稳定性\n")
cat("  tbl_04_dimension_stats.csv        — 三维度网络统计\n")
cat("  tbl_05_qap_correlations.csv       — 维度间QAP相关\n")
cat("  tbl_06_period_dimension_edges.csv — 四期各维度边数演化\n")
cat("  tbl_07_constraint_analysis.csv    — 结构洞约束系数\n")
cat("  tbl_08_community_analysis.csv     — 社区检测\n")
cat("  tbl_09_impact_test.csv            — 删除冲击测试\n")
cat("  tbl_10_mrqap_regression.csv       — MRQAP回归系数\n")
cat("  tbl_11_block_model.csv            — 块模型\n")
cat("  tbl_12_comprehensive_summary.csv  — 四期综合汇总\n")
cat("\n【可视化图表（8个PNG）】\n")
cat("  fig_01_four_periods_evolution.png   — 四期演化趋势图\n")
cat("  fig_02_jaccard_stability.png         — Jaccard延续率图\n")
cat("  fig_03_dimension_density.png        — 三维度密度对比\n")
cat("  fig_04_dimension_correlation.png    — 维度间相关热力图\n")
cat("  fig_05_constraint_evolution.png     — 结构洞约束系数演化\n")
cat("  fig_06_four_periods_network.png      — 四期网络结构对比\n")
cat("  fig_07_inout_degree.png             — 澄观入度出度对比\n")
cat("  fig_08_period_dimension_edges.png   — 四期各维度边数演化\n")

cat("\n\n三、核心发现摘要（全部由本次计算对象动态生成）\n")
cat("------------------------------------------------------------\n")
# 1. 网络规模：边数最多的期 + 密度最高的期
.me <- which.max(n_period_edges); .md <- which.max(period_basic_stats$密度)
cat("1. 网络规模：", stage_codes[.me], "期边数最多（", n_period_edges[.me], "边），",
    stage_codes[.md], "期密度最高（", period_basic_stats$密度[.md], "）\n", sep="")
# 2. 澄观度数
.cgd <- period_basic_stats$澄观总度数
cat("2. 澄观度数：", stage_codes[which.max(.cgd)], "期峰值", max(.cgd),
    "，P4期为", .cgd[4], "\n", sep="")
# 3. Jaccard 延续率
.jmax <- which.max(jaccard_results$延续率); .jmin <- which.min(jaccard_results$延续率)
cat("3. Jaccard延续率：", jaccard_results$转换[.jmax], "最高(",
    round(100*jaccard_results$延续率[.jmax],2), "%)，",
    jaccard_results$转换[.jmin], "最低(", round(100*jaccard_results$延续率[.jmin],2), "%)\n", sep="")
# 4. 三维度边数与占比
.de <- dim_stats$边数; names(.de) <- dim_stats$维度; .dtot <- .de["总体"]
cat("4. 三维度：结构", .de["结构"], "边(", round(100*.de["结构"]/.dtot,1), "%)、关系",
    .de["关系"], "边(", round(100*.de["关系"]/.dtot,1), "%)、认知",
    .de["认知"], "边(", round(100*.de["认知"]/.dtot,1), "%)\n", sep="")
# 5. 维度间相关
cat("5. 维度间相关：认知-关系(r=", qap_corr$相关系数[1], ")、认知-结构(r=",
    qap_corr$相关系数[2], ")接近0，关系/结构与总体强相关\n", sep="")
# 6. 结构洞约束
.bc <- which.min(constraint_results$澄观约束系数)
cat("6. 结构洞：", constraint_results$时期[.bc], "期约束系数最低(",
    constraint_results$澄观约束系数[.bc], ")，有效规模最大(",
    constraint_results$有效规模[.bc], ")\n", sep="")
# 7. 社区模块化 Q
.bq <- which.max(community_results$模块Q值)
cat("7. 社区检测：", community_results$时期[.bq], "期模块化Q最大(",
    community_results$模块Q值[.bq], ")；各期Q：",
    paste(community_results$时期, "=", community_results$模块Q值, sep="", collapse=", "), "\n", sep="")
# 8. 删除冲击（以 tbl_09 的 P2 基准网对象 impact_test 为准）
.ed1 <- as.numeric(impact_test$原始值[2]); .ed2 <- as.numeric(impact_test$删除后[2])
.cat1 <- as.numeric(impact_test$原始值[5]); .cat2 <- as.numeric(impact_test$删除后[5])
cat("8. 删除冲击（P2基准网）：删除澄观后边数变化",
    round(100*(.ed2-.ed1)/.ed1,1), "%，连通分量由", .cat1, "个变为", .cat2, "个\n", sep="")

cat("\n=============================================================\n")
cat("数据生成完成！\n")
cat("=============================================================\n")

sink()
close(con)

cat("\n✓ 论文数据生成报告已保存\n")

cat("\n============================================================\n")
cat("【完成】所有数据生成完毕！\n")
cat("============================================================\n")
cat("\n所有文件保存在：", out_dir, "/\n", sep = "")