# ============================================================
# 澄观社会资本网络 0-3阶多阶网络分析 - 完整修复版
# 包含：数据重新加载 + 所有高级分析
# ============================================================

# 1. 加载必要的包
packages <- c("igraph", "dplyr", "readxl", "writexl", "ggplot2", 
              "tidyr", "scales", "knitr", "stringr", "ggraph", 
              "tidygraph", "RColorBrewer")
for(pkg in packages){
  if(!require(pkg, character.only = TRUE, quietly = TRUE)){
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\02多阶网络_完整分析_独立版.R 迁移
# 数据源/输出统一指向本节目录；数据清洗、11节点MO/MA手动映射、结构洞/社区分析逻辑均未改动
# ------------------------------------------------------------

# 2. 设置工作路径与读取数据
base_path <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
file_path <- file.path(base_path, "多阶(1335n+2385e)边表.xlsx")

nodes_raw <- read_excel(file_path, sheet = "nodes1335")
edges <- read_excel(file_path, sheet = "edges2385")

# 3. 数据清洗（完整v5逻辑）
nodes <- nodes_raw %>%
  rename(col1 = label, col2 = id) %>%
  mutate(
    is_col1_id = grepl("^[AM][0-9]", col1),
    id_base = ifelse(is_col1_id, col1, col2),
    label_base = ifelse(is_col1_id, col2, col1)
  ) %>%
  select(id = id_base, label = label_base, ego_layer, data_source)

# 手动映射
manual_mapping <- data.frame(
  id = c("MO13", "MO12", "MA26", "MA08", "MA11", "MA29", "MO03", "MO19", "MO25", "MO26", "MO01"),
  label = c("慧量", "慧云", "杜羔", "高郢", "梁守谦", "郑元", "淮南法藏", "智恺", "玄珪", "智辉", "体真"),
  stringsAsFactors = FALSE
)

for(i in 1:nrow(manual_mapping)){
  mo_id <- manual_mapping$id[i]
  mo_label <- manual_mapping$label[i]
  match_rows <- which(nodes$label == mo_label | nodes$id == mo_label)
  if(length(match_rows) > 0){
    nodes$id[match_rows] <- mo_id
    nodes$label[match_rows] <- mo_label
  }
}

nodes$id <- as.character(nodes$id)
edges$id_source <- as.character(edges$id_source)
edges$id_target <- as.character(edges$id_target)

# 检查缺失
missing_source <- setdiff(edges$id_source, nodes$id)
missing_target <- setdiff(edges$id_target, nodes$id)
all_missing <- unique(c(missing_source, missing_target))
if(length(all_missing) > 0){
  supplement_nodes <- data.frame(
    id = all_missing, label = all_missing,
    ego_layer = "未知层级", data_source = "边表补充",
    stringsAsFactors = FALSE
  )
  nodes <- bind_rows(nodes, supplement_nodes)
}

# 构建网络
g <- graph_from_data_frame(
  d = edges[, c("id_source", "id_target")],
  vertices = nodes[, c("id", "label", "ego_layer", "data_source")],
  directed = TRUE
)

# 4. 计算所有网络指标
in_degree <- degree(g, mode = "in")
out_degree <- degree(g, mode = "out")
total_degree <- degree(g, mode = "all")
betweenness_vals <- igraph::betweenness(g, directed = TRUE)

# 创建 degree_df
degree_df <- data.frame(
  id = names(total_degree),
  label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  in_degree = as.numeric(in_degree),
  out_degree = as.numeric(out_degree),
  total_degree = as.numeric(total_degree),
  btwn = as.numeric(betweenness_vals),
  stringsAsFactors = FALSE
)

# 5. 结构洞分析
# Burt 结构洞按“无向简单图”计算：互惠对折为一条，避免同一对被 p_ij 的分母重复计权
gu <- igraph::simplify(igraph::as.undirected(g, mode = "collapse"), edge.attr.comb = "ignore")
cs <- igraph::constraint(gu)
if (is.null(names(cs))) names(cs) <- V(gu)$name
constraint_score <- as.numeric(cs[match(V(g)$name, names(cs))])

# 有效规模（Burt）：ES = n − 2t/n，n = 无向邻居数，t = 邻居之间连边数
vn <- V(gu)$name
es <- vapply(vn, function(vv){
  tryCatch({
    nb <- igraph::neighbors(gu, vv)
    n_ego <- length(nb)
    if (n_ego < 2) return(0)
    n_ego - 2 * igraph::ecount(igraph::induced_subgraph(gu, nb)) / n_ego
  }, error = function(e) NA_real_)
}, numeric(1))
effective_size_score <- as.numeric(es[match(V(g)$name, vn)])

structural_holes_df <- data.frame(
  id = V(g)$name, label = V(g)$label, ego_layer = V(g)$ego_layer,
  degree = as.numeric(total_degree),
  constraint = round(constraint_score, 4),
  effective_size = round(effective_size_score, 2),
  structural_hole_advantage = round((1 - constraint_score) * effective_size_score, 2)
)

cat("===== 结构洞Top20（低约束）=====\n")
top_holes <- structural_holes_df %>% arrange(constraint) %>% head(20) %>%
  select(label, ego_layer, degree, constraint, effective_size, structural_hole_advantage)
print(top_holes, row.names = FALSE)

cat("\n===== 澄观结构洞指标 =====\n")
cg_hole <- structural_holes_df %>% filter(id == "A001755")
if(nrow(cg_hole) > 0){
  cat("约束系数:", cg_hole$constraint, "\n")
  cat("有效规模:", cg_hole$effective_size, "\n")
  cat("结构洞优势:", cg_hole$structural_hole_advantage, "\n")
}

cat("\n===== 各阶层结构洞 =====\n")
layer_holes <- structural_holes_df %>%
  group_by(ego_layer) %>%
  summarise(
    节点数 = n(),
    平均约束 = round(mean(constraint, na.rm = TRUE), 4),
    平均有效规模 = round(mean(effective_size, na.rm = TRUE), 2),
    平均结构洞优势 = round(mean(structural_hole_advantage, na.rm = TRUE), 2),
    .groups = "drop"
  )
print(layer_holes)

# 6. 社区发现
# ============================================================
# Louvain 统一口径（全章共用，勿在别处另写 cluster_louvain）
# 1) 只吃「边对」输入（起点列、终点列），内部统一做 pmin/pmax 对称化 + 去自环 + 去重 + 字典序排序，
#    因此任何脚本、任何建图顺序，只要边集合相同，得到的图与划分必然相同；
# 2) 无向简单图，不加权；
# 3) 1:5000 次固定种子重启，取模块度 Q 最大者（消除 Louvain 的随机性依赖）。
# ============================================================
louvain_std <- function(from, to, nstart = 5000) {
  f <- trimws(as.character(from)); tt <- trimws(as.character(to))
  keep <- !is.na(f) & !is.na(tt) & f != tt
  a <- pmin(f, tt)[keep]; b <- pmax(f, tt)[keep]
  el <- unique(data.frame(a = a, b = b, stringsAsFactors = FALSE))
  el <- el[order(el$a, el$b), , drop = FALSE]
  gu <- igraph::graph_from_edgelist(as.matrix(el), directed = FALSE)
  best <- NULL; bestQ <- -Inf
  for (s0 in seq_len(nstart)) {
    set.seed(s0); lv <- igraph::cluster_louvain(gu, weights = NA)
    q <- igraph::modularity(lv)
    if (q > bestQ + 1e-9) { bestQ <- q; best <- lv }
  }
  best
}
# 加权版：道级聚合图（边权 = 道间无向边数），平行边权求和
louvain_std_w <- function(from, to, weight, nstart = 5000) {
  f <- as.character(from); tt <- as.character(to)
  keep <- !is.na(f) & !is.na(tt) & f != tt
  a <- pmin(f, tt)[keep]; b <- pmax(f, tt)[keep]; w <- weight[keep]
  key <- paste(a, b, sep = "\r")
  ws <- tapply(w, key, sum)
  parts <- do.call(rbind, strsplit(names(ws), "\r", fixed = TRUE))
  df <- data.frame(a = parts[, 1], b = parts[, 2], w = as.numeric(ws), stringsAsFactors = FALSE)
  df <- df[order(df$a, df$b), , drop = FALSE]
  gu <- igraph::graph_from_edgelist(as.matrix(df[, 1:2]), directed = FALSE)
  igraph::E(gu)$weight <- df$w
  best <- NULL; bestQ <- -Inf
  for (s0 in seq_len(nstart)) {
    set.seed(s0); lv <- igraph::cluster_louvain(gu, weights = igraph::E(gu)$weight)
    q <- igraph::modularity(lv)
    if (q > bestQ + 1e-9) { bestQ <- q; best <- lv }
  }
  best
}
el_g <- igraph::as_edgelist(g, names = TRUE)
comm_louvain <- louvain_std(el_g[, 1], el_g[, 2])
V(g)$community <- igraph::membership(comm_louvain)[V(g)$name]

community_df <- data.frame(
  id = V(g)$name, label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  community = as.numeric(igraph::membership(comm_louvain)[V(g)$name]),
  stringsAsFactors = FALSE
)

comm_stats <- community_df %>%
  group_by(community) %>%
  summarise(
    节点数 = n(),
    包含澄观 = sum(id == "A001755") > 0,
    主要层级 = names(sort(table(ego_layer), decreasing = TRUE))[1],
    .groups = "drop"
  ) %>% arrange(desc(节点数))

cat("\n===== 社区统计（Louvain）=====\n")
print(comm_stats, n = 20)

cg_comm <- community_df %>% filter(id == "A001755") %>% pull(community)
cg_comm_members <- community_df %>% filter(community == cg_comm)
cat("\n澄观所在社区:", cg_comm, "，节点数:", nrow(cg_comm_members), "\n")
cat("澄观社区层级分布:\n")
print(table(cg_comm_members$ego_layer))

# 7. 跨层桥梁节点
cat("\n===== 2-阶桥梁节点Top10 =====\n")
bridge_nodes <- degree_df %>%
  filter(ego_layer == "2-阶(扩展)") %>%
  arrange(desc(btwn)) %>%
  head(10) %>%
  select(label, in_degree, out_degree, total_degree, btwn)
print(bridge_nodes, row.names = FALSE)

# 8. 3-阶远端节点入度来源
cat("\n===== 指向3-阶远端节点的边来源 =====\n")
distant_in <- edges %>%
  left_join(nodes %>% select(id, target_layer = ego_layer), by = c("id_target" = "id")) %>%
  left_join(nodes %>% select(id, source_layer = ego_layer), by = c("id_source" = "id")) %>%
  filter(target_layer == "3-阶(远端)") %>%
  group_by(source_layer) %>%
  summarise(指向远端边数 = n(), .groups = "drop")
print(distant_in)

# 9. 澄观Ego网络
cg_idx <- which(V(g)$name == "A001755")
cg_ego <- induced_subgraph(g, c(cg_idx, neighbors(g, cg_idx, mode = "all")))
cat("\n===== 澄观Ego网络 =====\n")
cat("节点数:", vcount(cg_ego), "\n")
cat("边数:", ecount(cg_ego), "\n")
cat("密度:", edge_density(cg_ego), "\n")

# 10. 各社区核心节点Top3
cat("\n===== 各社区核心节点（Top3度）=====\n")
for(comm_id in 1:5){
  comm_nodes <- community_df %>% 
    filter(community == comm_id) %>%
    left_join(degree_df %>% select(id, total_degree), by = "id") %>%
    arrange(desc(total_degree)) %>%
    head(3)

  cat("\n社区", comm_id, "核心节点:\n")
  print(comm_nodes %>% select(label, ego_layer, total_degree), row.names = FALSE)
}

# 11. 导出结果
output_dir <- file.path(base_path, "多阶网络高级分析")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

write_xlsx(list(
  结构洞指标 = structural_holes_df,
  结构洞Top20 = top_holes,
  各阶层结构洞 = layer_holes,
  社区分配 = community_df,
  社区统计 = comm_stats,
  澄观社区成员 = cg_comm_members,
  跨层桥梁节点 = bridge_nodes,
  远端边来源 = distant_in
), path = file.path(output_dir, "高级分析指标_完整版.xlsx"))

cat("\n===== 所有分析完成 =====\n")
cat("输出目录:", output_dir, "\n")
