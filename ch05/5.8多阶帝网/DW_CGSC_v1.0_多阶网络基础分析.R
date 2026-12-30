# ============================================================
# 澄观社会资本网络 0-3阶多阶网络分析 (1335n + 2385e)
# 修复版v5：强制检查原始数据，手动映射MO/MA编码
# ============================================================

# 1. 加载必要的包 --------------------------------------------
packages <- c("igraph", "dplyr", "readxl", "writexl", "ggplot2", 
              "tidyr", "scales", "knitr", "stringr")
for(pkg in packages){
  if(!require(pkg, character.only = TRUE, quietly = TRUE)){
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\01多阶1334n_2383e_网络分析v5.R 迁移
# 数据源/输出统一指向本节目录；数据清洗、11节点MO/MA手动映射逻辑均未改动
# ------------------------------------------------------------

# 2. 设置工作路径与读取数据 ----------------------------------
base_path <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
file_path <- file.path(base_path, "多阶(1335n+2385e)边表.xlsx")

# 读取节点表和边表
nodes_raw <- read_excel(file_path, sheet = "nodes1335")
edges <- read_excel(file_path, sheet = "edges2385")

cat("===== 数据读取成功 =====\n")
cat("节点表:", nrow(nodes_raw), "行 x", ncol(nodes_raw), "列\n")
cat("原始列名:", paste(names(nodes_raw), collapse = ", "), "\n\n")

# 3. 检查原始数据中哪些行的第一列不是A开头
cat("===== 检查原始数据中第一列非A开头的行 =====\n")
nodes_raw$is_a_start <- grepl("^A[0-9]", nodes_raw[[1]])
nodes_raw$is_m_start <- grepl("^M[AO][0-9]", nodes_raw[[1]])

cat("第一列A开头的行数:", sum(nodes_raw$is_a_start), "\n")
cat("第一列M开头的行数:", sum(nodes_raw$is_m_start), "\n")
cat("第一列非A/M开头的行数:", sum(!nodes_raw$is_a_start & !nodes_raw$is_m_start), "\n\n")

# 显示非A/M开头的行
cat("第一列非A/M开头的行样例:\n")
non_am <- nodes_raw %>% filter(!is_a_start & !is_m_start) %>% head(20)
print(non_am %>% select(1, 2, 3, 4))

# 4. 手动建立列映射
cat("\n===== 手动建立ID-Label映射 =====\n")

# 根据Excel截图，手动建立映射表
# 这些节点的第一列是MO/MA编码，第二列是人名
manual_mapping <- data.frame(
  id = c("MO13", "MO12", "MA26", "MA08", "MA11", "MA29", "MO03", "MO19", "MO25", "MO26", "MO01"),
  label = c("慧量", "慧云", "杜羔", "高郢", "梁守谦", "郑元", "淮南法藏", "智恺", "玄珪", "智辉", "体真"),
  stringsAsFactors = FALSE
)

cat("手动映射表:\n")
print(manual_mapping)

# 5. 处理节点表
# 策略：先按常规方式处理，然后对非A开头的行应用手动映射
nodes <- nodes_raw %>%
  select(-is_a_start, -is_m_start) %>%
  rename(
    col1 = 1,  # 第一列（label或id）
    col2 = 2,  # 第二列（id或label）
    ego_layer = 3,
    data_source = 4
  ) %>%
  mutate(
    # 判断第一列是否是ID（A开头或M开头）
    is_col1_id = grepl("^[AM][0-9]", col1),

    # 基础映射
    id_base = ifelse(is_col1_id, col1, col2),
    label_base = ifelse(is_col1_id, col2, col1)
  )

# 对非A/M开头的行，应用手动映射
for(i in 1:nrow(manual_mapping)){
  mo_id <- manual_mapping$id[i]
  mo_label <- manual_mapping$label[i]

  # 找到label匹配的行
  match_rows <- which(nodes$label_base == mo_label | nodes$col1 == mo_label | nodes$col2 == mo_label)
  if(length(match_rows) > 0){
    nodes$id_base[match_rows] <- mo_id
    nodes$label_base[match_rows] <- mo_label
    cat("已映射:", mo_label, "->", mo_id, "\n")
  }
}

# 最终选择列
nodes <- nodes %>%
  select(id = id_base, label = label_base, ego_layer, data_source)

# 6. 验证映射结果
cat("\n===== 验证映射结果 =====\n")
mo_check <- nodes %>% filter(grepl("^M[AO][0-9]", id))
cat("MO/MA编码节点数:", nrow(mo_check), "\n")
if(nrow(mo_check) > 0){
  print(mo_check)
}

# 确保ID为字符型
nodes$id <- as.character(nodes$id)
edges$id_source <- as.character(edges$id_source)
edges$id_target <- as.character(edges$id_target)

# 7. 检查重复节点ID
cat("\n===== 重复节点ID检查 =====\n")
dup_ids <- nodes$id[duplicated(nodes$id)]
cat("重复ID数量:", length(dup_ids), "\n")
if(length(dup_ids) > 0){
  cat("重复ID:", paste(unique(dup_ids), collapse = ", "), "\n")
  dup_nodes <- nodes %>% filter(id %in% dup_ids) %>% arrange(id)
  print(dup_nodes, n = Inf)
  nodes <- nodes %>% distinct(id, .keep_all = TRUE)
  cat("去重后节点数:", nrow(nodes), "\n")
} else {
  cat("无重复ID\n")
}

# 8. 检查边表中的节点是否都在节点表中
cat("\n===== ID匹配检查 =====\n")
missing_source <- setdiff(edges$id_source, nodes$id)
missing_target <- setdiff(edges$id_target, nodes$id)

cat("边表source中缺失的ID数:", length(missing_source), "\n")
if(length(missing_source) > 0){
  cat("缺失source ID:", paste(missing_source, collapse = ", "), "\n")
}
cat("边表target中缺失的ID数:", length(missing_target), "\n")
if(length(missing_target) > 0){
  cat("缺失target ID:", paste(missing_target, collapse = ", "), "\n")
}

# 如果边表中有节点不在节点表中，创建补充节点
all_missing <- unique(c(missing_source, missing_target))
if(length(all_missing) > 0){
  cat("\n创建补充节点:", length(all_missing), "个\n")

  supplement_nodes <- data.frame(
    id = all_missing,
    label = all_missing,
    ego_layer = "未知层级",
    data_source = "边表补充",
    stringsAsFactors = FALSE
  )
  nodes <- bind_rows(nodes, supplement_nodes)
} else {
  cat("\n✅ 所有边表ID均已匹配！\n")
}

cat("总节点数:", nrow(nodes), "\n\n")

# 9. 检查澄观节点
chengguan_rows <- nodes %>% filter(label == "澄观")
cat("===== 澄观节点检查 =====\n")
cat("澄观节点数:", nrow(chengguan_rows), "\n")
if(nrow(chengguan_rows) > 0){
  cat("澄观节点ID:", chengguan_rows$id[1], "\n")
  cat("澄观所在层级:", chengguan_rows$ego_layer[1], "\n\n")
}

# 10. 构建igraph网络对象
g <- graph_from_data_frame(
  d = edges[, c("id_source", "id_target")],
  vertices = nodes[, c("id", "label", "ego_layer", "data_source")],
  directed = TRUE
)

cat("===== 网络构建成功 =====\n")
cat("节点数:", vcount(g), "\n")
cat("边数:", ecount(g), "\n\n")

# 11. 各阶层级统计
cat("===== 各阶层级节点分布 =====\n")
layer_stats <- nodes %>%
  group_by(ego_layer) %>%
  summarise(节点数 = n(), .groups = "drop") %>%
  arrange(ego_layer)
print(layer_stats)
cat("\n")

# 12. 度分布分析
cat("===== 度分布统计 =====\n")
in_degree <- degree(g, mode = "in")
out_degree <- degree(g, mode = "out")
total_degree <- degree(g, mode = "all")

degree_df <- data.frame(
  id = names(total_degree),
  label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  in_degree = as.numeric(in_degree),
  out_degree = as.numeric(out_degree),
  total_degree = as.numeric(total_degree)
)

cat("入度统计:\n")
print(summary(degree_df$in_degree))
cat("\n出度统计:\n")
print(summary(degree_df$out_degree))
cat("\n总度统计:\n")
print(summary(degree_df$total_degree))

# 入度Top20
cat("\n===== 入度Top20节点 =====\n")
top_in <- degree_df %>% arrange(desc(in_degree)) %>% head(20) %>%
  select(label, ego_layer, in_degree, out_degree, total_degree)
print(top_in, row.names = FALSE)

# 出度Top20
cat("\n===== 出度Top20节点 =====\n")
top_out <- degree_df %>% arrange(desc(out_degree)) %>% head(20) %>%
  select(label, ego_layer, in_degree, out_degree, total_degree)
print(top_out, row.names = FALSE)

# 13. 澄观的网络位置
cat("\n===== 澄观网络指标 =====\n")
if(nrow(chengguan_rows) > 0){
  cg_id <- chengguan_rows$id[1]
  cg_idx <- which(V(g)$name == cg_id)

  if(length(cg_idx) > 0){
    cat("澄观入度:", degree(g, cg_idx, mode = "in"), "\n")
    cat("澄观出度:", degree(g, cg_idx, mode = "out"), "\n")
    cat("澄观总度:", degree(g, cg_idx, mode = "all"), "\n")
    cat("澄观中介中心性:", betweenness(g, cg_idx, directed = TRUE), "\n")
    ev <- tryCatch(eigen_centrality(g, directed = TRUE)$vector[cg_idx], error = function(e) NA)
    cat("澄观特征向量中心性:", ev, "\n")
  }
}

# 14. 网络整体指标
cat("\n===== 网络整体指标 =====\n")
cat("网络密度:", edge_density(g), "\n")
cat("直径(弱连通):", diameter(g, directed = FALSE), "\n")
cat("传递性:", transitivity(g, type = "global"), "\n")

# 15. 各阶层平均度
cat("\n===== 各阶层平均度指标 =====\n")
layer_degree <- degree_df %>%
  group_by(ego_layer) %>%
  summarise(
    节点数 = n(),
    平均入度 = round(mean(in_degree), 2),
    平均出度 = round(mean(out_degree), 2),
    平均总度 = round(mean(total_degree), 2),
    最大入度 = max(in_degree),
    最大出度 = max(out_degree),
    .groups = "drop"
  )
print(layer_degree)

# 16. 导出结果
output_dir <- file.path(base_path, "多阶网络分析结果_v5")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

write_xlsx(list(
  节点度指标 = degree_df,
  各阶层统计 = layer_stats,
  各阶层度指标 = layer_degree
), path = file.path(output_dir, "多阶网络分析指标.xlsx"))

cat("\n===== 结果已导出到:", output_dir, "=====\n")
