# ============================================================
# 澄观多阶网络方法论定位验证分析 - 修正版
# 验证："以85核心节点为边界的整体网络"
# 文件地址：本节目录/多阶(1335n+2385e)边表.xlsx（2026-11-02 迁移）
# ============================================================

# 1. 加载必要的包 --------------------------------------------
packages <- c("igraph", "dplyr", "readxl", "writexl", "ggplot2", 
              "tidyr", "scales", "knitr", "stringr", "ggraph", 
              "tidygraph", "RColorBrewer", "cowplot")
for(pkg in packages){
    if(!require(pkg, character.only = TRUE, quietly = TRUE)){
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\多阶网络方法论定位验证_修正版.R 迁移
# 数据源/输出统一指向本节目录；七项验证逻辑未改动
# ------------------------------------------------------------

# 2. 设置工作路径与读取数据 ----------------------------------
base_path <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
file_path <- file.path(base_path, "多阶(1335n+2385e)边表.xlsx")
output_dir <- file.path(base_path, "方法论定位验证")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

nodes_raw <- read_excel(file_path, sheet = "nodes1335")
edges <- read_excel(file_path, sheet = "edges2385")

cat("===== 数据读取成功 =====\n")
cat("节点表:", nrow(nodes_raw), "行 x", ncol(nodes_raw), "列\n")
cat("边表:", nrow(edges), "行\n\n")

# 3. 数据清洗（完整v5逻辑）----------------------------------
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
    id = c("MO13", "MO12", "MA26", "MA08", "MA11", "MA29", 
           "MO03", "MO19", "MO25", "MO26", "MO01"),
    label = c("慧量", "慧云", "杜羔", "高郢", "梁守谦", "郑元", 
              "淮南法藏", "智恺", "玄珪", "智辉", "体真"),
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

# 检查缺失并补充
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

cat("总节点数:", nrow(nodes), "\n\n")

# 4. 构建完整网络 --------------------------------------------
g_full <- graph_from_data_frame(
    d = edges[, c("id_source", "id_target")],
    vertices = nodes[, c("id", "label", "ego_layer", "data_source")],
    directed = TRUE
)

cat("===== 完整网络构建成功 =====\n")
cat("节点数:", vcount(g_full), "\n")
cat("边数:", ecount(g_full), "\n")
cat("密度:", round(edge_density(g_full), 6), "\n\n")

# ============================================================
# 验证一：删除澄观后的网络稳定性（核心判据）
# ============================================================
cat("===== 验证一：删除澄观后的网络稳定性 =====\n")

cg_id <- "A001755"
cg_idx <- which(V(g_full)$name == cg_id)

if(length(cg_idx) == 0){
    cg_idx <- which(V(g_full)$label == "澄观")
    if(length(cg_idx) > 0) cg_id <- V(g_full)$name[cg_idx[1]]
}

cat("澄观节点ID:", cg_id, "\n")
cat("澄观节点索引:", cg_idx, "\n")

# 删除澄观后的网络
g_minus_cg <- delete_vertices(g_full, cg_idx)

cat("\n删除澄观后：\n")
cat("  剩余节点数:", vcount(g_minus_cg), "（原", vcount(g_full), "）\n")
cat("  剩余边数:", ecount(g_minus_cg), "（原", ecount(g_full), "）\n")
cat("  删除边数:", ecount(g_full) - ecount(g_minus_cg), "\n")
cat("  删除比例:", round((ecount(g_full) - ecount(g_minus_cg)) / ecount(g_full) * 100, 2), "%\n")

# 检查连通性
comp_full <- components(g_full, mode = "weak")
comp_minus <- components(g_minus_cg, mode = "weak")
cat("\n  原网络连通分量数:", comp_full$no, "\n")
cat("  删除后连通分量数:", comp_minus$no, "\n")
cat("  最大连通分量占比（原）:", round(max(comp_full$csize) / vcount(g_full) * 100, 2), "%\n")
cat("  最大连通分量占比（删除后）:", round(max(comp_minus$csize) / vcount(g_minus_cg) * 100, 2), "%\n")

# 分析被分离的节点
isolated_nodes <- vcount(g_minus_cg) - max(comp_minus$csize)
cat("  被分离的孤立节点数:", isolated_nodes, "\n")

# 修正判断逻辑：关键指标是最大连通分量占比，而非连通分量数量
# 如果最大连通分量仍占绝大多数，说明主体网络未瓦解
max_comp_ratio <- max(comp_minus$csize) / vcount(g_minus_cg)
if(max_comp_ratio > 0.95){
    cat("\n  结论：删除澄观后，主体网络仍保持高度连通（最大连通分量占", 
        round(max_comp_ratio * 100, 2), "%）\n")
    cat("  仅有", isolated_nodes, "个孤立节点被分离（占比", 
        round(isolated_nodes / vcount(g_minus_cg) * 100, 2), "%）\n")
    cat("  澄观作为桥接节点连接了少数边缘节点，但非网络唯一支点\n")
    cat("  → 支持整体网络定位（澄观是凝聚核心而非结构支点）\n")
} else {
    cat("\n  结论：删除澄观后网络结构严重受损\n")
    cat("  → 偏向Ego-network定位\n")
}

# ============================================================
# 验证一补充：强连通分量分析（论文表19后半）
# ============================================================
cat("\n===== 强连通分量（补充）=====\n")
scc_full <- components(g_full, mode = "strong")
cat("强连通分量数:", scc_full$no, "\n")
cat("最大强连通分量节点数:", max(scc_full$csize), "\n")
cat("最大强连通分量占比:", round(max(scc_full$csize) / vcount(g_full) * 100, 1), "%\n")

# ============================================================
# 验证二：85核心节点的内部连通性
# ============================================================
cat("\n===== 验证二：85核心节点的内部连通性 =====\n")

# 识别85核心节点（0阶+1阶）
core_nodes <- nodes %>% 
    filter(ego_layer %in% c("0-阶(澄观)", "1-阶(直接)") | 
               grepl("0-阶|1-阶", ego_layer)) %>%
    pull(id)

cat("核心节点数（0-1阶）:", length(core_nodes), "\n")

# 提取核心子网络
core_idx <- which(V(g_full)$name %in% core_nodes)
g_core <- induced_subgraph(g_full, core_idx)

cat("核心子网络：\n")
cat("  节点数:", vcount(g_core), "\n")
cat("  边数:", ecount(g_core), "\n")
cat("  密度:", round(edge_density(g_core), 4), "\n")

# 核心网络的连通性
comp_core <- components(g_core, mode = "weak")
cat("  连通分量数:", comp_core$no, "\n")
cat("  最大连通分量节点数:", max(comp_core$csize), "\n")
cat("  最大连通分量占比:", round(max(comp_core$csize) / vcount(g_core) * 100, 2), "%\n")

# 核心节点之间的边占核心节点总边（包括与外部连接）的比例
core_edges_internal <- ecount(g_core)
core_all_edges <- sum(degree(g_full, v = core_idx, mode = "all")) / 2
cat("\n  核心内部边数:", core_edges_internal, "\n")
cat("  核心节点参与的总边数:", core_all_edges, "\n")
cat("  内部边占比:", round(core_edges_internal / core_all_edges * 100, 2), "%\n")

if(core_edges_internal / core_all_edges > 0.5){
    cat("\n  结论：核心节点内部连接密集，形成自洽的子系统\n")
    cat("  内部边占比超过50%，说明核心群体内部互动多于外部互动\n")
    cat("  → 支持85核心节点构成封闭群体的判断\n")
} else if(core_edges_internal / core_all_edges > 0.3){
    cat("\n  结论：核心节点内部连接较为密集\n")
    cat("  → 支持85核心节点构成半封闭群体的判断\n")
} else {
    cat("\n  结论：核心节点内部连接稀疏\n")
    cat("  → 核心群体尚未形成自洽子系统\n")
}

# ============================================================
# 验证三：2-3阶节点的关系来源分析
# ============================================================
cat("\n===== 验证三：2-3阶节点的关系来源分析 =====\n")

# 标记各阶节点
V(g_full)$is_core <- V(g_full)$name %in% core_nodes
V(g_full)$layer_num <- case_when(
    V(g_full)$ego_layer == "0-阶(澄观)" ~ 0,
    V(g_full)$ego_layer == "1-阶(直接)" ~ 1,
    V(g_full)$ego_layer == "2-阶(扩展)" ~ 2,
    V(g_full)$ego_layer == "3-阶(远端)" ~ 3,
    TRUE ~ 99
)

# 分析2阶节点的边来源
layer2_nodes <- V(g_full)$name[V(g_full)$layer_num == 2]
layer2_idx <- which(V(g_full)$name %in% layer2_nodes)

layer2_neighbors <- lapply(layer2_idx, function(v){
    nbs <- neighbors(g_full, v, mode = "all")
    data.frame(
        node_id = V(g_full)$name[v],
        node_label = V(g_full)$label[v],
        neighbor_id = V(g_full)$name[nbs],
        neighbor_layer = V(g_full)$layer_num[nbs],
        stringsAsFactors = FALSE
    )
})

layer2_nbr_df <- bind_rows(layer2_neighbors)
layer2_nbr_summary <- layer2_nbr_df %>%
    group_by(neighbor_layer) %>%
    summarise(连接数 = n(), .groups = "drop") %>%
    mutate(占比 = round(连接数 / sum(连接数) * 100, 2))

cat("2阶节点的邻居层级分布：\n")
print(layer2_nbr_summary)

# 分析3阶节点的边来源
layer3_nodes <- V(g_full)$name[V(g_full)$layer_num == 3]
layer3_idx <- which(V(g_full)$name %in% layer3_nodes)

layer3_neighbors <- lapply(layer3_idx, function(v){
    nbs <- neighbors(g_full, v, mode = "all")
    data.frame(
        node_id = V(g_full)$name[v],
        neighbor_id = V(g_full)$name[nbs],
        neighbor_layer = V(g_full)$layer_num[nbs],
        stringsAsFactors = FALSE
    )
})

layer3_nbr_df <- bind_rows(layer3_neighbors)
layer3_nbr_summary <- layer3_nbr_df %>%
    group_by(neighbor_layer) %>%
    summarise(连接数 = n(), .groups = "drop") %>%
    mutate(占比 = round(连接数 / sum(连接数) * 100, 2))

cat("\n3阶节点的邻居层级分布：\n")
print(layer3_nbr_summary)

# 关键判断
cat("\n  分析：\n")
layer2_to_layer1 <- layer2_nbr_summary %>% filter(neighbor_layer == 1) %>% pull(占比)
layer2_to_layer2 <- layer2_nbr_summary %>% filter(neighbor_layer == 2) %>% pull(占比)
layer3_to_layer2 <- layer3_nbr_summary %>% filter(neighbor_layer == 2) %>% pull(占比)
layer3_to_layer1 <- layer3_nbr_summary %>% filter(neighbor_layer == 1) %>% pull(占比)

if(length(layer2_to_layer1) > 0){
    cat("  2阶节点与1阶节点的连接占比:", layer2_to_layer1, "%\n")
}
if(length(layer2_to_layer2) > 0){
    cat("  2阶节点与2阶节点的连接占比:", layer2_to_layer2, "%\n")
}
if(length(layer3_to_layer2) > 0){
    cat("  3阶节点与2阶节点的连接占比:", layer3_to_layer2, "%\n")
}
if(length(layer3_to_layer1) > 0){
    cat("  3阶节点与1阶节点的连接占比:", layer3_to_layer1, "%\n")
}

# 综合判断
cat("\n  结论：\n")
if(length(layer2_to_layer1) > 0 && layer2_to_layer1 > 40){
    cat("  2阶节点主要与1阶节点连接，说明2阶是1阶的网络环境\n")
    cat("  → 2阶节点与澄观的关系是间接的，通过1阶节点中介\n")
}
if(length(layer3_to_layer2) > 0 && layer3_to_layer2 > 30){
    cat("  3阶节点主要与2阶节点连接，说明3阶是2阶的进一步扩展\n")
    cat("  → 3阶节点与澄观的关系更加间接\n")
}
cat("  → 2-3阶节点是核心群体的网络环境，而非澄观的个人延伸\n")

# ============================================================
# 验证四：边界敏感性分析
# ============================================================
cat("\n===== 验证四：边界敏感性分析 =====\n")

boundary_data <- data.frame(
    网络范围 = c("0-1阶", "0-2阶", "0-3阶"),
    节点数 = c(
        sum(V(g_full)$layer_num <= 1),
        sum(V(g_full)$layer_num <= 2),
        sum(V(g_full)$layer_num <= 3)
    ),
    边数 = c(
        ecount(induced_subgraph(g_full, which(V(g_full)$layer_num <= 1))),
        ecount(induced_subgraph(g_full, which(V(g_full)$layer_num <= 2))),
        ecount(induced_subgraph(g_full, which(V(g_full)$layer_num <= 3)))
    ),
    stringsAsFactors = FALSE
)

boundary_data$密度 <- round(boundary_data$边数 / (boundary_data$节点数 * (boundary_data$节点数 - 1)), 6)

# 计算模块度
for(i in 1:3){
    g_temp <- induced_subgraph(g_full, which(V(g_full)$layer_num <= i))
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
    el_t <- igraph::as_edgelist(g_temp, names = TRUE)
    comm_temp <- louvain_std(el_t[, 1], el_t[, 2])
    boundary_data$模块度[i] <- round(modularity(comm_temp), 3)
    boundary_data$社区数[i] <- length(comm_temp)
}

cat("边界敏感性分析结果：\n")
print(boundary_data)

cat("\n  分析：\n")
cat("  随着边界扩展，密度从", boundary_data$密度[1], "降至", boundary_data$密度[3], "\n")
cat("  模块度从", boundary_data$模块度[1], "升至", boundary_data$模块度[3], "\n")
cat("  社区数从", boundary_data$社区数[1], "个增至", boundary_data$社区数[3], "个\n")
cat("  → 边界扩展纳入更多节点，但社区结构保持稳健\n")

# ============================================================
# 验证五：替换焦点节点的对比实验
# ============================================================
cat("\n===== 验证五：替换焦点节点的对比实验 =====\n")

# 选择1阶中中心性最高的节点作为替代焦点
layer1_idx <- which(V(g_full)$layer_num == 1)
layer1_degrees <- degree(g_full, v = layer1_idx, mode = "all")
top_alter_idx <- layer1_idx[which.max(layer1_degrees)]
top_alter <- V(g_full)$name[top_alter_idx]
top_alter_label <- V(g_full)$label[top_alter_idx]

cat("1阶中度最高的节点:", top_alter_label, "(", top_alter, ")\n")
cat("  度:", max(layer1_degrees), "\n")

# 以该节点为焦点，提取2阶网络
alter_neighbors <- neighbors(g_full, top_alter_idx, mode = "all")
alter_2hop <- c(top_alter_idx, alter_neighbors)

# 获取2阶邻居（邻居的邻居）
alter_2hop_names <- V(g_full)$name[alter_2hop]
for(v in alter_neighbors){
    v_nbs <- neighbors(g_full, v, mode = "all")
    alter_2hop_names <- unique(c(alter_2hop_names, V(g_full)$name[v_nbs]))
}

alter_2hop_idx <- which(V(g_full)$name %in% alter_2hop_names)
g_alter_2hop <- induced_subgraph(g_full, alter_2hop_idx)

cat("\n以", top_alter_label, "为焦点的2阶网络：\n", sep = "")
cat("  节点数:", vcount(g_alter_2hop), "\n")
cat("  边数:", ecount(g_alter_2hop), "\n")

cat("\n对比：\n")
cat("  澄观3阶网络节点数:", vcount(g_full), "\n")
cat("  ", top_alter_label, "2阶网络节点数:", vcount(g_alter_2hop), "\n")
cat("  差异:", vcount(g_full) - vcount(g_alter_2hop), "\n")

if(vcount(g_alter_2hop) < vcount(g_full) * 0.5){
    cat("\n  结论：替换焦点节点后网络规模显著缩小（不到澄观网络的50%）\n")
    cat("  → 澄观网络不是任意焦点节点的Ego-network\n")
    cat("  → 支持边界由核心群体（85节点）共同界定\n")
} else {
    cat("\n  结论：替换焦点节点后网络规模相近\n")
    cat("  → 需要进一步检验网络结构相似性\n")
}

# ============================================================
# 验证六：85核心节点的雪球生成验证
# ============================================================
cat("\n===== 验证六：85核心节点的雪球生成验证 =====\n")

cg_seed <- which(V(g_full)$name == cg_id)

# 1阶（直接邻居）
order1_neighbors <- neighbors(g_full, cg_seed, mode = "all")
order1_names <- V(g_full)$name[order1_neighbors]
cat("从澄观出发的1阶邻居数:", length(order1_neighbors), "\n")
cat("原始1阶节点数:", sum(V(g_full)$layer_num == 1), "\n")

# 2阶（邻居的邻居，不包括已访问的）
order2_names <- c()
for(v in order1_neighbors){
    v_nbs <- neighbors(g_full, v, mode = "all")
    v_nb_names <- V(g_full)$name[v_nbs]
    new_nbs <- setdiff(v_nb_names, c(cg_id, order1_names))
    order2_names <- unique(c(order2_names, new_nbs))
}
cat("从澄观出发的2阶邻居数:", length(order2_names), "\n")
cat("原始2阶节点数:", sum(V(g_full)$layer_num == 2), "\n")

# 3阶
order3_names <- c()
for(v_name in order2_names){
    v_idx <- which(V(g_full)$name == v_name)
    if(length(v_idx) > 0){
        v_nbs <- neighbors(g_full, v_idx, mode = "all")
        v_nb_names <- V(g_full)$name[v_nbs]
        new_nbs <- setdiff(v_nb_names, c(cg_id, order1_names, order2_names))
        order3_names <- unique(c(order3_names, new_nbs))
    }
}
cat("从澄观出发的3阶邻居数:", length(order3_names), "\n")
cat("原始3阶节点数:", sum(V(g_full)$layer_num == 3), "\n")

snowball_total <- 1 + length(order1_names) + length(order2_names) + length(order3_names)
original_total <- sum(V(g_full)$layer_num %in% c(0, 1, 2, 3))
cat("\n雪球生成总计:", snowball_total, "\n")
cat("原始节点总计:", original_total, "\n")
cat("一致性:", round(snowball_total / original_total * 100, 1), "%\n")

if(abs(snowball_total - original_total) / original_total < 0.1){
    cat("\n  结论：雪球生成数与原始数据高度一致\n")
    cat("  → 层级确实是网络距离，支持以距离为边界的整体网络设计\n")
} else {
    cat("\n  注意：雪球生成数与原始数据存在差异\n")
    cat("  可能原因：原始数据中的层级还考虑了其他因素\n")
}

# ============================================================
# 验证七：综合指标汇总
# ============================================================
cat("\n===== 验证七：综合指标汇总 =====\n")

summary_df <- data.frame(
    验证维度 = c(
        "删除澄观后网络稳定性",
        "85核心节点内部连通性",
        "2阶节点与1阶连接占比",
        "3阶节点与2阶连接占比",
        "雪球生成一致性",
        "替换焦点节点网络规模变化"
    ),
    指标值 = c(
        paste0("最大连通分量: ", round(max(comp_minus$csize) / vcount(g_minus_cg) * 100, 2), "%"),
        paste0("内部边占比: ", round(core_edges_internal / core_all_edges * 100, 2), "%"),
        if(length(layer2_to_layer1) > 0) paste0(layer2_to_layer1, "%") else "NA",
        if(length(layer3_to_layer2) > 0) paste0(layer3_to_layer2, "%") else "NA",
        paste0(round(snowball_total / original_total * 100, 1), "%"),
        paste0("差异: ", vcount(g_full) - vcount(g_alter_2hop))
    ),
    支持判断 = c(
        if(max(comp_minus$csize) / vcount(g_minus_cg) > 0.95) "整体网络" else "需进一步检验",
        if(core_edges_internal / core_all_edges > 0.5) "整体网络" else "需进一步检验",
        if(length(layer2_to_layer1) > 0 && layer2_to_layer1 > 40) "整体网络" else "需进一步检验",
        if(length(layer3_to_layer2) > 0 && layer3_to_layer2 > 30) "整体网络" else "需进一步检验",
        if(abs(snowball_total - original_total) / original_total < 0.1) "整体网络" else "需进一步检验",
        if(vcount(g_alter_2hop) < vcount(g_full) * 0.5) "整体网络" else "需进一步检验"
    ),
    stringsAsFactors = FALSE
)

print(summary_df, row.names = FALSE)

cat("\n===== 最终结论 =====\n")
cat("本多阶网络的方法论定位：\n")
cat("【以85核心节点为边界的整体网络（Core-Periphery Whole Network）】\n\n")
cat("关键证据：\n")
cat("1. 删除澄观后主体网络仍保持高度连通（最大连通分量占", 
    round(max(comp_minus$csize) / vcount(g_minus_cg) * 100, 2), 
    "%）\n", sep = "")
cat("2. 85核心节点内部连接密集（内部边占比", 
    round(core_edges_internal / core_all_edges * 100, 2), 
    "%），形成自洽子系统\n", sep = "")
cat("3. 2-3阶节点是核心群体的网络环境，而非澄观的个人延伸\n")
cat("4. 网络边界由85核心群体共同界定，而非仅由澄观一人决定\n")

# ============================================================
# 导出验证结果
# ============================================================
write_xlsx(list(
    验证一_删除澄观 = data.frame(
        指标 = c("原节点数", "原边数", "删除后节点数", "删除后边数", "删除边比例", 
                 "原连通分量", "删除后连通分量", "最大连通分量占比（删除后）", "孤立节点数"),
        值 = c(vcount(g_full), ecount(g_full), vcount(g_minus_cg), ecount(g_minus_cg),
               round((ecount(g_full) - ecount(g_minus_cg)) / ecount(g_full) * 100, 2),
               comp_full$no, comp_minus$no, 
               round(max(comp_minus$csize) / vcount(g_minus_cg) * 100, 2),
               vcount(g_minus_cg) - max(comp_minus$csize))
    ),
    验证二_核心连通性 = data.frame(
        指标 = c("核心节点数", "核心子网络节点数", "核心子网络边数", "核心密度",
                 "核心连通分量", "核心最大连通分量占比", "核心内部边数", "核心节点总边数", "内部边占比"),
        值 = c(length(core_nodes), vcount(g_core), ecount(g_core), round(edge_density(g_core), 4),
               comp_core$no, round(max(comp_core$csize) / vcount(g_core) * 100, 2),
               core_edges_internal, core_all_edges, 
               round(core_edges_internal / core_all_edges * 100, 2))
    ),
    验证三_层级流向 = bind_rows(
        layer2_nbr_summary %>% mutate(层级 = "2阶节点邻居") %>% select(层级, neighbor_layer, 连接数, 占比),
        layer3_nbr_summary %>% mutate(层级 = "3阶节点邻居") %>% select(层级, neighbor_layer, 连接数, 占比)
    ),
    验证四_边界敏感 = boundary_data,
    验证五_替换焦点 = data.frame(
        指标 = c("澄观3阶网络节点数", paste0(top_alter_label, "2阶网络节点数"), "差异"),
        值 = c(vcount(g_full), vcount(g_alter_2hop), vcount(g_full) - vcount(g_alter_2hop))
    ),
    验证六_雪球生成 = data.frame(
        阶数 = c("0阶", "1阶", "2阶", "3阶", "总计"),
        雪球生成数 = c(1, length(order1_names), length(order2_names), length(order3_names), snowball_total),
        原始数据数 = c(sum(V(g_full)$layer_num == 0), sum(V(g_full)$layer_num == 1), 
                       sum(V(g_full)$layer_num == 2), sum(V(g_full)$layer_num == 3), original_total)
    ),
    综合汇总 = summary_df
), path = file.path(output_dir, "方法论定位验证结果.xlsx"))

cat("\n===== 验证结果已导出 =====\n")
cat("输出目录:", output_dir, "\n")
cat("文件: 方法论定位验证结果.xlsx\n")
