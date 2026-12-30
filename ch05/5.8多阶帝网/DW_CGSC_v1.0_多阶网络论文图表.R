# ============================================================
# 澄观社会资本网络 0-3阶多阶网络 - 论文专用可视化
# 包含：图1-9 + 新增出版级图表
# ============================================================

# 1. 加载必要的包
packages <- c("igraph", "dplyr", "readxl", "writexl", "ggplot2", 
              "tidyr", "scales", "knitr", "stringr", "ggraph", 
              "tidygraph", "RColorBrewer", "cowplot", "ggforce",
              "patchwork")
for(pkg in packages){
  if(!require(pkg, character.only = TRUE, quietly = TRUE)){
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\多阶网络_论文图表_1-9.R 迁移
# 数据源/输出统一指向本节目录；图1-9出版级绘图逻辑未改动
# ------------------------------------------------------------

# 2. 设置工作路径与读取数据
base_path <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
file_path <- file.path(base_path, "多阶(1335n+2385e)边表.xlsx")
output_dir <- file.path(base_path, "多阶网络论文图表")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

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

# 计算指标
in_degree <- degree(g, mode = "in")
out_degree <- degree(g, mode = "out")
total_degree <- degree(g, mode = "all")

# 创建 degree_df
degree_df <- data.frame(
  id = names(total_degree),
  label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  in_degree = as.numeric(in_degree),
  out_degree = as.numeric(out_degree),
  total_degree = as.numeric(total_degree),
  stringsAsFactors = FALSE
)

# 层级统计
layer_stats <- nodes %>%
  group_by(ego_layer) %>%
  summarise(节点数 = n(), .groups = "drop") %>%
  arrange(ego_layer)

layer_degree <- degree_df %>%
  group_by(ego_layer) %>%
  summarise(
    节点数 = n(),
    平均入度 = round(mean(in_degree), 2),
    平均出度 = round(mean(out_degree), 2),
    平均总度 = round(mean(total_degree), 2),
    .groups = "drop"
  )

# 层级流向
edge_layer_df <- edges %>%
  left_join(nodes %>% select(id, source_layer = ego_layer), by = c("id_source" = "id")) %>%
  left_join(nodes %>% select(id, target_layer = ego_layer), by = c("id_target" = "id"))

layer_flow <- edge_layer_df %>%
  group_by(source_layer, target_layer) %>%
  summarise(边数 = n(), .groups = "drop") %>%
  arrange(desc(边数))

# ============================================================
# 图1：各阶层节点分布（出版级）
# ============================================================
cat("生成图1：各阶层节点分布...\n")

# 自定义层级顺序和颜色
layer_order <- c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)")
layer_colors <- c("0-阶(澄观)" = "#C0392B", 
                    "1-阶(直接)" = "#2980B9", 
                    "2-阶(扩展)" = "#27AE60", 
                    "3-阶(远端)" = "#8E44AD")

layer_stats_plot <- layer_stats %>%
  mutate(ego_layer = factor(ego_layer, levels = layer_order))

p1 <- ggplot(layer_stats_plot, aes(x = ego_layer, y = 节点数, fill = ego_layer)) +
  geom_bar(stat = "identity", width = 0.6, color = "black", size = 0.3) +
  geom_text(aes(label = 节点数), vjust = -0.8, size = 5, fontface = "bold") +
  scale_fill_manual(values = layer_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "澄观0-3阶多阶网络各层级节点分布",
       x = "Ego层级", y = "节点数") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 12),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图1_各阶层节点分布_出版级.png"), p1, 
       width = 10, height = 7, dpi = 600)

# ============================================================
# 图2：度分布（对数-对数，出版级）
# ============================================================
cat("生成图2：度分布...\n")

degree_dist <- degree_df %>%
  filter(total_degree > 0) %>%
  group_by(total_degree) %>%
  summarise(频数 = n(), .groups = "drop")

p2 <- ggplot(degree_dist, aes(x = total_degree, y = 频数)) +
  geom_point(size = 3, alpha = 0.7, color = "#2C3E50") +
  geom_line(alpha = 0.3, color = "#7F8C8D") +
  scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50, 100, 200),
                  labels = c("1", "2", "5", "10", "20", "50", "100", "200")) +
  scale_y_log10(breaks = c(1, 10, 100, 1000),
                labels = c("1", "10", "100", "1000")) +
  labs(title = "多阶网络度分布（对数-对数坐标）",
       subtitle = "N=1335, 最小度=1, 最大度=163",
       x = "总度 (log10)", y = "频数 (log10)") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#7F8C8D"),
    axis.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "#ECF0F1"),
    panel.grid.minor = element_line(color = "#F8F9F9"),
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图2_度分布_loglog_出版级.png"), p2, 
       width = 10, height = 7, dpi = 600)

# ============================================================
# 图3：各阶层平均度对比（出版级）
# ============================================================
cat("生成图3：各阶层平均度对比...\n")

layer_degree_long <- layer_degree %>%
  select(ego_layer, 平均入度, 平均出度, 平均总度) %>%
  pivot_longer(cols = c(平均入度, 平均出度, 平均总度),
               names_to = "度类型", values_to = "平均值") %>%
  mutate(
    ego_layer = factor(ego_layer, levels = layer_order),
    度类型 = factor(度类型, levels = c("平均入度", "平均出度", "平均总度"))
  )

p3 <- ggplot(layer_degree_long, aes(x = ego_layer, y = 平均值, fill = 度类型)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), 
           width = 0.7, color = "black", size = 0.2) +
  geom_text(aes(label = 平均值), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3.5, fontface = "bold") +
  scale_fill_manual(values = c("平均入度" = "#E74C3C", 
                                "平均出度" = "#3498DB", 
                                "平均总度" = "#2ECC71")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "各阶层平均度指标对比",
       subtitle = "1-阶出度>入度，印证辐射型结构",
       x = "Ego层级", y = "平均度", fill = "度类型") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#7F8C8D"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 11),
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图3_各阶层平均度对比_出版级.png"), p3, 
       width = 11, height = 7, dpi = 600)

# ============================================================
# 图4：层级流向热力图（出版级）
# ============================================================
cat("生成图4：层级流向热力图...\n")

layer_flow_matrix <- layer_flow %>%
  tidyr::complete(source_layer, target_layer, fill = list(边数 = 0)) %>%
  mutate(
    source_layer = factor(source_layer, levels = layer_order),
    target_layer = factor(target_layer, levels = layer_order)
  )

p4 <- ggplot(layer_flow_matrix, aes(x = source_layer, y = target_layer, fill = 边数)) +
  geom_tile(color = "white", size = 0.5) +
  geom_text(aes(label = 边数), color = "black", size = 4, fontface = "bold") +
  scale_fill_gradient(low = "#FEF9E7", high = "#C0392B", 
                       na.value = "white",
                       breaks = c(0, 200, 400, 600, 800),
                       labels = c("0", "200", "400", "600", "800")) +
  labs(title = "层级间边流向热力图",
       subtitle = "2-阶→3-阶为最大流向（891条）",
       x = "Source层级", y = "Target层级", fill = "边数") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#7F8C8D"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 11),
    axis.text.x = element_text(angle = 30, hjust = 1),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid = element_blank()
  )

ggsave(file.path(output_dir, "图4_层级流向热力图_出版级.png"), p4, 
       width = 10, height = 8, dpi = 600)

# ============================================================
# 图5：澄观Ego网络子图（新增）
# ============================================================
cat("生成图5：澄观Ego网络子图...\n")

cg_idx <- which(V(g)$name == "A001755")
cg_neighbors_all <- neighbors(g, cg_idx, mode = "all")
cg_ego_nodes <- c(cg_idx, cg_neighbors_all)

g_ego <- induced_subgraph(g, cg_ego_nodes)

tg_ego <- as_tbl_graph(g_ego) %>%
  activate(nodes) %>%
  mutate(
    is_chengguan = (name == "A001755"),
    ego_layer = V(g_ego)$ego_layer,
    degree = centrality_degree(mode = "all")
  )

set.seed(42)
p_ego <- ggraph(tg_ego, layout = "stress") +
  geom_edge_link(aes(alpha = 0.3), color = "#BDC3C7", 
                 arrow = arrow(length = unit(1, "mm")), 
                 end_cap = circle(2, "mm")) +
  geom_node_point(aes(color = ego_layer, size = degree), alpha = 0.85) +
  geom_node_text(aes(label = ifelse(is_chengguan, "澄观", 
                                     ifelse(degree > 20, label, ""))), 
                 repel = TRUE, size = 3.5, fontface = "bold") +
  scale_color_manual(values = layer_colors) +
  scale_size_continuous(range = c(2, 10)) +
  labs(title = "澄观Ego网络（1-阶直接邻居）",
       subtitle = paste("节点数:", vcount(g_ego), "，边数:", ecount(g_ego), 
                        "，密度:", round(edge_density(g_ego), 4)),
       color = "层级", size = "度") +
  theme_graph(base_size = 12) +
  theme(legend.position = "right")

ggsave(file.path(output_dir, "图5_澄观Ego网络_出版级.png"), p_ego, 
       width = 10, height = 8, dpi = 600)

# ============================================================
# 图6：结构洞散点图（出版级）
# ============================================================
cat("生成图6：结构洞分析...\n")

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
  id = V(g)$name,
  label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  degree = as.numeric(total_degree),
  constraint = round(constraint_score, 4),
  effective_size = round(effective_size_score, 2),
  stringsAsFactors = FALSE
) %>%
  mutate(
    structural_hole_advantage = round((1 - constraint) * effective_size, 2),
    is_chengguan = (id == "A001755")
  )

# 标记重要节点
important_nodes <- structural_holes_df %>%
  filter(constraint < 0.05 | effective_size > 50 | is_chengguan)

p6 <- ggplot(structural_holes_df, aes(x = effective_size, y = constraint, color = ego_layer)) +
  geom_point(aes(size = degree), alpha = 0.5) +
  geom_point(data = structural_holes_df %>% filter(is_chengguan),
             aes(size = degree), color = "#E74C3C", shape = 18, size = 8) +
  geom_text(data = important_nodes,
            aes(label = label), repel = TRUE, size = 3.5, fontface = "bold") +
  scale_color_manual(values = layer_colors) +
  scale_size_continuous(range = c(1, 8)) +
  labs(title = "结构洞分析：约束系数 vs 有效规模",
       subtitle = "红色菱形=澄观，左下角=高结构洞优势（低约束+高有效规模）",
       x = "有效规模", y = "约束系数", color = "层级", size = "度") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 11, color = "#7F8C8D"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "#ECF0F1"),
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图6_结构洞分析_出版级.png"), p6, 
       width = 10, height = 8, dpi = 600)

# 图7：社区发现（修复版v3）
cat("生成图7：社区发现（修复版v3）...\n")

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
V(g)$community <- as.factor(igraph::membership(comm_louvain)[V(g)$name])
V(g)$degree <- degree(g, mode = "all")

# 使用igraph内置布局（Kamada-Kawai）
set.seed(42)
layout_kk <- layout_with_kk(g)

# 创建绘图数据
node_data <- data.frame(
  x = layout_kk[,1],
  y = layout_kk[,2],
  community = V(g)$community,
  degree = V(g)$degree,
  is_chengguan = (V(g)$name == "A001755"),
  label = V(g)$label,
  stringsAsFactors = FALSE
)

# 创建边数据（采样10%边以避免过度绘制）
set.seed(42)
sample_edges <- sample(1:ecount(g), size = round(ecount(g) * 0.1))
edge_list <- as_edgelist(g, names = FALSE)[sample_edges, ]
edge_data <- data.frame(
  x = layout_kk[edge_list[,1], 1],
  y = layout_kk[edge_list[,1], 2],
  xend = layout_kk[edge_list[,2], 1],
  yend = layout_kk[edge_list[,2], 2]
)

p7 <- ggplot() +
  # 边（采样10%）
  geom_segment(data = edge_data, 
               aes(x = x, y = y, xend = xend, yend = yend),
               alpha = 0.1, color = "#BDC3C7", size = 0.15) +
  # 节点
  geom_point(data = node_data, 
             aes(x = x, y = y, color = community, size = degree),
             alpha = 0.6) +
  # 澄观高亮
  geom_point(data = node_data %>% filter(is_chengguan),
             aes(x = x, y = y), color = "#E74C3C", shape = 18, size = 12) +
  # 澄观标签
  geom_text(data = node_data %>% filter(is_chengguan),
            aes(x = x, y = y, label = "澄观"), 
            size = 5, fontface = "bold", color = "#E74C3C", 
            vjust = -1.5, hjust = 0.5) +
  scale_size_continuous(range = c(1, 8)) +
  labs(title = "社区发现（Louvain算法）",
       subtitle = paste("模块度 Q =", round(modularity(comm_louvain), 3), 
                        "，社区数 =", length(comm_louvain),
                        "，边采样10%以优化显示"),
       color = "社区", size = "度") +
  coord_fixed() +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 11, color = "#7F8C8D"),
    axis.title = element_blank(),
    axis.text = element_blank(),
    panel.grid = element_blank(),
    legend.position = "right"
  )

ggsave(file.path(output_dir, "图7_社区发现_Louvain_出版级.png"), p7, 
       width = 12, height = 10, dpi = 600)


# ============================================================
# 图8：各阶层结构洞箱线图（新增）
# ============================================================
cat("生成图8：各阶层结构洞箱线图...\n")

p8 <- ggplot(structural_holes_df, aes(x = ego_layer, y = constraint, fill = ego_layer)) +
  geom_boxplot(alpha = 0.7, color = "black", size = 0.3) +
  geom_jitter(aes(size = degree), alpha = 0.3, width = 0.2) +
  scale_fill_manual(values = layer_colors) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(title = "各阶层约束系数分布",
       subtitle = "越低=越凝聚，越高=越分散",
       x = "Ego层级", y = "约束系数") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#7F8C8D"),
    legend.position = "none",
    axis.title = element_text(face = "bold"),
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图8_各阶层约束系数_出版级.png"), p8, 
       width = 10, height = 7, dpi = 600)

# ============================================================
# 图9：核心-边缘结构（k-core，出版级）
# ============================================================
cat("生成图9：核心-边缘结构...\n")

coreness_score <- coreness(g, mode = "all")
core_df <- data.frame(
  id = V(g)$name,
  label = V(g)$label,
  ego_layer = V(g)$ego_layer,
  coreness = coreness_score,
  degree = as.numeric(total_degree)
)

core_summary <- core_df %>%
  group_by(coreness) %>%
  summarise(
    节点数 = n(),
    包含澄观 = sum(id == "A001755") > 0,
    最大度 = max(degree),
    .groups = "drop"
  ) %>%
  arrange(desc(coreness))

p9 <- ggplot(core_df, aes(x = coreness, fill = ego_layer)) +
  geom_bar(color = "black", size = 0.2, width = 0.8) +
  scale_fill_manual(values = layer_colors) +
  scale_x_continuous(breaks = 0:max(coreness_score)) +
  labs(title = "核心-边缘结构（k-core分解）",
       subtitle = paste("最大核心度:", max(coreness_score), 
                        "，核心层节点数:", sum(core_df$coreness == max(coreness_score))),
       x = "k-core值", y = "节点数", fill = "层级") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#7F8C8D"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.border = element_rect(fill = NA, color = "black", size = 0.5)
  )

ggsave(file.path(output_dir, "图9_核心边缘结构_出版级.png"), p9, 
       width = 10, height = 7, dpi = 600)

# ============================================================
# 表7：k-core 分解统计表（打印输出，供论文引用）
# ============================================================
cat("\n===== k-core 分解统计（表7）=====\n")
core_summary_print <- core_df %>%
  group_by(coreness) %>%
  summarise(
    节点数 = n(),
    包含澄观 = sum(id == "A001755") > 0,
    主要层级 = names(sort(table(ego_layer), decreasing = TRUE))[1],
    最大度 = max(degree),
    .groups = "drop"
  ) %>%
  arrange(desc(coreness))
print(core_summary_print, n = Inf)

# ============================================================
# 导出所有数据
# ============================================================
write_xlsx(list(
  层级统计 = layer_stats,
  层级度指标 = layer_degree,
  层级流向 = layer_flow,
  结构洞指标 = structural_holes_df,
  核心度分析 = core_df
), path = file.path(output_dir, "论文图表数据.xlsx"))

cat("\n===== 所有论文图表生成完成 =====\n")
cat("输出目录:", output_dir, "\n")
cat("生成图表:\n")
cat("  图1_各阶层节点分布_出版级.png\n")
cat("  图2_度分布_loglog_出版级.png\n")
cat("  图3_各阶层平均度对比_出版级.png\n")
cat("  图4_层级流向热力图_出版级.png\n")
cat("  图5_澄观Ego网络_出版级.png\n")
cat("  图6_结构洞分析_出版级.png\n")
cat("  图7_社区发现_Louvain_出版级.png\n")
cat("  图8_各阶层约束系数_出版级.png\n")
cat("  图9_核心边缘结构_出版级.png\n")
cat("  论文图表数据.xlsx\n")
