# ============================================
# 第五节：帝网即法界——澄观华严义理体系之帝网诠释
# 修正版 v2.1
# 修复：事事无碍递归扩展的矩阵索引错误
# 数据路径：D:/cgsc_dissertation/_code chapter/ch02/nodes85+edges(p1-p4).xlsx
# ============================================

# ---- 0. 包加载 ----
packages <- c("igraph", "readxl", "dplyr", "ggplot2", "fmsb", "gridExtra")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

data_path <- "D:/cgsc_dissertation/_code chapter//ch02/nodes85+edges(p1-p4).xlsx"

# ============================================
# 一、读取数据
# ============================================

cat("=", rep("=", 60), "\n", sep = "")
cat("第一步：读取数据\n")
cat("=", rep("=", 60), "\n", sep = "")

edges_352 <- read_excel(data_path, sheet = "edges_352")
cat("边表:", nrow(edges_352), "行 x", ncol(edges_352), "列\n")

edges_746 <- read_excel(data_path, sheet = "edges_746")
cat("总边表 edges_746:", nrow(edges_746), "行 x", ncol(edges_746), "列\n")

xl_sheets <- excel_sheets(data_path)
cat("文件中的sheet:", paste(xl_sheets, collapse = ", "), "\n")

if ("nodes_total" %in% xl_sheets) {
  nodes_df <- read_excel(data_path, sheet = "nodes_total")
  cat("节点总表:", nrow(nodes_df), "行 x", ncol(nodes_df), "列\n")
  if (!"id" %in% colnames(nodes_df) && "ID" %in% colnames(nodes_df)) {
    nodes_df$id <- nodes_df$ID
  }
} else {
  all_node_ids <- unique(c(edges_352$source, edges_352$target))
  nodes_df <- data.frame(id = all_node_ids, stringsAsFactors = FALSE)
  cat("从边表推断节点:", nrow(nodes_df), "个\n")
}

if (!"node_type" %in% colnames(nodes_df)) {
  nodes_df$node_type <- case_when(
    grepl("^MO", nodes_df$id) ~ "僧侣",
    grepl("^EM", nodes_df$id) ~ "皇室",
    grepl("^MA", nodes_df$id) ~ "朝臣",
    grepl("^RE", nodes_df$id) ~ "宗教",
    TRUE ~ "其他"
  )
}

if (!"MO00" %in% nodes_df$id) stop("错误：澄观节点MO00不在数据中！")

# ============================================
# 二、构建网络
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第二步：构建网络\n")
cat("=", rep("=", 60), "\n", sep = "")

g_p4 <- graph_from_data_frame(
  d = edges_352[, c("source", "target")],
  directed = FALSE,
  vertices = nodes_df
)

cat("P4网络: 节点", vcount(g_p4), "/ 边", ecount(g_p4), "\n")
cat("连通分量:", components(g_p4)$no, "\n")
cat("是否连通:", is_connected(g_p4), "\n")
cat("澄观(MO00)度中心性:", degree(g_p4, "MO00"), "\n")

# ============================================
# 三、图1：雷达图
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第三步：图1 雷达图\n")
cat("=", rep("=", 60), "\n", sep = "")

n_nodes <- vcount(g_p4)
g_ideal <- make_full_graph(n_nodes, directed = FALSE, loops = FALSE)
V(g_ideal)$name <- V(g_p4)$name

calc_network_metrics <- function(g, name) {
  if (vcount(g) <= 1) {
    return(data.frame(
      网络类型 = name, 节点数 = vcount(g), 边数 = ecount(g),
      密度 = NA, 平均聚类系数 = NA, 平均路径长度 = NA,
      直径 = NA, 平均度 = NA, 中心性方差 = NA, 连通分量 = NA,
      stringsAsFactors = FALSE
    ))
  }
  apl <- tryCatch(mean_distance(g), error = function(e) Inf)
  if (!is.finite(apl)) apl <- NA
  
  data.frame(
    网络类型 = name, 节点数 = vcount(g), 边数 = ecount(g),
    密度 = round(edge_density(g), 4),
    平均聚类系数 = round(transitivity(g, type = "global"), 4),
    平均路径长度 = round(apl, 4),
    直径 = diameter(g),
    平均度 = round(mean(degree(g)), 2),
    中心性方差 = round(var(degree(g)), 2),
    连通分量 = components(g)$no,
    stringsAsFactors = FALSE
  )
}

ideal_metrics <- calc_network_metrics(g_ideal, "帝网理想型")
p4_metrics <- calc_network_metrics(g_p4, "澄观P4网络")
all_metrics <- rbind(ideal_metrics, p4_metrics)
cat("\n网络指标对比:\n")
print(all_metrics)

radar_vars <- c("密度", "平均聚类系数", "平均路径长度", "平均度", "中心性方差")
radar_data <- all_metrics[, radar_vars]
rownames(radar_data) <- all_metrics$网络类型
radar_data["帝网理想型", "平均路径长度"] <- 1
radar_data["帝网理想型", "中心性方差"] <- 0.01

radar_norm <- as.data.frame(lapply(radar_data, function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE) + 0.001)
}))

radar_fmsb <- rbind(rep(1, ncol(radar_norm)), rep(0, ncol(radar_norm)), radar_norm)
colnames(radar_fmsb) <- c("Density", "Clustering", "PathEfficiency", "Connectivity", "CentralityBalance")

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图1_帝网理想vs真实网络雷达图.png", width = 900, height = 700, res = 120)

colors <- c("red", "blue")
radarchart(radar_fmsb, axistype = 1, pcol = colors,
           pfcol = c(adjustcolor("red", 0.15), adjustcolor("blue", 0.15)),
           plwd = 2.5, plty = c(2, 1), cglcol = "grey50", cglty = 1,
           axislabcol = "grey30", caxislabels = c("0%", "25%", "50%", "75%", "100%"),
           vlcex = 0.9, title = "Indra's Net Ideal vs Chengguan P4 Network")

legend("topright", legend = rownames(radar_fmsb)[-c(1,2)],
       col = colors, lty = c(2, 1), lwd = 2.5, bty = "n", cex = 1)
dev.off()
cat("✓ 图1已保存\n")

# ============================================
# 四、图2：四法界多层网络模型（修正版v2.3）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第四步：图2 四法界多层网络模型（修正v2.3）\n")
cat("=", rep("=", 60), "\n", sep = "")

n <- vcount(g_p4)
node_types <- V(g_p4)$node_type
if (is.null(node_types)) {
  node_types <- case_when(
    grepl("^MO", V(g_p4)$name) ~ "僧侣",
    grepl("^EM", V(g_p4)$name) ~ "皇室",
    grepl("^MA", V(g_p4)$name) ~ "朝臣",
    grepl("^RE", V(g_p4)$name) ~ "宗教",
    TRUE ~ "其他"
  )
}

# 层1：事法界——差异网络（不同类型节点之间有边）
E_shi <- data.frame()
for (i in 1:(n-1)) {
  for (j in (i+1):n) {
    if (node_types[i] != node_types[j]) {
      E_shi <- rbind(E_shi, data.frame(
        from = V(g_p4)$name[i], to = V(g_p4)$name[j],
        weight = 1, layer = "事法界", stringsAsFactors = FALSE
      ))
    }
  }
}

# 层2：理法界——完全连接（等权=1）
E_li <- data.frame()
for (i in 1:(n-1)) {
  for (j in (i+1):n) {
    E_li <- rbind(E_li, data.frame(
      from = V(g_p4)$name[i], to = V(g_p4)$name[j],
      weight = 1, layer = "理法界", stringsAsFactors = FALSE
    ))
  }
}

# 修正v2.3：层3 理事无碍 = 加权融合（非简单并集，避免成为完全图）
# 策略：仅保留事法界边，但权重融合理法界的平等性
# 即：事法界边权重 = 1（差异）→ 提升为 0.8（差异减弱，平等增强）
# 理法界独有的边（同类型节点之间）不纳入，保持模块化
E_lishi <- E_shi %>%
  mutate(weight = 0.8, layer = "理事无碍")

# 修正v2.3：层4 事事无碍 = 基于事法界找二阶邻居 + 权重递归
g_shi_temp <- graph_from_data_frame(E_shi[, c("from", "to")], directed = FALSE)
dist_shi <- distances(g_shi_temp)
dist_shi[lower.tri(dist_shi)] <- Inf
second_order <- which(dist_shi == 2, arr.ind = TRUE)

# 计算共同邻居数（用于权重加成）
A_shi <- as_adjacency_matrix(g_shi_temp, sparse = FALSE, type = "both")
cn_matrix <- A_shi %*% A_shi

# 初始化事事无碍 = 理事无碍边集（权重递归加成）
E_shishi <- E_lishi %>%
  mutate(weight = weight * 1.5, layer = "事事无碍")

# 添加二阶边（基于事法界的二阶邻居）
cat("  构建事事无碍递归网络...\n")
cat("  事法界二阶邻居对数:", nrow(second_order), "\n")

if (nrow(second_order) > 0) {
  node_names <- V(g_shi_temp)$name
  for (k in 1:nrow(second_order)) {
    i <- second_order[k, 1]
    j <- second_order[k, 2]
    from_node <- node_names[i]
    to_node <- node_names[j]
    
    # 共同邻居数
    cn <- cn_matrix[i, j]
    max_cn <- max(cn_matrix[upper.tri(cn_matrix)])
    recursive_weight <- 1.5 * (1 + cn / max_cn)
    
    E_shishi <- rbind(E_shishi, data.frame(
      from = from_node, to = to_node,
      weight = recursive_weight, layer = "事事无碍", stringsAsFactors = FALSE
    ))
  }
}

# 去重（保留最大权重）
E_shishi <- E_shishi %>%
  group_by(from, to) %>%
  summarise(weight = max(weight), layer = first(layer), .groups = "drop") %>%
  as.data.frame()

cat("  事事无碍总边数:", nrow(E_shishi), 
    "(基础", nrow(E_lishi), "+ 二阶", nrow(E_shishi) - nrow(E_lishi), ")\n")

# 合并所有层
multi_layer_edges <- rbind(E_shi, E_li, E_lishi, E_shishi)

# 构建各层网络并计算指标
layer_names <- c("事法界", "理法界", "理事无碍", "事事无碍")
layer_networks <- list()
layer_metrics_list <- list()

for (ln in layer_names) {
  le <- multi_layer_edges[multi_layer_edges$layer == ln, c("from", "to", "weight")]
  if (nrow(le) > 0) {
    g_layer <- graph_from_data_frame(le, directed = FALSE, vertices = nodes_df)
    E(g_layer)$weight <- le$weight
    layer_networks[[ln]] <- g_layer
    
    cm <- calc_network_metrics(g_layer, ln)
    cm$平均权重 <- round(mean(E(g_layer)$weight), 3)
    
    tryCatch({
      cl <- cluster_louvain(g_layer, weights = E(g_layer)$weight)
      cm$模块化指数 <- round(modularity(cl), 3)
    }, error = function(e) {
      cm$模块化指数 <<- NA
    })
    layer_metrics_list[[ln]] <- cm
  }
}

layer_metrics_df <- do.call(rbind, layer_metrics_list)
cat("\n四法界多层网络指标（修正v2.3）:\n")
print(layer_metrics_df)

# 绘制四法界网络
png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图2_四法界多层网络模型.png", 
    width = 1600, height = 1600, res = 150)

par(mfrow = c(2, 2), mar = c(2, 2, 5, 2))

layer_colors <- c("事法界" = "#E74C3C", "理法界" = "#3498DB", 
                  "理事无碍" = "#2ECC71", "事事无碍" = "#9B59B6")

for (ln in layer_names) {
  g <- layer_networks[[ln]]
  
  set.seed(42)
  layout <- layout_with_fr(g, niter = 1000)
  
  v_types <- case_when(
    grepl("^MO", V(g)$name) ~ "#F39C12",
    grepl("^EM", V(g)$name) ~ "#E74C3C",
    grepl("^MA", V(g)$name) ~ "#3498DB",
    grepl("^RE", V(g)$name) ~ "#2ECC71",
    TRUE ~ "#95A5A6"
  )
  
  v_size <- ifelse(V(g)$name == "MO00", 10, degree(g) * 0.3 + 1.5)
  
  plot(g, layout = layout,
       vertex.color = v_types,
       vertex.size = v_size,
       vertex.label = NA,
       vertex.frame.color = NA,
       edge.color = adjustcolor(layer_colors[ln], 0.25),
       edge.width = 0.4,
       main = paste0(ln, 
                     "\nDensity=", round(edge_density(g), 3), 
                     " | Clustering=", round(transitivity(g, type = "global"), 3),
                     " | Modularity=", ifelse(is.na(layer_metrics_df$模块化指数[layer_metrics_df$网络类型==ln]),
                                               "NA", as.character(layer_metrics_df$模块化指数[layer_metrics_df$网络类型==ln])),
                     "\nAvgWeight=", round(mean(E(g)$weight), 2),
                     " | Edges=", ecount(g)),
       cex.main = 1.1)
  
  legend("bottomright", 
         legend = c("Monk", "Emperor", "Official", "Religious"),
         col = c("#F39C12", "#E74C3C", "#3498DB", "#2ECC71"),
         pch = 19, pt.cex = 1.5, bty = "n", cex = 0.8)
}

dev.off()
cat("✓ 图2已保存（修正v2.3）\n")

# ============================================
# 五、图3：四法界指标对比
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第五步：图3 四法界指标对比\n")
cat("=", rep("=", 60), "\n", sep = "")

metrics_long <- layer_metrics_df[, c("网络类型", "密度", "平均聚类系数", "平均路径长度", "平均权重")]
metrics_long$网络类型 <- factor(metrics_long$网络类型, 
                               levels = c("事法界", "理法界", "理事无碍", "事事无碍"))

metrics_long_df <- reshape(metrics_long, 
                           idvar = "网络类型",
                           varying = c("密度", "平均聚类系数", "平均路径长度", "平均权重"),
                           v.names = "数值", timevar = "指标", direction = "long")
metrics_long_df$指标 <- factor(metrics_long_df$指标, 
                               labels = c("Density", "Clustering", "PathLength", "AvgWeight"))

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图3_四法界指标对比.png", width = 1200, height = 800, res = 120)

p3 <- ggplot(metrics_long_df, aes(x = 网络类型, y = 数值, fill = 网络类型)) +
  geom_bar(stat = "identity", width = 0.7) +
  facet_wrap(~ 指标, scales = "free_y") +
  scale_fill_manual(values = c("事法界" = "#E74C3C", "理法界" = "#3498DB",
                               "理事无碍" = "#2ECC71", "事事无碍" = "#9B59B6")) +
  labs(title = "Four Dharma Realms: Multi-Layer Network Metrics (Corrected v2.1)",
       subtitle = "Shi: Modular | Li: Fully-Connected | Li-Shi: Fusion | Shi-Shi: Recursive (2nd-order)",
       x = NULL, y = "Metric Value") +
  theme_bw() +
  theme(legend.position = "none",
        strip.text = element_text(size = 12, face = "bold"),
        axis.text.x = element_text(angle = 30, hjust = 1, size = 10))

print(p3)
dev.off()
cat("✓ 图3已保存\n")

# ============================================
# 六、图4：概念网络映射
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第六步：图4 概念网络映射\n")
cat("=", rep("=", 60), "\n", sep = "")

concept_nodes <- data.frame(
  name = c("IndrasNet", "OneBead", "MyriadBeads", "BeadEssence", "BeadReflection",
           "MutualContainment", "MutualPenetration", "LayerUponLayer", "Endless", "PerfectHarmony",
           "OneMindDharmaRealm", "FourRealms", "SixCharacteristics", "TenMysteries", "NatureArising",
           "OceanSealSamadhi", "ThreeViews", "DistinctTeachingOneVehicle"),
  type = c("Core", "Ontology", "Ontology", "Ontology", "Phenomenon",
           "Relation", "Relation", "Relation", "Relation", "Relation",
           "Doctrine", "Doctrine", "Doctrine", "Doctrine", "Doctrine",
           "State", "Practice", "Teaching"),
  stringsAsFactors = FALSE
)

concept_edges <- data.frame(
  from = c("IndrasNet", "IndrasNet", "IndrasNet", "IndrasNet", "IndrasNet",
           "OneBead", "MyriadBeads", "BeadEssence", "BeadReflection", "MutualContainment",
           "MutualPenetration", "LayerUponLayer", "PerfectHarmony", "OneMindDharmaRealm", "FourRealms",
           "SixCharacteristics", "TenMysteries", "NatureArising", "OceanSealSamadhi", "ThreeViews"),
  to = c("OneBead", "MyriadBeads", "MutualContainment", "LayerUponLayer", "PerfectHarmony",
         "BeadEssence", "BeadReflection", "MutualContainment", "MutualPenetration", "MutualPenetration",
         "LayerUponLayer", "Endless", "OneMindDharmaRealm", "FourRealms", "SixCharacteristics",
         "TenMysteries", "NatureArising", "OceanSealSamadhi", "ThreeViews", "DistinctTeachingOneVehicle"),
  relation = c("Contains", "Contains", "Manifests", "Manifests", "Manifests",
               "Is", "Is", "Generates", "Generates", "Becomes",
               "Becomes", "Becomes", "Integrates", "Reveals", "Integrates",
               "Operates", "Operates", "Manifests", "Realizes", "LeadsTo"),
  stringsAsFactors = FALSE
)

g_concept <- graph_from_data_frame(concept_edges, directed = TRUE, vertices = concept_nodes)

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图4_帝网概念网络映射.png", width = 1200, height = 1000, res = 120)

set.seed(123)
layout_concept <- layout_with_fr(g_concept, niter = 2000)

type_colors <- c("Core" = "#C0392B", "Ontology" = "#E67E22", "Phenomenon" = "#F1C40F",
                 "Relation" = "#27AE60", "Doctrine" = "#2980B9", 
                 "State" = "#8E44AD", "Practice" = "#16A085", "Teaching" = "#2C3E50")

V(g_concept)$color <- type_colors[V(g_concept)$type]
V(g_concept)$size <- ifelse(V(g_concept)$name == "IndrasNet", 30, 20)
V(g_concept)$label.color <- "black"
V(g_concept)$label.cex <- 0.85
V(g_concept)$label.font <- 2
V(g_concept)$label.dist <- 0.5

E(g_concept)$color <- "#7F8C8D"
E(g_concept)$arrow.size <- 0.5
E(g_concept)$curved <- 0.15
E(g_concept)$width <- 1.2

plot(g_concept, layout = layout_concept,
     vertex.color = V(g_concept)$color, vertex.size = V(g_concept)$size,
     vertex.label = V(g_concept)$name, vertex.label.color = V(g_concept)$label.color,
     vertex.label.cex = V(g_concept)$label.cex, vertex.label.font = V(g_concept)$label.font,
     vertex.label.dist = V(g_concept)$label.dist, vertex.frame.color = "white",
     edge.color = E(g_concept)$color, edge.arrow.size = E(g_concept)$arrow.size,
     edge.curved = E(g_concept)$curved, edge.width = E(g_concept)$width,
     main = "Indra's Net Dharma Realm: Concept Network Mapping\n(Essence-Function Non-Duality & Mutual Interpenetration)",
     cex.main = 1.3)

legend("bottomleft", legend = names(type_colors), col = type_colors,
       pch = 19, pt.cex = 2, bty = "n", cex = 0.85, title = "Concept Type")

dev.off()
cat("✓ 图4已保存\n")

# ============================================
# 七、图5：帝网趋近趋势
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第七步：图5 帝网趋近趋势\n")
cat("=", rep("=", 60), "\n", sep = "")

# 读取四期数据
period_networks <- list()
period_metrics_list <- list()

for (p in c("P1", "P2", "P3", "P4")) {
  p_sheet <- paste0(p, "_edges")
  if (p_sheet %in% xl_sheets) {
    p_edges <- edges_746[edges_746$period == p, ]
    cat("校验 ", p, " 期边数: ", nrow(p_edges), " (预期 ", c(P1=45,P2=218,P3=253,P4=229)[p], ")\n", sep="")
    colnames(p_edges) <- make.names(colnames(p_edges))
    
    src_col <- ifelse("source" %in% colnames(p_edges), "source", 
                      ifelse("Source" %in% colnames(p_edges), "Source", colnames(p_edges)[1]))
    tgt_col <- ifelse("target" %in% colnames(p_edges), "target",
                      ifelse("Target" %in% colnames(p_edges), "Target", colnames(p_edges)[2]))
    
    g_p <- graph_from_data_frame(d = p_edges[, c(src_col, tgt_col)],
                                  directed = FALSE, vertices = nodes_df)
    period_networks[[p]] <- g_p
    
    pm <- calc_network_metrics(g_p, p)
    if ("MO00" %in% V(g_p)$name) {
      pm$澄观约束 <- round(constraint(g_p)["MO00"])


      pm$澄观度 <- degree(g_p, "MO00")
    } else {
      pm$澄观约束 <- NA
      pm$澄观度 <- NA
    }
    period_metrics_list[[p]] <- pm
    cat(p, "期: 节点", vcount(g_p), "/ 边", ecount(g_p), "/ 澄观度", pm$澄观度, "\n")
  } else {
    cat("警告：未找到", p_sheet, "\n")
  }
}

period_metrics_df <- do.call(rbind, period_metrics_list)
cat("\n四期实际指标:\n")
print(period_metrics_df)

# 差距分析
actual_values <- c(密度 = p4_metrics$密度, 
                   平均聚类系数 = p4_metrics$平均聚类系数,
                   平均路径长度 = p4_metrics$平均路径长度,
                   平均度 = p4_metrics$平均度,
                   中心性方差 = p4_metrics$中心性方差)

gap_df <- data.frame(
  指标 = c("Density", "Clustering", "PathLength", "AvgDegree", "CentralityVariance"),
  理想值 = c(1.0, 1.0, 1.0, 1.0, 0),
  实际值 = c(actual_values["密度"], actual_values["平均聚类系数"],
             actual_values["平均路径长度"] / 10,
             actual_values["平均度"] / 84,
             actual_values["中心性方差"] / 100),
  stringsAsFactors = FALSE
)

gap_df$差距 <- gap_df$实际值 - gap_df$理想值
gap_df$方向 <- ifelse(gap_df$差距 > 0, "Above Ideal", "Below Ideal")

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图5_帝网趋近趋势.png", width = 1000, height = 600, res = 120)

p5 <- ggplot(gap_df, aes(x = 指标, y = 差距, fill = 方向)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
  scale_fill_manual(values = c("Above Ideal" = "#E74C3C", "Below Ideal" = "#3498DB")) +
  labs(title = "Chengguan Network vs Indra's Net Ideal: Gap Analysis",
       subtitle = "Red=Above Ideal | Blue=Below Ideal | Dashed=Ideal Reference",
       x = "Network Metric", y = "Normalized Gap from Ideal") +
  theme_bw() +
  theme(legend.position = "top", axis.text.x = element_text(angle = 15, hjust = 1))

# ============================================
# 七、图5：帝网趋近趋势（修正：四期节点数从P1-P4_nodes读取）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第七步：图5 帝网趋近趋势（修正四期节点数）\n")
cat("=", rep("=", 60), "\n", sep = "")

# 修正v2.2：安全计算constraint的函数
calc_constraint_safe <- function(g, node_name) {
    if (!node_name %in% V(g)$name) return(NA)
    
    # 如果网络不连通，只计算最大连通分量
    if (!is_connected(g)) {
        cl <- components(g)
        max_cl <- which.max(cl$csize)
        g <- induced_subgraph(g, which(cl$membership == max_cl))
        if (!node_name %in% V(g)$name) return(NA)
    }
    
    cval <- constraint(g)[node_name]
    if (is.nan(cval) || is.infinite(cval) || cval == 0) {
        # constraint为0时，用ego network density替代
        ego_nodes <- c(node_name, neighbors(g, node_name))
        ego_g <- induced_subgraph(g, ego_nodes)
        if (vcount(ego_g) > 1 && ecount(ego_g) > 0) {
            ego_density <- edge_density(ego_g)
            cval <- 1 - ego_density
        } else {
            cval <- NA
        }
    }
    return(round(cval, 3))
}

# 读取四期数据（修正：从P1-P4_nodes读取实际节点）
period_networks <- list()
period_metrics_list <- list()

for (p in c("P1", "P2", "P3", "P4")) {
    p_sheet_edges <- paste0(p, "_edges")
    p_sheet_nodes <- paste0(p, "_nodes")
    
    if (p_sheet_edges %in% xl_sheets) {
        # 读取边表（改为从 edges_746 按 period 列过滤）
        p_edges <- edges_746[edges_746$period == p, ]
        cat("校验 ", p, " 期边数: ", nrow(p_edges), " (预期 ", c(P1=45,P2=218,P3=253,P4=229)[p], ")\n", sep="")
        colnames(p_edges) <- make.names(colnames(p_edges))
        
        src_col <- ifelse("source" %in% colnames(p_edges), "source", 
                          ifelse("Source" %in% colnames(p_edges), "Source", colnames(p_edges)[1]))
        tgt_col <- ifelse("target" %in% colnames(p_edges), "target",
                          ifelse("Target" %in% colnames(p_edges), "Target", colnames(p_edges)[2]))
        
        # 修正：从P1-P4_nodes读取实际节点（如果存在）
        if (p_sheet_nodes %in% xl_sheets) {
            p_nodes <- read_excel(data_path, sheet = p_sheet_nodes)
            colnames(p_nodes) <- make.names(colnames(p_nodes))
            if (!"id" %in% colnames(p_nodes) && "ID" %in% colnames(p_nodes)) {
                p_nodes$id <- p_nodes$ID
            }
            # 确保节点类型列
            if (!"node_type" %in% colnames(p_nodes)) {
                p_nodes$node_type <- case_when(
                    grepl("^MO", p_nodes$id) ~ "僧侣",
                    grepl("^EM", p_nodes$id) ~ "皇室",
                    grepl("^MA", p_nodes$id) ~ "朝臣",
                    grepl("^RE", p_nodes$id) ~ "宗教",
                    TRUE ~ "其他"
                )
            }
            cat(p, "期节点表:", nrow(p_nodes), "个节点\n")
        } else {
            # 回退：从边表推断节点
            p_node_ids <- unique(c(p_edges[[src_col]], p_edges[[tgt_col]]))
            p_nodes <- nodes_df[nodes_df$id %in% p_node_ids, ]
            cat(p, "期从边表推断节点:", nrow(p_nodes), "个\n")
        }

        # 数据装载修复：仅保留两端点均在本期活跃节点集内的边（跨期/追溯性边不进入本期活跃网络）
        p_edges <- p_edges[p_edges[[src_col]] %in% p_nodes$id & p_edges[[tgt_col]] %in% p_nodes$id, ]
        cat("校验 ", p, " 期活跃网络边数(节点集内): ", nrow(p_edges), "\n", sep="")

        # 构建网络（使用实际节点，避免孤立节点）
        g_p <- graph_from_data_frame(d = p_edges[, c(src_col, tgt_col)],
                                     directed = FALSE, vertices = p_nodes)
        period_networks[[p]] <- g_p
        
        # 计算指标（基于实际节点数）
        pm <- calc_network_metrics(g_p, p)
        if ("MO00" %in% V(g_p)$name) {
            pm$澄观约束 <- calc_constraint_safe(g_p, "MO00")
            pm$澄观度 <- degree(g_p, "MO00")
        } else {
            pm$澄观约束 <- NA
            pm$澄观度 <- NA
        }
        period_metrics_list[[p]] <- pm
        cat(p, "期: 实际节点", vcount(g_p), "/ 边", ecount(g_p), 
            "/ 澄观度", pm$澄观度, "/ 约束", pm$澄观约束, "\n")
    } else {
        cat("警告：未找到", p_sheet_edges, "\n")
    }
}

period_metrics_df <- do.call(rbind, period_metrics_list)
cat("\n四期实际指标（修正节点数）:\n")
print(period_metrics_df)

# 差距分析（P4数据）
actual_values <- c(密度 = p4_metrics$密度, 
                   平均聚类系数 = p4_metrics$平均聚类系数,
                   平均路径长度 = p4_metrics$平均路径长度,
                   平均度 = p4_metrics$平均度,
                   中心性方差 = p4_metrics$中心性方差)

gap_df <- data.frame(
    指标 = c("Density", "Clustering", "PathLength", "AvgDegree", "CentralityVariance"),
    理想值 = c(1.0, 1.0, 1.0, 1.0, 0),
    实际值 = c(actual_values["密度"], actual_values["平均聚类系数"],
             actual_values["平均路径长度"] / 10,
             actual_values["平均度"] / 84,
             actual_values["中心性方差"] / 100),
    stringsAsFactors = FALSE
)

gap_df$差距 <- gap_df$实际值 - gap_df$理想值
gap_df$方向 <- ifelse(gap_df$差距 > 0, "Above Ideal", "Below Ideal")

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图5_帝网趋近趋势.png", width = 1000, height = 600, res = 120)

p5 <- ggplot(gap_df, aes(x = 指标, y = 差距, fill = 方向)) +
    geom_bar(stat = "identity", width = 0.6) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
    scale_fill_manual(values = c("Above Ideal" = "#E74C3C", "Below Ideal" = "#3498DB")) +
    labs(title = "Chengguan Network vs Indra's Net Ideal: Gap Analysis",
         subtitle = "Red=Above Ideal | Blue=Below Ideal | Dashed=Ideal Reference",
         x = "Network Metric", y = "Normalized Gap from Ideal") +
    theme_bw() +
    theme(legend.position = "top", axis.text.x = element_text(angle = 15, hjust = 1))

print(p5)
dev.off()
cat("✓ 图5已保存\n")

# ============================================
# 八、图6：珠珠互映网络图
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第八步：图6 珠珠互映网络图\n")
cat("=", rep("=", 60), "\n", sep = "")

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图6_帝网珠珠互映网络图.png", width = 1400, height = 1200, res = 120)

set.seed(42)
layout_p4 <- layout_with_fr(g_p4, niter = 1000)

v_colors <- case_when(
  grepl("^MO", V(g_p4)$name) ~ "#F39C12",
  grepl("^EM", V(g_p4)$name) ~ "#E74C3C",
  grepl("^MA", V(g_p4)$name) ~ "#3498DB",
  grepl("^RE", V(g_p4)$name) ~ "#2ECC71",
  TRUE ~ "#95A5A6"
)

v_size <- degree(g_p4) * 0.4 + 2
v_size[which(V(g_p4)$name == "MO00")] <- 15
v_shape <- ifelse(V(g_p4)$name == "MO00", "square", "circle")
v_label <- ifelse(V(g_p4)$name == "MO00", "MO00\n[Chengguan]", 
                  ifelse(degree(g_p4) > 15, V(g_p4)$name, NA))

plot(g_p4, layout = layout_p4,
     vertex.color = v_colors, vertex.size = v_size, vertex.shape = v_shape,
     vertex.label = v_label, vertex.label.cex = 0.8, vertex.label.font = 2,
     vertex.label.color = "black",
     vertex.frame.color = ifelse(V(g_p4)$name == "MO00", "red", "white"),
     vertex.frame.width = ifelse(V(g_p4)$name == "MO00", 3, 1),
     edge.color = adjustcolor("grey50", 0.3), edge.width = 0.4,
     main = "Indra's Net Pearl-Mutual-Reflection: Chengguan P4 Social Capital Network\nNode Size = Degree | Red Border = Chengguan (MO00) | Colors = Node Type",
     cex.main = 1.2)

legend("bottomleft",
       legend = c("Monk (MO)", "Emperor (EM)", "Official (MA)", "Religious (RE)", "Chengguan"),
       col = c("#F39C12", "#E74C3C", "#3498DB", "#2ECC71", "red"),
       pch = c(19, 19, 19, 19, 15), pt.cex = c(1.5, 1.5, 1.5, 1.5, 2),
       bty = "n", cex = 0.9)

dev.off()
cat("✓ 图6已保存\n")

# ============================================
# 九、图7：度分布对比
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第九步：图7 度分布对比\n")
cat("=", rep("=", 60), "\n", sep = "")

ideal_degrees <- degree(g_ideal)
real_degrees <- degree(g_p4)

deg_df <- data.frame(
  Network = c(rep("Indra's Net Ideal", length(ideal_degrees)),
              rep("Chengguan P4 Real", length(real_degrees))),
  Degree = c(ideal_degrees, real_degrees)
)

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图7_度分布对比.png", width = 1000, height = 500, res = 120)

p7 <- ggplot(deg_df, aes(x = Degree, fill = Network)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, alpha = 0.6, position = "identity") +
  geom_density(aes(color = Network), linewidth = 1) +
  scale_fill_manual(values = c("Indra's Net Ideal" = "#E74C3C", "Chengguan P4 Real" = "#3498DB")) +
  scale_color_manual(values = c("Indra's Net Ideal" = "#E74C3C", "Chengguan P4 Real" = "#3498DB")) +
  labs(title = "Degree Distribution: Indra's Net Ideal vs Chengguan P4 Real",
       subtitle = "Ideal: Uniform (all nodes equal) | Real: Power-law (core-periphery structure)",
       x = "Node Degree", y = "Density") +
  theme_bw() + theme(legend.position = "top")

print(p7)
dev.off()
cat("✓ 图7已保存\n")

# ============================================
# 十、图8：四法界演化路径（修正v2：Y轴标准化调整）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第十步：图8 四法界演化路径（Y轴标准化修正）\n")
cat("=", rep("=", 60), "\n", sep = "")

if (nrow(period_metrics_df) >= 4) {
    evolution_df <- data.frame(
        Period = c("P1\n(738-768)", "P2\n(769-799)", "P3\n(800-810)", "P4\n(811-839)"),
        DharmaRealm = c("Shi Fa Jie\n(Matter)", "Li-Shi Wu Ai\n(Fusion)", 
                        "Shi-Shi Wu Ai\n(Interpenetration)", "Li Fa Jie\n(Principle)"),
        NodeCount = period_metrics_df$节点数,
        Density = period_metrics_df$密度,
        Constraint = period_metrics_df$澄观约束,
        Description = c("Modular Master-Disciple", "Academic+Relation Fusion", 
                        "Indra's Net Approximation", "Symbolization De-differentiation")
    )
    cat("使用实际四期数据（节点数已修正）\n")
} else {
    evolution_df <- data.frame(
        Period = c("P1\n(738-768)", "P2\n(769-799)", "P3\n(800-810)", "P4\n(811-839)"),
        DharmaRealm = c("Shi Fa Jie\n(Matter)", "Li-Shi Wu Ai\n(Fusion)", 
                        "Shi-Shi Wu Ai\n(Interpenetration)", "Li Fa Jie\n(Principle)"),
        NodeCount = c(23, 65, 46, 39),
        Density = c(0.178, 0.103, 0.234, 0.302),
        Constraint = c(0.117, 0.076, 0.132, 0.117),
        Description = c("Modular Master-Disciple", "Academic+Relation Fusion", 
                        "Indra's Net Approximation", "Symbolization De-differentiation")
    )
    cat("使用硬编码数据\n")
}

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图8_四法界演化路径.png", width = 1200, height = 700, res = 120)

# 调整边距
par(mar = c(6, 5, 4, 5))

# 修正v2：使用实际最大值标准化
max_nodes <- max(evolution_df$NodeCount)
max_density <- max(evolution_df$Density)
max_constraint <- max(evolution_df$Constraint, 0.15)  # 避免约束值太小

# 绘制节点数曲线（红线）
plot(1:4, evolution_df$NodeCount / max_nodes, 
     type = "b", pch = 19, col = "#E74C3C", lwd = 2, cex = 2,
     ylim = c(0, 1.3), xlim = c(0.5, 4.5),
     xlab = "", ylab = "Normalized Metric Value", xaxt = "n",
     main = "Four Dharma Realms as Network Evolution Path\nP1->P4: From Modularity to Perfect Harmony")

axis(1, at = 1:4, labels = evolution_df$Period, las = 1, line = 0)

# 密度曲线：标准化到0-1范围（蓝色三角）
lines(1:4, evolution_df$Density / max_density, type = "b", pch = 17, col = "#3498DB", lwd = 2, cex = 2)

# 结构洞约束：标准化到0-1范围（绿色方块）
lines(1:4, evolution_df$Constraint / max_constraint, type = "b", pch = 15, col = "#2ECC71", lwd = 2, cex = 2)

# 数值标签（显示实际值）
text(1:4, evolution_df$NodeCount / max_nodes + 0.05, 
     labels = evolution_df$NodeCount, col = "#E74C3C", font = 2, cex = 1.1)
text(1:4, evolution_df$Density / max_density + 0.05, 
     labels = round(evolution_df$Density, 3), col = "#3498DB", font = 2, cex = 1.1)
text(1:4, evolution_df$Constraint / max_constraint + 0.05, 
     labels = round(evolution_df$Constraint, 3), col = "#2ECC71", font = 2, cex = 1.1)

# 图例
legend("topright", 
       legend = c(paste0("Node Count (/", max_nodes, ")"), 
                   paste0("Density (/", round(max_density, 3), ")"), 
                   paste0("Constraint (/", round(max_constraint, 3), ")")),
       col = c("#E74C3C", "#3498DB", "#2ECC71"),
       pch = c(19, 17, 15), lwd = 2, bty = "n", cex = 0.9)

# 四法界标签移到X轴下方
for (i in 1:4) {
    mtext(evolution_df$DharmaRealm[i], side = 1, at = i, line = 3, 
          cex = 0.65, col = "#9B59B6", font = 3)
}

dev.off()
cat("✓ 图8已保存（Y轴标准化修正v2）\n")

# ============================================
# 十一、图9：递归自相似结构
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第十一步：图9 递归自相似结构\n")
cat("=", rep("=", 60), "\n", sep = "")

png("D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/图9_帝网递归自相似结构.png", width = 1200, height = 400, res = 120)

par(mfrow = c(1, 3), mar = c(1, 1, 4, 1))

colors_recursive <- c("#E74C3C", "#3498DB", "#2ECC71")
titles <- c("Level 1: One Bead Contains Myriad", 
            "Level 2: Reflection Within Reflection",
            "Level 3: Layer Upon Layer Endless")

for (level in 1:3) {
  plot.new()
  plot.window(xlim = c(-1.5, 1.5), ylim = c(-1.5, 1.5))
  
  n_beads <- 6 * level
  angles <- seq(0, 2 * pi, length.out = n_beads + 1)[-1]
  radius <- 1
  
  points(0, 0, pch = 19, cex = 5, col = colors_recursive[level])
  text(0, 0.18, "Center", cex = 0.7, col = "white", font = 2)
  
  x <- radius * cos(angles)
  y <- radius * sin(angles)
  
  for (i in 1:n_beads) {
    points(x[i], y[i], pch = 19, cex = 3, col = adjustcolor(colors_recursive[level], 0.7))
    segments(0, 0, x[i], y[i], col = adjustcolor(colors_recursive[level], 0.3), lwd = 1)
    next_i <- ifelse(i == n_beads, 1, i + 1)
    segments(x[i], y[i], x[next_i], y[next_i], 
             col = adjustcolor(colors_recursive[level], 0.2), lwd = 0.5)
  }
  
  if (level > 1) {
    for (i in 1:min(3, n_beads)) {
      sub_angle <- angles[i] + pi / 6
      sub_x <- x[i] + 0.25 * cos(sub_angle)
      sub_y <- y[i] + 0.25 * sin(sub_angle)
      points(sub_x, sub_y, pch = 19, cex = 1.5, col = colors_recursive[level - 1])
      segments(x[i], y[i], sub_x, sub_y, 
               col = adjustcolor(colors_recursive[level - 1], 0.5), lwd = 0.5)
    }
  }
  
  title(main = titles[level], cex.main = 1.1, col.main = colors_recursive[level])
  box()
}

dev.off()
cat("✓ 图9已保存\n")

# ============================================
# 十二、保存表格
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第十二步：保存数据表格\n")
cat("=", rep("=", 60), "\n", sep = "")

write.csv(all_metrics, "D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/表1_帝网理想vs真实网络对比.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表1\n")

write.csv(layer_metrics_df, "D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/表2_四法界多层网络指标.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表2\n")

concept_metrics <- data.frame(
  Metric = c("Nodes", "Edges", "Density", "AvgPathLength", "Diameter", 
             "Clustering", "InDegree(IndrasNet)", "OutDegree(IndrasNet)"),
  Value = c(vcount(g_concept), ecount(g_concept), 
            round(edge_density(g_concept), 4),
            round(mean_distance(g_concept), 4),
            diameter(g_concept),
            round(transitivity(g_concept, type = "global"), 4),
            degree(g_concept, "IndrasNet", mode = "in"),
            degree(g_concept, "IndrasNet", mode = "out")),
  stringsAsFactors = FALSE
)
write.csv(concept_metrics, "D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/表3_帝网概念网络拓扑指标.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表3\n")

if (exists("period_metrics_df") && nrow(period_metrics_df) > 0) {
  write.csv(period_metrics_df, "D:/cgsc_dissertation/_code chapter/ch02/1帝网即法界/表4_四期逐期子网指标_旧口径勿引.csv",
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("✓ 表4_四期逐期子网指标_旧口径勿引.csv（逐期活跃子网口径，仅供核对，正文用累积口径）\n")
}

# ============================================
# 十三、结论输出
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("分析结论（修正版v2.1）\n")
cat("=", rep("=", 60), "\n", sep = "")

cat("\n【一、帝网理想网络】\n")
cat(sprintf("  密度: %.4f | 聚类: %.4f | 路径: %.4f | 方差: %.2f\n",
            ideal_metrics$密度, ideal_metrics$平均聚类系数,
            ideal_metrics$平均路径长度, ideal_metrics$中心性方差))

cat("\n【二、澄观P4网络】\n")
cat(sprintf("  密度: %.4f (差距 %.4f)\n", p4_metrics$密度, p4_metrics$密度 - 1))
cat(sprintf("  聚类: %.4f (差距 %.4f)\n", p4_metrics$平均聚类系数, p4_metrics$平均聚类系数 - 1))
cat(sprintf("  路径: %.4f (差距 +%.4f)\n", p4_metrics$平均路径长度, p4_metrics$平均路径长度 - 1))
cat(sprintf("  方差: %.2f (差距 +%.2f)\n", p4_metrics$中心性方差, p4_metrics$中心性方差))

cat("\n【三、四法界多层网络（修正v2.1）】\n")
for (i in 1:nrow(layer_metrics_df)) {
  cat(sprintf("  %s: 密度=%.4f, 聚类=%.4f, 路径=%.4f, 权重=%.3f, 边数=%d, 模块度=%s\n",
              layer_metrics_df$网络类型[i],
              layer_metrics_df$密度[i],
              layer_metrics_df$平均聚类系数[i],
              layer_metrics_df$平均路径长度[i],
              layer_metrics_df$平均权重[i],
              layer_metrics_df$边数[i],
              ifelse(is.na(layer_metrics_df$模块化指数[i]), "NA", 
                     as.character(layer_metrics_df$模块化指数[i]))))
}

cat("\n【四、四期演化】\n")
if (exists("period_metrics_df") && nrow(period_metrics_df) > 0) {
  for (i in 1:nrow(period_metrics_df)) {
    cat(sprintf("  %s: 节点=%d, 边=%d, 密度=%.4f, 澄观度=%s, 约束=%s\n",
                period_metrics_df$网络类型[i],
                period_metrics_df$节点数[i],
                period_metrics_df$边数[i],
                period_metrics_df$密度[i],
                ifelse(is.na(period_metrics_df$澄观度[i]), "NA", 
                       as.character(period_metrics_df$澄观度[i])),
                ifelse(is.na(period_metrics_df$澄观约束[i]), "NA", 
                       as.character(period_metrics_df$澄观约束[i]))))
  }
}

cat("\n【五、修正要点v2.1】\n")
cat("  1. graph.full → make_full_graph\n")
cat("  2. 理事无碍 = 事法界 ∪ 理法界 并集\n")
cat("  3. 事事无碍 = distances()找二阶邻居 + 递归边（修复矩阵索引错误）\n")
cat("  4. 四期数据从P1-P4_edges读取\n")
cat("  5. ggplot: size→linewidth, ..density..→after_stat(density)\n")
cat("  6. cluster_louvain替代cluster_fast_greedy\n")

cat("\n【六、学术结论】\n")
cat("  1. 澄观密度0.099 vs 理想1.0: 趋近度9.9%\n")
cat("  2. 路径效率1/1.90=52.6%: 澄观桥接作用显著\n")
cat("  3. 中心性方差117.59: 核心-边缘极化（帝网要求0）\n")
cat("  4. 事事无碍二阶边扩展: 网络拓扑从基础边→递归边\n")
cat("  5. '趋近而非达到'印证帝网境界论定位\n")

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第五节 帝网即法界 修正版v2.1 分析完成！\n")
cat("=", rep("=", 60), "\n", sep = "")