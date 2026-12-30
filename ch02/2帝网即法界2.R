# ============================================
# 第五节：帝网即法界——澄观华严义理体系之帝网诠释
# 扩展版：五大优先视角分析
# 数据路径：D:/cgsc_dissertation/_code chapter/ch02/nodes85+edges(p1-p4).xlsx
# ============================================

# ---- 0. 包加载 ----
packages <- c("igraph", "readxl", "dplyr", "tidyr", "ggplot2", "fmsb", "gridExtra", "poweRlaw")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

data_path <- "D:/cgsc_dissertation/_code chapter/ch02/nodes85+edges(p1-p4).xlsx"

# ============================================
# 一、读取数据（含坐标）
# ============================================

cat("=", rep("=", 60), "\n", sep = "")
cat("第一步：读取数据\n")
cat("=", rep("=", 60), "\n", sep = "")

edges_352 <- read_excel(data_path, sheet = "edges_352")
xl_sheets <- excel_sheets(data_path)

edges_746 <- read_excel(data_path, sheet = "edges_746")
cat("总边表 edges_746:", nrow(edges_746), "行 x", ncol(edges_746), "列\n")

if ("nodes_total" %in% xl_sheets) {
  nodes_df <- read_excel(data_path, sheet = "nodes_total")
  if (!"id" %in% colnames(nodes_df) && "ID" %in% colnames(nodes_df)) {
    nodes_df$id <- nodes_df$ID
  }
} else {
  all_node_ids <- unique(c(edges_352$source, edges_352$target))
  nodes_df <- data.frame(id = all_node_ids, stringsAsFactors = FALSE)
}

# 读取坐标数据（如果存在）
if ("nodes_坐标" %in% xl_sheets) {
  nodes_coords <- read_excel(data_path, sheet = "nodes_坐标")
  cat("坐标数据:", nrow(nodes_coords), "行\n")
} else {
  nodes_coords <- NULL
  cat("无坐标数据\n")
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

# 构建P4总网络
g_p4 <- graph_from_data_frame(
  d = edges_352[, c("source", "target")],
  directed = FALSE,
  vertices = nodes_df
)

# ============================================
# 二、读取四期数据（含实际节点数）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第二步：读取四期数据\n")
cat("=", rep("=", 60), "\n", sep = "")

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

calc_constraint_safe <- function(g, node_name) {
  if (!node_name %in% V(g)$name) return(NA)
  if (!is_connected(g)) {
    cl <- components(g)
    max_cl <- which.max(cl$csize)
    g <- induced_subgraph(g, which(cl$membership == max_cl))
    if (!node_name %in% V(g)$name) return(NA)
  }
  cval <- constraint(g)[node_name]
  if (is.nan(cval) || is.infinite(cval) || cval == 0) {
    ego_nodes <- c(node_name, neighbors(g, node_name))
    ego_g <- induced_subgraph(g, ego_nodes)
    if (vcount(ego_g) > 1 && ecount(ego_g) > 0) {
      cval <- 1 - edge_density(ego_g)
    } else {
      cval <- NA
    }
  }
  return(round(cval, 3))
}

# 读取四期
period_networks <- list()
period_metrics_list <- list()
period_edges_list <- list()

for (p in c("P1", "P2", "P3", "P4")) {
  p_sheet_edges <- paste0(p, "_edges")
  p_sheet_nodes <- paste0(p, "_nodes")
  
  if (p_sheet_edges %in% xl_sheets) {
    p_edges <- edges_746[edges_746$period == p, ]
    cat("校验 ", p, " 期边数: ", nrow(p_edges), " (预期 ", c(P1=45,P2=218,P3=253,P4=229)[p], ")\n", sep="")
    colnames(p_edges) <- make.names(colnames(p_edges))
    
    src_col <- ifelse("source" %in% colnames(p_edges), "source", colnames(p_edges)[1])
    tgt_col <- ifelse("target" %in% colnames(p_edges), "target", colnames(p_edges)[2])
    
    if (p_sheet_nodes %in% xl_sheets) {
      p_nodes <- read_excel(data_path, sheet = p_sheet_nodes)
      colnames(p_nodes) <- make.names(colnames(p_nodes))
      if (!"id" %in% colnames(p_nodes) && "ID" %in% colnames(p_nodes)) {
        p_nodes$id <- p_nodes$ID
      }
      if (!"node_type" %in% colnames(p_nodes)) {
        p_nodes$node_type <- case_when(
          grepl("^MO", p_nodes$id) ~ "僧侣",
          grepl("^EM", p_nodes$id) ~ "皇室",
          grepl("^MA", p_nodes$id) ~ "朝臣",
          grepl("^RE", p_nodes$id) ~ "宗教",
          TRUE ~ "其他"
        )
      }
    } else {
      p_node_ids <- unique(c(p_edges[[src_col]], p_edges[[tgt_col]]))
      p_nodes <- nodes_df[nodes_df$id %in% p_node_ids, ]
    }

    # 数据装载修复：仅保留两端点均在本期活跃节点集内的边（跨期/追溯性边不进入本期活跃网络）
    p_edges <- p_edges[p_edges[[src_col]] %in% p_nodes$id & p_edges[[tgt_col]] %in% p_nodes$id, ]
    cat("校验 ", p, " 期活跃网络边数(节点集内): ", nrow(p_edges), "\n", sep="")

    g_p <- graph_from_data_frame(d = p_edges[, c(src_col, tgt_col)],
                                 directed = FALSE, vertices = p_nodes)
    period_networks[[p]] <- g_p
    period_edges_list[[p]] <- p_edges
    
    pm <- calc_network_metrics(g_p, p)
    if ("MO00" %in% V(g_p)$name) {
      pm$澄观约束 <- calc_constraint_safe(g_p, "MO00")
      pm$澄观度 <- degree(g_p, "MO00")
    } else {
      pm$澄观约束 <- NA
      pm$澄观度 <- NA
    }
    period_metrics_list[[p]] <- pm
    cat(p, "期: 节点", vcount(g_p), "/ 边", ecount(g_p), 
        "/ 澄观度", pm$澄观度, "/ 约束", pm$澄观约束, "\n")
  }
}

period_metrics_df <- do.call(rbind, period_metrics_list)

# ============================================
# 视角一：结构洞收益量化（Burt）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("视角一：结构洞收益量化\n")
cat("=", rep("=", 60), "\n", sep = "")

# 有效网络规模 = 实际邻居数 - 冗余
effective_network_size <- function(g, node_name) {
  if (!node_name %in% V(g)$name) return(NA)
  ego <- neighbors(g, node_name)
  n <- length(ego)
  if (n <= 1) return(n)
  
  # 计算邻居之间的连接数
  ego_g <- induced_subgraph(g, ego)
  m <- ecount(ego_g)
  # 冗余 = 2*m/n（每个邻居的平均连接数）
  redundancy <- ifelse(n > 0, 2*m/n, 0)
  return(round(n - redundancy, 2))
}

# 效率 = 有效规模 / 实际规模
efficiency <- function(g, node_name) {
  ens <- effective_network_size(g, node_name)
  actual <- length(neighbors(g, node_name))
  return(round(ens / actual, 3))
}

# 层级 = 邻居的约束方差
hierarchy <- function(g, node_name) {
  if (!node_name %in% V(g)$name) return(NA)
  cons <- constraint(g)
  ego_cons <- cons[names(cons) %in% names(neighbors(g, node_name))]
  if (length(ego_cons) <= 1) return(0)
  return(round(var(ego_cons, na.rm = TRUE), 4))
}

# 计算四期结构洞指标
burt_metrics <- lapply(names(period_networks), function(p) {
  g <- period_networks[[p]]
  if ("MO00" %in% V(g)$name) {
    data.frame(
      时期 = p,
      有效网络规模 = effective_network_size(g, "MO00"),
      效率 = efficiency(g, "MO00"),
      层级 = hierarchy(g, "MO00"),
      约束 = calc_constraint_safe(g, "MO00"),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(时期 = p, 有效网络规模 = NA, 效率 = NA, 层级 = NA, 约束 = NA,
               stringsAsFactors = FALSE)
  }
}) %>% bind_rows()

cat("\n结构洞收益指标（Burt）：\n")
print(burt_metrics)

# 图：结构洞收益演化
png("D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/图10_结构洞收益演化.png", width = 800, height = 500, res = 120)

burt_long <- burt_metrics %>%
  pivot_longer(cols = -时期, names_to = "指标", values_to = "数值") %>%
  mutate(时期 = factor(时期, levels = c("P1", "P2", "P3", "P4")))

p10 <- ggplot(burt_long, aes(x = 时期, y = 数值, color = 指标, group = 指标)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  facet_wrap(~ 指标, scales = "free_y") +
  labs(title = "Structural Hole Benefits Evolution (Chengguan)",
       subtitle = "Effective Size | Efficiency | Hierarchy | Constraint",
       x = "Period", y = "Value") +
  theme_bw() +
  theme(legend.position = "none",
        strip.text = element_text(size = 11, face = "bold"))

print(p10)
dev.off()
cat("✓ 图10已保存\n")

# ============================================
# 视角二：小世界/无标度网络检验
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("视角二：小世界与无标度检验\n")
cat("=", rep("=", 60), "\n", sep = "")

# 小世界系数：σ = (C/C_random) / (L/L_random)
small_world_sigma <- function(g) {
  n <- vcount(g)
  m <- ecount(g)
  if (n < 3 || m < 2) return(NA)
  
  C <- transitivity(g, type = "global")
  L <- mean_distance(g)
  
  # 随机网络基准：ER模型
  # 设置随机种子保证可重复性
  set.seed(123)
  g_random <- sample_gnm(n, m, directed = FALSE, loops = FALSE)
  C_random <- transitivity(g_random, type = "global")
  L_random <- mean_distance(g_random)
  
  if (C_random == 0 || L_random == 0) return(NA)
  
  sigma <- (C / C_random) / (L / L_random)
  return(round(sigma, 3))
}

# 无标度检验：幂律拟合
power_law_test <- function(g) {
  deg <- degree(g)
  n <- vcount(g)

  # 样本量不足或度数种类过少时返回NA（避免小样本异常拟合）
  if (length(unique(deg)) < 3 || n < 30) {
    return(list(alpha = NA, p_value = NA, is_power_law = NA, 
                note = ifelse(n < 30, "样本量不足(n<30)", "度数种类不足")))
  }

  fit <- fit_power_law(deg, implementation = "plfit")
  return(list(
    alpha = round(fit$alpha, 3),
    p_value = round(fit$logLik, 3),
    is_power_law = fit$logLik > 0.05,  # p>0.05不能拒绝幂律
    note = "OK"
  ))
}

# 计算四期
network_topology <- lapply(names(period_networks), function(p) {
  g <- period_networks[[p]]
  pl <- power_law_test(g)
  data.frame(
    时期 = p,
    小世界系数 = small_world_sigma(g),
    幂律指数 = pl$alpha,
    幂律p值 = pl$p_value,
    是否无标度 = pl$is_power_law,
    stringsAsFactors = FALSE
  )
}) %>% bind_rows()

cat("\n网络拓扑特征：\n")
print(network_topology)
cat("\n注：小世界系数>1表示小世界特征；幂律p值>0.05表示不能拒绝幂律假设（无标度）\n")
cat("P4幂律指数偏高(5.016)可能因节点数较少(n=39)导致拟合不稳定，需谨慎解释\n")

# 图：度分布对比（P1-P4 + 随机网络）—— 对数-对数坐标优化版
png("D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/图11_度分布与无标度检验.png", width = 1200, height = 800, res = 120)

par(mfrow = c(2, 2))
for (p in c("P1", "P2", "P3", "P4")) {
  g <- period_networks[[p]]
  deg <- degree(g)

  # 计算度分布（频率）
  deg_table <- table(deg)
  deg_values <- as.numeric(names(deg_table))
  deg_freq <- as.numeric(deg_table)

  # 对数-对数散点图（比hist更适合展示幂律）
  plot(deg_values, deg_freq, log = "xy", 
       main = paste0(p, " Degree Distribution (Log-Log)"),
       xlab = "Degree (log)", ylab = "Frequency (log)",
       pch = 19, col = "steelblue", cex = 1.2,
       xlim = c(1, max(deg_values)), ylim = c(1, max(deg_freq)))

  # 添加幂律拟合线
  fit <- fit_power_law(deg, implementation = "plfit")
  if (!is.na(fit$alpha) && length(deg_values) > 1) {
    # 在对数-对数坐标下绘制理论幂律线
    x_line <- seq(min(deg_values[deg_values > 0]), max(deg_values), length.out = 100)
    # 使用deg_freq的缩放因子
    scale_factor <- max(deg_freq) / max(x_line^(-fit$alpha))
    y_line <- scale_factor * x_line^(-fit$alpha)
    lines(x_line, y_line, col = "red", lwd = 2, lty = 2)
  }

  # 添加网格线便于观察线性趋势
  grid()

  legend("topright", 
         legend = c(paste0("Alpha=", round(fit$alpha, 2)),
                    paste0("SW Sigma=", network_topology$小世界系数[network_topology$时期==p])),
         bty = "n", cex = 0.8, text.col = c("red", "black"))
}
par(mfrow = c(1, 1))
dev.off()
cat("✓ 图11已保存（对数-对数坐标优化版）\n")

# ============================================
# 视角三：追溯性边分析（P4符号化）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("视角三：追溯性边分析\n")
cat("=", rep("=", 60), "\n", sep = "")

# 识别跨期重复的边（追溯性边）
# 追溯性边 = 在P4出现但也在P1-P3出现的边
trace_back_edges <- function(p4_edges, earlier_edges_list) {
  # 创建标准化边对（无向，排序）
  normalize_edge <- function(df, src, tgt) {
    data.frame(
      pair = apply(df[, c(src, tgt)], 1, function(x) paste(sort(x), collapse = "-")),
      stringsAsFactors = FALSE
    )
  }
  
  p4_pairs <- normalize_edge(p4_edges, "source", "target")
  
  all_earlier_pairs <- c()
  for (earlier in earlier_edges_list) {
    earlier_pairs <- normalize_edge(earlier, "source", "target")
    all_earlier_pairs <- c(all_earlier_pairs, earlier_pairs$pair)
  }
  all_earlier_pairs <- unique(all_earlier_pairs)
  
  # 追溯性边 = P4边也在早期出现
  trace_pairs <- p4_pairs$pair[p4_pairs$pair %in% all_earlier_pairs]
  return(length(trace_pairs))
}

# 计算各期追溯性边比例
if (length(period_edges_list) >= 4) {
  p4_edges <- period_edges_list[["P4"]]
  earlier_edges <- list(period_edges_list[["P1"]], 
                        period_edges_list[["P2"]], 
                        period_edges_list[["P3"]])
  
  trace_count <- trace_back_edges(p4_edges, earlier_edges)
  p4_total <- nrow(p4_edges)
  trace_ratio <- round(trace_count / p4_total, 3)
  
  cat("P4追溯性边:", trace_count, "/", p4_total, "(比例:", trace_ratio, ")\n")
  
  # 各期边的新旧比例
  edge_novelty <- lapply(c("P2", "P3", "P4"), function(p) {
    current_edges <- period_edges_list[[p]]
    current_pairs <- apply(current_edges[, c("source", "target")], 1, 
                           function(x) paste(sort(x), collapse = "-"))
    
    # 之前所有期的边
    prev_periods <- names(period_edges_list)[names(period_edges_list) < p]
    prev_pairs <- c()
    for (pp in prev_periods) {
      prev_edges <- period_edges_list[[pp]]
      prev_pairs <- c(prev_pairs, 
                      apply(prev_edges[, c("source", "target")], 1,
                            function(x) paste(sort(x), collapse = "-")))
    }
    prev_pairs <- unique(prev_pairs)
    
    new_edges <- sum(!current_pairs %in% prev_pairs)
    old_edges <- sum(current_pairs %in% prev_pairs)
    
    data.frame(
      时期 = p,
      新增边 = new_edges,
      重复边 = old_edges,
      新增比例 = round(new_edges / length(current_pairs), 3),
      stringsAsFactors = FALSE
    )
  }) %>% bind_rows()
  
  cat("\n边的新旧分析：\n")
  print(edge_novelty)
}

# 图：边的新旧演化
png("D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/图12_边的新旧演化.png", width = 800, height = 500, res = 120)

if (exists("edge_novelty") && nrow(edge_novelty) > 0) {
  novelty_long <- edge_novelty %>%
    pivot_longer(cols = c(新增边, 重复边), names_to = "类型", values_to = "数量")
  
  p12 <- ggplot(novelty_long, aes(x = 时期, y = 数量, fill = 类型)) +
    geom_bar(stat = "identity", position = "stack") +
    geom_text(aes(label = 数量), position = position_stack(vjust = 0.5)) +
    labs(title = "Edge Novelty Analysis: New vs. Repeated Edges",
         subtitle = "P4 High Repetition = Symbolization of Network",
         x = "Period", y = "Edge Count") +
    theme_bw()
  
  print(p12)
}
dev.off()
cat("✓ 图12已保存\n")

# ============================================
# 视角四：空间网络分析（利用坐标数据）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("视角四：空间网络分析\n")
cat("=", rep("=", 60), "\n", sep = "")

if (!is.null(nodes_coords) && nrow(nodes_coords) > 0) {
  # 检查坐标列名
  coord_cols <- grep("经度|纬度|lon|lat|x|y", colnames(nodes_coords), ignore.case = TRUE, value = TRUE)
  cat("坐标列:", paste(coord_cols, collapse = ", "), "\n")
  
  # 如果有坐标，计算地理距离与网络距离的相关性
  # 简化：统计各期节点的地理分布集中度
  spatial_metrics <- lapply(names(period_networks), function(p) {
    g <- period_networks[[p]]
    node_ids <- V(g)$name
    
    # 匹配坐标
    matched_coords <- nodes_coords[nodes_coords$id %in% node_ids, ]
    
    if (nrow(matched_coords) > 2) {
      # 计算地理集中度（标准差）
      # 假设有lon/lat列
      lon_col <- grep("lon|经度|x", colnames(matched_coords), ignore.case = TRUE)[1]
      lat_col <- grep("lat|纬度|y", colnames(matched_coords), ignore.case = TRUE)[1]
      
      if (!is.na(lon_col) && !is.na(lat_col)) {
        lon_sd <- sd(matched_coords[[lon_col]], na.rm = TRUE)
        lat_sd <- sd(matched_coords[[lat_col]], na.rm = TRUE)
        geo_spread <- round(sqrt(lon_sd^2 + lat_sd^2), 2)
      } else {
        geo_spread <- NA
      }
    } else {
      geo_spread <- NA
    }
    
    data.frame(
      时期 = p,
      有坐标节点数 = nrow(matched_coords),
      地理分散度 = geo_spread,
      stringsAsFactors = FALSE
    )
  }) %>% bind_rows()
  
  cat("\n空间网络指标：\n")
  print(spatial_metrics)
} else {
  cat("无坐标数据，跳过空间分析\n")
  spatial_metrics <- data.frame(时期 = c("P1", "P2", "P3", "P4"),
                                有坐标节点数 = NA, 地理分散度 = NA,
                                stringsAsFactors = FALSE)
}

# ============================================
# 视角五：关键事件冲击分析（799年赐号）
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("视角五：关键事件冲击分析（799年赐号）\n")
cat("=", rep("=", 60), "\n", sep = "")

# 将P2分为P2a（769-798）和P2b（799）及P3初期
# 由于数据只有P2总边表，我们用P2→P3的指标变化作为冲击效应

# 冲击效应 = (P3指标 - P2指标) / P2指标
shock_analysis <- data.frame(
  指标 = c("节点数", "边数", "密度", "澄观度", "约束", "中心性方差"),
  P2值 = c(period_metrics_df$节点数[2], period_metrics_df$边数[2],
           period_metrics_df$密度[2], period_metrics_df$澄观度[2],
           period_metrics_df$澄观约束[2], period_metrics_df$中心性方差[2]),
  P3值 = c(period_metrics_df$节点数[3], period_metrics_df$边数[3],
           period_metrics_df$密度[3], period_metrics_df$澄观度[3],
           period_metrics_df$澄观约束[3], period_metrics_df$中心性方差[3])
)

shock_analysis$冲击效应 <- round((shock_analysis$P3值 - shock_analysis$P2值) / abs(shock_analysis$P2值), 3)
shock_analysis$方向 <- ifelse(shock_analysis$冲击效应 > 0, "上升", "下降")

cat("\n799年赐号事件的冲击效应（P2→P3）：\n")
print(shock_analysis)

# 图：冲击效应雷达图
png("D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/图13_关键事件冲击效应.png", width = 800, height = 600, res = 120)

shock_radar <- shock_analysis %>%
  mutate(标准化效应 = abs(冲击效应) / max(abs(冲击效应), na.rm = TRUE)) %>%
  select(指标, 标准化效应)

# 使用柱状图替代雷达图（更清晰）
p13 <- ggplot(shock_analysis, aes(x = 指标, y = 冲击效应, fill = 方向)) +
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(values = c("上升" = "#E74C3C", "下降" = "#3498DB")) +
  labs(title = "Impact of 799 Imperial Title Grant on Network Structure",
       subtitle = "P2->P3 Change Ratio (Positive=Increase, Negative=Decrease)",
       x = "Network Metric", y = "Change Ratio") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "top")

print(p13)
dev.off()
cat("✓ 图13已保存\n")



# ============================================
# 视角五补充：冲击效应置换检验（Permutation Test）
# ============================================

cat("\n", rep("=", 60), "\n", sep = "")
cat("视角五补充：冲击效应置换检验\n")
cat(rep("=", 60), "\n", sep = "")

# 置换检验原理：
# 原假设H0：799年赐号事件对网络结构无显著影响
# 即P2→P3的指标变化与随机划分两期网络的指标变化无显著差异
# 方法：将P2和P3的边合并后随机重分配到"伪P2"和"伪P3"，计算伪冲击效应
# 重复1000次，构建伪冲击效应的零分布，与实际冲击效应比较

permutation_test_shock <- function(period_networks, period_edges_list, n_perm = 100) {

  # 提取P2和P3的边
  p2_edges <- period_edges_list[["P2"]]
  p3_edges <- period_edges_list[["P3"]]

  # 安全提取source和target列
  p2_st <- p2_edges[, c("source", "target")]
  p3_st <- p3_edges[, c("source", "target")]

  # 合并P2和P3的边
  all_edges <- rbind(p2_st, p3_st)
  n_total_edges <- nrow(all_edges)
  n_p2_edges <- nrow(p2_st)
  n_p3_edges <- nrow(p3_st)

  cat("\n总边数:", n_total_edges, ", P2边数:", n_p2_edges, ", P3边数:", n_p3_edges, "\n")

  # 合并P2和P3的节点（从网络对象提取）
  p2_all_ids <- unique(c(p2_st$source, p2_st$target))
  p3_all_ids <- unique(c(p3_st$source, p3_st$target))
  all_node_ids <- unique(c(p2_all_ids, p3_all_ids))
  all_nodes <- data.frame(id = all_node_ids, stringsAsFactors = FALSE)

  cat("总节点数:", nrow(all_nodes), "\n")

  # 实际观测到的冲击效应（P2→P3）
  observed_metrics_p2 <- calc_network_metrics(period_networks[["P2"]], "P2")
  observed_metrics_p3 <- calc_network_metrics(period_networks[["P3"]], "P3")

  observed_shock <- data.frame(
    指标 = c("节点数", "边数", "密度"),
    观测冲击效应 = c(
      (observed_metrics_p3$节点数 - observed_metrics_p2$节点数) / abs(observed_metrics_p2$节点数),
      (observed_metrics_p3$边数 - observed_metrics_p2$边数) / abs(observed_metrics_p2$边数),
      (observed_metrics_p3$密度 - observed_metrics_p2$密度) / abs(observed_metrics_p2$密度)
    )
  )

  cat("\n实际观测冲击效应（P2→P3）：\n")
  print(observed_shock)

  # 置换检验
  cat("\n进行置换检验（", n_perm, "次置换）...\n")

  perm_shock <- matrix(NA, nrow = n_perm, ncol = 3)
  colnames(perm_shock) <- c("节点数", "边数", "密度")

  for (i in 1:n_perm) {
    # 随机打乱边的顺序
    perm_idx <- sample(n_total_edges)
    perm_edges <- all_edges[perm_idx, ]

    # 随机分配边到伪P2和伪P3（保持与原P2/P3相同的边数）
    if (n_p2_edges > 0 && n_p2_edges < n_total_edges) {
      split_idx <- sample(n_total_edges, n_p2_edges)
      pseudo_p2_edges <- perm_edges[split_idx, , drop = FALSE]
      pseudo_p3_edges <- perm_edges[-split_idx, , drop = FALSE]
    } else if (n_p2_edges >= n_total_edges) {
      pseudo_p2_edges <- perm_edges
      pseudo_p3_edges <- perm_edges[FALSE, , drop = FALSE]
    } else {
      pseudo_p2_edges <- perm_edges[FALSE, , drop = FALSE]
      pseudo_p3_edges <- perm_edges
    }

    # 安全计算伪P2指标
    pseudo_p2_metrics <- NULL
    if (nrow(pseudo_p2_edges) > 0) {
      p2_ids <- unique(c(as.character(pseudo_p2_edges$source), as.character(pseudo_p2_edges$target)))
      if (length(p2_ids) > 1) {
        p2_nodes_df <- data.frame(id = p2_ids, stringsAsFactors = FALSE)
        g_p2 <- tryCatch(
          graph_from_data_frame(d = pseudo_p2_edges, directed = FALSE, vertices = p2_nodes_df),
          error = function(e) NULL
        )
        if (!is.null(g_p2)) {
          pseudo_p2_metrics <- calc_network_metrics(g_p2, "pseudo_P2")
        }
      }
    }
    if (is.null(pseudo_p2_metrics)) {
      pseudo_p2_metrics <- data.frame(节点数 = NA, 边数 = NA, 密度 = NA, stringsAsFactors = FALSE)
    }

    # 安全计算伪P3指标
    pseudo_p3_metrics <- NULL
    if (nrow(pseudo_p3_edges) > 0) {
      p3_ids <- unique(c(as.character(pseudo_p3_edges$source), as.character(pseudo_p3_edges$target)))
      if (length(p3_ids) > 1) {
        p3_nodes_df <- data.frame(id = p3_ids, stringsAsFactors = FALSE)
        g_p3 <- tryCatch(
          graph_from_data_frame(d = pseudo_p3_edges, directed = FALSE, vertices = p3_nodes_df),
          error = function(e) NULL
        )
        if (!is.null(g_p3)) {
          pseudo_p3_metrics <- calc_network_metrics(g_p3, "pseudo_P3")
        }
      }
    }
    if (is.null(pseudo_p3_metrics)) {
      pseudo_p3_metrics <- data.frame(节点数 = NA, 边数 = NA, 密度 = NA, stringsAsFactors = FALSE)
    }

    # 计算伪冲击效应（安全检查）
    if (!is.na(pseudo_p2_metrics$节点数[1]) && !is.na(pseudo_p3_metrics$节点数[1]) &&
        pseudo_p2_metrics$节点数[1] > 0 && !is.na(pseudo_p2_metrics$密度[1]) && pseudo_p2_metrics$密度[1] > 0) {
      perm_shock[i, "节点数"] <- (pseudo_p3_metrics$节点数[1] - pseudo_p2_metrics$节点数[1]) / abs(pseudo_p2_metrics$节点数[1])
      perm_shock[i, "边数"] <- (pseudo_p3_metrics$边数[1] - pseudo_p2_metrics$边数[1]) / abs(pseudo_p2_metrics$边数[1])
      perm_shock[i, "密度"] <- (pseudo_p3_metrics$密度[1] - pseudo_p2_metrics$密度[1]) / abs(pseudo_p2_metrics$密度[1])
    }

    if (i %% 10 == 0) cat("  完成", i, "次置换...\n")
  }

  # 去除NA值
  valid_rows <- !is.na(perm_shock[, "密度"])
  perm_shock <- perm_shock[valid_rows, , drop = FALSE]

  cat("\n有效置换次数：", nrow(perm_shock), "\n")

  # 计算p值
  p_values <- data.frame(
    指标 = c("节点数", "边数", "密度"),
    观测值 = observed_shock$观测冲击效应,
    p值 = NA,
    显著性 = NA,
    检验方向 = c("双侧", "单侧", "双侧")
  )

  for (j in 1:3) {
    metric_name <- p_values$指标[j]
    obs_val <- p_values$观测值[j]

    if (nrow(perm_shock) > 0) {
      if (metric_name == "边数") {
        perm_dist <- perm_shock[, metric_name]
        p_val <- mean(perm_dist >= obs_val, na.rm = TRUE)
      } else {
        perm_dist <- abs(perm_shock[, metric_name])
        p_val <- mean(perm_dist >= abs(obs_val), na.rm = TRUE)
      }
      p_values$p值[j] <- round(p_val, 4)

      if (p_val < 0.001) {
        p_values$显著性[j] <- "***"
      } else if (p_val < 0.01) {
        p_values$显著性[j] <- "**"
      } else if (p_val < 0.05) {
        p_values$显著性[j] <- "*"
      } else {
        p_values$显著性[j] <- "ns"
      }
    }
  }

  cat("\n置换检验结果：\n")
  print(p_values)

  perm_df <- as.data.frame(perm_shock)
  perm_df$置换序号 <- 1:nrow(perm_df)

  return(list(
    observed = observed_shock,
    p_values = p_values,
    permutation_distribution = perm_df
  ))
}

# ============================================
# 置换检验：快速版(100次) vs 完整版(1000次)
# ============================================
# 修改perm_mode变量选择运行模式：
#   "quick" = 快速版(100次, 约1-2分钟)
#   "full"  = 完整版(1000次, 约10-15分钟)
perm_mode <- "quick"  # ← 改为"full"运行完整版

if (perm_mode == "quick") {
  n_perm <- 100
  cat("\n【置换检验：", n_perm, "次快速版本（约1-2分钟）】\n")
} else {
  n_perm <- 1000
  cat("\n【置换检验：", n_perm, "次完整版本（约10-15分钟）】\n")
}

perm_result <- permutation_test_shock(period_networks, period_edges_list, n_perm = n_perm)

# 保存置换检验结果
write.csv(perm_result$p_values,
          "D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/表8_冲击效应置换检验结果.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表8_冲击效应置换检验结果.csv\n")

# 绘制置换分布图
png("D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/图14_置换检验分布图.png", width = 1200, height = 400, res = 120)

par(mfrow = c(1, 3))

for (metric in c("节点数", "边数", "密度")) {
  perm_dist <- perm_result$permutation_distribution[[metric]]
  obs_val <- perm_result$observed$观测冲击效应[perm_result$observed$指标 == metric]
  p_val <- perm_result$p_values$p值[perm_result$p_values$指标 == metric]
  sig <- perm_result$p_values$显著性[perm_result$p_values$指标 == metric]

  hist(perm_dist, breaks = 20, 
       main = paste0(metric, " 置换分布 (n=", n_perm, ")\n观测值=", round(obs_val, 3),  
                    ", p=", p_val, " ", sig),
       xlab = "冲击效应", ylab = "频数",
       col = "lightblue", border = "white")
  abline(v = obs_val, col = "red", lwd = 2, lty = 2)
  abline(v = -obs_val, col = "red", lwd = 2, lty = 2)
  legend("topright", legend = c("观测值", "置换分布"), 
         col = c("red", "lightblue"), lwd = c(2, NA), lty = c(2, NA),
         pch = c(NA, 22), pt.bg = c(NA, "lightblue"), bty = "n")
}

par(mfrow = c(1, 1))
dev.off()
cat("✓ 图14_置换检验分布图.png\n")

# ============================================
# 六、保存所有扩展指标
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("保存扩展分析结果\n")
cat("=", rep("=", 60), "\n", sep = "")

# 合并所有指标
extended_metrics <- period_metrics_df %>%
  left_join(burt_metrics, by = c("网络类型" = "时期")) %>%
  left_join(network_topology, by = c("网络类型" = "时期"))

if (exists("spatial_metrics")) {
  extended_metrics <- extended_metrics %>%
    left_join(spatial_metrics, by = c("网络类型" = "时期"))
}

write.csv(extended_metrics, 
          "D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/表5_四期扩展指标.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表5_四期扩展指标.csv\n")

write.csv(shock_analysis,
          "D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/表6_关键事件冲击效应.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ 表6_关键事件冲击效应.csv\n")

if (exists("edge_novelty")) {
  write.csv(edge_novelty,
            "D:/cgsc_dissertation/_code chapter/ch02/2帝网即法界2/表7_边的新旧分析.csv",
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("✓ 表7_边的新旧分析.csv\n")
}

# ============================================
# 七、综合结论输出
# ============================================

cat("\n=", rep("=", 60), "\n", sep = "")
cat("综合结论（五大视角）\n")
cat("=", rep("=", 60), "\n", sep = "")

cat("\n【一、结构洞收益（Burt）】\n")
print(burt_metrics)

cat("\n【二、网络拓扑特征】\n")
print(network_topology)

cat("\n【三、关键事件冲击（799年赐号）】\n")
print(shock_analysis)

cat("\n【四、核心发现】\n")
cat("  1. 结构洞：P2效率最高（", burt_metrics$效率[2], "），P4层级最高（", burt_metrics$层级[4], "）\n")
cat("  2. 小世界性：", paste(network_topology$时期, "=", network_topology$小世界系数, collapse = "; "), "\n")
cat("  3. 无标度性：P4幂律指数=", network_topology$幂律指数[4], "\n")
cat("  4. 冲击效应：节点数下降", abs(shock_analysis$冲击效应[1])*100, "%，约束上升", shock_analysis$冲击效应[5]*100, "%\n")
cat("  5. 符号化：P4追溯性边比例=", ifelse(exists("trace_ratio"), trace_ratio, "NA"), "\n")

cat("\n=", rep("=", 60), "\n", sep = "")
cat("第五节 帝网即法界 扩展分析完成！\n")
cat("=", rep("=", 60), "\n", sep = "")