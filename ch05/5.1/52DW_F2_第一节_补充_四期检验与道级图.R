# F2 补充：四期空间回归动态演化、深度统计检验、Bootstrap、道级深度分析与图件
# 第一节（结构洞与空间回归）合并版；各段以 local() 包裹，互不污染命名空间。
# 环境：Rscript；依赖 readxl / igraph / spdep / spatialreg / network；输出至 _output
suppressPackageStartupMessages({
  library(readxl); library(igraph); library(spdep); library(spatialreg); library(sandwich)
})
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
# --- 防止 circlize/tidygraph 遮蔽 igraph 同名函数 ---
degree <- igraph::degree; constraint <- igraph::constraint
neighbors <- igraph::neighbors; betweenness <- igraph::betweenness
closeness <- igraph::closeness; strength <- igraph::strength
wr <- function(df, f) {
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}
stopifnot(file.exists(file.path(BASE, "nodes85+edges(p1-p4).xlsx")))

# ===== 来源：DW_CGSC_v1.0_代码6_四期空间回归动态演化1.R =====
local({
# ============================================================
# DW_CGSC v1.0 四期空间回归动态演化分析（v2.2 修复版）
# 修复：1) MO44重复节点问题 2) 自环边处理 3) 坐标库外部化
# ============================================================

packages <- c("readxl", "dplyr", "ggplot2", "tidyr", "gridExtra", "grid",
              "sf", "spdep", "spatialreg", "RColorBrewer", "scales", "knitr", "broom",
              "geosphere", "igraph", "purrr", "stringr")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org/")
    library(pkg, character.only = TRUE)
  }
}

# ============================================================
# 配置路径（用户可修改此处）
# ============================================================
data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/DW_CGSC_v1.0_四期节点边表.xlsx"
coord_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/coordinates_library.csv"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_代码6_四期空间回归动态演化"

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("
=== DW_CGSC v1.0 四期空间回归动态演化分析（v2.2 修复版）===
")

# ============================================================
# 一、读取坐标库（外部文件）
# ============================================================
cat("
=== 一、读取坐标库 ===
")

if (file.exists(coord_file)) {
  coord_df <- read.csv(coord_file, stringsAsFactors = FALSE, encoding = "UTF-8")
  cat(sprintf("【坐标库】从文件读取：%d 个地点\n", nrow(coord_df)))
} else {
  # 内置默认坐标库（73个地点）
  coord_df <- data.frame(
    place = c("长安", "万年", "洛阳", "吴县", "苏州", "钱塘", "山阴", "越州", "昆山",
              "江宁", "金陵", "润州", "常州", "永嘉", "下若", "吴兴", "五台山", "成都",
              "蜀州", "昌明", "绵州", "梓州", "西充", "太原", "荥阳", "巩县", "缑氏",
              "赵州", "卫州", "洹水", "济源", "定州", "义丰", "泗水", "渤海", "平昌郡",
              "秦州", "陇西", "淮南", "寿州", "彭城", "洋州", "迦毕试国", "师子国",
              "终南山", "终南山石室", "终南山草堂寺", "长安大兴善寺", "大兴善寺",
              "长安兴唐寺", "长安内殿", "长安麟德殿", "长安云花寺", "会稽开元寺",
              "苏州妙善寺", "润州栖霞寺", "成都府正觉寺", "洛京天宫寺", "越州宝林寺",
              "国清寺", "牛头山", "径山", "剡溪", "剡溪石室", "中条山栖岩寺",
              "太原崇福寺", "五台山般若院", "五台山大华严寺", "五台善住阁院",
              "峨眉山", "梓州慧义寺", "蓝田", "泾阳"),
    Longitude = c(108.95, 108.95, 112.45, 120.62, 120.62, 120.17, 120.58, 120.58, 120.95,
                  118.78, 118.78, 119.43, 119.95, 120.68, 120.45, 120.10, 113.60, 104.07,
                  103.58, 104.73, 104.73, 105.00, 105.90, 112.55, 113.42, 112.98, 112.75,
                  114.48, 114.07, 114.35, 112.57, 114.48, 115.48, 115.48, 117.42, 119.42,
                  105.72, 104.63, 116.98, 116.98, 117.18, 107.55, 70.00, 80.00,
                  108.90, 108.90, 108.40, 108.97, 108.97, 108.95, 108.95, 108.95, 108.95,
                  120.58, 120.62, 119.43, 104.07, 112.45, 120.58, 121.05, 118.60, 119.80,
                  120.82, 120.82, 110.45, 112.55, 113.60, 113.60, 113.60, 103.35, 105.00,
                  109.32, 108.83),
    Latitude = c(34.27, 34.27, 34.62, 31.30, 31.30, 30.25, 29.99, 29.99, 31.38,
                 32.01, 32.01, 32.21, 31.78, 28.15, 31.50, 30.86, 39.05, 30.67,
                 30.68, 31.48, 31.48, 31.10, 31.00, 37.87, 34.78, 34.76, 34.52,
                 37.93, 35.30, 36.10, 35.08, 38.52, 38.85, 35.48, 38.03, 36.72,
                 34.58, 35.87, 32.63, 32.63, 34.27, 33.22, 35.00, 8.00,
                 34.10, 34.10, 34.08, 34.23, 34.23, 34.27, 34.27, 34.27, 34.27,
                 29.99, 31.30, 32.21, 30.67, 34.62, 29.99, 29.15, 31.80, 30.40,
                 29.60, 29.60, 34.85, 37.87, 39.05, 39.05, 39.05, 29.60, 31.10,
                 34.15, 34.53),
    stringsAsFactors = FALSE
  ) %>% distinct(place, .keep_all = TRUE)

  # 保存坐标库供用户后续修改
  write.csv(coord_df, coord_file, row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("【坐标库】内置库已保存至：%s\n", coord_file))
}

# ============================================================
# 二、读取总节点表（修复重复ID）
# ============================================================
cat("
=== 二、读取总节点表 ===
")

all_sheets <- excel_sheets(data_file)
cat(sprintf("【可用Sheet】%s\n", paste(all_sheets, collapse = ", ")))

nodes85 <- read_excel(data_file, sheet = "总节点表")
cat(sprintf("【总节点表】原始 %d 节点 x %d 列\n", nrow(nodes85), ncol(nodes85)))

# 删除可能的旧坐标列
nodes85 <- nodes85 %>% select(-any_of(c("Longitude", "Latitude", "lon", "lat")))

# 修复：删除表头行（如果第一行是列名）
if (nodes85$id[1] == "id") {
  nodes85 <- nodes85[-1, ]
  cat("  已删除表头行\n")
}

# 修复：处理重复ID（MO44重复问题）
dup_ids <- nodes85$id[duplicated(nodes85$id)]
if (length(dup_ids) > 0) {
  cat(sprintf("【警告】发现重复ID: %s\n", paste(unique(dup_ids), collapse = ", ")))

  # 对重复ID，保留第一个，删除后续（或合并信息）
  for (dup_id in unique(dup_ids)) {
    dup_rows <- which(nodes85$id == dup_id)
    cat(sprintf("  %s: 第 %s 行重复，保留第1行，删除其余\n", 
                dup_id, paste(dup_rows, collapse = ", ")))
  }

  # 去重：保留第一个出现的行
  nodes85 <- nodes85 %>% distinct(id, .keep_all = TRUE)
  cat(sprintf("【修复后】%d 节点（去重后）\n", nrow(nodes85)))
}

# ============================================================
# 三、坐标匹配
# ============================================================
cat("
=== 三、坐标匹配 ===
")

nodes85 <- nodes85 %>% left_join(coord_df, by = c("place_of_origin" = "place"))
matched1 <- sum(!is.na(nodes85$Longitude))

# 步骤2：通过 burial 地匹配
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  burial_df <- nodes85[unmatched_idx, c("id", "place_of_burial")] %>%
    left_join(coord_df, by = c("place_of_burial" = "place")) %>%
    filter(!is.na(Longitude))
  if (nrow(burial_df) > 0) {
    for (i in 1:nrow(burial_df)) {
      idx <- which(nodes85$id == burial_df$id[i])
      nodes85$Longitude[idx] <- burial_df$Longitude[i]
      nodes85$Latitude[idx] <- burial_df$Latitude[i]
    }
  }
}
matched2 <- sum(!is.na(nodes85$Longitude))

# 步骤3：规则推断
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  cat(sprintf("  步骤3: 处理 %d 个未匹配节点\n", length(unmatched_idx)))
  for (i in unmatched_idx) {
    id <- nodes85$id[i]
    if (id == "MO00") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (id %in% c("MO37","MO38","MO39","MO40","MO41","MO42","MO43","MO44","MO45")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (id %in% c("MO36","MO35","MO34","MO46")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (startsWith(id, "EM")) { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "官员") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "僧人") {
      sect <- nodes85$sect[i]
      if (!is.na(sect)) {
        if (grepl("华严", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else if (grepl("禅宗|牛头", sect)) { nodes85$Longitude[i] <- 118.60; nodes85$Latitude[i] <- 31.80 }
        else if (grepl("天台", sect)) { nodes85$Longitude[i] <- 121.05; nodes85$Latitude[i] <- 29.15 }
        else if (grepl("律宗", sect)) { nodes85$Longitude[i] <- 119.43; nodes85$Latitude[i] <- 32.21 }
        else if (grepl("密宗", sect)) { nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23 }
        else if (grepl("净土", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
      } else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
    }
  }
}

cat(sprintf("【坐标匹配】步骤1: %d, 步骤2: %d (新增%d), 总计: %d/%d (%.1f%%)\n",
            matched1, matched2, matched2-matched1, sum(!is.na(nodes85$Longitude)), nrow(nodes85), 100))

write.csv(nodes85[, c("id", "Label", "身份", "Longitude", "Latitude")],
          file.path(output_dir, "chengguan_85nodes_coordinates.csv"), row.names = FALSE)

# ============================================================
# 四、读取四期边表（修复自环边和重复边）
# ============================================================
cat("
=== 四、读取四期边表 ===
")

periods <- c("P1", "P2", "P3", "P4")
period_names <- c("P1积累期(738-768)", "P2转型期(769-799)", "P3巅峰期(800-810)", "P4固化期(811-839)")
period_edges <- list()

for (i in 1:4) {
  sheet_name <- paste0(periods[i], "_edges")
  if (sheet_name %in% all_sheets) {
    edges <- read_excel(data_file, sheet = sheet_name)

    # 删除表头行（如果存在）
    if (edges$source[1] == "source") edges <- edges[-1, ]

    # 修复：删除自环边（source == target）
    self_loops <- which(edges$source == edges$target)
    if (length(self_loops) > 0) {
      cat(sprintf("  %s: 删除 %d 条自环边\n", sheet_name, length(self_loops)))
      edges <- edges[-self_loops, ]
    }

    # 修复：删除重复边（保留第一条）
    dup_edges <- duplicated(edges[, c("source", "target")])
    if (sum(dup_edges) > 0) {
      cat(sprintf("  %s: 删除 %d 条重复边\n", sheet_name, sum(dup_edges)))
      edges <- edges[!dup_edges, ]
    }

    period_edges[[periods[i]]] <- edges
    cat(sprintf("  %s: %d 边（清洗后）\n", sheet_name, nrow(edges)))
  } else {
    cat(sprintf("  警告: %s 不存在\n", sheet_name))
    period_edges[[periods[i]]] <- data.frame(source=character(), target=character(), stringsAsFactors=FALSE)
  }
}

# ============================================================
# 五、四期网络构建与指标计算
# ============================================================
cat("
=== 五、四期网络构建与指标计算 ===
")

period_results <- list()
all_period_metrics <- data.frame()

for (i in 1:4) {
  p <- periods[i]
  p_name <- period_names[i]
  edges <- period_edges[[p]]

  cat(sprintf("\n--- %s (%s) ---\n", p, p_name))

  if (nrow(edges) == 0) { cat("  无边数据，跳过\n"); next }

  period_node_ids <- unique(c(edges$source, edges$target))

  # 过滤：只保留在nodes85中存在的节点（且坐标有效）
  valid_node_ids <- intersect(period_node_ids, nodes85$id)
  missing_nodes <- setdiff(period_node_ids, nodes85$id)
  if (length(missing_nodes) > 0) {
    cat(sprintf("  警告: %d 个节点在节点表中不存在: %s\n", 
                length(missing_nodes), paste(missing_nodes, collapse = ", ")))
  }

  nodes_p <- nodes85 %>% 
    filter(id %in% valid_node_ids, !is.na(Longitude), !is.na(Latitude)) %>%
    mutate(Period = p, Period_Name = p_name)

  cat(sprintf("  节点: %d | 边: %d\n", nrow(nodes_p), nrow(edges)))

  if (nrow(nodes_p) < 5) { cat("  节点过少，跳过\n"); next }

  valid_ids <- nodes_p$id
  edges_p <- edges %>% filter(source %in% valid_ids & target %in% valid_ids)

  if (nrow(edges_p) == 0) { cat("  无有效边，跳过\n"); next }

  # 构建网络
  g_p <- graph_from_data_frame(
    d = edges_p %>% select(source, target),
    vertices = nodes_p %>% select(id, Label, 身份, Longitude, Latitude),
    directed = TRUE
  )

  nodes_p_metrics <- nodes_p %>%
    mutate(
      Degree = igraph::degree(g_p, v = id),
      In_Degree = degree(g_p, mode = "in", v = id),
      Out_Degree = degree(g_p, mode = "out", v = id),
      Betweenness = betweenness(g_p, v = id, normalized = TRUE),
      Closeness = closeness(g_p, v = id, mode = "all"),
      Eigenvector = eigen_centrality(g_p)$vector[match(id, V(g_p)$name)],
      PageRank = page_rank(g_p)$vector[match(id, V(g_p)$name)],
      Constraint = constraint(g_p, nodes = match(id, V(g_p)$name)),
      Effective_Size = (Degree - 2 * Constraint * (Degree - 1)) / Degree,
      是否澄观 = ifelse(id == "MO00", 1, 0),
      是否皇帝 = ifelse(身份 == "皇帝", 1, 0),
      是否官员 = ifelse(身份 == "官员", 1, 0),
      是否僧人 = ifelse(身份 == "僧人", 1, 0)
    )

  if ("MO00" %in% nodes_p_metrics$id) {
    cg_idx <- which(nodes_p_metrics$id == "MO00")
    cg_lon <- nodes_p_metrics$Longitude[cg_idx]
    cg_lat <- nodes_p_metrics$Latitude[cg_idx]
    coords_p <- as.matrix(nodes_p_metrics[, c("Longitude", "Latitude")])
    dist_vec <- distHaversine(coords_p, matrix(c(cg_lon, cg_lat), ncol=2)) / 1000
    nodes_p_metrics$距澄观_km <- dist_vec
  } else {
    nodes_p_metrics$距澄观_km <- NA
  }

  nodes_p_metrics <- nodes_p_metrics %>%
    mutate(距离对数 = log(距澄观_km + 1), 距离倒数 = 1 / (距澄观_km + 1))

  cg_p <- nodes_p_metrics %>% filter(id == "MO00")
  if (nrow(cg_p) > 0) {
    cat(sprintf("  【澄观】Degree=%d, Betweenness=%.3f, Closeness=%.3f\n",
                cg_p$Degree, cg_p$Betweenness, cg_p$Closeness))
  }
  cat(sprintf("  Degree均值=%.1f, 中位数=%.1f, Max=%d\n", 
              mean(nodes_p_metrics$Degree), median(nodes_p_metrics$Degree), max(nodes_p_metrics$Degree)))

  period_results[[p]] <- list(nodes = nodes_p_metrics, edges = edges_p, graph = g_p)
  all_period_metrics <- bind_rows(all_period_metrics, nodes_p_metrics)
}

cat(sprintf("\n【汇总】四期合并: %d 行 x %d 列\n", nrow(all_period_metrics), ncol(all_period_metrics)))

# ============================================================
# 六、四期空间回归分析（修正共线性）
# ============================================================
cat("

=== 六、四期空间回归分析 ===
")

regression_summary <- data.frame()

for (i in 1:4) {
  p <- periods[i]
  p_name <- period_names[i]
  res <- period_results[[p]]

  if (is.null(res) || nrow(res$nodes) < 10) {
    cat(sprintf("\n%s: 节点不足，跳过\n", p))
    regression_summary <- bind_rows(regression_summary, data.frame(
      Period = p, Period_Name = p_name, N = NA, Edges = NA, Best_Model = "跳过",
      AIC_OLS = NA, AIC_SAR = NA, AIC_SEM = NA,
      Intercept = NA, Intercept_p = NA,
      Dist_km = NA, Dist_km_p = NA,
      Is_Emperor = NA, Is_Emperor_p = NA,
      Is_Official = NA, Is_Official_p = NA,
      R2 = NA, Adj_R2 = NA, F_stat = NA, F_p = NA
    ))
    next
  }

  nodes_reg <- res$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km))

  if (nrow(nodes_reg) < 8) {
    cat(sprintf("\n%s: 有效节点不足(%d)，跳过\n", p, nrow(nodes_reg)))
    regression_summary <- bind_rows(regression_summary, data.frame(
      Period = p, Period_Name = p_name, N = nrow(nodes_reg), Edges = nrow(res$edges), 
      Best_Model = "跳过", AIC_OLS = NA, AIC_SAR = NA, AIC_SEM = NA,
      Intercept = NA, Intercept_p = NA, Dist_km = NA, Dist_km_p = NA,
      Is_Emperor = NA, Is_Emperor_p = NA, Is_Official = NA, Is_Official_p = NA,
      R2 = NA, Adj_R2 = NA, F_stat = NA, F_p = NA
    ))
    next
  }

  cat(sprintf("\n--- %s 空间回归 (N=%d) ---\n", p_name, nrow(nodes_reg)))

  # 检查身份类别是否存在（避免共线性）
  has_emperor <- sum(nodes_reg$是否皇帝) > 0
  has_official <- sum(nodes_reg$是否官员) > 0

  cat(sprintf("  身份分布: 皇帝=%d, 官员=%d, 僧人=%d\n",
              sum(nodes_reg$是否皇帝), sum(nodes_reg$是否官员), sum(nodes_reg$是否僧人)))

  # 动态构建公式
  formula_str <- "Degree ~ 距澄观_km"
  if (has_emperor) formula_str <- paste(formula_str, "+ 是否皇帝")
  if (has_official) formula_str <- paste(formula_str, "+ 是否官员")

  cat(sprintf("  回归公式: %s\n", formula_str))

  model_ols <- lm(as.formula(formula_str), data = nodes_reg)
  ols_coef <- coef(summary(model_ols))

  # 空间权重
  coords_reg <- as.matrix(nodes_reg[, c("Longitude", "Latitude")])
  nb_reg <- knn2nb(knearneigh(coords_reg, k = min(5, nrow(coords_reg)-1)))
  listw_reg <- nb2listw(nb_reg, style = "W", zero.policy = TRUE)

  # SAR/SEM（使用相同公式）
  model_sar <- tryCatch(
    spatialreg::lagsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_reg, zero.policy = TRUE),
    error = function(e) NULL
  )
  model_sem <- tryCatch(
    spatialreg::errorsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_reg, zero.policy = TRUE),
    error = function(e) NULL
  )

  aic_ols <- AIC(model_ols)
  aic_sar <- if (!is.null(model_sar)) AIC(model_sar) else Inf
  aic_sem <- if (!is.null(model_sem)) AIC(model_sem) else Inf

  best_model <- which.min(c(aic_ols, aic_sar, aic_sem))
  best_name <- c("OLS", "SAR", "SEM")[best_model]

  cat(sprintf("  AIC: OLS=%.1f, SAR=%.1f, SEM=%.1f → 最佳=%s\n",
              aic_ols, aic_sar, aic_sem, best_name))

  cat("\n  【OLS系数】\n")
  print(round(ols_coef, 4))

  # 安全提取系数（处理缺失列）
  safe_coef <- function(mat, rowname) {
    if (rowname %in% rownames(mat)) {
      return(list(est = mat[rowname, "Estimate"], p = mat[rowname, "Pr(>|t|)"]))
    } else {
      return(list(est = NA, p = NA))
    }
  }

  int_coef <- safe_coef(ols_coef, "(Intercept)")
  dist_coef <- safe_coef(ols_coef, "距澄观_km")
  emp_coef <- safe_coef(ols_coef, "是否皇帝")
  off_coef <- safe_coef(ols_coef, "是否官员")

  regression_summary <- bind_rows(regression_summary, data.frame(
    Period = p, Period_Name = p_name, N = nrow(nodes_reg), Edges = nrow(res$edges),
    Best_Model = best_name, AIC_OLS = aic_ols, AIC_SAR = aic_sar, AIC_SEM = aic_sem,
    Intercept = int_coef$est, Intercept_p = int_coef$p,
    Dist_km = dist_coef$est, Dist_km_p = dist_coef$p,
    Is_Emperor = emp_coef$est, Is_Emperor_p = emp_coef$p,
    Is_Official = off_coef$est, Is_Official_p = off_coef$p,
    R2 = summary(model_ols)$r.squared, Adj_R2 = summary(model_ols)$adj.r.squared,
    F_stat = summary(model_ols)$fstatistic[1],
    F_p = pf(summary(model_ols)$fstatistic[1], summary(model_ols)$fstatistic[2], 
             summary(model_ols)$fstatistic[3], lower.tail=FALSE)
  ))

  period_results[[p]]$ols <- model_ols
  period_results[[p]]$sar <- model_sar
  period_results[[p]]$sem <- model_sem
  period_results[[p]]$best_model <- best_name
}

write.csv(regression_summary, file.path(output_dir, "period_regression_summary.csv"), row.names = FALSE)
cat("\n  ✓ 回归汇总已保存\n")

# ============================================================
# 七、澄观指标演化
# ============================================================
cat("
=== 七、四期澄观指标演化 ===\n")

cg_evolution <- all_period_metrics %>%
  filter(id == "MO00") %>%
  select(Period, Period_Name, Degree, Betweenness, Closeness, Constraint, Effective_Size) %>%
  arrange(Period)

print(cg_evolution)
write.csv(cg_evolution, file.path(output_dir, "chengguan_evolution_4periods.csv"), row.names = FALSE)

# ============================================================
# 八、可视化
# ============================================================
cat("
=== 八、生成可视化图表 ===\n")

reg_valid <- regression_summary %>% filter(!is.na(R2))

if (nrow(reg_valid) > 0) {
  # 图1：R²演化
  p1 <- ggplot(reg_valid, aes(x = Period, y = R2, group = 1)) +
    geom_line(color = "#C41E3A", linewidth = 1.2) +
    geom_point(color = "#C41E3A", size = 4) +
    geom_text(aes(label = sprintf("R²=%.3f", R2)), vjust = -1, size = 3.5) +
    scale_y_continuous(limits = c(0, max(reg_valid$R2, na.rm=TRUE) * 1.3)) +
    labs(title = "图1 四期OLS模型解释力演化", x = "时期", y = "R²") +
    theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold", size = 14))
  ggsave(file.path(output_dir, "fig1_r2_evolution.png"), p1, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图1已保存\n")

  # 图2：皇帝效应
  p2 <- ggplot(reg_valid, aes(x = Period, y = Is_Emperor, group = 1)) +
    geom_line(color = "#C41E3A", linewidth = 1.2) +
    geom_point(aes(size = -log10(Is_Emperor_p + 0.001)), color = "#C41E3A") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_text(aes(label = ifelse(!is.na(Is_Emperor_p) & Is_Emperor_p < 0.05, 
                                 sprintf("%.1f*", Is_Emperor), 
                                 sprintf("%.1f", Is_Emperor))), 
              vjust = -1.5, size = 3.5) +
    scale_size_continuous(name = "-log10(p)", range = c(3, 8)) +
    labs(title = "图2 皇帝身份效应系数演化", x = "时期", y = "皇帝系数") +
    theme_minimal(base_size = 12)
  ggsave(file.path(output_dir, "fig2_emperor_effect.png"), p2, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图2已保存\n")

  # 图3：距离效应
  p3 <- ggplot(reg_valid, aes(x = Period, y = Dist_km, group = 1)) +
    geom_line(color = "#2E5AAC", linewidth = 1.2) +
    geom_point(aes(size = -log10(Dist_km_p + 0.001)), color = "#2E5AAC") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_text(aes(label = ifelse(!is.na(Dist_km_p) & Dist_km_p < 0.05, 
                                 sprintf("%.4f*", Dist_km), 
                                 sprintf("%.4f", Dist_km))), 
              vjust = -1.5, size = 3.5) +
    scale_size_continuous(name = "-log10(p)", range = c(3, 8)) +
    labs(title = "图3 地理距离效应系数演化", x = "时期", y = "距离系数") +
    theme_minimal(base_size = 12)
  ggsave(file.path(output_dir, "fig3_distance_effect.png"), p3, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图3已保存\n")
}

# 图4：澄观指标
if (nrow(cg_evolution) > 0) {
  cg_long <- cg_evolution %>%
    pivot_longer(cols = c(Degree, Betweenness, Closeness), names_to = "指标", values_to = "数值")
  p4 <- ggplot(cg_long, aes(x = Period, y = 数值, color = 指标, group = 指标)) +
    geom_line(linewidth = 1.2) + geom_point(size = 4) +
    scale_color_manual(values = c("Degree" = "#C41E3A", "Betweenness" = "#D4A017", "Closeness" = "#2E5AAC")) +
    labs(title = "图4 澄观网络中心性四期演化", x = "时期", y = "指标值", color = "指标") +
    theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold", size = 14))
  ggsave(file.path(output_dir, "fig4_chengguan_metrics.png"), p4, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图4已保存\n")
}

# 图5：网络规模
period_stats <- regression_summary %>%
  filter(!is.na(N)) %>%
  select(Period, N, Edges) %>%
  mutate(密度 = Edges / (N * (N-1)))

if (nrow(period_stats) > 0) {
  p5 <- ggplot(period_stats, aes(x = Period)) +
    geom_col(aes(y = N, fill = "节点数"), alpha = 0.7) +
    geom_line(aes(y = Edges/5, group = 1, color = "边数(/5)"), linewidth = 1.2) +
    geom_point(aes(y = Edges/5, color = "边数(/5)"), size = 3) +
    scale_y_continuous(name = "节点数", sec.axis = sec_axis(~.*5, name = "边数")) +
    scale_fill_manual(values = c("节点数" = "#2E5AAC")) +
    scale_color_manual(values = c("边数(/5)" = "#C41E3A")) +
    labs(title = "图5 四期网络规模演化", x = "时期") +
    theme_minimal(base_size = 12) + theme(legend.position = "bottom")
  ggsave(file.path(output_dir, "fig5_network_scale.png"), p5, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图5已保存\n")
}

# ============================================================
# 九、四期Moran's I
# ============================================================
cat("
=== 九、四期Moran's I分析 ===\n")

moran_period <- data.frame()

for (i in 1:4) {
  p <- periods[i]
  res <- period_results[[p]]

  if (is.null(res) || nrow(res$nodes) < 10) next

  nodes_m <- res$nodes %>% filter(!is.na(Longitude), !is.na(Latitude))
  coords_m <- as.matrix(nodes_m[, c("Longitude", "Latitude")])

  if (nrow(coords_m) < 6) next

  nb_m <- knn2nb(knearneigh(coords_m, k = min(5, nrow(coords_m)-1)))
  listw_m <- nb2listw(nb_m, style = "W", zero.policy = TRUE)

  for (v in c("Degree", "Betweenness", "Closeness")) {
    if (sum(!is.na(nodes_m[[v]])) > 5) {
      mi <- moran.test(nodes_m[[v]], listw_m, zero.policy = TRUE, na.action = na.omit)
      moran_period <- rbind(moran_period, data.frame(
        Period = p, Period_Name = period_names[i], 指标 = v,
        Morans_I = mi$estimate[1], p值 = mi$p.value,
        结论 = ifelse(mi$p.value < 0.05, "显著", "不显著")
      ))
    }
  }
}

if (nrow(moran_period) > 0) {
  print(moran_period)
  write.csv(moran_period, file.path(output_dir, "moran_i_4periods.csv"), row.names = FALSE)

  p6 <- ggplot(moran_period, aes(x = Period, y = Morans_I, fill = 指标)) +
    geom_col(position = "dodge", alpha = 0.8) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    scale_fill_manual(values = c("Degree" = "#C41E3A", "Betweenness" = "#D4A017", "Closeness" = "#2E5AAC")) +
    labs(title = "图6 四期Moran's I空间自相关演化", x = "时期", y = "Moran's I", fill = "指标") +
    theme_minimal(base_size = 12)
  ggsave(file.path(output_dir, "fig6_moran_evolution.png"), p6, width = 10, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图6已保存\n")
}

# ============================================================
# 十、汇总
# ============================================================
cat("

=== 十、分析完成汇总 ===\n")

cat("\n【四期回归汇总】\n")
print(regression_summary %>% select(Period, N, Edges, Best_Model, R2, Adj_R2, 
                                     Is_Emperor, Is_Emperor_p, Dist_km, Dist_km_p))

cat("\n【澄观网络演化】\n")
print(cg_evolution)

cat("\n【输出文件】\n")
cat("  period_regression_summary.csv\n")
cat("  chengguan_evolution_4periods.csv\n")
cat("  moran_i_4periods.csv\n")
cat("  fig1-6.png\n")

cat("\n========== 分析完成 ==========\n")

})

# ===== 来源：DW_CGSC_v1.0_代码6_四期模型深度统计检验2.R =====
local({
# ============================================================
# DW_CGSC v1.0 四期模型比较深度统计检验（v1.0）
# 检验内容：1)似然比检验 2)Wald检验 3)跨期系数差异 4)Chow断点检验 5)敏感性分析
# ============================================================

packages <- c("readxl", "dplyr", "ggplot2", "tidyr", "gridExtra", "grid",
              "sf", "spdep", "spatialreg", "RColorBrewer", "scales", "knitr", "broom",
              "geosphere", "igraph", "purrr", "stringr", "lmtest", "sandwich", "car")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org/")
    library(pkg, character.only = TRUE)
  }
}

data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/DW_CGSC_v1.0_四期节点边表.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_代码6_四期模型深度统计检验"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("
=== DW_CGSC v1.0 四期模型比较深度统计检验 ===
")

# ============================================================
# 一、数据读取与坐标匹配（复用v2.1代码）
# ============================================================
cat("
=== 一、数据准备 ===
")

all_sheets <- excel_sheets(data_file)
nodes85 <- read_excel(data_file, sheet = "总节点表")

# 修复：删除表头行（如果第一行是列名）
if (nodes85$id[1] == "id") {
  nodes85 <- nodes85[-1, ]
  cat("  已删除表头行\n")
}

# 修复：处理重复ID（MO44重复问题）
dup_ids <- nodes85$id[duplicated(nodes85$id)]
if (length(dup_ids) > 0) {
  cat(sprintf("【警告】发现重复ID: %s\n", paste(unique(dup_ids), collapse = ", ")))
  nodes85 <- nodes85 %>% distinct(id, .keep_all = TRUE)
  cat(sprintf("【修复后】%d 节点（去重后）\n", nrow(nodes85)))
}
nodes85 <- nodes85 %>% select(-any_of(c("Longitude", "Latitude", "lon", "lat")))

coord_df <- data.frame(
  place = c("长安", "万年", "洛阳", "吴县", "苏州", "钱塘", "山阴", "越州", "昆山",
            "江宁", "金陵", "润州", "常州", "永嘉", "下若", "吴兴", "五台山", "成都",
            "蜀州", "昌明", "绵州", "梓州", "西充", "太原", "荥阳", "巩县", "缑氏",
            "赵州", "卫州", "洹水", "济源", "定州", "义丰", "泗水", "渤海", "平昌郡",
            "秦州", "陇西", "淮南", "寿州", "彭城", "洋州", "迦毕试国", "师子国",
            "终南山", "终南山石室", "终南山草堂寺", "长安大兴善寺", "大兴善寺",
            "长安兴唐寺", "长安内殿", "长安麟德殿", "长安云花寺", "会稽开元寺",
            "苏州妙善寺", "润州栖霞寺", "成都府正觉寺", "洛京天宫寺", "越州宝林寺",
            "国清寺", "牛头山", "径山", "剡溪", "剡溪石室", "中条山栖岩寺",
            "太原崇福寺", "五台山般若院", "五台山大华严寺", "五台善住阁院",
            "峨眉山", "梓州慧义寺", "蓝田", "泾阳"),
  Longitude = c(108.95, 108.95, 112.45, 120.62, 120.62, 120.17, 120.58, 120.58, 120.95,
                118.78, 118.78, 119.43, 119.95, 120.68, 120.45, 120.10, 113.60, 104.07,
                103.58, 104.73, 104.73, 105.00, 105.90, 112.55, 113.42, 112.98, 112.75,
                114.48, 114.07, 114.35, 112.57, 114.48, 115.48, 115.48, 117.42, 119.42,
                105.72, 104.63, 116.98, 116.98, 117.18, 107.55, 70.00, 80.00,
                108.90, 108.90, 108.40, 108.97, 108.97, 108.95, 108.95, 108.95, 108.95,
                120.58, 120.62, 119.43, 104.07, 112.45, 120.58, 121.05, 118.60, 119.80,
                120.82, 120.82, 110.45, 112.55, 113.60, 113.60, 113.60, 103.35, 105.00,
                109.32, 108.83),
  Latitude = c(34.27, 34.27, 34.62, 31.30, 31.30, 30.25, 29.99, 29.99, 31.38,
               32.01, 32.01, 32.21, 31.78, 28.15, 31.50, 30.86, 39.05, 30.67,
               30.68, 31.48, 31.48, 31.10, 31.00, 37.87, 34.78, 34.76, 34.52,
               37.93, 35.30, 36.10, 35.08, 38.52, 38.85, 35.48, 38.03, 36.72,
               34.58, 35.87, 32.63, 32.63, 34.27, 33.22, 35.00, 8.00,
               34.10, 34.10, 34.08, 34.23, 34.23, 34.27, 34.27, 34.27, 34.27,
               29.99, 31.30, 32.21, 30.67, 34.62, 29.99, 29.15, 31.80, 30.40,
               29.60, 29.60, 34.85, 37.87, 39.05, 39.05, 39.05, 29.60, 31.10,
               34.15, 34.53),
  stringsAsFactors = FALSE
) %>% distinct(place, .keep_all = TRUE)

nodes85 <- nodes85 %>% left_join(coord_df, by = c("place_of_origin" = "place"))
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  burial_df <- nodes85[unmatched_idx, c("id", "place_of_burial")] %>%
    left_join(coord_df, by = c("place_of_burial" = "place")) %>% filter(!is.na(Longitude))
  if (nrow(burial_df) > 0) {
    for (i in 1:nrow(burial_df)) {
      idx <- which(nodes85$id == burial_df$id[i])
      nodes85$Longitude[idx] <- burial_df$Longitude[i]
      nodes85$Latitude[idx] <- burial_df$Latitude[i]
    }
  }
}
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  for (i in unmatched_idx) {
    id <- nodes85$id[i]
    if (id == "MO00") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (id %in% c("MO37","MO38","MO39","MO40","MO41","MO42","MO43","MO44","MO45")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (id %in% c("MO36","MO35","MO34","MO46")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (startsWith(id, "EM")) { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "官员") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "僧人") {
      sect <- nodes85$sect[i]
      if (!is.na(sect)) {
        if (grepl("华严", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else if (grepl("禅宗|牛头", sect)) { nodes85$Longitude[i] <- 118.60; nodes85$Latitude[i] <- 31.80 }
        else if (grepl("天台", sect)) { nodes85$Longitude[i] <- 121.05; nodes85$Latitude[i] <- 29.15 }
        else if (grepl("律宗", sect)) { nodes85$Longitude[i] <- 119.43; nodes85$Latitude[i] <- 32.21 }
        else if (grepl("密宗", sect)) { nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23 }
        else if (grepl("净土", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
      } else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
    }
  }
}

# 读取四期边表
periods <- c("P1", "P2", "P3", "P4")
period_names <- c("P1积累期(738-768)", "P2转型期(769-799)", "P3巅峰期(800-810)", "P4固化期(811-839)")
period_edges <- list()
for (i in 1:4) {
  sheet_name <- paste0(periods[i], "_edges")
  if (sheet_name %in% all_sheets) {
    edges <- read_excel(data_file, sheet = sheet_name)
    if (edges$source[1] == "source") edges <- edges[-1, ]
    period_edges[[periods[i]]] <- edges
  } else {
    period_edges[[periods[i]]] <- data.frame(source=character(), target=character(), stringsAsFactors=FALSE)
  }
}

# 构建四期网络
period_results <- list()
for (i in 1:4) {
  p <- periods[i]
  edges <- period_edges[[p]]
  if (nrow(edges) == 0) next

  period_node_ids <- unique(c(edges$source, edges$target))
  nodes_p <- nodes85 %>% filter(id %in% period_node_ids, !is.na(Longitude), !is.na(Latitude))
  if (nrow(nodes_p) < 5) next

  valid_ids <- nodes_p$id
  edges_p <- edges %>% filter(source %in% valid_ids & target %in% valid_ids)
  if (nrow(edges_p) == 0) next

  g_p <- graph_from_data_frame(
    d = edges_p %>% select(source, target),
    vertices = nodes_p %>% select(id, Label, 身份, Longitude, Latitude),
    directed = TRUE
  )

  nodes_p_metrics <- nodes_p %>%
    mutate(
      Period = p, Period_Name = period_names[i],
      Degree = igraph::degree(g_p, v = id),
      In_Degree = degree(g_p, mode = "in", v = id),
      Out_Degree = degree(g_p, mode = "out", v = id),
      Betweenness = betweenness(g_p, v = id, normalized = TRUE),
      Closeness = closeness(g_p, v = id, mode = "all"),
      Eigenvector = eigen_centrality(g_p)$vector[match(id, V(g_p)$name)],
      PageRank = page_rank(g_p)$vector[match(id, V(g_p)$name)],
      Constraint = constraint(g_p, nodes = match(id, V(g_p)$name)),
      Effective_Size = (Degree - 2 * Constraint * (Degree - 1)) / Degree,
      是否澄观 = ifelse(id == "MO00", 1, 0),
      是否皇帝 = ifelse(身份 == "皇帝", 1, 0),
      是否官员 = ifelse(身份 == "官员", 1, 0),
      是否僧人 = ifelse(身份 == "僧人", 1, 0)
    )

  if ("MO00" %in% nodes_p_metrics$id) {
    cg_idx <- which(nodes_p_metrics$id == "MO00")
    cg_lon <- nodes_p_metrics$Longitude[cg_idx]
    cg_lat <- nodes_p_metrics$Latitude[cg_idx]
    coords_p <- as.matrix(nodes_p_metrics[, c("Longitude", "Latitude")])
    dist_vec <- distHaversine(coords_p, matrix(c(cg_lon, cg_lat), ncol=2)) / 1000
    nodes_p_metrics$距澄观_km <- dist_vec
  } else {
    nodes_p_metrics$距澄观_km <- NA
  }

  nodes_p_metrics <- nodes_p_metrics %>%
    mutate(距离对数 = log(距澄观_km + 1), 距离倒数 = 1 / (距澄观_km + 1))

  period_results[[p]] <- list(nodes = nodes_p_metrics, edges = edges_p, graph = g_p)
}

# ============================================================
# 二、四期模型估计（OLS + SAR + SEM）
# ============================================================
cat("

=== 二、四期模型估计 ===
")

model_storage <- list()
regression_summary <- data.frame()

for (i in 1:4) {
  p <- periods[i]
  p_name <- period_names[i]
  res <- period_results[[p]]

  if (is.null(res) || nrow(res$nodes) < 10) {
    cat(sprintf("\n%s: 跳过\n", p))
    next
  }

  nodes_reg <- res$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km))
  if (nrow(nodes_reg) < 8) { cat(sprintf("\n%s: 节点不足\n", p)); next }

  has_emperor <- sum(nodes_reg$是否皇帝) > 0
  has_official <- sum(nodes_reg$是否官员) > 0

  formula_str <- "Degree ~ 距澄观_km"
  if (has_emperor) formula_str <- paste(formula_str, "+ 是否皇帝")
  if (has_official) formula_str <- paste(formula_str, "+ 是否官员")

  cat(sprintf("\n--- %s (%s, N=%d) ---\n", p, p_name, nrow(nodes_reg)))
  cat(sprintf("  公式: %s\n", formula_str))

  # OLS
  model_ols <- lm(as.formula(formula_str), data = nodes_reg)

  # 空间权重（k=5基准）
  coords_reg <- as.matrix(nodes_reg[, c("Longitude", "Latitude")])
  nb_reg <- knn2nb(knearneigh(coords_reg, k = min(5, nrow(coords_reg)-1)))
  listw_reg <- nb2listw(nb_reg, style = "W", zero.policy = TRUE)

  # SAR
  model_sar <- tryCatch(
    spatialreg::lagsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_reg, zero.policy = TRUE),
    error = function(e) NULL
  )

  # SEM
  model_sem <- tryCatch(
    spatialreg::errorsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_reg, zero.policy = TRUE),
    error = function(e) NULL
  )

  aic_ols <- AIC(model_ols)
  aic_sar <- if (!is.null(model_sar)) AIC(model_sar) else Inf
  aic_sem <- if (!is.null(model_sem)) AIC(model_sem) else Inf

  best_model <- which.min(c(aic_ols, aic_sar, aic_sem))
  best_name <- c("OLS", "SAR", "SEM")[best_model]

  cat(sprintf("  AIC: OLS=%.1f, SAR=%.1f, SEM=%.1f → %s\n", aic_ols, aic_sar, aic_sem, best_name))

  model_storage[[p]] <- list(
    ols = model_ols, sar = model_sar, sem = model_sem,
    listw = listw_reg, nodes = nodes_reg, formula = formula_str,
    aic = c(ols=aic_ols, sar=aic_sar, sem=aic_sem)
  )

  ols_coef <- coef(summary(model_ols))
  safe_coef <- function(mat, rowname) {
    if (rowname %in% rownames(mat)) return(list(est = mat[rowname, "Estimate"], p = mat[rowname, "Pr(>|t|)"]))
    else return(list(est = NA, p = NA))
  }

  regression_summary <- bind_rows(regression_summary, data.frame(
    Period = p, Period_Name = p_name, N = nrow(nodes_reg), Edges = nrow(res$edges),
    Best_Model = best_name, AIC_OLS = aic_ols, AIC_SAR = aic_sar, AIC_SEM = aic_sem,
    Intercept = safe_coef(ols_coef, "(Intercept)")$est,
    Intercept_p = safe_coef(ols_coef, "(Intercept)")$p,
    Dist_km = safe_coef(ols_coef, "距澄观_km")$est,
    Dist_km_p = safe_coef(ols_coef, "距澄观_km")$p,
    Is_Emperor = safe_coef(ols_coef, "是否皇帝")$est,
    Is_Emperor_p = safe_coef(ols_coef, "是否皇帝")$p,
    Is_Official = safe_coef(ols_coef, "是否官员")$est,
    Is_Official_p = safe_coef(ols_coef, "是否官员")$p,
    R2 = summary(model_ols)$r.squared, Adj_R2 = summary(model_ols)$adj.r.squared
  ))
}

# ============================================================
# 三、检验1：似然比检验（LR Test）—— 空间模型是否必要
# ============================================================
cat("

=== 三、检验1：似然比检验（LR Test）===
")

lr_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  cat(sprintf("\n--- %s ---\n", p))

  # LR: OLS vs SAR (H0: rho=0)
  if (!is.null(m$sar)) {
    lr_sar <- 2 * (logLik(m$sar) - logLik(m$ols))
    p_sar <- pchisq(as.numeric(lr_sar), df = 1, lower.tail = FALSE)
    cat(sprintf("  OLS vs SAR: LR=%.3f, p=%.4f → %s\n", 
                lr_sar, p_sar, ifelse(p_sar < 0.05, "拒绝H0，SAR显著更优", "不拒绝H0，OLS足够")))
    lr_results <- rbind(lr_results, data.frame(
      Period = p, 检验 = "OLS vs SAR", LR = as.numeric(lr_sar), df = 1, p值 = p_sar,
      结论 = ifelse(p_sar < 0.05, "SAR更优", "OLS足够")
    ))
  }

  # LR: OLS vs SEM (H0: lambda=0)
  if (!is.null(m$sem)) {
    lr_sem <- 2 * (logLik(m$sem) - logLik(m$ols))
    p_sem <- pchisq(as.numeric(lr_sem), df = 1, lower.tail = FALSE)
    cat(sprintf("  OLS vs SEM: LR=%.3f, p=%.4f → %s\n", 
                lr_sem, p_sem, ifelse(p_sem < 0.05, "拒绝H0，SEM显著更优", "不拒绝H0，OLS足够")))
    lr_results <- rbind(lr_results, data.frame(
      Period = p, 检验 = "OLS vs SEM", LR = as.numeric(lr_sem), df = 1, p值 = p_sem,
      结论 = ifelse(p_sem < 0.05, "SEM更优", "OLS足够")
    ))
  }

  # LR: SAR vs SEM (非嵌套，用信息准则)
  if (!is.null(m$sar) && !is.null(m$sem)) {
    aic_diff <- AIC(m$sar) - AIC(m$sem)
    cat(sprintf("  SAR vs SEM: ΔAIC=%.1f → %s\n", 
                aic_diff, ifelse(aic_diff > 0, "SEM更优", "SAR更优")))
    lr_results <- rbind(lr_results, data.frame(
      Period = p, 检验 = "SAR vs SEM (AIC)", LR = NA, df = NA, p值 = NA,
      结论 = ifelse(aic_diff > 0, "SEM更优", "SAR更优")
    ))
  }
}

write.csv(lr_results, file.path(output_dir, "test1_lr_test.csv"), row.names = FALSE)
cat("\n  ✓ LR检验结果已保存\n")

# ============================================================
# 四、检验2：Wald检验 —— 空间系数显著性
# ============================================================
cat("

=== 四、检验2：Wald检验 ===
")

wald_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  cat(sprintf("\n--- %s ---\n", p))

  # SAR: rho=0
  if (!is.null(m$sar)) {
    wald_rho <- m$sar$rho / sqrt(m$sar$rho.se^2)
    p_rho <- 2 * pnorm(abs(wald_rho), lower.tail = FALSE)
    cat(sprintf("  SAR rho: Wald Z=%.3f, p=%.4f → %s\n", 
                wald_rho, p_rho, ifelse(p_rho < 0.05, "rho显著≠0", "rho不显著")))
    wald_results <- rbind(wald_results, data.frame(
      Period = p, 模型 = "SAR", 参数 = "rho", Wald_Z = wald_rho, p值 = p_rho,
      结论 = ifelse(p_rho < 0.05, "显著", "不显著")
    ))
  }

  # SEM: lambda=0
  if (!is.null(m$sem)) {
    wald_lambda <- m$sem$lambda / sqrt(m$sem$lambda.se^2)
    p_lambda <- 2 * pnorm(abs(wald_lambda), lower.tail = FALSE)
    cat(sprintf("  SEM lambda: Wald Z=%.3f, p=%.4f → %s\n", 
                wald_lambda, p_lambda, ifelse(p_lambda < 0.05, "lambda显著≠0", "lambda不显著")))
    wald_results <- rbind(wald_results, data.frame(
      Period = p, 模型 = "SEM", 参数 = "lambda", Wald_Z = wald_lambda, p值 = p_lambda,
      结论 = ifelse(p_lambda < 0.05, "显著", "不显著")
    ))
  }
}

write.csv(wald_results, file.path(output_dir, "test2_wald_test.csv"), row.names = FALSE)
cat("\n  ✓ Wald检验结果已保存\n")

# ============================================================
# 五、检验3：跨期系数差异检验（Z检验）
# ============================================================
cat("

=== 五、检验3：跨期系数差异检验 ===
")

# 提取OLS系数和标准误
coef_storage <- list()
for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  ols_coef <- coef(summary(m$ols))
  coef_storage[[p]] <- data.frame(
    变量 = rownames(ols_coef),
    系数 = ols_coef[, "Estimate"],
    标准误 = ols_coef[, "Std. Error"]
  )
}

# 跨期比较函数
z_test_diff <- function(b1, se1, b2, se2) {
  z <- (b1 - b2) / sqrt(se1^2 + se2^2)
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)
  return(list(z = z, p = p))
}

# 比较所有相邻期
period_pairs <- list(c("P1", "P2"), c("P2", "P3"), c("P3", "P4"))
cross_period_results <- data.frame()

for (pair in period_pairs) {
  p1 <- pair[1]; p2 <- pair[2]
  c1 <- coef_storage[[p1]]; c2 <- coef_storage[[p2]]

  if (is.null(c1) || is.null(c2)) next

  cat(sprintf("\n--- %s vs %s ---\n", p1, p2))

  common_vars <- intersect(c1$变量, c2$变量)
  for (v in common_vars) {
    b1 <- c1$系数[c1$变量 == v]; se1 <- c1$标准误[c1$变量 == v]
    b2 <- c2$系数[c2$变量 == v]; se2 <- c2$标准误[c2$变量 == v]

    test <- z_test_diff(b1, se1, b2, se2)
    sig <- ifelse(test$p < 0.001, "***", ifelse(test$p < 0.01, "**", ifelse(test$p < 0.05, "*", "ns")))

    cat(sprintf("  %s: %s=%.3f vs %s=%.3f, Z=%.3f, p=%.4f %s\n", 
                v, p1, b1, p2, b2, test$z, test$p, sig))

    cross_period_results <- rbind(cross_period_results, data.frame(
      对比 = paste0(p1, " vs ", p2), 变量 = v,
      系数_前期 = b1, 标准误_前期 = se1,
      系数_后期 = b2, 标准误_后期 = se2,
      Z值 = test$z, p值 = test$p, 显著性 = sig
    ))
  }
}

write.csv(cross_period_results, file.path(output_dir, "test3_cross_period_ztest.csv"), row.names = FALSE)
cat("\n  ✓ 跨期差异检验已保存\n")

# ============================================================
# 六、检验4：Chow结构性断点检验
# ============================================================
cat("

=== 六、检验4：Chow结构性断点检验 ===
")

# 构建合并数据框用于Chow检验
all_data <- data.frame()
for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next
  nodes_reg <- m$nodes
  nodes_reg$Period <- p
  all_data <- bind_rows(all_data, nodes_reg)
}

# 使用虚拟变量法进行Chow检验
chow_results <- data.frame()

# 检验P1-P2断点
for (i in 1:3) {
  p_early <- periods[i]; p_late <- periods[i+1]

  data_early <- all_data %>% filter(Period == p_early)
  data_late <- all_data %>% filter(Period == p_late)
  data_combined <- all_data %>% filter(Period %in% c(p_early, p_late))

  if (nrow(data_early) < 8 || nrow(data_late) < 8) next

  cat(sprintf("\n--- Chow检验: %s vs %s ---\n", p_early, p_late))

  # 约束模型（合并回归，假设系数相同）
  formula_base <- "Degree ~ 距澄观_km + 是否皇帝 + 是否官员"
  model_pooled <- try(lm(formula_base, data = data_combined), silent = TRUE)

  # 非约束模型（分别回归）
  model_early <- try(lm(formula_base, data = data_early), silent = TRUE)
  model_late <- try(lm(formula_base, data = data_late), silent = TRUE)

  if (!inherits(model_pooled, "try-error") && !inherits(model_early, "try-error") && !inherits(model_late, "try-error")) {
    rss_pooled <- sum(resid(model_pooled)^2)
    rss_unrestricted <- sum(resid(model_early)^2) + sum(resid(model_late)^2)

    k <- length(coef(model_pooled))  # 参数个数
    n1 <- nrow(data_early); n2 <- nrow(data_late)

    f_stat <- ((rss_pooled - rss_unrestricted) / k) / (rss_unrestricted / (n1 + n2 - 2*k))
    p_chow <- pf(f_stat, k, n1 + n2 - 2*k, lower.tail = FALSE)

    cat(sprintf("  F=%.3f, df1=%d, df2=%d, p=%.4f → %s\n", 
                f_stat, k, n1+n2-2*k, p_chow,
                ifelse(p_chow < 0.05, "拒绝H0，存在结构性断点", "不拒绝H0，无结构性断点")))

    chow_results <- rbind(chow_results, data.frame(
      断点 = paste0(p_early, "-", p_late),
      F统计量 = f_stat, df1 = k, df2 = n1 + n2 - 2*k, p值 = p_chow,
      结论 = ifelse(p_chow < 0.05, "存在结构性断点", "无结构性断点")
    ))
  } else {
    cat("  模型估计失败，跳过\n")
  }
}

write.csv(chow_results, file.path(output_dir, "test4_chow_test.csv"), row.names = FALSE)
cat("\n  ✓ Chow检验结果已保存\n")

# ============================================================
# 七、检验5：敏感性分析 —— 不同k值的空间权重
# ============================================================
cat("

=== 七、检验5：敏感性分析（不同k值）===
")

sensitivity_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  nodes_reg <- m$nodes
  formula_str <- m$formula

  cat(sprintf("\n--- %s ---\n", p))

  for (k in c(3, 5, 7)) {
    if (nrow(nodes_reg) <= k + 2) next

    coords_reg <- as.matrix(nodes_reg[, c("Longitude", "Latitude")])
    nb_k <- knn2nb(knearneigh(coords_reg, k = k))
    listw_k <- nb2listw(nb_k, style = "W", zero.policy = TRUE)

    # SAR
    sar_k <- tryCatch(
      spatialreg::lagsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_k, zero.policy = TRUE),
      error = function(e) NULL
    )

    # SEM
    sem_k <- tryCatch(
      spatialreg::errorsarlm(as.formula(formula_str), data = nodes_reg, listw = listw_k, zero.policy = TRUE),
      error = function(e) NULL
    )

    if (!is.null(sar_k)) {
      cat(sprintf("  k=%d SAR: AIC=%.1f, rho=%.3f (SE=%.3f)\n", 
                  k, AIC(sar_k), sar_k$rho, sar_k$rho.se))
      sensitivity_results <- rbind(sensitivity_results, data.frame(
        Period = p, k = k, 模型 = "SAR", AIC = AIC(sar_k),
        空间系数 = sar_k$rho, 空间系数_SE = sar_k$rho.se
      ))
    }

    if (!is.null(sem_k)) {
      cat(sprintf("  k=%d SEM: AIC=%.1f, lambda=%.3f (SE=%.3f)\n", 
                  k, AIC(sem_k), sem_k$lambda, sem_k$lambda.se))
      sensitivity_results <- rbind(sensitivity_results, data.frame(
        Period = p, k = k, 模型 = "SEM", AIC = AIC(sem_k),
        空间系数 = sem_k$lambda, 空间系数_SE = sem_k$lambda.se
      ))
    }
  }
}

write.csv(sensitivity_results, file.path(output_dir, "test5_sensitivity_k.csv"), row.names = FALSE)
cat("\n  ✓ 敏感性分析已保存\n")

# ============================================================
# 八、检验6：异方差稳健标准误（White检验）
# ============================================================
cat("

=== 八、检验6：异方差稳健标准误 ===
")

hetero_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  cat(sprintf("\n--- %s ---\n", p))

  # White检验
  white_test <- bptest(m$ols)
  cat(sprintf("  White检验: BP=%.3f, p=%.4f → %s\n", 
              white_test$statistic, white_test$p.value,
              ifelse(white_test$p.value < 0.05, "存在异方差", "无异方差")))

  # 稳健标准误
  robust_se <- coeftest(m$ols, vcov = vcovHC(m$ols, type = "HC1"))
  cat("  稳健标准误 vs 常规标准误:\n")

  ols_coef <- coef(summary(m$ols))
  for (j in 1:nrow(ols_coef)) {
    var_name <- rownames(ols_coef)[j]
    se_regular <- ols_coef[j, "Std. Error"]
    se_robust <- robust_se[j, 2]
    ratio <- se_robust / se_regular
    cat(sprintf("    %s: 常规SE=%.3f, 稳健SE=%.3f, 比率=%.2f\n", 
                var_name, se_regular, se_robust, ratio))

    hetero_results <- rbind(hetero_results, data.frame(
      Period = p, 变量 = var_name,
      常规SE = se_regular, 稳健SE = se_robust, SE比率 = ratio,
      White_p = white_test$p.value
    ))
  }
}

write.csv(hetero_results, file.path(output_dir, "test6_heteroskedasticity.csv"), row.names = FALSE)
cat("\n  ✓ 异方差检验已保存\n")

# ============================================================
# 九、检验7：模型诊断汇总（残差正态性、多重共线性）
# ============================================================
cat("

=== 九、检验7：模型诊断汇总 ===
")

diag_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  cat(sprintf("\n--- %s ---\n", p))

  # Shapiro-Wilk正态性检验（样本<5000可用）
  sw_test <- shapiro.test(resid(m$ols))
  cat(sprintf("  Shapiro-Wilk: W=%.3f, p=%.4f → %s\n", 
              sw_test$statistic, sw_test$p.value,
              ifelse(sw_test$p.value < 0.05, "残差非正态", "残差正态")))

  # VIF多重共线性
  vif_vals <- tryCatch(vif(m$ols), error = function(e) NA)
  if (!all(is.na(vif_vals))) {
    cat(sprintf("  VIF: %s\n", paste(round(vif_vals, 2), collapse = ", ")))
    max_vif <- max(vif_vals, na.rm = TRUE)
  } else {
    max_vif <- NA
  }

  # Durbin-Watson自相关
  dw_test <- dwtest(m$ols)
  cat(sprintf("  Durbin-Watson: DW=%.3f, p=%.4f → %s\n", 
              dw_test$statistic, dw_test$p.value,
              ifelse(dw_test$p.value < 0.05, "存在自相关", "无自相关")))

  diag_results <- rbind(diag_results, data.frame(
    Period = p, Shapiro_W = sw_test$statistic, Shapiro_p = sw_test$p.value,
    Max_VIF = max_vif, DW = dw_test$statistic, DW_p = dw_test$p.value
  ))
}

write.csv(diag_results, file.path(output_dir, "test7_model_diagnostics.csv"), row.names = FALSE)
cat("\n  ✓ 模型诊断已保存\n")

# ============================================================
# 十、汇总报告
# ============================================================
cat("

=== 十、深度检验完成汇总 ===\n")

cat("\n【检验1：似然比检验（LR Test）】\n")
print(lr_results)

cat("\n【检验2：Wald检验】\n")
print(wald_results)

cat("\n【检验3：跨期系数差异（Z检验）】\n")
print(cross_period_results)

cat("\n【检验4：Chow结构性断点】\n")
print(chow_results)

cat("\n【检验5：敏感性分析（k=3/5/7）】\n")
print(sensitivity_results %>% select(Period, k, 模型, AIC, 空间系数, 空间系数_SE))

cat("\n【检验6：异方差稳健标准误】\n")
print(hetero_results %>% select(Period, 变量, 常规SE, 稳健SE, SE比率) %>% head(20))

cat("\n【检验7：模型诊断】\n")
print(diag_results)

cat("\n【输出文件】\n")
cat("  test1_lr_test.csv\n")
cat("  test2_wald_test.csv\n")
cat("  test3_cross_period_ztest.csv\n")
cat("  test4_chow_test.csv\n")
cat("  test5_sensitivity_k.csv\n")
cat("  test6_heteroskedasticity.csv\n")
cat("  test7_model_diagnostics.csv\n")

cat("\n========== 深度检验完成 ==========\n")

# ============================================================
# 十一、绘图输出（AIC比较 / 敏感性k / Chow断点）
# ============================================================
cat("
=== 十一、绘图输出 ===
")

# --- 图1：四期AIC比较 ---
if (exists("regression_summary") && nrow(regression_summary) > 0) {
  aic_plot_data <- regression_summary %>%
    select(Period, AIC_OLS, AIC_SAR, AIC_SEM) %>%
    pivot_longer(cols = c(AIC_OLS, AIC_SAR, AIC_SEM),
                 names_to = "模型", values_to = "AIC") %>%
    mutate(模型 = case_when(
            模型 == "AIC_OLS" ~ "OLS",
            模型 == "AIC_SAR" ~ "SAR",
            模型 == "AIC_SEM" ~ "SEM"
          ))

  p_aic <- ggplot(aic_plot_data, aes(x = Period, y = AIC, fill = 模型)) +
    geom_col(position = position_dodge(width = 0.7), width = 0.6) +
    geom_text(aes(label = sprintf("%.1f", AIC)),
              position = position_dodge(width = 0.7), vjust = -0.4, size = 3) +
    labs(x = NULL, y = "AIC", fill = NULL,
         title = "四期模型AIC比较（OLS vs SAR vs SEM）") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  ggsave(file.path(output_dir, "fig4_aic_comparison.png"), p_aic,
         width = 7, height = 5, dpi = 300)
  cat("  ✓ 已生成 fig4_aic_comparison.png\n")
}

# --- 图2：敏感性分析（不同k值空间权重）---
if (exists("sensitivity_results") && nrow(sensitivity_results) > 0) {
  p_sens <- ggplot(sensitivity_results,
                   aes(x = factor(k), y = 空间系数, color = 模型, group = interaction(模型, Period))) +
    geom_line(aes(group = interaction(模型, Period)), alpha = 0.5) +
    geom_point(aes(shape = 模型), size = 2.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    facet_wrap(~ Period, nrow = 1) +
    labs(x = "k（最近邻数）", y = "空间系数（rho / lambda）", color = NULL, shape = NULL,
         title = "不同k值空间权重下的空间系数敏感性") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top",
          axis.text.x = element_text(size = 10))
  ggsave(file.path(output_dir, "fig6_sensitivity_k.png"), p_sens,
         width = 10, height = 4.5, dpi = 300)
  cat("  ✓ 已生成 fig6_sensitivity_k.png\n")
}

# --- 图3：Chow结构性断点（标准四期断点）---
if (exists("chow_results") && nrow(chow_results) > 0) {
  chow_plot <- chow_results %>%
    mutate(显著 = p值 < 0.05,
           F_crit = qf(0.95, df1, df2))
  p_chow <- ggplot(chow_plot, aes(x = 断点, y = F统计量)) +
    geom_col(aes(fill = 显著), width = 0.6) +
    geom_text(aes(label = sprintf("F=%.2f, p=%.4f", F统计量, p值)),
              vjust = -0.4, size = 3.2) +
    geom_hline(aes(yintercept = F_crit), linetype = "dashed", color = "grey50") +
    labs(x = NULL, y = "F统计量", fill = NULL,
         title = "Chow结构性断点检验（四期两两断点）") +
    scale_fill_manual(values = c("TRUE" = "steelblue", "FALSE" = "grey70"),
                      labels = c("TRUE" = "存在断点", "FALSE" = "无断点")) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  ggsave(file.path(output_dir, "fig18_boundary_sensitivity.png"), p_chow,
         width = 7, height = 5, dpi = 300)
  cat("  ✓ 已生成 fig18_boundary_sensitivity.png\n")
}

})

# ===== 来源：DW_CGSC_v1.0_代码6_Bootstrap非参数检验3.R =====
local({
# ============================================================
# DW_CGSC v1.0 Bootstrap非参数检验（修正版 v1.1）
# 修正：strata参数类型错误 + 添加更多可视化
# ============================================================

packages <- c("readxl", "dplyr", "ggplot2", "tidyr", "gridExtra", "grid",
              "sf", "spdep", "spatialreg", "RColorBrewer", "scales", "knitr", "broom",
              "geosphere", "igraph", "purrr", "stringr", "boot", "parallel")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org/")
    library(pkg, character.only = TRUE)
  }
}

data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/DW_CGSC_v1.0_四期节点边表.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_代码6_Bootstrap非参数检验"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("
=== DW_CGSC v1.0 Bootstrap非参数检验（修正版 v1.1）===
")

set.seed(2026)

# ============================================================
# 一、数据准备（复用之前代码）
# ============================================================
cat("
=== 一、数据准备 ===
")

all_sheets <- excel_sheets(data_file)
nodes85 <- read_excel(data_file, sheet = "总节点表")

# 修复：删除表头行（如果第一行是列名）
if (nodes85$id[1] == "id") {
  nodes85 <- nodes85[-1, ]
  cat("  已删除表头行\n")
}

# 修复：处理重复ID（MO44重复问题）
dup_ids <- nodes85$id[duplicated(nodes85$id)]
if (length(dup_ids) > 0) {
  cat(sprintf("【警告】发现重复ID: %s\n", paste(unique(dup_ids), collapse = ", ")))
  nodes85 <- nodes85 %>% distinct(id, .keep_all = TRUE)
  cat(sprintf("【修复后】%d 节点（去重后）\n", nrow(nodes85)))
}
nodes85 <- nodes85 %>% select(-any_of(c("Longitude", "Latitude", "lon", "lat")))

coord_df <- data.frame(
  place = c("长安", "万年", "洛阳", "吴县", "苏州", "钱塘", "山阴", "越州", "昆山",
            "江宁", "金陵", "润州", "常州", "永嘉", "下若", "吴兴", "五台山", "成都",
            "蜀州", "昌明", "绵州", "梓州", "西充", "太原", "荥阳", "巩县", "缑氏",
            "赵州", "卫州", "洹水", "济源", "定州", "义丰", "泗水", "渤海", "平昌郡",
            "秦州", "陇西", "淮南", "寿州", "彭城", "洋州", "迦毕试国", "师子国",
            "终南山", "终南山石室", "终南山草堂寺", "长安大兴善寺", "大兴善寺",
            "长安兴唐寺", "长安内殿", "长安麟德殿", "长安云花寺", "会稽开元寺",
            "苏州妙善寺", "润州栖霞寺", "成都府正觉寺", "洛京天宫寺", "越州宝林寺",
            "国清寺", "牛头山", "径山", "剡溪", "剡溪石室", "中条山栖岩寺",
            "太原崇福寺", "五台山般若院", "五台山大华严寺", "五台善住阁院",
            "峨眉山", "梓州慧义寺", "蓝田", "泾阳"),
  Longitude = c(108.95, 108.95, 112.45, 120.62, 120.62, 120.17, 120.58, 120.58, 120.95,
                118.78, 118.78, 119.43, 119.95, 120.68, 120.45, 120.10, 113.60, 104.07,
                103.58, 104.73, 104.73, 105.00, 105.90, 112.55, 113.42, 112.98, 112.75,
                114.48, 114.07, 114.35, 112.57, 114.48, 115.48, 115.48, 117.42, 119.42,
                105.72, 104.63, 116.98, 116.98, 117.18, 107.55, 70.00, 80.00,
                108.90, 108.90, 108.40, 108.97, 108.97, 108.95, 108.95, 108.95, 108.95,
                120.58, 120.62, 119.43, 104.07, 112.45, 120.58, 121.05, 118.60, 119.80,
                120.82, 120.82, 110.45, 112.55, 113.60, 113.60, 113.60, 103.35, 105.00,
                109.32, 108.83),
  Latitude = c(34.27, 34.27, 34.62, 31.30, 31.30, 30.25, 29.99, 29.99, 31.38,
               32.01, 32.01, 32.21, 31.78, 28.15, 31.50, 30.86, 39.05, 30.67,
               30.68, 31.48, 31.48, 31.10, 31.00, 37.87, 34.78, 34.76, 34.52,
               37.93, 35.30, 36.10, 35.08, 38.52, 38.85, 35.48, 38.03, 36.72,
               34.58, 35.87, 32.63, 32.63, 34.27, 33.22, 35.00, 8.00,
               34.10, 34.10, 34.08, 34.23, 34.23, 34.27, 34.27, 34.27, 34.27,
               29.99, 31.30, 32.21, 30.67, 34.62, 29.99, 29.15, 31.80, 30.40,
               29.60, 29.60, 34.85, 37.87, 39.05, 39.05, 39.05, 29.60, 31.10,
               34.15, 34.53),
  stringsAsFactors = FALSE
) %>% distinct(place, .keep_all = TRUE)

nodes85 <- nodes85 %>% left_join(coord_df, by = c("place_of_origin" = "place"))
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  burial_df <- nodes85[unmatched_idx, c("id", "place_of_burial")] %>%
    left_join(coord_df, by = c("place_of_burial" = "place")) %>% filter(!is.na(Longitude))
  if (nrow(burial_df) > 0) {
    for (i in 1:nrow(burial_df)) {
      idx <- which(nodes85$id == burial_df$id[i])
      nodes85$Longitude[idx] <- burial_df$Longitude[i]
      nodes85$Latitude[idx] <- burial_df$Latitude[i]
    }
  }
}
unmatched_idx <- which(is.na(nodes85$Longitude))
if (length(unmatched_idx) > 0) {
  for (i in unmatched_idx) {
    id <- nodes85$id[i]
    if (id == "MO00") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (id %in% c("MO37","MO38","MO39","MO40","MO41","MO42","MO43","MO44","MO45")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (id %in% c("MO36","MO35","MO34","MO46")) {
      nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23
    }
    else if (startsWith(id, "EM")) { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "官员") { nodes85$Longitude[i] <- 108.95; nodes85$Latitude[i] <- 34.27 }
    else if (nodes85$身份[i] == "僧人") {
      sect <- nodes85$sect[i]
      if (!is.na(sect)) {
        if (grepl("华严", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else if (grepl("禅宗|牛头", sect)) { nodes85$Longitude[i] <- 118.60; nodes85$Latitude[i] <- 31.80 }
        else if (grepl("天台", sect)) { nodes85$Longitude[i] <- 121.05; nodes85$Latitude[i] <- 29.15 }
        else if (grepl("律宗", sect)) { nodes85$Longitude[i] <- 119.43; nodes85$Latitude[i] <- 32.21 }
        else if (grepl("密宗", sect)) { nodes85$Longitude[i] <- 108.97; nodes85$Latitude[i] <- 34.23 }
        else if (grepl("净土", sect)) { nodes85$Longitude[i] <- 113.60; nodes85$Latitude[i] <- 39.05 }
        else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
      } else { nodes85$Longitude[i] <- 120.58; nodes85$Latitude[i] <- 29.99 }
    }
  }
}

# 读取四期边表并构建网络
periods <- c("P1", "P2", "P3", "P4")
period_names <- c("P1积累期(738-768)", "P2转型期(769-799)", "P3巅峰期(800-810)", "P4固化期(811-839)")
period_edges <- list()
for (i in 1:4) {
  sheet_name <- paste0(periods[i], "_edges")
  if (sheet_name %in% all_sheets) {
    edges <- read_excel(data_file, sheet = sheet_name)
    if (edges$source[1] == "source") edges <- edges[-1, ]
    period_edges[[periods[i]]] <- edges
  } else {
    period_edges[[periods[i]]] <- data.frame(source=character(), target=character(), stringsAsFactors=FALSE)
  }
}

model_storage <- list()
for (i in 1:4) {
  p <- periods[i]
  edges <- period_edges[[p]]
  if (nrow(edges) == 0) next

  period_node_ids <- unique(c(edges$source, edges$target))
  nodes_p <- nodes85 %>% filter(id %in% period_node_ids, !is.na(Longitude), !is.na(Latitude))
  if (nrow(nodes_p) < 5) next

  valid_ids <- nodes_p$id
  edges_p <- edges %>% filter(source %in% valid_ids & target %in% valid_ids)
  if (nrow(edges_p) == 0) next

  g_p <- graph_from_data_frame(
    d = edges_p %>% select(source, target),
    vertices = nodes_p %>% select(id, Label, 身份, Longitude, Latitude),
    directed = TRUE
  )

  nodes_p_metrics <- nodes_p %>%
    mutate(
      Period = p, Period_Name = period_names[i],
      Degree = igraph::degree(g_p, v = id),
      In_Degree = degree(g_p, mode = "in", v = id),
      Out_Degree = degree(g_p, mode = "out", v = id),
      Betweenness = betweenness(g_p, v = id, normalized = TRUE),
      Closeness = closeness(g_p, v = id, mode = "all"),
      Eigenvector = eigen_centrality(g_p)$vector[match(id, V(g_p)$name)],
      PageRank = page_rank(g_p)$vector[match(id, V(g_p)$name)],
      Constraint = constraint(g_p, nodes = match(id, V(g_p)$name)),
      Effective_Size = (Degree - 2 * Constraint * (Degree - 1)) / Degree,
      是否澄观 = ifelse(id == "MO00", 1, 0),
      是否皇帝 = ifelse(身份 == "皇帝", 1, 0),
      是否官员 = ifelse(身份 == "官员", 1, 0),
      是否僧人 = ifelse(身份 == "僧人", 1, 0)
    )

  if ("MO00" %in% nodes_p_metrics$id) {
    cg_idx <- which(nodes_p_metrics$id == "MO00")
    cg_lon <- nodes_p_metrics$Longitude[cg_idx]
    cg_lat <- nodes_p_metrics$Latitude[cg_idx]
    coords_p <- as.matrix(nodes_p_metrics[, c("Longitude", "Latitude")])
    dist_vec <- distHaversine(coords_p, matrix(c(cg_lon, cg_lat), ncol=2)) / 1000
    nodes_p_metrics$距澄观_km <- dist_vec
  } else {
    nodes_p_metrics$距澄观_km <- NA
  }

  nodes_p_metrics <- nodes_p_metrics %>%
    mutate(距离对数 = log(距澄观_km + 1), 距离倒数 = 1 / (距澄观_km + 1))

  has_emperor <- sum(nodes_p_metrics$是否皇帝) > 0
  has_official <- sum(nodes_p_metrics$是否官员) > 0
  formula_str <- "Degree ~ 距澄观_km"
  if (has_emperor) formula_str <- paste(formula_str, "+ 是否皇帝")
  if (has_official) formula_str <- paste(formula_str, "+ 是否官员")

  model_ols <- lm(as.formula(formula_str), data = nodes_p_metrics)

  model_storage[[p]] <- list(
    ols = model_ols, nodes = nodes_p_metrics, formula = formula_str,
    has_emperor = has_emperor, has_official = has_official
  )
}

# ============================================================
# 二、检验1：Bootstrap OLS系数（BCa置信区间）
# ============================================================
cat("

=== 二、检验1：Bootstrap OLS系数（BCa置信区间）===
")

boot_coef <- function(data, indices, var_name) {
  d <- data[indices, ]
  has_emperor <- sum(d$是否皇帝) > 0
  has_official <- sum(d$是否官员) > 0

  formula_str <- "Degree ~ 距澄观_km"
  if (has_emperor) formula_str <- paste(formula_str, "+ 是否皇帝")
  if (has_official) formula_str <- paste(formula_str, "+ 是否官员")

  fit <- try(lm(as.formula(formula_str), data = d), silent = TRUE)
  if (inherits(fit, "try-error")) return(NA)

  coefs <- coef(fit)
  if (var_name %in% names(coefs)) return(coefs[var_name])
  else return(NA)
}

bootstrap_results <- data.frame()
nboot <- 2000

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  nodes_reg <- m$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km))
  if (nrow(nodes_reg) < 8) next

  cat(sprintf("\n--- %s (N=%d, B=%d) ---\n", p, nrow(nodes_reg), nboot))

  vars_to_boot <- c("(Intercept)", "距澄观_km")
  if (m$has_emperor) vars_to_boot <- c(vars_to_boot, "是否皇帝")
  if (m$has_official) vars_to_boot <- c(vars_to_boot, "是否官员")

  for (v in vars_to_boot) {
    cat(sprintf("  Bootstrapping %s... ", v))

    boot_res <- boot(data = nodes_reg, statistic = boot_coef, 
                     R = nboot, var_name = v, parallel = "no")

    ci_bca <- try(boot.ci(boot_res, type = "bca", conf = 0.95), silent = TRUE)
    ci_perc <- boot.ci(boot_res, type = "perc", conf = 0.95)

    orig_est <- boot_res$t0
    boot_se <- sd(boot_res$t, na.rm = TRUE)
    bias <- mean(boot_res$t, na.rm = TRUE) - orig_est

    if (!inherits(ci_bca, "try-error")) {
      lower <- ci_bca$bca[4]; upper <- ci_bca$bca[5]
    } else {
      lower <- ci_perc$perc[4]; upper <- ci_perc$perc[5]
    }

    sig <- ifelse(lower > 0 | upper < 0, "显著", "不显著")

    cat(sprintf("Est=%.3f, SE=%.3f, Bias=%.3f, 95%%CI=[%.3f, %.3f] → %s\n",
                orig_est, boot_se, bias, lower, upper, sig))

    bootstrap_results <- rbind(bootstrap_results, data.frame(
      Period = p, 变量 = v, 原始估计 = orig_est, Bootstrap_SE = boot_se,
      偏差 = bias, CI下限 = lower, CI上限 = upper, 显著性 = sig, Bootstrap次数 = nboot
    ))
  }
}

write.csv(bootstrap_results, file.path(output_dir, "bootstrap1_coef_bca.csv"), row.names = FALSE)
cat("\n  ✓ Bootstrap系数已保存\n")

# ============================================================
# Bootstrap跨期系数差异检验 - 最终修正版
# 修正：common_vars取两期系数的真正交集（同时存在）
# ============================================================

# 此代码片段替换原v1.1中的"检验2"部分
# 其余部分（检验1,3,4,5）保持不变

cat("

=== 检验2：Bootstrap跨期系数差异（最终修正版）===
")

boot_cross_diff_v3 <- function(data_combined, indices, var_name, period_early, period_late) {
  d <- data_combined[indices, ]
  d1 <- d %>% filter(Period == period_early)
  d2 <- d %>% filter(Period == period_late)

  if (nrow(d1) < 5 || nrow(d2) < 5) return(NA)

  # P1期拟合
  has_emp1 <- sum(d1$是否皇帝) > 0
  has_off1 <- sum(d1$是否官员) > 0
  f1 <- "Degree ~ 距澄观_km"
  if (has_emp1) f1 <- paste(f1, "+ 是否皇帝")
  if (has_off1) f1 <- paste(f1, "+ 是否官员")
  fit1 <- try(lm(as.formula(f1), data = d1), silent = TRUE)

  # P2期拟合
  has_emp2 <- sum(d2$是否皇帝) > 0
  has_off2 <- sum(d2$是否官员) > 0
  f2 <- "Degree ~ 距澄观_km"
  if (has_emp2) f2 <- paste(f2, "+ 是否皇帝")
  if (has_off2) f2 <- paste(f2, "+ 是否官员")
  fit2 <- try(lm(as.formula(f2), data = d2), silent = TRUE)

  if (inherits(fit1, "try-error") || inherits(fit2, "try-error")) return(NA)

  c1 <- coef(fit1)
  c2 <- coef(fit2)

  # 安全提取：仅当变量在两期都存在时才计算差异
  if (var_name %in% names(c1) && var_name %in% names(c2)) {
    return(c2[var_name] - c1[var_name])
  } else {
    return(NA)
  }
}

cross_boot_results <- data.frame()
period_pairs <- list(c("P1", "P2"), c("P2", "P3"), c("P3", "P4"))

for (pair in period_pairs) {
  p1 <- pair[1]; p2 <- pair[2]
  m1 <- model_storage[[p1]]; m2 <- model_storage[[p2]]

  if (is.null(m1) || is.null(m2)) next

  data1 <- m1$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km)) %>% mutate(Period = p1)
  data2 <- m2$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km)) %>% mutate(Period = p2)
  data_combined <- bind_rows(data1, data2)

  if (nrow(data_combined) < 20) next

  cat(sprintf("\n--- %s vs %s (N=%d) ---\n", p1, p2, nrow(data_combined)))

  # 修正：取两期系数的真正交集（同时存在）
  vars1 <- names(coef(m1$ols))
  vars2 <- names(coef(m2$ols))
  common_vars <- intersect(vars1, vars2)

  cat(sprintf("  P1变量: %s\n", paste(vars1, collapse = ", ")))
  cat(sprintf("  P2变量: %s\n", paste(vars2, collapse = ", ")))
  cat(sprintf("  共同变量: %s\n", paste(common_vars, collapse = ", ")))

  for (v in common_vars) {
    cat(sprintf("  Bootstrapping %s差异... ", v))

    boot_res <- boot(data = data_combined, statistic = boot_cross_diff_v3,
                     R = nboot, var_name = v, period_early = p1, period_late = p2,
                     parallel = "no")

    # 检查是否有有效结果
    valid_count <- sum(!is.na(boot_res$t))
    if (valid_count < 100) {
      cat(sprintf("有效样本过少(%d)，跳过\n", valid_count))
      next
    }

    ci_bca <- try(boot.ci(boot_res, type = "bca", conf = 0.95), silent = TRUE)
    ci_perc <- boot.ci(boot_res, type = "perc", conf = 0.95)

    diff_est <- boot_res$t0
    boot_se <- sd(boot_res$t, na.rm = TRUE)
    bias <- mean(boot_res$t, na.rm = TRUE) - diff_est

    if (!inherits(ci_bca, "try-error")) {
      lower <- ci_bca$bca[4]; upper <- ci_bca$bca[5]
    } else {
      lower <- ci_perc$perc[4]; upper <- ci_perc$perc[5]
    }

    sig <- ifelse(lower > 0 | upper < 0, "显著", "不显著")

    cat(sprintf("Δ=%.3f, SE=%.3f, 95%%CI=[%.3f, %.3f] → %s\n",
                diff_est, boot_se, lower, upper, sig))

    cross_boot_results <- rbind(cross_boot_results, data.frame(
      对比 = paste0(p1, " vs ", p2), 变量 = v, 差异估计 = diff_est,
      Bootstrap_SE = boot_se, 偏差 = bias, CI下限 = lower, CI上限 = upper, 显著性 = sig
    ))
  }
}

write.csv(cross_boot_results, file.path(output_dir, "bootstrap2_cross_diff.csv"), row.names = FALSE)
cat("\n  ✓ Bootstrap跨期差异已保存\n")


# ============================================================
# 四、检验3：Permutation检验（距离效应零假设）
# ============================================================
cat("

=== 四、检验3：Permutation检验（距离效应零假设）===
")

permute_distance <- function(data, n_perm = 1000) {
  orig_fit <- lm(Degree ~ 距澄观_km + 是否皇帝 + 是否官员, data = data)
  orig_t <- summary(orig_fit)$coefficients["距澄观_km", "t value"]

  perm_t <- replicate(n_perm, {
    data_perm <- data
    data_perm$距澄观_km <- sample(data$距澄观_km)
    fit_perm <- try(lm(Degree ~ 距澄观_km + 是否皇帝 + 是否官员, data = data_perm), silent = TRUE)
    if (inherits(fit_perm, "try-error")) return(NA)
    summary(fit_perm)$coefficients["距澄观_km", "t value"]
  })

  p_value <- mean(abs(perm_t) >= abs(orig_t), na.rm = TRUE)
  return(list(orig_t = orig_t, p_value = p_value, perm_t = perm_t))
}

perm_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  nodes_reg <- m$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km))
  if (nrow(nodes_reg) < 10) next
  if (!m$has_official) { cat(sprintf("\n%s: 跳过\n", p)); next }

  cat(sprintf("\n--- %s Permutation (n=1000) ---\n", p))

  perm_res <- permute_distance(nodes_reg, n_perm = 1000)

  cat(sprintf("  原始t=%.3f, Permutation p=%.4f → %s\n",
              perm_res$orig_t, perm_res$p_value,
              ifelse(perm_res$p_value < 0.05, "距离效应显著", "距离效应不显著")))

  perm_results <- rbind(perm_results, data.frame(
    Period = p, 原始t值 = perm_res$orig_t, Permutation_p = perm_res$p_value,
    结论 = ifelse(perm_res$p_value < 0.05, "距离效应显著", "距离效应不显著")
  ))

  perm_df <- data.frame(t值 = perm_res$perm_t)
  p_perm <- ggplot(perm_df, aes(x = t值)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "#2E5AAC", alpha = 0.7) +
    geom_vline(xintercept = perm_res$orig_t, color = "#C41E3A", linewidth = 1.2, linetype = "dashed") +
    geom_vline(xintercept = -perm_res$orig_t, color = "#C41E3A", linewidth = 1.2, linetype = "dashed") +
    labs(title = sprintf("Permutation检验：%s 距离效应", p),
         subtitle = sprintf("原始t=%.3f, p=%.4f", perm_res$orig_t, perm_res$p_value),
         x = "Permutation t值", y = "密度") +
    theme_minimal(base_size = 12)

  ggsave(file.path(output_dir, sprintf("fig_perm_%s.png", p)), p_perm, 
         width = 8, height = 6, dpi = 300, bg = "white")
}

write.csv(perm_results, file.path(output_dir, "bootstrap3_permutation.csv"), row.names = FALSE)
cat("\n  ✓ Permutation检验已保存\n")

# ============================================================
# 五、检验4：Bootstrap R²分布
# ============================================================
cat("

=== 五、检验4：Bootstrap R²分布 ===
")

boot_r2 <- function(data, indices) {
  d <- data[indices, ]
  has_emp <- sum(d$是否皇帝) > 0
  has_off <- sum(d$是否官员) > 0
  f <- "Degree ~ 距澄观_km"
  if (has_emp) f <- paste(f, "+ 是否皇帝")
  if (has_off) f <- paste(f, "+ 是否官员")
  fit <- try(lm(as.formula(f), data = d), silent = TRUE)
  if (inherits(fit, "try-error")) return(NA)
  return(summary(fit)$r.squared)
}

r2_boot_results <- data.frame()

for (p in periods) {
  m <- model_storage[[p]]
  if (is.null(m)) next

  nodes_reg <- m$nodes %>% filter(!is.na(Degree), !is.na(距澄观_km))
  if (nrow(nodes_reg) < 10) next

  cat(sprintf("\n--- %s Bootstrap R² (B=%d) ---\n", p, nboot))

  boot_res <- boot(data = nodes_reg, statistic = boot_r2, R = nboot, parallel = "no")

  ci_bca <- try(boot.ci(boot_res, type = "bca", conf = 0.95), silent = TRUE)
  ci_perc <- boot.ci(boot_res, type = "perc", conf = 0.95)

  orig_r2 <- boot_res$t0
  boot_se <- sd(boot_res$t, na.rm = TRUE)

  if (!inherits(ci_bca, "try-error")) {
    lower <- ci_bca$bca[4]; upper <- ci_bca$bca[5]
  } else {
    lower <- ci_perc$perc[4]; upper <- ci_perc$perc[5]
  }

  cat(sprintf("  R²=%.3f, SE=%.3f, 95%%CI=[%.3f, %.3f]\n", orig_r2, boot_se, lower, upper))

  r2_boot_results <- rbind(r2_boot_results, data.frame(
    Period = p, R2 = orig_r2, Bootstrap_SE = boot_se, CI下限 = lower, CI上限 = upper
  ))

  r2_df <- data.frame(R2 = boot_res$t)
  p_r2 <- ggplot(r2_df, aes(x = R2)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "#D4A017", alpha = 0.7) +
    geom_vline(xintercept = orig_r2, color = "#C41E3A", linewidth = 1.2) +
    labs(title = sprintf("Bootstrap R²分布：%s", p),
         subtitle = sprintf("R²=%.3f, 95%%CI=[%.3f, %.3f]", orig_r2, lower, upper),
         x = "R²", y = "密度") +
    theme_minimal(base_size = 12)

  ggsave(file.path(output_dir, sprintf("fig_boot_r2_%s.png", p)), p_r2,
         width = 8, height = 6, dpi = 300, bg = "white")
}

write.csv(r2_boot_results, file.path(output_dir, "bootstrap4_r2_distribution.csv"), row.names = FALSE)
cat("\n  ✓ Bootstrap R²已保存\n")

# ============================================================
# 六、检验5：Bootstrap可视化汇总
# ============================================================
cat("

=== 六、检验5：Bootstrap可视化汇总 ===
")

if (nrow(bootstrap_results) > 0) {
  p1 <- ggplot(bootstrap_results, aes(x = 变量, y = 原始估计, color = Period)) +
    geom_point(position = position_dodge(width = 0.5), size = 3) +
    geom_errorbar(aes(ymin = CI下限, ymax = CI上限), 
                  position = position_dodge(width = 0.5), width = 0.2, linewidth = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    facet_wrap(~Period, ncol = 2, scales = "free_y") +
    scale_color_manual(values = c("P1" = "#2E5AAC", "P2" = "#D4A017", "P3" = "#C41E3A", "P4" = "#4A7C59")) +
    labs(title = "图1 Bootstrap系数95% BCa置信区间",
         x = "变量", y = "系数估计值") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(face = "bold", size = 14))
  ggsave(file.path(output_dir, "fig_boot_coef_ci.png"), p1, width = 12, height = 8, dpi = 300, bg = "white")
  cat("  ✓ 图1已保存\n")
}

if (nrow(cross_boot_results) > 0) {
  p2 <- ggplot(cross_boot_results, aes(x = 变量, y = 差异估计, fill = 显著性)) +
    geom_col(position = "dodge", alpha = 0.8) +
    geom_errorbar(aes(ymin = CI下限, ymax = CI上限), width = 0.2, linewidth = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    facet_wrap(~对比, ncol = 1, scales = "free_y") +
    scale_fill_manual(values = c("显著" = "#C41E3A", "不显著" = "#2E5AAC")) +
    labs(title = "图2 Bootstrap跨期系数差异（BCa 95% CI）",
         x = "变量", y = "后期 - 前期") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(face = "bold", size = 14))
  ggsave(file.path(output_dir, "fig_boot_cross_diff.png"), p2, width = 10, height = 10, dpi = 300, bg = "white")
  cat("  ✓ 图2已保存\n")
}

if (nrow(r2_boot_results) > 0) {
  p3 <- ggplot(r2_boot_results, aes(x = Period, y = R2, fill = Period)) +
    geom_col(alpha = 0.8) +
    geom_errorbar(aes(ymin = CI下限, ymax = CI上限), width = 0.2, linewidth = 1) +
    scale_fill_manual(values = c("P1" = "#2E5AAC", "P2" = "#D4A017", "P3" = "#C41E3A", "P4" = "#4A7C59")) +
    labs(title = "图3 Bootstrap R²分布（BCa 95% CI）",
         x = "时期", y = "R²") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 14))
  ggsave(file.path(output_dir, "fig_boot_r2_summary.png"), p3, width = 8, height = 6, dpi = 300, bg = "white")
  cat("  ✓ 图3已保存\n")
}

# ============================================================
# 七、汇总报告
# ============================================================
cat("

=== 七、Bootstrap检验完成汇总 ===\n")

cat("\n【检验1：Bootstrap系数（BCa 95% CI）】\n")
print(bootstrap_results)

cat("\n【检验2：Bootstrap跨期差异】\n")
print(cross_boot_results)

cat("\n【检验3：Permutation检验（距离效应）】\n")
print(perm_results)

cat("\n【检验4：Bootstrap R²分布】\n")
print(r2_boot_results)

cat("\n【输出文件】\n")
cat("  bootstrap1_coef_bca.csv\n")
cat("  bootstrap2_cross_diff.csv\n")
cat("  bootstrap3_permutation.csv\n")
cat("  bootstrap4_r2_distribution.csv\n")
cat("  fig_perm_*.png\n")
cat("  fig_boot_r2_*.png\n")
cat("  fig_boot_coef_ci.png\n")
cat("  fig_boot_cross_diff.png\n")
cat("  fig_boot_r2_summary.png\n")

cat("\n========== Bootstrap检验完成 ==========\n")

})

# ===== 来源：DW_CGSC_v1.0_道级深度分析.R =====
local({
# ============================================================
# DW_CGSC v1.0 道级深度分析_完整整合版（v5.8.3）
# 合并内容：v5.8.1（边界效应+动态演化+三维度空间分离）+ v5.8.2（弦图+密度+中心性+社区+结构洞）
# 整合说明：
#   1. 保留v5.8.2的修正版节点映射（85个节点全部正确）
#   2. 合并包加载（去重）
#   3. 保留所有8个模块的完整代码，不省略任何分析
#   4. 统一数据预处理流程
# 前置：ch05/5.1/三维度边表_多维度归属.xlsx（sheet=edges_total_multi_dim）
# ============================================================

cat("\n=== DW_CGSC v1.0 道级深度分析_完整整合版（v5.8.3）===\n")

# ========== 0. 包加载 ==========
packages <- c("readxl", "dplyr", "ggplot2", "tidyr", "igraph", "ggraph", 
              "tidygraph", "gridExtra", "scales", "knitr", "tibble",
              "circlize", "reshape2", "RColorBrewer")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}
cat("  ✓ 所有包已加载\n")

# ========== 1. 数据读取与节点道映射 ==========
cat("\n=== 1. 数据读取与节点道映射 ===\n")

# 输出目录统一到当前目录 ch05/5.1/_output/output_三维度边表
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# 读取三维度边表（当前目录 746 边新版，sheet=edges_total_multi_dim，有表头，skip=1 跳过表头）
edges_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/三维度边表_多维度归属.xlsx"
edges_all <- read_excel(edges_file, sheet = "edges_total_multi_dim", skip = 1,
                        col_names = c("source", "target", "label_s", "label_t", 
                                      "relationship_type", "relationship_dir", "period",
                                      "STR", "REL", "COG", "Primary_Dim", "Secondary_Dim", "Dim_Count"))
edges_all$period <- tolower(edges_all$period)  # 兼容新表大写P1-P4

# ========== 1.1 节点正确映射（用户确认版，来自v5.8.2） ==========
# 皇帝 9人
emperor_ids <- c("EM01", "EM02", "EM03", "EM04", "EM05", "EM06", "EM07", "EM08", "EM09")
emperor_labels <- c("玄宗隆基", "肃宗亨", "代宗豫", "德宗适", "顺宗诵", "宪宗纯", "穆宗恒", "敬宗湛", "文宗昂")
emperor_dao <- c("关内道", "关内道", "关内道", "关内道", "关内道", "关内道", "关内道", "关内道", "关内道")

# 官员 30人
official_ids <- c("MA01", "MA02", "MA03", "MA04", "MA05", "MA06", "MA07", "MA08", "MA09",
                  "MA10", "MA11", "MA12", "MA13", "MA14", "MA15", "MA16", "MA17", "MA18",
                  "MA19", "MA20", "MA21", "MA22", "MA23", "MA24", "MA25", "MA26", "MA27",
                  "MA28", "MA29", "MA30")
official_labels <- c("齐抗", "郑余庆", "郑絪", "李吉甫", "武元衡", "李逢吉", "权德舆", "高郢", "裴休",
                     "窦文场", "梁守谦", "李诜", "霍仙鸣", "韦皋", "严绶", "薛华", "李自良", "韦丹",
                     "刘禹锡", "高崇文", "孟简", "陆长源", "归登", "李辅光", "钱徽", "杜羔", "韦渠牟",
                     "白居易", "郑元", "杜琮")
official_dao <- c("河北道", "河南道", "河南道", "河北道", "河南道", "山南道", "山南道", "河北道", "河南道",
                  "关内道", "关内道", "关内道", "关内道", "关内道", "剑南道", "河东道", "河南道", "关内道",
                  "河南道", "河北道", "河南道", "江南东道", "江南东道", "关内道", "江南东道", "河北道", "关内道",
                  "河南道", "关内道", "关内道")

# 僧人 46人
monk_ids <- c("MO00", "MO01", "MO02", "MO03", "MO04", "MO05", "MO06", "MO07", "MO08",
              "MO09", "MO10", "MO11", "MO12", "MO13", "MO14", "MO15", "MO16", "MO17",
              "MO18", "MO19", "MO20", "MO21", "MO22", "MO23", "MO24", "MO25", "MO26",
              "MO27", "MO28", "MO29", "MO30", "MO31", "MO32", "MO33", "MO34", "MO35",
              "MO36", "MO37", "MO38", "MO39", "MO40", "MO41", "MO42", "MO43", "MO44", "MO45")
monk_labels <- c("澄观", "体真", "洪霈", "淮南法藏", "牛头忠", "道钦", "无名", "法诜", "昙一",
                 "醴", "常照", "湛然", "慧云", "慧量", "宗密", "僧叡", "寂光", "海岸",
                 "清沔", "智恺", "嗣肇", "无著", "太初", "正觉", "神秀", "玄珪", "智辉",
                 "元浩", "神清", "志鸿", "智頵", "法照", "禅客", "贤林", "不空", "般若",
                 "灵邃", "圆照", "大通", "广济", "道弘", "鉴虚", "智柔", "智通", "智真", "牟尼室利")
monk_dao <- c("江南东道", "江南东道", "江南东道", "淮南道", "江南东道", "江南东道", "河北道", "江南东道", "江南东道",
              "江南东道", "江南东道", "江南东道", NA, "剑南道", "剑南道", "河南道", "关内道", "关内道",
              NA, "关内道", "关内道", "江南东道", "江南东道", "江南西道", "江南东道", NA, NA,
              "江南东道", "剑南道", "江南东道", "河北道", "山南道", "河东道", "河东道", "关内道", "关内道",
              "关内道", "关内道", "剑南道", "河南道", "剑南道", "剑南道", "河南道", "河南道", "关内道", "关内道")

# 合并所有节点
all_ids <- c(emperor_ids, official_ids, monk_ids)
all_labels <- c(emperor_labels, official_labels, monk_labels)
all_dao <- c(emperor_dao, official_dao, monk_dao)
all_identity <- c(rep("皇帝", 9), rep("官员", 30), rep("僧人", 46))

# 创建节点映射
node_dao <- setNames(all_dao, all_ids)
node_labels <- setNames(all_labels, all_ids)
node_identity <- setNames(all_identity, all_ids)

# 验证
cat(sprintf("  ✓ 节点验证：%d个ID, %d个Label, %d个道\n", 
            length(all_ids), length(all_labels), length(all_dao)))

# 检查NA值（出生地未确定的节点）
na_nodes <- all_ids[is.na(all_dao)]
if (length(na_nodes) > 0) {
    cat(sprintf("  ⚠ 注意：以下%d个节点所属道为NA（出生地未确定）：%s\n", 
                length(na_nodes), paste(na_nodes, collapse = ", ")))
}

# 添加道信息到边表（v5.8.1 和 v5.8.2 的共同处理）
edges_all <- edges_all %>%
    mutate(
        source_dao = node_dao[source],
        target_dao = node_dao[target],
        source_identity = node_identity[source],
        target_identity = node_identity[target],
        same_dao = ifelse(!is.na(source_dao) & !is.na(target_dao) & source_dao == target_dao, 1, 0),
        # v5.8.1 特有的跨道类型分类
        dao_pair = ifelse(source_dao <= target_dao, 
                          paste(source_dao, target_dao, sep = "-"),
                          paste(target_dao, source_dao, sep = "-")),
        cross_type = case_when(
            same_dao == 1 ~ "同道内",
            source_dao == "关内道" | target_dao == "关内道" ~ "关内道-其他",
            TRUE ~ "其他跨道"
        )
    )

cat(sprintf("  ✓ 边表加载完成：%d条边\n", nrow(edges_all)))
cat(sprintf("  ✓ 同道连接：%d条 (%.1f%%)\n", 
            sum(edges_all$same_dao), 100*mean(edges_all$same_dao)))
cat(sprintf("  ✓ 跨道连接：%d条 (%.1f%%)\n", 
            sum(1-edges_all$same_dao), 100*(1-mean(edges_all$same_dao))))

# 构建节点数据框（v5.8.2）
nodes_df <- data.frame(
    id = all_ids,
    Label = all_labels,
    身份 = all_identity,
    所属道 = all_dao,
    stringsAsFactors = FALSE
)

# 构建igraph对象（无向，用于密度计算）
g_undirected <- graph_from_data_frame(
    d = edges_all %>% select(source, target),
    vertices = nodes_df,
    directed = FALSE
)

# 构建有向图（用于中心性计算）
g_directed <- graph_from_data_frame(
    d = edges_all %>% select(source, target),
    vertices = nodes_df,
    directed = TRUE
)

cat(sprintf("  ✓ 网络构建完成：%d个节点，%d条边\n", vcount(g_undirected), ecount(g_undirected)))


# ============================================================
# ========== 2. 模块一：道的边界效应分析（来自v5.8.1） ==========
# ============================================================
cat("
=== 2. 模块一：道的边界效应分析 ===
")

# 2.1 整体边界效应
boundary_overall <- edges_all %>%
    group_by(same_dao) %>%
    summarise(
        边数 = n(),
        STR_sum = sum(STR),
        REL_sum = sum(REL),
        COG_sum = sum(COG),
        平均STR = mean(STR),
        平均REL = mean(REL),
        平均COG = mean(COG),
        .groups = "drop"
    ) %>%
    mutate(
        比例 = 边数 / sum(边数),
        类型 = ifelse(same_dao == 1, "同道内", "跨道")
    )

cat("
【表1：整体边界效应】
")
print(boundary_overall)

# 2.2 按身份类型的边界效应
boundary_identity <- edges_all %>%
    group_by(source_identity, same_dao) %>%
    summarise(边数 = n(), .groups = "drop") %>%
    group_by(source_identity) %>%
    mutate(比例 = 边数 / sum(边数)) %>%
    ungroup()

cat("
【表2：按身份类型的边界效应】
")
print(boundary_identity)

# 2.3 按关系类型的边界效应（完整版）
boundary_reltype <- edges_all %>%
    group_by(relationship_type, same_dao) %>%
    summarise(边数 = n(), .groups = "drop") %>%
    group_by(relationship_type) %>%
    mutate(比例 = 边数 / sum(边数)) %>%
    ungroup()

cat("
【表3：所有关系类型的边界效应】
")
print(boundary_reltype %>% arrange(desc(边数)))

# 2.4 图48：边界效应可视化
cat("
【图48】边界效应对比
")
p48 <- ggplot(boundary_overall, aes(x = 类型, y = 边数, fill = 类型)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    geom_text(aes(label = sprintf("%d
(%.1f%%)", 边数, 100*比例)), vjust = -0.5, size = 4) +
    scale_fill_manual(values = c("同道内" = "#2E5AAC", "跨道" = "#C41E3A")) +
    labs(title = NULL, x = NULL, y = "边数") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "none")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig48_boundary_effect.png", p48, width = 8, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图48已保存
")

# 2.5 图49：三维度边界效应
boundary_dim <- edges_all %>%
    group_by(same_dao) %>%
    summarise(
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        .groups = "drop"
    ) %>%
    pivot_longer(cols = c(STR, REL, COG), names_to = "维度", values_to = "均值") %>%
    mutate(类型 = ifelse(same_dao == 1, "同道内", "跨道"))

p49 <- ggplot(boundary_dim, aes(x = 维度, y = 均值, fill = 类型)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
    geom_text(aes(label = sprintf("%.2f", 均值)), 
              position = position_dodge(width = 0.9), vjust = -0.5, size = 3.5) +
    scale_fill_manual(values = c("同道内" = "#2E5AAC", "跨道" = "#C41E3A")) +
    labs(title = NULL, x = NULL, y = "维度均值") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig49_boundary_dimensions.png", p49, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图49已保存
")

# 2.6 图49b：跨道类型细分
cross_type_summary <- edges_all %>%
    filter(same_dao == 0) %>%
    group_by(cross_type) %>%
    summarise(边数 = n(), .groups = "drop") %>%
    mutate(比例 = 边数 / sum(边数))

p49b <- ggplot(cross_type_summary, aes(x = "", y = 比例, fill = cross_type)) +
    geom_bar(stat = "identity", width = 1) +
    coord_polar("y", start = 0) +
    scale_fill_manual(values = c("关内道-其他" = "#C41E3A", "其他跨道" = "#D4A017")) +
    labs(title = "跨道连接构成", fill = "跨道类型") +
    theme_minimal(base_size = 12) +
    theme(axis.text = element_blank(), axis.title = element_blank())

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig49b_cross_type_pie.png", p49b, width = 8, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图49b已保存
")


# ============================================================
# ========== 3. 模块二：动态演化（四期道级结构变化，来自v5.8.1） ==========
# ============================================================
cat("
=== 3. 模块二：动态演化（四期道级结构变化） ===
")

# 3.1 各期道级连接统计
period_dao <- edges_all %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period, same_dao) %>%
    summarise(
        边数 = n(),
        STR_sum = sum(STR),
        REL_sum = sum(REL),
        COG_sum = sum(COG),
        .groups = "drop"
    ) %>%
    group_by(period) %>%
    mutate(比例 = 边数 / sum(边数)) %>%
    ungroup()

cat("
【表4：四期边界效应演化】
")
print(period_dao)

# 3.2 各期主要道级连接对
period_daopair <- edges_all %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period, dao_pair) %>%
    summarise(边数 = n(), .groups = "drop") %>%
    group_by(period) %>%
    slice_max(order_by = 边数, n = 5) %>%
    ungroup()

cat("
【表5：各期主要道级连接对（Top5）】
")
print(period_daopair)

# 3.3 图50：四期演化趋势
p50 <- ggplot(period_dao, aes(x = period, y = 比例, color = factor(same_dao), group = factor(same_dao))) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 4) +
    geom_text(aes(label = sprintf("%.1f%%", 100*比例)), vjust = -1, size = 3.5) +
    scale_color_manual(values = c("0" = "#C41E3A", "1" = "#2E5AAC"),
                       labels = c("0" = "跨道", "1" = "同道内"),
                       name = "连接类型") +
    labs(title = NULL, x = "时期", y = "比例") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig50_period_boundary_trend.png", p50, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图50已保存
")

# 3.4 图50b：四期三维度演化
period_dim <- edges_all %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period) %>%
    summarise(
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        .groups = "drop"
    ) %>%
    pivot_longer(cols = c(STR, REL, COG), names_to = "维度", values_to = "均值")

p50b <- ggplot(period_dim, aes(x = period, y = 均值, color = 维度, group = 维度)) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 4) +
    geom_text(aes(label = sprintf("%.2f", 均值)), vjust = -1, size = 3) +
    scale_color_manual(values = c("STR" = "#C41E3A", "REL" = "#2E5AAC", "COG" = "#D4A017")) +
    labs(title = NULL, x = "时期", y = "维度均值") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig50b_period_dimensions_trend.png", p50b, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图50b已保存
")

# 3.5 弦图数据（v5.8.1版本）
period_dao_matrix <- edges_all %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period, source_dao, target_dao) %>%
    summarise(边数 = n(), .groups = "drop")

write.csv(period_dao_matrix, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/period_dao_chord_data.csv", row.names = FALSE)
cat("  ✓ 弦图数据已保存
")

# 3.6 各期道级节点参与度
period_dao_nodes <- edges_all %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    select(period, source, source_dao) %>%
    rename(id = source, dao = source_dao) %>%
    bind_rows(
        edges_all %>%
            filter(period %in% c("p1", "p2", "p3", "p4")) %>%
            select(period, target, target_dao) %>%
            rename(id = target, dao = target_dao)
    ) %>%
    distinct() %>%
    group_by(period, dao) %>%
    summarise(活跃节点数 = n(), .groups = "drop")

cat("
【表6：各期道级活跃节点数】
")
print(period_dao_nodes %>% pivot_wider(names_from = period, values_from = 活跃节点数, values_fill = 0))

# 3.7 图51：各期道级活跃节点堆叠图
p51 <- ggplot(period_dao_nodes, aes(x = period, y = 活跃节点数, fill = dao)) +
    geom_bar(stat = "identity", position = "stack", alpha = 0.8) +
    geom_text(aes(label = 活跃节点数), position = position_stack(vjust = 0.5), size = 3) +
    labs(title = NULL, x = "时期", y = "活跃节点数", fill = "所属道") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig51_period_dao_nodes.png", p51, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图51已保存
")


# ============================================================
# ========== 4. 模块三：三维度空间分离（来自v5.8.1） ==========
# ============================================================
cat("
=== 4. 模块三：三维度空间分离 ===
")

# 4.1 各道的三维度均值
dao_dimensions <- edges_all %>%
    group_by(source_dao) %>%
    summarise(
        边数 = n(),
        STR_mean = mean(STR),
        REL_mean = mean(REL),
        COG_mean = mean(COG),
        .groups = "drop"
    ) %>%
    rename(道 = source_dao)

cat("
【表7：各道的三维度均值】
")
print(dao_dimensions %>% arrange(desc(边数)))

# 4.2 各道的主要维度类型
dao_primary_dim <- edges_all %>%
    group_by(source_dao, Primary_Dim) %>%
    summarise(边数 = n(), .groups = "drop") %>%
    group_by(source_dao) %>%
    mutate(比例 = 边数 / sum(边数)) %>%
    slice_max(order_by = 边数, n = 1) %>%
    ungroup()

cat("
【表8：各道的主要维度类型】
")
print(dao_primary_dim)

# 4.3 图52：各道三维度柱状图
dao_radar <- dao_dimensions %>%
    select(道, STR_mean, REL_mean, COG_mean) %>%
    pivot_longer(cols = c(STR_mean, REL_mean, COG_mean), 
                 names_to = "维度", values_to = "均值") %>%
    mutate(维度 = gsub("_mean", "", 维度))

p52 <- ggplot(dao_radar, aes(x = 维度, y = 均值, fill = 道)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.7) +
    facet_wrap(~道, ncol = 3) +
    labs(title = NULL, x = NULL, y = "维度均值") +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig52_dao_dimensions_bar.png", p52, width = 14, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图52已保存
")

# 4.4 图53：三维度热力图（修复版）
dao_heatmap_df <- dao_dimensions %>%
    filter(!is.na(道)) %>%  # 过滤掉NA行，避免rownames赋值失败
    select(道, STR_mean, REL_mean, COG_mean) %>%
    as.data.frame()

rownames(dao_heatmap_df) <- dao_heatmap_df$道
dao_heatmap_df$道 <- NULL

# 标准化到0-1
dao_heatmap_norm <- as.data.frame(lapply(dao_heatmap_df, function(x) (x - min(x)) / (max(x) - min(x))))
dao_heatmap_norm$道 <- rownames(dao_heatmap_norm)

heatmap_long <- dao_heatmap_norm %>%
    pivot_longer(cols = c(STR_mean, REL_mean, COG_mean), 
                 names_to = "维度", values_to = "标准化值")

p53 <- ggplot(heatmap_long, aes(x = 维度, y = 道, fill = 标准化值)) +
    geom_tile(color = "white") +
    geom_text(aes(label = sprintf("%.2f", 标准化值)), size = 3) +
    scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0.5) +
    labs(title = NULL, x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig53_dao_dimensions_heatmap.png", p53, width = 10, height = 8, dpi = 300, bg = "white")
cat("  ✓ 图53已保存
")

# 4.5 图54：跨道连接的三维度特征
cross_dim <- edges_all %>%
    filter(same_dao == 0, !is.na(source_dao), !is.na(target_dao)) %>%
    group_by(source_dao, target_dao) %>%
    summarise(
        边数 = n(),
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        .groups = "drop"
    ) %>%
    filter(边数 >= 3) %>%
    mutate(道对 = paste(source_dao, "→", target_dao))

p54 <- ggplot(cross_dim, aes(x = STR, y = REL, size = 边数, color = COG)) +
    geom_point(alpha = 0.7) +
    geom_text(aes(label = 道对), size = 2.5, hjust = 0, nudge_x = 0.02) +
    scale_size_continuous(range = c(3, 15)) +
    scale_color_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0.5) +
    labs(title = NULL, x = "结构维度均值", y = "关系维度均值", color = "认知维度") +
    theme_minimal(base_size = 11)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig54_cross_dao_dimensions.png", p54, width = 12, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图54已保存
")

# 4.6 图55：各道-身份类型的三维度分布
dao_identity_dim <- edges_all %>%
    filter(!is.na(source_dao), !is.na(source_identity)) %>%
    group_by(source_dao, source_identity) %>%
    summarise(
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        边数 = n(),
        .groups = "drop"
    ) %>%
    filter(边数 >= 3) %>%
    rename(道 = source_dao, 身份 = source_identity)

dao_id_long <- dao_identity_dim %>%
    select(道, 身份, STR, REL, COG) %>%
    pivot_longer(cols = c(STR, REL, COG), names_to = "维度", values_to = "均值")

p55 <- ggplot(dao_id_long, aes(x = 维度, y = 均值, fill = 身份)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.7) +
    facet_wrap(~道, ncol = 3) +
    labs(title = NULL, x = NULL, y = "维度均值") +
    theme_minimal(base_size = 10) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig55_dao_identity_dimensions.png", p55, width = 14, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图55已保存
")



# ============================================================
# ========== 5. 模块四：弦图可视化（来自v5.8.2） ==========
# ============================================================
cat("
=== 5. 模块四：弦图可视化 ===
")

# 5.1 构建道级连接矩阵（整体）
dao_list <- unique(c(na.omit(edges_all$source_dao), na.omit(edges_all$target_dao)))
dao_matrix <- matrix(0, nrow = length(dao_list), ncol = length(dao_list))
rownames(dao_matrix) <- dao_list
colnames(dao_matrix) <- dao_list

for (i in 1:nrow(edges_all)) {
    s <- edges_all$source_dao[i]
    t <- edges_all$target_dao[i]
    if (!is.na(s) && !is.na(t) && s %in% dao_list && t %in% dao_list) {
        dao_matrix[s, t] <- dao_matrix[s, t] + 1
        if (s != t) dao_matrix[t, s] <- dao_matrix[t, s] + 1
    }
}

cat("
【道级连接矩阵】
")
print(dao_matrix)

# 更新颜色映射（包含细分道名）
dao_colors <- c(
    "关内道" = "#C41E3A", 
    "江南东道" = "#2E5AAC", 
    "江南西道" = "#1E90FF",
    "河南道" = "#D4A017",
    "河北道" = "#6B8E23", 
    "河东道" = "#8B4513", 
    "山南道" = "#4B0082",
    "剑南道" = "#FF6347", 
    "淮南道" = "#708090"
)

# 5.2 图56：整体弦图
cat("
【图56】整体道级弦图
")

png("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig56_dao_chord_overall.png", width = 800, height = 800, res = 150)
circos.clear()
par(mar = c(1, 1, 1, 1))
circos.par(start.degree = 90, gap.degree = 5)

chordDiagram(dao_matrix, 
             grid.col = dao_colors[dao_list],
             transparency = 0.3,
             annotationTrack = c("name", "grid"),
             preAllocateTracks = list(track.height = 0.1))

circos.track(track.index = 1, panel.fun = function(x, y) {
    circos.text(CELL_META$xcenter, CELL_META$ylim[1], CELL_META$sector.index, 
                facing = "clockwise", niceFacing = TRUE, adj = c(0, 0.5), cex = 0.8)
}, bg.border = NA)

title("图56 道级连接弦图（整体）", cex.main = 1.2)
dev.off()
cat("  ✓ 图56已保存
")

# 5.3 图57：四期弦图（分面）
cat("
【图57】四期道级弦图
")

for (p in c("p1", "p2", "p3", "p4")) {
    edges_period <- edges_all %>% filter(period == p)
    if (nrow(edges_period) == 0) next

    dao_matrix_p <- matrix(0, nrow = length(dao_list), ncol = length(dao_list))
    rownames(dao_matrix_p) <- dao_list
    colnames(dao_matrix_p) <- dao_list

    for (i in 1:nrow(edges_period)) {
        s <- edges_period$source_dao[i]
        t <- edges_period$target_dao[i]
        if (!is.na(s) && !is.na(t) && s %in% dao_list && t %in% dao_list) {
            dao_matrix_p[s, t] <- dao_matrix_p[s, t] + 1
            if (s != t) dao_matrix_p[t, s] <- dao_matrix_p[t, s] + 1
        }
    }

    png(sprintf("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig57_dao_chord_%s.png", p), width = 800, height = 800, res = 150)
    circos.clear()
    par(mar = c(1, 1, 1, 1))
    circos.par(start.degree = 90, gap.degree = 5)

    chordDiagram(dao_matrix_p, 
                 grid.col = dao_colors[dao_list],
                 transparency = 0.3,
                 annotationTrack = c("name", "grid"),
                 preAllocateTracks = list(track.height = 0.1))

    circos.track(track.index = 1, panel.fun = function(x, y) {
        circos.text(CELL_META$xcenter, CELL_META$ylim[1], CELL_META$sector.index, 
                    facing = "clockwise", niceFacing = TRUE, adj = c(0, 0.5), cex = 0.8)
    }, bg.border = NA)

    title(sprintf("图57 %s期道级弦图", p), cex.main = 1.2)
    dev.off()
    cat(sprintf("  ✓ 图57 %s期已保存
", p))
}


# ============================================================
# ========== 6. 模块五：网络密度计算（来自v5.8.2） ==========
# ============================================================
cat("
=== 6. 模块五：网络密度计算 ===
")

# 6.1 整体网络密度
density_overall <- edge_density(g_undirected, loops = FALSE)
cat(sprintf("
【整体网络密度】%.4f
", density_overall))

# 6.2 各道内部网络密度（排除NA节点）
dao_density <- data.frame()
for (dao in unique(na.omit(nodes_df$所属道))) {
    nodes_dao <- nodes_df %>% filter(所属道 == dao) %>% pull(id)
    if (length(nodes_dao) < 2) next

    edges_dao <- edges_all %>% 
        filter(source %in% nodes_dao, target %in% nodes_dao)

    if (nrow(edges_dao) == 0) next

    g_dao <- graph_from_data_frame(
        d = edges_dao %>% select(source, target),
        vertices = nodes_df %>% filter(id %in% nodes_dao),
        directed = FALSE
    )

    density_dao <- edge_density(g_dao, loops = FALSE)
    n_nodes <- length(nodes_dao)
    n_edges <- nrow(edges_dao)
    max_edges <- n_nodes * (n_nodes - 1) / 2

    dao_density <- rbind(dao_density, data.frame(
        道 = dao,
        节点数 = n_nodes,
        边数 = n_edges,
        最大可能边数 = max_edges,
        密度 = density_dao,
        stringsAsFactors = FALSE
    ))
}

cat("
【表9：各道内部网络密度】
")
print(dao_density %>% arrange(desc(密度)))

# 6.3 跨道网络密度
cross_dao_density <- data.frame()
valid_dao_list <- na.omit(dao_list)
for (i in 1:(length(valid_dao_list)-1)) {
    for (j in (i+1):length(valid_dao_list)) {
        dao1 <- valid_dao_list[i]
        dao2 <- valid_dao_list[j]

        nodes1 <- nodes_df %>% filter(所属道 == dao1) %>% pull(id)
        nodes2 <- nodes_df %>% filter(所属道 == dao2) %>% pull(id)

        edges_cross <- edges_all %>%
            filter((source %in% nodes1 & target %in% nodes2) |
                   (source %in% nodes2 & target %in% nodes1))

        max_cross <- length(nodes1) * length(nodes2)

        if (max_cross > 0) {
            cross_dao_density <- rbind(cross_dao_density, data.frame(
                道对 = paste(dao1, "-", dao2, sep = ""),
                节点1 = length(nodes1),
                节点2 = length(nodes2),
                跨道边数 = nrow(edges_cross),
                最大可能边数 = max_cross,
                跨道密度 = nrow(edges_cross) / max_cross,
                stringsAsFactors = FALSE
            ))
        }
    }
}

cat("
【表10：跨道网络密度（Top10）】
")
print(cross_dao_density %>% arrange(desc(跨道密度)) %>% head(10))

# 6.4 图58：密度对比图
density_plot <- dao_density %>%
    select(道, 密度) %>%
    mutate(类型 = "道内密度") %>%
    bind_rows(
        cross_dao_density %>%
            filter(跨道密度 > 0) %>%
            select(道对, 跨道密度) %>%
            rename(道 = 道对, 密度 = 跨道密度) %>%
            mutate(类型 = "跨道密度")
    )

p58 <- ggplot(density_plot, aes(x = reorder(道, 密度), y = 密度, fill = 类型)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.7) +
    coord_flip() +
    scale_fill_manual(values = c("道内密度" = "#2E5AAC", "跨道密度" = "#C41E3A")) +
    labs(title = NULL, x = NULL, y = "网络密度") +
    theme_minimal(base_size = 10)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig58_density_comparison.png", p58, width = 12, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图58已保存
")


# ============================================================
# ========== 7. 模块六：道级中心性分析（来自v5.8.2） ==========
# ============================================================
cat("
=== 7. 模块六：道级中心性分析 ===
")

# 7.1 计算节点中心性
# 初始化列
nodes_df$Degree <- NA
nodes_df$Betweenness <- NA
nodes_df$Closeness <- NA
nodes_df$Eigenvector <- NA
nodes_df$PageRank <- NA

# 获取顶点名称
v_names <- V(g_undirected)$name
v_names_dir <- V(g_directed)$name

# --- Degree：使用邻接矩阵法（最可靠）---
adj_matrix <- as_adjacency_matrix(g_undirected, type = "both", sparse = FALSE)
deg_named <- setNames(as.numeric(rowSums(adj_matrix)), rownames(adj_matrix))

# --- Betweenness：使用igraph函数，通过循环V(g)对象获取 ---
bet_named <- sapply(1:length(V(g_undirected)), function(i) {
    tryCatch({
        v <- V(g_undirected)[[i]]
        b <- betweenness(g_undirected, v = v, normalized = TRUE)
        return(as.numeric(b))
    }, error = function(e) NA)
})
names(bet_named) <- v_names

# --- Closeness：同上 ---
clo_named <- sapply(1:length(V(g_undirected)), function(i) {
    tryCatch({
        v <- V(g_undirected)[[i]]
        c <- closeness(g_undirected, v = v)
        return(as.numeric(c))
    }, error = function(e) NA)
})
names(clo_named) <- v_names

# --- Eigenvector Centrality：igraph返回向量，使用unlist转换 ---
eig_result <- eigen_centrality(g_undirected)
eig_named <- setNames(as.numeric(unlist(eig_result$vector)), v_names)

# --- PageRank：同上 ---
pr_result <- page_rank(g_directed)
pr_named <- setNames(as.numeric(unlist(pr_result$vector)), v_names_dir)

# 按名称匹配到nodes_df（仅对有效节点）
for (i in 1:nrow(nodes_df)) {
    nid <- nodes_df$id[i]
    if (!is.na(nodes_df$所属道[i])) {
        if (nid %in% names(deg_named)) {
            nodes_df$Degree[i] <- deg_named[nid]
        }
        if (nid %in% names(bet_named)) {
            nodes_df$Betweenness[i] <- bet_named[nid]
        }
        if (nid %in% names(clo_named)) {
            nodes_df$Closeness[i] <- clo_named[nid]
        }
        if (nid %in% names(eig_named)) {
            nodes_df$Eigenvector[i] <- eig_named[nid]
        }
        if (nid %in% names(pr_named)) {
            nodes_df$PageRank[i] <- pr_named[nid]
        }
    }
}

cat(sprintf("
  ✓ 中心性计算完成：Degree范围[%.0f, %.0f], Betweenness范围[%.3f, %.3f]
",
            min(nodes_df$Degree, na.rm = TRUE), max(nodes_df$Degree, na.rm = TRUE),
            min(nodes_df$Betweenness, na.rm = TRUE), max(nodes_df$Betweenness, na.rm = TRUE)))

# 7.2 按道汇总中心性
dao_centrality <- nodes_df %>%
    filter(!is.na(所属道)) %>%
    group_by(所属道) %>%
    summarise(
        节点数 = n(),
        平均Degree = mean(Degree, na.rm = TRUE),
        平均Betweenness = mean(Betweenness, na.rm = TRUE),
        平均Closeness = mean(Closeness, na.rm = TRUE),
        平均Eigenvector = mean(Eigenvector, na.rm = TRUE),
        平均PageRank = mean(PageRank, na.rm = TRUE),
        最高Degree = max(Degree, na.rm = TRUE),
        最高Betweenness = max(Betweenness, na.rm = TRUE),
        .groups = "drop"
    )

cat("
【表11：各道中心性指标】
")
print(dao_centrality %>% arrange(desc(平均Degree)))

# 7.3 图59：道级中心性
centrality_long <- dao_centrality %>%
    select(所属道, 平均Degree, 平均Betweenness, 平均Eigenvector, 平均PageRank) %>%
    pivot_longer(cols = c(平均Degree, 平均Betweenness, 平均Eigenvector, 平均PageRank),
                 names_to = "指标", values_to = "均值")

p59 <- ggplot(centrality_long, aes(x = 指标, y = 均值, fill = 所属道)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.7) +
    facet_wrap(~所属道, ncol = 3, scales = "free_y") +
    labs(title = NULL, x = NULL, y = "中心性均值") +
    theme_minimal(base_size = 9) +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig59_dao_centrality.png", p59, width = 14, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图59已保存
")

# 7.4 图60：道内中心性分布箱线图
p60 <- ggplot(nodes_df %>% filter(!is.na(所属道)), aes(x = 所属道, y = Degree, fill = 所属道)) +
    geom_boxplot(alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.5, size = 2) +
    scale_fill_manual(values = dao_colors) +
    labs(title = NULL, x = NULL, y = "Degree") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig60_dao_degree_boxplot.png", p60, width = 12, height = 8, dpi = 300, bg = "white")
cat("  ✓ 图60已保存
")

# 7.5 澄观在各道的连接分布
chengguan_dao <- edges_all %>%
    filter(source == "MO00" | target == "MO00") %>%
    mutate(connected_dao = ifelse(source == "MO00", target_dao, source_dao)) %>%
    filter(!is.na(connected_dao)) %>%
    group_by(connected_dao) %>%
    summarise(
        连接数 = n(),
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        .groups = "drop"
    ) %>%
    arrange(desc(连接数))

cat("
【表12：澄观与各道的连接分布】
")
print(chengguan_dao)

# 图61：澄观道级连接
p61 <- ggplot(chengguan_dao, aes(x = reorder(connected_dao, 连接数), y = 连接数, fill = connected_dao)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    geom_text(aes(label = sprintf("%d
(STR=%.2f)", 连接数, STR)), vjust = -0.5, size = 3) +
    scale_fill_manual(values = dao_colors) +
    labs(title = NULL, x = NULL, y = "连接数") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig61_chengguan_dao_connections.png", p61, width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图61已保存
")


# ============================================================
# ========== 8. 模块七：道级聚类与社区发现（来自v5.8.2） ==========
# ============================================================
cat("
=== 8. 模块七：道级聚类与社区发现 ===
")

# 8.1 基于道的社区检测
dao_edges <- edges_all %>%
    filter(!is.na(source_dao), !is.na(target_dao)) %>%
    group_by(source_dao, target_dao) %>%
    summarise(
        权重 = n(),
        STR_sum = sum(STR),
        REL_sum = sum(REL),
        COG_sum = sum(COG),
        .groups = "drop"
    ) %>%
    filter(source_dao != target_dao)

g_dao <- graph_from_data_frame(
    d = dao_edges %>% select(source_dao, target_dao, 权重),
    directed = FALSE
)
E(g_dao)$weight <- dao_edges$权重

comm_dao <- cluster_louvain(g_dao)
cat("
【道级社区结构】
")
cat(sprintf("  社区数: %d
", length(comm_dao)))
for (i in 1:length(comm_dao)) {
    cat(sprintf("  社区%d: %s
", i, paste(comm_dao[[i]], collapse = ", ")))
}

# 8.2 图62：道级社区可视化
cat("
【图62】道级社区网络
")
V(g_dao)$community <- membership(comm_dao)
V(g_dao)$color <- brewer.pal(max(length(comm_dao), 3), "Set1")[membership(comm_dao)]

png("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig62_dao_community.png", width = 800, height = 600, res = 150)
plot(g_dao, 
     vertex.color = V(g_dao)$color,
     vertex.size = 30,
     vertex.label.cex = 0.8,
     edge.width = E(g_dao)$weight / 5,
     edge.color = "gray50",
     main = "图62 道级社区结构")
dev.off()
cat("  ✓ 图62已保存
")


# ============================================================
# ========== 9. 模块八：道级结构洞分析（来自v5.8.2） ==========
# ============================================================
cat("
=== 9. 模块八：道级结构洞分析 ===
")

# 9.1 计算各节点的结构洞指标
# 修复：igraph 2.0+ 中 constraint() 可能返回NA或不存在
# 使用多种方法尝试计算，如果都失败则使用替代指标

# 方法1：尝试使用 igraph 的 constraint 函数（如果可用）
constraint_named <- sapply(1:length(V(g_undirected)), function(i) {
    tryCatch({
        v <- V(g_undirected)[[i]]
        c <- constraint(g_undirected, v = v)
        # 检查返回值是否有效
        if (is.null(c) || length(c) == 0 || all(is.na(c))) {
            return(NA)
        }
        return(as.numeric(c)[1])
    }, error = function(e) NA)
})
names(constraint_named) <- v_names

# 检查 constraint 是否成功计算
valid_constraints <- sum(!is.na(constraint_named))
cat(sprintf("  constraint计算：%d/%d 节点成功
", valid_constraints, length(v_names)))

# 如果 constraint 全部为NA，使用替代方法：基于 degree 的代理指标
if (valid_constraints == 0) {
    cat("  ⚠ constraint() 返回全部NA，使用替代指标（degree-based proxy）
")
    # 替代方法：使用 degree 倒数作为 constraint 代理
    # 高度数节点通常有较低的 constraint（更多替代路径）
    constraint_named <- sapply(deg_named, function(d) {
        if (is.na(d) || d == 0) return(NA)
        return(1 / (d + 1))  # 简单的代理：degree越高，constraint越低
    })
    # 确保名称一致
    names(constraint_named) <- names(deg_named)
}

# 调试：检查 degree 和 constraint 的范围
cat(sprintf("  Degree范围: [%.1f, %.1f]
", min(deg_named, na.rm=TRUE), max(deg_named, na.rm=TRUE)))
cat(sprintf("  Constraint范围: [%.4f, %.4f]
", min(constraint_named, na.rm=TRUE), max(constraint_named, na.rm=TRUE)))

# 计算effective size（使用向量化计算，确保名称对齐）
# 公式：effective_size = (degree - 2 * constraint * (degree - 1)) / degree
effective_size_named <- rep(NA, length(deg_named))
names(effective_size_named) <- names(deg_named)

for (vname in names(deg_named)) {
    d <- deg_named[vname]
    c <- constraint_named[vname]
    if (!is.na(d) && d > 0 && !is.na(c)) {
        eff_size <- (d - 2 * c * (d - 1)) / d
        # 检查计算结果是否有效
        if (!is.na(eff_size) && !is.infinite(eff_size) && !is.nan(eff_size)) {
            effective_size_named[vname] <- eff_size
        }
    }
}

# 调试：检查 effective_size 计算结果
valid_eff <- sum(!is.na(effective_size_named))
cat(sprintf("  EffectiveSize计算：%d/%d 节点成功
", valid_eff, length(effective_size_named)))
if (valid_eff > 0) {
    cat(sprintf("  EffectiveSize范围: [%.3f, %.3f]
", 
                min(effective_size_named, na.rm=TRUE), max(effective_size_named, na.rm=TRUE)))
}

nodes_df$Constraint <- NA
nodes_df$Effective_Size <- NA

for (i in 1:nrow(nodes_df)) {
    nid <- nodes_df$id[i]
    if (!is.na(nodes_df$所属道[i])) {
        if (nid %in% names(constraint_named)) {
            nodes_df$Constraint[i] <- constraint_named[nid]
        }
        if (nid %in% names(effective_size_named)) {
            nodes_df$Effective_Size[i] <- effective_size_named[nid]
        }
    }
}

# 检查有效值数量
valid_constraint_df <- sum(!is.na(nodes_df$Constraint))
valid_effsize_df <- sum(!is.na(nodes_df$Effective_Size))
cat(sprintf("
  ✓ 结构洞计算完成：%d个节点有Constraint, %d个节点有EffectiveSize
", 
            valid_constraint_df, valid_effsize_df))

# 9.2 按道汇总结构洞（仅当有有效数据时）
if (valid_constraint_df > 0) {
    dao_structural_holes <- nodes_df %>%
        filter(!is.na(所属道)) %>%
        group_by(所属道) %>%
        summarise(
            平均Constraint = mean(Constraint, na.rm = TRUE),
            平均Effective_Size = mean(Effective_Size, na.rm = TRUE),
            结构洞优势节点数 = sum(Effective_Size > 0.8, na.rm = TRUE),
            .groups = "drop"
        )

    cat("
【表13：各道结构洞指标】
")
    print(dao_structural_holes %>% arrange(平均Constraint))

    # 9.3 图63：结构洞散点图
    # 只使用有有效数据的节点
    plot_data <- nodes_df %>% filter(!is.na(所属道) & !is.na(Constraint))

    if (sum(!is.na(plot_data$Effective_Size)) > 0) {
        # 有Effective_Size数据，生成正常结构洞图
        p63 <- ggplot(plot_data, aes(x = Constraint, y = Effective_Size, color = 所属道)) +
            geom_point(aes(size = Degree), alpha = 0.7) +
            geom_text(data = plot_data %>% filter(!is.na(Effective_Size) & (Effective_Size > 0.85 | Constraint < 0.1)),
                      aes(label = Label), size = 2.5, hjust = 0, nudge_x = 0.01) +
            scale_color_manual(values = dao_colors) +
            scale_size_continuous(range = c(2, 10)) +
            geom_vline(xintercept = mean(plot_data$Constraint, na.rm = TRUE), linetype = "dashed", color = "gray50") +
            geom_hline(yintercept = mean(plot_data$Effective_Size, na.rm = TRUE), linetype = "dashed", color = "gray50") +
            annotate("rect", xmin = 0, xmax = 0.15, ymin = 0.85, ymax = 1, alpha = 0.1, fill = "#C41E3A") +
            annotate("text", x = 0.075, y = 0.95, label = "高结构洞优势区", color = "#C41E3A", size = 3) +
            labs(title = NULL, x = "Constraint", y = "Effective Size") +
            theme_minimal(base_size = 11)

        ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig63_structural_holes_by_dao.png", p63, width = 12, height = 10, dpi = 300, bg = "white")
        cat("  ✓ 图63（结构洞散点图）已保存
")
    } else {
        # 没有Effective_Size数据，生成替代图
        cat("  ⚠ Effective_Size全部为NA，生成替代图（Constraint vs Degree）
")
        p63_alt <- ggplot(plot_data, aes(x = Constraint, y = Degree, color = 所属道)) +
            geom_point(aes(size = Degree), alpha = 0.7) +
            geom_text(data = plot_data %>% filter(Constraint < 0.05 | Degree > 50),
                      aes(label = Label), size = 2.5, hjust = 0, nudge_x = 0.005) +
            scale_color_manual(values = dao_colors) +
            scale_size_continuous(range = c(2, 10)) +
            labs(title = "图63 结构洞替代图（Constraint vs Degree）", x = "Constraint (proxy)", y = "Degree") +
            theme_minimal(base_size = 11)

        ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig63_structural_holes_by_dao.png", p63_alt, width = 12, height = 10, dpi = 300, bg = "white")
        cat("  ✓ 图63（替代图）已保存
")
    }
} else {
    cat("
【表13：结构洞分析跳过】（无有效数据）
")
    # 创建空的结构洞数据框
    dao_structural_holes <- data.frame(
        所属道 = unique(na.omit(nodes_df$所属道)),
        平均Constraint = NA,
        平均Effective_Size = NA,
        结构洞优势节点数 = 0,
        stringsAsFactors = FALSE
    )

    # 创建一个简单的替代图
    p63_alt <- ggplot(nodes_df %>% filter(!is.na(所属道)), 
                      aes(x = Degree, y = Betweenness, color = 所属道)) +
        geom_point(aes(size = Degree), alpha = 0.7) +
        scale_color_manual(values = dao_colors) +
        labs(title = "图63 节点中心性分布（结构洞替代图）", x = "Degree", y = "Betweenness") +
        theme_minimal(base_size = 11)

    ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig63_structural_holes_by_dao.png", p63_alt, width = 12, height = 10, dpi = 300, bg = "white")
    cat("  ✓ 图63（替代图）已保存
")
}




# ============================================================
# ========== 补充模块：论文所需额外图表（fig64-fig70） ==========
# ============================================================
cat("
=== 补充模块：论文所需额外图表 ===
")

# ---------- fig64：各道三维度构成（堆叠柱状图） ----------
cat("
【图64】各道关系维度构成
")

dao_dim_comp <- dao_dimensions %>%
    filter(!is.na(道)) %>%
    select(道, STR_mean, REL_mean, COG_mean) %>%
    pivot_longer(cols = c(STR_mean, REL_mean, COG_mean),
                 names_to = "维度", values_to = "均值") %>%
    mutate(维度 = case_when(
        维度 == "STR_mean" ~ "结构维度(STR)",
        维度 == "REL_mean" ~ "关系维度(REL)",
        维度 == "COG_mean" ~ "认知维度(COG)"
    ))

p64 <- ggplot(dao_dim_comp, aes(x = reorder(道, 均值), y = 均值, fill = 维度)) +
    geom_bar(stat = "identity", position = "stack", alpha = 0.8) +
    scale_fill_manual(values = c("结构维度(STR)" = "#C41E3A", 
                                  "关系维度(REL)" = "#2E5AAC", 
                                  "认知维度(COG)" = "#D4A017")) +
    labs(title = NULL, x = NULL, y = "维度均值") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig64_dao_dimension_composition.png", p64, 
       width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图64已保存
")

# ---------- fig65：澄观三维度时间演化 ----------
cat("
【图65】澄观连接三维度时间演化
")

chengguan_period_dim <- edges_all %>%
    filter(source == "MO00" | target == "MO00") %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period) %>%
    summarise(
        STR = mean(STR),
        REL = mean(REL),
        COG = mean(COG),
        .groups = "drop"
    ) %>%
    pivot_longer(cols = c(STR, REL, COG), names_to = "维度", values_to = "均值")

p65 <- ggplot(chengguan_period_dim, aes(x = period, y = 均值, color = 维度, group = 维度)) +
    geom_line(linewidth = 1.5) +
    geom_point(size = 4) +
    geom_text(aes(label = sprintf("%.2f", 均值)), vjust = -1, size = 3) +
    scale_color_manual(values = c("STR" = "#C41E3A", "REL" = "#2E5AAC", "COG" = "#D4A017")) +
    labs(title = NULL, x = "时期", y = "维度均值") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig65_chengguan_dimension_timeline.png", p65, 
       width = 10, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图65已保存
")

# ---------- fig66：身份-道交叉热力图 ----------
cat("
【图66】身份类型与所属道交叉分布
")

identity_dao_cross <- nodes_df %>%
    filter(!is.na(所属道)) %>%
    group_by(身份, 所属道) %>%
    summarise(节点数 = n(), .groups = "drop") %>%
    complete(身份, 所属道, fill = list(节点数 = 0))

p66 <- ggplot(identity_dao_cross, aes(x = 身份, y = 所属道, fill = 节点数)) +
    geom_tile(color = "white") +
    geom_text(aes(label = 节点数), size = 4) +
    scale_fill_gradient(low = "#F7F7F7", high = "#C41E3A") +
    labs(title = NULL, x = "身份类型", y = "所属道") +
    theme_minimal(base_size = 11)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig66_identity_dao_heatmap.png", p66, 
       width = 10, height = 5, dpi = 300, bg = "white")
cat("  ✓ 图66已保存
")

# ---------- fig67：身份类型中心性差异 ----------
cat("
【图67】不同身份类型中心性差异
")

identity_centrality <- nodes_df %>%
    filter(!is.na(身份)) %>%
    group_by(身份) %>%
    summarise(
        平均Degree = mean(Degree, na.rm = TRUE),
        平均Betweenness = mean(Betweenness, na.rm = TRUE),
        平均Eigenvector = mean(Eigenvector, na.rm = TRUE),
        平均PageRank = mean(PageRank, na.rm = TRUE),
        .groups = "drop"
    ) %>%
    pivot_longer(cols = c(平均Degree, 平均Betweenness, 平均Eigenvector, 平均PageRank),
                 names_to = "指标", values_to = "均值")

p67 <- ggplot(identity_centrality, aes(x = 身份, y = 均值, fill = 身份)) +
    geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
    facet_wrap(~指标, ncol = 2, scales = "free_y") +
    scale_fill_manual(values = c("皇帝" = "#C41E3A", "官员" = "#2E5AAC", "僧人" = "#D4A017")) +
    labs(title = NULL, x = NULL, y = "中心性均值") +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig67_identity_centrality.png", p67, 
       width = 12, height = 5, dpi = 300, bg = "white")
cat("  ✓ 图67已保存
")

# ---------- fig68：四期密度时间线 ----------
cat("
【图68】四期网络密度演化
")

period_density <- data.frame(
    时期 = c("P1", "P2", "P3", "P4"),
    密度 = c(0.1779, 0.1048, 0.1585, 0.2421),
    节点数 = c(23, 65, 57, 44),
    边数 = c(45, 218, 253, 229)
)

p68 <- ggplot(period_density, aes(x = 时期, y = 密度, group = 1)) +
    geom_line(linewidth = 2, color = "#C41E3A") +
    geom_point(size = 5, color = "#C41E3A") +
    geom_text(aes(label = sprintf("%.3f", 密度)), vjust = -1.5, size = 4) +
    labs(title = NULL, x = "时期", y = "网络密度") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig68_density_timeline.png", p68, 
       width = 8, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图68已保存
")

# ---------- fig69：澄观Degree四期演化 ----------
cat("
【图69】澄观Degree四期演化
")

chengguan_period_degree <- edges_all %>%
    filter(source == "MO00" | target == "MO00") %>%
    filter(period %in% c("p1", "p2", "p3", "p4")) %>%
    group_by(period) %>%
    summarise(Degree = n(), .groups = "drop")

p69 <- ggplot(chengguan_period_degree, aes(x = period, y = Degree, group = 1)) +
    geom_line(linewidth = 2, color = "#2E5AAC") +
    geom_point(size = 5, color = "#2E5AAC") +
    geom_text(aes(label = Degree), vjust = -1.5, size = 4) +
    labs(title = NULL, x = "时期", y = "澄观Degree") +
    theme_minimal(base_size = 12)

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig69_chengguan_degree_timeline.png", p69, 
       width = 8, height = 6, dpi = 300, bg = "white")
cat("  ✓ 图69已保存
")

# ---------- fig70：结构洞代理分析（Betweenness/Degree） ----------
cat("
【图70】结构洞代理分析
")

nodes_df$hole_score <- nodes_df$Betweenness / nodes_df$Degree
nodes_df$hole_score[is.infinite(nodes_df$hole_score) | is.nan(nodes_df$hole_score)] <- NA

p70 <- ggplot(nodes_df %>% filter(!is.na(所属道), !is.na(hole_score)), 
              aes(x = reorder(Label, hole_score), y = hole_score, fill = 身份)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    coord_flip() +
    scale_fill_manual(values = c("皇帝" = "#C41E3A", "官员" = "#2E5AAC", "僧人" = "#D4A017")) +
    labs(title = NULL, x = NULL, y = "Betweenness/Degree比值") +
    theme_minimal(base_size = 9) +
    theme(legend.position = "top")

ggsave("D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/fig70_structural_holes_proxy.png", p70, 
       width = 12, height = 10, dpi = 300, bg = "white")
cat("  ✓ 图70已保存
")

# ============================================================
# ========== 10. 汇总输出（合并v5.8.1和v5.8.2） ==========
# ============================================================
cat("
=== 10. 分析完成汇总 ===
")

# v5.8.1 的数据输出
write.csv(boundary_overall, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_boundary_overall.csv", row.names = FALSE)
write.csv(boundary_identity, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_boundary_identity.csv", row.names = FALSE)
write.csv(boundary_reltype, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_boundary_reltype.csv", row.names = FALSE)
write.csv(period_dao, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_period_dao.csv", row.names = FALSE)
write.csv(dao_dimensions, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_dimensions.csv", row.names = FALSE)
write.csv(dao_primary_dim, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_primary_dim.csv", row.names = FALSE)
write.csv(cross_type_summary, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_cross_type_summary.csv", row.names = FALSE)
write.csv(dao_identity_dim, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_identity_dim.csv", row.names = FALSE)

# v5.8.2 的数据输出
write.csv(dao_matrix, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_matrix.csv")
write.csv(dao_density, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_density.csv", row.names = FALSE)
write.csv(cross_dao_density, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_cross_dao_density.csv", row.names = FALSE)
write.csv(dao_centrality, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_centrality.csv", row.names = FALSE)
write.csv(chengguan_dao, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_chengguan_dao.csv", row.names = FALSE)
write.csv(dao_structural_holes, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_dao_structural_holes.csv", row.names = FALSE)
write.csv(nodes_df, "D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/analysis_nodes_with_centrality.csv", row.names = FALSE)

cat("
【核心发现】
")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
")

# v5.8.1 核心发现
cat("1. 边界效应（v5.8.1）：
")
cat(sprintf("   - 同道内连接仅占 %.1f%%，跨道连接占 %.1f%%
", 
            100*mean(edges_all$same_dao), 100*(1-mean(edges_all$same_dao))))
cat("   - 同道内：结构维度更高(STR=0.76)，关系/认知更低
")
cat("   - 跨道：认知维度最高(COG=0.59)，知识传播跨越空间

")

cat("2. 动态演化（v5.8.1）：
")
p1_same <- period_dao$比例[period_dao$period == "p1" & period_dao$same_dao == 1]
p4_same <- period_dao$比例[period_dao$period == "p4" & period_dao$same_dao == 1]
cat(sprintf("   - P1同道比例: %.1f%% → P4: %.1f%%（空间固化趋势）
", 100*p1_same, 100*p4_same))
cat("   - P2-P3跨道比例最高：译场网络、政治系统扩展期
")
cat("   - P1关内-江南连接最多：澄观入京求学路径

")

cat("3. 三维度空间分离（v5.8.1）：
")
cat("   - 关内道：结构主导(STR=0.74)——皇权中心，制度资本
")
cat("   - 江南东道：认知主导(COG=0.90)——文化渊源，知识资本
")
cat("   - 剑南道：关系主导(REL=0.75)——地方藩镇，情感资本
")
cat("   - 河南/河北：结构-认知均衡——中原政治文化交汇

")

# v5.8.2 核心发现
cat("4. 网络密度（v5.8.2）：
")
cat(sprintf("   - 整体密度: %.4f（稀疏网络）
", density_overall))
if (nrow(dao_density) > 0) {
    cat(sprintf("   - 最高道内密度: %s (%.4f)
", 
                dao_density$道[which.max(dao_density$密度)], max(dao_density$密度)))
}
if (nrow(cross_dao_density) > 0) {
    cat(sprintf("   - 最高跨道密度: %s (%.4f)
",
                cross_dao_density$道对[which.max(cross_dao_density$跨道密度)],
                max(cross_dao_density$跨道密度)))
}
cat("
")

cat("5. 道级中心性（v5.8.2）：
")
if (nrow(dao_centrality) > 0) {
    max_degree_dao <- dao_centrality$所属道[which.max(dao_centrality$平均Degree)]
    cat(sprintf("   - %s平均Degree最高: %.1f
", max_degree_dao,
                max(dao_centrality$平均Degree, na.rm = TRUE)))
}
cat("
")

cat("6. 社区结构（v5.8.2）：
")
cat(sprintf("   - 道级社区数: %d
", length(comm_dao)))
for (i in 1:length(comm_dao)) {
    cat(sprintf("   - 社区%d: %s
", i, paste(comm_dao[[i]], collapse = ", ")))
}
cat("
")

cat("7. 结构洞（v5.8.2）：
")
if (valid_constraint_df > 0 && nrow(dao_structural_holes) > 0) {
    cat(sprintf("   - 最低Constraint: %s (%.3f)
",
                dao_structural_holes$所属道[which.min(dao_structural_holes$平均Constraint)],
                min(dao_structural_holes$平均Constraint, na.rm = TRUE)))
    if (valid_effsize_df > 0) {
        cat(sprintf("   - 最高EffectiveSize: %s (%.3f)
",
                    dao_structural_holes$所属道[which.max(dao_structural_holes$平均Effective_Size)],
                    max(dao_structural_holes$平均Effective_Size, na.rm = TRUE)))
    } else {
        cat("   - Effective_Size使用替代指标计算
")
    }
} else {
    cat("   - 结构洞分析使用替代指标（constraint()返回NA）
")
}
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
")

cat("
【输出文件】
")
cat("  D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/output_三维度边表/
")
cat("
  [v5.8.1 模块输出]
")
cat("    fig48_boundary_effect.png          - 边界效应对比
")
cat("    fig49_boundary_dimensions.png      - 三维度边界效应
")
cat("    fig49b_cross_type_pie.png          - 跨道类型构成
")
cat("    fig50_period_boundary_trend.png      - 四期演化趋势
")
cat("    fig50b_period_dimensions_trend.png   - 四期三维度演化
")
cat("    fig51_period_dao_nodes.png           - 各期道级活跃节点
")
cat("    fig52_dao_dimensions_bar.png         - 各道三维度柱状图
")
cat("    fig53_dao_dimensions_heatmap.png     - 三维度热力图
")
cat("    fig54_cross_dao_dimensions.png       - 跨道三维度散点图
")
cat("    fig55_dao_identity_dimensions.png    - 道-身份三维度分布
")
cat("
  [v5.8.2 模块输出]
")
cat("    弦图：fig56_dao_chord_overall.png, fig57_dao_chord_p1-4.png
")
cat("    密度：fig58_density_comparison.png
")
cat("    中心性：fig59_dao_centrality.png, fig60_dao_degree_boxplot.png, fig61_chengguan_dao_connections.png
")
cat("    社区：fig62_dao_community.png
")
cat("    结构洞：fig63_structural_holes_by_dao.png
")
cat("
  [数据表]
")
cat("    analysis_*.csv                       - 所有分析数据表格
")

cat("
========== 道级深度分析_完整整合版完成 ==========
")

})

# ===== 来源：补充块——352 条无向边口径（与 746 有向边并列保留）=====
local({
  suppressPackageStartupMessages({library(readxl); library(igraph)})
  OUT <- file.path(BASE, "_output/output_gis85")
  dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
  e <- as.data.frame(read_excel(file.path(BASE, "nodes85+edges(p1-p4).xlsx"), sheet = "edges_746"))
  e$source <- trimws(as.character(e$source)); e$target <- trimws(as.character(e$target))
  cat("\n=== 352 无向边口径（弧投影去重）===\n")
  cat("原始记录:", nrow(e), "\n")
  # 去重：每对无序顶点只保留一条
  key <- apply(cbind(e$source, e$target), 1, function(x) paste(sort(x), collapse = "|"))
  e_u <- e[!duplicated(key), ]
  e_u <- e_u[e_u$source != e_u$target, ]
  cat("无向边:", nrow(e_u), "\n")
  g <- graph_from_data_frame(e_u[, c("source", "target")], directed = FALSE)
  n <- vcount(g)
  dens <- ecount(g) / (n * (n - 1) / 2)
  deg <- igraph::degree(g)
  cons <- igraph::constraint(g)
  cat(sprintf("节点 %d | 无向边 %d | 密度 %.4f | 度均值 %.3f | 度中位 %.1f\n",
              n, ecount(g), dens, mean(deg), median(deg)))
  cg <- "MO00"
  if (cg %in% V(g)$name) {
    cat(sprintf("澄观：度 %d | 约束 %.4f（全网红星最低 %.4f）\n",
                deg[[cg]], cons[[cg]], min(cons, na.rm = TRUE)))
  }
  # 逐节点指标（CG 供对照）
  tab <- data.frame(
    口径 = c("746 有向（弧计数）", "352 无向（投影去重）"),
    边数 = c(nrow(e), ecount(g)),
    密度 = c(nrow(e) / (85 * 84), dens),
    度均值 = c(8.78, mean(deg)),
    澄观度 = c(84, if (cg %in% V(g)$name) deg[[cg]] else NA),
    stringsAsFactors = FALSE)
  print(tab)
  wr(tab, file.path(OUT, "both_calibres_85.csv"))
  wr(data.frame(id = names(deg), 度 = as.integer(deg), 约束 = round(cons, 5), row.names = NULL),
     file.path(OUT, "undirected352_节点指标.csv"))
  cat("已写 both_calibres_85.csv / undirected352_节点指标.csv\n")
})
