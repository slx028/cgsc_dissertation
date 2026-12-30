# ============================================================
# DW_CGSC_v1.0_子网络ERGM_六类关系
# 澄观社会资本网络：六类关系子网络的 ERGM 比较（85 节点 / 746 条关系记录）
#
# 口径说明（本脚本的定案）：
#   1) 六类：政治系统、请法往来、译场协作、文本著作、师承法脉、同门寺务；
#      时空关系不在此列（另立第五章，单独成章）。
#   2) 归并规则一律取自 D:/cgsc_dissertation/_code chapter/ch05/_input/ch01_关系类型_66to6_映射.csv
#      （66 个原始标签，746 条记录零遗漏），脚本内不另写一套映射。
#   3) 子网按“无向简单图”建：同一对人物的多条关系合并为一条边，不考虑方向。
#      理由：本节比较的是“哪类关系在空间上跨越更远”，与方向无关；合并后
#      同一对人物不会因多条记录被重复计权。因此“关系记录数”与“去重后节点
#      对数”须分别报告，二者不等（如政治系统 351 条记录→287 个有序对→
#      163 个无序节点对；正文表中所列“去重节点对”即后者，与 edgecount 一致）。
#   4) 六类共用同一模型设定（edges + 三个地理协变量），系数可直接横向比较。
#   5) 统计量一律由邻接矩阵算出（不用 degree(gmode="graph")，该参数在有向图
#      上返回值不可用）。
#
# 依赖：ergm, network, sna, geosphere, ggplot2, readxl
# ============================================================

options(stringsAsFactors = FALSE)
packages <- c("ergm", "network", "sna", "geosphere", "ggplot2", "readxl")
for (p in packages) {
  if (!require(p, character.only = TRUE, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
    library(p, character.only = TRUE)
  }
}

# ---- 路径 ----
BASE_DIR  <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLSX      <- file.path(BASE_DIR, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE_DIR, "chengguan_nodes_cleaned_85.csv")
MAP_CSV   <- file.path(BASE_DIR, "ch01_关系类型_66to6_映射.csv")
OUT_DIR   <- file.path(BASE_DIR, "_output/output_六类子网")
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

SIX <- c("政治系统", "请法往来", "译场协作", "文本著作", "师承法脉", "同门寺务")

cat("========================================\n")
cat("六类关系子网络 ERGM（85 节点 / 746 条记录）\n")
cat("========================================\n\n")

# ---- 1. 数据 ----
cat("步骤1：读取数据...\n")

# 节点表为 GBK 编码：逐编码试读，读不到即报错（不静默返回 0 行）
read_csv_smart <- function(path) {
  for (enc in c("UTF-8-BOM", "UTF-8", "GB18030", "GBK")) {
    df <- suppressWarnings(try(read.csv(path, stringsAsFactors = FALSE,
                                        fileEncoding = enc, check.names = FALSE),
                               silent = TRUE))
    if (!inherits(df, "try-error") && nrow(df) >= 1 && ncol(df) >= 2 &&
        "身份" %in% names(df)) {
      cat("  节点表编码:", enc, "\n")
      return(df)
    }
  }
  stop("节点表读取失败（编码或列名不符）：", path)
}

nodes <- read_csv_smart(NODES_CSV)
cat("节点数:", nrow(nodes), "\n")
if (nrow(nodes) != 85) stop("节点表行数应为 85，实为 ", nrow(nodes))
for (v in c("ID", "Longitude", "Latitude", "Political_Status")) {
  if (!v %in% names(nodes)) stop("节点表缺少列：", v)
}

nodes_total <- readxl::read_excel(XLSX, sheet = "nodes_total")
node_ids <- nodes$ID
nodes_total$csv_id <- NA_character_
for (i in seq_len(nrow(nodes_total))) {
  if (nodes_total$id_CB_HSNA[i] %in% node_ids) {
    nodes_total$csv_id[i] <- nodes_total$id_CB_HSNA[i]
  } else if (nodes_total$id[i] %in% node_ids) {
    nodes_total$csv_id[i] <- nodes_total$id[i]
  }
}
bridge <- data.frame(MO = nodes_total$id, csv_id = nodes_total$csv_id,
                     stringsAsFactors = FALSE)
cg_csv <- nodes_total$csv_id[nodes_total$id_CB_HSNA == "A001755"]
if (length(cg_csv) == 0 || is.na(cg_csv[1])) {
  if ("A001755" %in% nodes$ID) cg_csv <- "A001755" else
    if ("MO00" %in% nodes$ID) cg_csv <- "MO00"
}
if (length(cg_csv) == 0 || is.na(cg_csv[1])) stop("找不到澄观节点，ID 桥失败")
cg_csv <- cg_csv[1]
cat("澄观桥接: A001755 <->", cg_csv, "\n")

edges_all <- readxl::read_excel(XLSX, sheet = "edges_746")
cat("edges_746 记录数:", nrow(edges_all), "\n")

type_map <- read.csv(MAP_CSV, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
type2cat <- setNames(type_map[["归入类别"]], type_map[["原始关系类型"]])

edges_all$Category <- type2cat[edges_all$relationship_type]
if (any(is.na(edges_all$Category))) {
  cat("!!! 以下 relationship_type 未在映射表中：\n")
  print(unique(edges_all$relationship_type[is.na(edges_all$Category)]))
  stop("映射不完整，终止")
}
edges_all$Source <- bridge$csv_id[match(edges_all$source, bridge$MO)]
edges_all$Target <- bridge$csv_id[match(edges_all$target, bridge$MO)]

unmatched <- !(c(edges_all$Source, edges_all$Target) %in% nodes$ID)
if (any(unmatched)) {
  cat("!!! 有端点未落到 85 节点表，条数：", sum(unmatched), "\n")
  print(head(unique(c(edges_all$Source, edges_all$Target)[unmatched]), 10))
}
cat("ID 桥匹配率：", round(100 * mean(!unmatched), 2), "%\n\n")

cat("六类关系记录数（应与 ch01 表一致：351/122/102/80/67/24）：\n")
print(table(factor(edges_all$Category, levels = SIX)))

# ---- 2. 六类子网（无向简单图） ----
cat("\n步骤2：构建六类子网（无向简单图）...\n")
node_list <- nodes$ID
n <- length(node_list)
cg_idx <- which(node_list == cg_csv)

build_net <- function(edges_df) {
  net <- network.initialize(length(node_list), directed = FALSE)
  network.vertex.names(net) <- node_list
  set.vertex.attribute(net, "Identity", nodes$身份)
  set.vertex.attribute(net, "Political_Status", nodes$Political_Status)
  for (i in seq_len(nrow(edges_df))) {
    from <- edges_df$Source[i]; to <- edges_df$Target[i]
    if (!is.na(from) && !is.na(to) && from != to &&
        from %in% node_list && to %in% node_list) {
      net[which(node_list == from), which(node_list == to)] <- 1
    }
  }
  net
}

# 地理协变量（对称矩阵）
coords <- nodes[, c("Longitude", "Latitude")]
dist_matrix <- matrix(0, nrow = n, ncol = n)
for (i in 1:n) for (j in 1:n) if (i != j) {
  dist_matrix[i, j] <- geosphere::distHaversine(as.numeric(coords[i, ]),
                                                as.numeric(coords[j, ])) / 1000
}
dist_matrix <- (dist_matrix + t(dist_matrix)) / 2
log_dist_matrix <- log(dist_matrix + 1)
pol_matrix <- outer(nodes$Political_Status, nodes$Political_Status,
                    FUN = function(x, y) (x + y) / 2)
geo_pol_matrix <- log_dist_matrix * (1 - pol_matrix)
chengguan_matrix <- matrix(0, nrow = n, ncol = n)
chengguan_matrix[cg_idx, ] <- 1
chengguan_matrix[, cg_idx] <- 1
chengguan_matrix[cg_idx, cg_idx] <- 0
chengguan_geo_matrix <- log_dist_matrix * chengguan_matrix

attach_matrices <- function(net) {
  set.network.attribute(net, "log_dist", log_dist_matrix)
  set.network.attribute(net, "geo_pol", geo_pol_matrix)
  set.network.attribute(net, "pol_status", pol_matrix)
  set.network.attribute(net, "chengguan_geo", chengguan_geo_matrix)
  net
}

nets <- list(); rows <- list()
for (cc in SIX) {
  sub <- edges_all[edges_all$Category == cc, ]
  net <- attach_matrices(build_net(sub))
  nets[[cc]] <- net
  adj <- as.matrix(net)
  nb_cg <- sum(adj[cg_idx, ] > 0)                     # 澄观邻居数
  rec_cg <- sum(sub$Source == cg_csv | sub$Target == cg_csv)  # 澄观关系记录数
  noniso <- sum(apply(adj, 1, sum) > 0 | apply(adj, 2, sum) > 0)
  rows[[cc]] <- data.frame(
    类别 = cc,
    关系记录数 = nrow(sub),
    占比 = round(100 * nrow(sub) / nrow(edges_all), 1),
    子网边数_去重 = network.edgecount(net),
    涉及节点 = noniso,
    密度 = round(network.density(net), 4),
    澄观关系记录 = rec_cg,
    澄观邻居 = nb_cg,
    P1 = sum(sub$period == "P1"), P2 = sum(sub$period == "P2"),
    P3 = sum(sub$period == "P3"), P4 = sum(sub$period == "P4"),
    stringsAsFactors = FALSE
  )
  cat(sprintf("%-8s 记录=%3d 去重边=%3d 节点=%2d 密度=%.4f 澄观记录=%3d 澄观邻居=%2d\n",
              cc, nrow(sub), network.edgecount(net), noniso,
              network.density(net), rec_cg, nb_cg))
}
net_stats <- do.call(rbind, rows)
write.csv(net_stats, file.path(OUT_DIR, "六类子网_基本统计.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ---- 3. 六类统一设定的 ERGM（无向） ----
cat("\n步骤3：六类统一设定 ERGM（edges + log_dist + geo_pol + chengguan_geo，无向）...\n")
models <- list()
for (cc in SIX) {
  cat("\n---", cc, "---\n")
  models[[cc]] <- tryCatch({
    m <- ergm(nets[[cc]] ~ edges + edgecov("log_dist") + edgecov("geo_pol") +
                edgecov("chengguan_geo"),
              control = control.ergm(MCMC.samplesize = 20000, MCMC.interval = 2000,
                                     MCMLE.maxit = 40, seed = 42))
    cat(cc, "统一设定拟合完成\n"); m
  }, error = function(e) {
    cat(cc, "统一设定失败（", conditionMessage(e), "），改用 edges + chengguan_geo\n")
    ergm(nets[[cc]] ~ edges + edgecov("chengguan_geo"),
         control = control.ergm(MCMC.samplesize = 20000, MCMC.interval = 2000,
                                MCMLE.maxit = 40, seed = 42))
  })
}

extract_coef <- function(model, name) {
  ct <- summary(model)$coefficients
  data.frame(类别 = name, 变量 = rownames(ct),
             估计值 = round(ct[, 1], 4), 标准误 = round(ct[, 2], 4),
             z值 = round(ct[, 4], 4), P值 = round(ct[, 5], 4),
             显著性 = ifelse(ct[, 5] < 0.001, "***",
                        ifelse(ct[, 5] < 0.01, "**",
                          ifelse(ct[, 5] < 0.05, "*", "ns"))),
             stringsAsFactors = FALSE)
}
all_coef <- do.call(rbind, lapply(SIX, function(cc) extract_coef(models[[cc]], cc)))
write.csv(all_coef, file.path(OUT_DIR, "六类子网_ERGM系数.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n系数表已保存：六类子网_ERGM系数.csv\n")
print(all_coef)

# ---- 4. 地理效应对比图 ----
geo_vars <- c("edgecov.log_dist", "edgecov.geo_pol", "edgecov.chengguan_geo")
geo_df <- all_coef[all_coef$变量 %in% geo_vars, ]
geo_df$变量 <- factor(geo_df$变量, levels = geo_vars,
                      labels = c("log_dist", "geo_pol", "chengguan_geo"))
geo_df$类别 <- factor(geo_df$类别, levels = SIX)

p <- ggplot(geo_df, aes(x = 变量, y = 估计值, fill = 类别)) +
  geom_col(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.2f%s", 估计值, 显著性)),
            position = position_dodge(width = 0.9),
            vjust = ifelse(geo_df$估计值 > 0, -0.4, 1.2), size = 2.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(title = "地理效应的六类子网差异（85 节点 / 746 条关系记录）",
       subtitle = "正值＝远距离促进，负值＝近距离促进",
       x = "地理变量", y = "估计系数 (θ)", fill = "关系类别") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1), legend.position = "bottom")
ggsave(file.path(OUT_DIR, "六类子网_地理效应对比.png"), p,
       width = 11, height = 6.5, dpi = 300, bg = "white")

cat("\n========================================\n")
cat("结果写至：", OUT_DIR, "\n")
cat("1. 六类子网_基本统计.csv\n2. 六类子网_ERGM系数.csv\n3. 六类子网_地理效应对比.png\n")
cat("========================================\n")
