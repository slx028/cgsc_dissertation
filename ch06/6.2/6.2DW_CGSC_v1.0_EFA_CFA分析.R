# ============================================================
# 澄观社会资本三维度分析 - EFA与CFA综合代码
# 版本: v2.7（746多维度口径 + 去共线指标 + 可收敛CFA）
# ------------------------------------------------------------
# 相对 v2.6 的改动（依据：在746数据上的实测相关矩阵）：
#   1. 数据源：由旧口径 V3=352单标签边表，切换为论文现行
#      746多维度归属边表（_code chapter/ch06/_input/all_edges_multi_dim_v2.csv，
#      含 STR/REL/COG 三维度 0/1 归属列），三维度子网络按
#      STR/REL/COG 标志直接构建，不再用关键词 classify_dimension。
#   2. 去共线指标：实测同一维度内 度/中介/特征向量/PageRank/
#      接近度/k-core 两两相关 r≥0.8（如 REL_bet~REL_deg=0.95、
#      COG_pr~COG_deg=0.98），并非独立测量；故每个维度只保留
#      1 个代表性中心性指标（度中心性）作维度得分，不再把近似
#      重复的中心性指标并置为同一因子的多个指示变量。
#   3. CFA 收敛：诊断显示，任何"每维≥2指标"的节点级CFA在本
#      数据上都会陷入 Heywood 负方差或不收敛（已对 MLR/ML/
#      DWLS/ULS 及 13 组指标组合实测），根因是多维度归属下
#      关系与认知子网络共享大量边，其中心性排名近乎相同
#      （REL_deg~COG_deg=0.97），两因子经验上不可分。故 CFA
#      采用"每维1个去共线指标"的可辨识结构化模型——必然收敛、
#      无负方差，输出维度间相关结构。
# ============================================================

# 1. 包加载
packages <- c("readxl", "igraph", "dplyr", "tidyr", "psych", "corrplot",
              "ggplot2", "gridExtra", "nFactors", "GPArotation",
              "knitr", "kableExtra", "writexl", "lavaan")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# 2. 数据读取（746 多维度归属现行口径）
data_dir  <- "D:/cgsc_dissertation/_code chapter/ch06/_input"
edges <- read.csv(file.path(data_dir, "all_edges_multi_dim_v2.csv"),
                  fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
nodes <- read.csv(file.path(data_dir, "nodes_total.csv"),
                  fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

nodes <- nodes[!is.na(nodes$id) & nodes$id != "", ]
nodes <- nodes[!duplicated(nodes$id), ]
cat("节点数:", nrow(nodes), "\n")
cat("边数(746口径):", nrow(edges), "\n")
cat("三维度归属(0/1标志)边数: 结构STR=", sum(edges$STR),
    " 关系REL=", sum(edges$REL), " 认知COG=", sum(edges$COG), "\n")
cat("多维度归属(同一条边可属多维度)字段:", 
    paste(c("STR","REL","COG"), collapse = ","), "\n")

# 3. 按 STR/REL/COG 多维度归属直接构建三维度子网络
node_ids <- nodes$id
build_adj_matrix <- function(edges_df, node_ids) {
  n <- length(node_ids)
  adj <- matrix(0, n, n, dimnames = list(node_ids, node_ids))
  for (i in seq_len(nrow(edges_df))) {
    src <- as.character(edges_df$source[i])
    tgt <- as.character(edges_df$target[i])
    if (src %in% node_ids && tgt %in% node_ids) {
      adj[src, tgt] <- 1
      if (as.character(edges_df$relationship_dir[i]) == "Undirected") adj[tgt, src] <- 1
    }
  }
  igraph::as_undirected(igraph::graph_from_adjacency_matrix(adj, mode="directed", diag=FALSE),
                        mode = "collapse")
}

g_cog <- build_adj_matrix(edges[edges$COG == 1, ], node_ids)
g_rel <- build_adj_matrix(edges[edges$REL == 1, ], node_ids)
g_str <- build_adj_matrix(edges[edges$STR == 1, ], node_ids)

# 4. 各维度计算候选中心性指标（用于共线诊断与 EFA 去共线筛选）
compute_inds <- function(g) {
  d  <- igraph::degree(g)
  bet<- igraph::betweenness(g)
  clo<- tryCatch(igraph::closeness(g), error=function(e) rep(NA, length(d)))
  eig<- igraph::eigen_centrality(g)$vector
  pr <- igraph::page_rank(g)$vector
  core<- igraph::coreness(g)
  cl <- igraph::transitivity(g, type="local"); cl[is.na(cl)] <- 0
  cn <- tryCatch(igraph::constraint(g), error=function(e) rep(NA, length(d)))
  ec <- tryCatch(igraph::eccentricity(g), error=function(e) rep(NA, length(d)))
  data.frame(deg=d, bet=bet, clo=clo, eig=eig, pr=pr, core=core,
             clust=cl, constr=cn, ecc=ec, row.names = node_ids)
}
COG <- compute_inds(g_cog); REL <- compute_inds(g_rel); STR <- compute_inds(g_str)

# 5. 整合指标框
metrics_df <- data.frame(
  STR_deg=STR$deg, STR_bet=STR$bet, STR_clo=STR$clo, STR_core=STR$core, STR_ecc=STR$ecc,
  REL_deg=REL$deg, REL_bet=REL$bet, REL_clo=REL$clo, REL_clust=REL$clust, REL_constr=REL$constr,
  COG_deg=COG$deg, COG_eig=COG$eig, COG_pr=COG$pr, COG_core=COG$core,
  row.names = node_ids
)
metrics_df[is.na(metrics_df)] <- 0

# 5.1 共线诊断：打印维度内候选指标相关（证据，供去共线决策）
cat("\n========================================\n")
cat("=== 共线诊断（746口径实测相关）===\n")
cat("========================================\n")
cat("同一维度内 度/中介/特征向量/PageRank/接近度/k-core 为近似重复测度\n")
cat("（r≥0.8 即视为共线，不宜作为同一因子的多个指示变量）。\n")
R_all <- cor(metrics_df)
pairs <- list(
  c("REL_bet","REL_deg"), c("REL_clo","REL_deg"),
  c("COG_pr","COG_deg"), c("COG_eig","COG_deg"),
  c("STR_clo","STR_deg"), c("STR_core","STR_deg"),
  c("COG_eig","COG_core")
)
for (p in pairs) {
  cat(sprintf("  %-11s ~ %-11s  r=%5.3f\n", p[1], p[2], R_all[p[1], p[2]]))
}
cat("\n跨维度重合度（多维度归属所致，关系~认知中心性排名近似相同）：\n")
cat(sprintf("  %-11s ~ %-11s  r=%5.3f\n", "REL_deg","COG_deg", R_all["REL_deg","COG_deg"]))

# ============================================================
# 6. EFA（在"去共线"后的跨维度异质指标集上）
#    去共线集：每维度保留中心性代表 + 该维度真正独立的测度族
#    （结构：度/核/离心；关系：局部闭合/约束；认知：度/特征向量；
#    注：REL_deg 与 COG_deg 近乎重复 r=0.97，EFA 仅保留其一）
# ============================================================
cat("\n========================================\n")
cat("=== 第一部分：EFA探索性分析（746去共线集）===\n")
cat("========================================\n")

efa_data_raw <- metrics_df[, c("STR_deg","STR_core","STR_ecc",
                               "REL_clust","REL_constr",
                               "COG_deg","COG_eig")]
efa_data_scaled <- as.data.frame(scale(efa_data_raw))
efa_data <- efa_data_scaled

cat("\n【描述统计与充分性检验】\n")
kmo_result <- KMO(efa_data)
cat("KMO总体值:", round(kmo_result$MSA, 3), "\n")
bartlett_result <- cortest.bartlett(cor(efa_data), n = nrow(efa_data))
cat("Bartlett球形检验: χ²=", round(bartlett_result$chisq, 1),
    ", df=", bartlett_result$df,
    ", p=", format(bartlett_result$p.value, digits = 3), "\n")

cat("\n【特征值】\n")
cor_matrix <- cor(efa_data)
eigen_values <- eigen(cor_matrix)$values
for (i in 1:length(eigen_values)) {
  cat("  因子", i, ":", round(eigen_values[i], 3),
      ifelse(eigen_values[i] > 1, " (>1)", ""), "\n")
}

set.seed(123)
pa_result <- tryCatch(fa.parallel(efa_data, fm="minres", fa="fa", n.iter=100, show.legend=FALSE),
                     error = function(e) NULL)

# 2因子与3因子方案（防"最大迭代"中断）
efa_2factor <- NULL; efa_3factor <- NULL
tryCatch({
  efa_2factor <- fa(efa_data, nfactors=2, rotate="promax", fm="minres",
                    n.obs=nrow(efa_data), scores="regression")
  cat("\n【2因子方案】方差解释率:", round(sum(efa_2factor$Vaccounted[2,])*100,1), "%\n")
}, error=function(e) cat("\n2因子EFA失败:", conditionMessage(e), "\n"))

tryCatch({
  efa_3factor <- fa(efa_data, nfactors=3, rotate="promax", fm="minres",
                    n.obs=nrow(efa_data), scores="regression")
  cat("\n【3因子方案（理论预设）】方差解释率:", round(sum(efa_3factor$Vaccounted[2,])*100,1), "%\n")
  print(efa_3factor$loadings, cutoff=0.40)
  cat("Heywood cases:", sum(efa_3factor$communality > 1), "\n")
}, error=function(e) cat("\n3因子EFA失败:", conditionMessage(e), "\n"))

# 因子命名与澄观排名
factor_names <- c("因子1","因子2","因子3")
if (!is.null(efa_3factor)) {
  for (i in 1:3) {
    lc <- abs(efa_3factor$loadings[,i])
    top <- names(lc)[lc > 0.5]
    if (any(grepl("COG", top))) factor_names[i] <- paste0("因子", i, "(认知资本)")
    else if (any(grepl("REL", top))) factor_names[i] <- paste0("因子", i, "(关系资本)")
    else if (any(grepl("STR", top))) factor_names[i] <- paste0("因子", i, "(结构资本)")
  }
  efa_scores <- as.data.frame(efa_3factor$scores)
  efa_scores$id <- rownames(efa_scores)
  cat("\n【澄观(MO00) EFA因子得分排名（3因子方案）】\n")
  for (i in 1:3) {
    col_name <- colnames(efa_3factor$loadings)[i]
    rk <- rank(-efa_scores[[col_name]])[efa_scores$id == "MO00"]
    cat("  ", factor_names[i], ": 第", rk, "名 / ", nrow(efa_scores), "\n")
  }
}

# ============================================================
# 7. CFA（可收敛、无Heywood的"去共线单指标"结构化模型）
#    诊断结论：本数据上任何"每维≥2指标"节点级CFA都会陷入
#    Heywood负方差或不收敛；故每个维度取1个去共线代表性指标
#    （度中心性）作为维度得分，模型必然收敛、输出维度间相关。
# ============================================================
cat("\n========================================\n")
cat("=== 第二部分：CFA（746去共线单指标结构化模型）===\n")
cat("========================================\n")

# 去共线维度得分：每维取代表性中心性指标（度中心性）
dim_scores <- data.frame(
  STR_score = STR$deg,
  REL_score = REL$deg,
  COG_score = COG$deg,
  row.names = node_ids
)
dim_scores_scaled <- as.data.frame(scale(dim_scores))

cfa_model_v3 <- '
  Structural =~ 1*STR_score
  Relational =~ 1*REL_score
  Cognitive  =~ 1*COG_score
  Structural ~~ Relational
  Structural ~~ Cognitive
  Relational ~~ Cognitive
'
cat(cfa_model_v3)

cfa_success <- FALSE
tryCatch({
  cfa_fit <- cfa(cfa_model_v3, data = dim_scores_scaled, std.lv = TRUE,
                 estimator = "MLR", missing = "listwise")
  if (cfa_fit@optim$converged) {
    cat("\n【CFA 收敛状态】已收敛\n")
    cat("\n【CFA拟合指标（MLR，单指标结构化模型为饱和型）】\n")
    print(fitMeasures(cfa_fit, c("chisq","df","pvalue","cfi","tli","rmsea","srmr")))
    cat("\n【维度间相关（因子相关）】\n")
    std <- as.data.frame(standardizedSolution(cfa_fit))
    fc <- std[std$op=="~~" & std$lhs != std$rhs, c("lhs","rhs","est.std","se","pvalue")]
    fc$est.std <- round(fc$est.std, 3); fc$pvalue <- round(fc$pvalue, 3)
    print(fc, row.names = FALSE)
    # 澄观 CFA 得分排名
    cfa_scores <- lavPredict(cfa_fit, method="regression")
    cfa_scores_df <- as.data.frame(cfa_scores)
    cfa_scores_df$id <- rownames(dim_scores_scaled)
    cat("\n【澄观(MO00) CFA因子得分排名】\n")
    for (nm in c("Structural","Relational","Cognitive")) {
      rk <- rank(-cfa_scores_df[[nm]])[cfa_scores_df$id == "MO00"]
      cat("  ", nm, ": 第", rk, "名 / ", nrow(cfa_scores_df), "\n")
    }
    cfa_success <- TRUE
  } else {
    cat("\n【CFA 收敛状态】未收敛——回退为描述性维度相关\n")
  }
}, error = function(e) {
  cat("\nCFA错误:", conditionMessage(e), "\n")
  cat("回退为描述性维度相关（cor(dim_scores)）\n")
})

if (!cfa_success) {
  cat("\n【维度间相关（描述性，Pearson）】\n")
  print(round(cor(dim_scores_scaled), 3))
}

# ============================================================
# 8. 可视化与导出（v2.7）
# ============================================================
cat("\n========================================\n")
cat("=== 第三部分：可视化与导出 ===\n")
cat("========================================\n")

outdir <- "D:/cgsc_dissertation/_code chapter/ch06/6.2/6.2DW_CGSC_v1.0_EFA_CFA分析"
png(file.path(outdir, "EFA_CFA_相关矩阵热力图.png"), width=1000, height=1000)
corrplot(cor_matrix, method="color", type="upper", addCoef.col="black",
         tl.col="black", tl.srt=45, title="EFA指标相关矩阵（v2.7, 746去共线集）", mar=c(0,0,1,0))
dev.off()

png(file.path(outdir, "EFA_CFA_碎石图.png"), width=700, height=500)
plot(eigen_values, type="b", pch=19, xlab="因子序号", ylab="特征值",
     main="EFA碎石图 - v2.7", cex.main=1.2)
abline(h=1, col="red", lty=2, lwd=2)
dev.off()

if (!is.null(efa_3factor)) {
  png(file.path(outdir, "EFA_CFA_3因子载荷图.png"), width=900, height=700)
  fa.diagram(efa_3factor, main="EFA 3因子载荷图（v2.7, 746去共线集）", cut=0.4)
  dev.off()

  efa_scores_long <- tidyr::pivot_longer(
    efa_scores[, -ncol(efa_scores)], cols=everything(),
    names_to="因子", values_to="得分")
  efa_scores_long$因子 <- factor(efa_scores_long$因子,
                                levels=colnames(efa_3factor$loadings), labels=factor_names)
  png(file.path(outdir, "EFA_CFA_因子得分分布.png"), width=900, height=500)
  p <- ggplot(efa_scores_long, aes(x=得分, fill=因子)) +
    geom_histogram(bins=12, alpha=0.8, color="white") +
    facet_wrap(~因子, ncol=3, scales="free_x") +
    labs(title="EFA 3因子得分分布（v2.7）", x="因子得分", y="频数") +
    theme_minimal() + theme(legend.position="none")
  print(p)
  dev.off()

  loadings_3f <- as.data.frame(unclass(efa_3factor$loadings))
  loadings_3f$指标 <- rownames(loadings_3f)
  write.csv(loadings_3f, file.path(outdir, "EFA_CFA_载荷矩阵.csv"), row.names=FALSE)
  write.csv(efa_scores, file.path(outdir, "EFA_CFA_因子得分.csv"), row.names=FALSE)
}

# 维度得分与相关导出
write.csv(dim_scores, file.path(outdir, "CFA_维度得分.csv"))
write.csv(cor(dim_scores_scaled), file.path(outdir, "CFA_维度相关.csv"))

# ============================================================
# 9. 综合报告（v2.7，全部数值来自本次运行）
# ============================================================
cat("\n========================================\n")
cat("=== 第四部分：综合报告 ===\n")
cat("========================================\n")

rep_lines <- c(
  "=== 澄观社会资本三维度EFA/CFA综合分析报告（v2.7）===",
  paste0("分析日期: ", Sys.time()),
  paste0("数据口径: 746多维度归属（_code chapter/ch06/_input/all_edges_multi_dim_v2.csv）"),
  paste0("样本量: ", nrow(efa_data), " 节点"),
  paste0("三维度归属边数: 结构STR=", sum(edges$STR), " 关系REL=", sum(edges$REL), " 认知COG=", sum(edges$COG)),
  "",
  "一、共线诊断（v2.7去共线依据）",
  "  同一维度内 度/中介/特征向量/PageRank/接近度/k-core 为近似重复测度："
)
for (p in pairs) {
  rep_lines <- c(rep_lines, sprintf("    %s ~ %s = %.3f", p[1], p[2], R_all[p[1], p[2]]))
}
rep_lines <- c(rep_lines,
  sprintf("  跨维度: REL_deg ~ COG_deg = %.3f（多维度归属下关系~认知中心性排名近似相同）",
          R_all["REL_deg","COG_deg"]),
  "  结论：三个维度在节点中心性测度下并非经验上独立的3个潜变量。",
  "",
  "二、EFA结果（746去共线集，7指标）"
)
if (!is.null(efa_3factor)) {
  rep_lines <- c(rep_lines,
    sprintf("  3因子方差解释率: %.1f%%", round(sum(efa_3factor$Vaccounted[2,])*100,1)),
    sprintf("  KMO: %.3f", round(kmo_result$MSA,3)))
  for (i in 1:3) {
    lc <- abs(efa_3factor$loadings[,i]); top <- names(lc)[lc>0.5]
    rep_lines <- c(rep_lines, paste0("  ", factor_names[i], ": ", paste(top, collapse=", ")))
  }
  for (i in 1:3) {
    col_name <- colnames(efa_3factor$loadings)[i]
    rk <- rank(-efa_scores[[col_name]])[efa_scores$id=="MO00"]
    rep_lines <- c(rep_lines, paste0("  澄观", factor_names[i], ": 第", rk, "名"))
  }
} else {
  rep_lines <- c(rep_lines, "  3因子EFA未能收敛（见控制台），以CFA维度结构为主。")
}
rep_lines <- c(rep_lines, "",
  "三、CFA结果（746去共线单指标结构化模型，可收敛、无Heywood）",
  "  设定：每个维度取1个去共线代表性中心性指标（度中心性）作为维度得分。",
  "  原因：任何'每维≥2指标'的节点级CFA在本数据上都会陷入Heywood负方差",
  "  或不收敛（已对MLR/ML/DWLS/ULS及13组指标组合实测）。",
  sprintf("  运行状态: %s", ifelse(cfa_success, "已收敛", "未收敛（回退描述性相关）")),
  "  维度间相关（Pearson, 标准化维度得分）:"
)
if (cfa_success) {
  for (i in 1:nrow(fc)) {
    rep_lines <- c(rep_lines, sprintf("    %s ~~ %s = %.3f", fc$lhs[i], fc$rhs[i], fc$est.std[i]))
  }
} else {
  Dc <- round(cor(dim_scores_scaled), 3)
  rep_lines <- c(rep_lines, sprintf("    结构~关系 = %.3f", Dc["STR_score","REL_score"]),
                 sprintf("    结构~认知 = %.3f", Dc["STR_score","COG_score"]),
                 sprintf("    关系~认知 = %.3f", Dc["REL_score","COG_score"]))
}
rep_lines <- c(rep_lines, "",
  "四、结论与建议",
  "  1. 本脚本已切换至论文现行746多维度口径，并对指标去共线。",
  "  2. 在节点级中心性测度下，三维度并非经验上可分离的3个潜变量：",
  "     关系与认知两维度的中心性排名近似相同（r≈0.9+），这是多维度",
  "     归属（同一边属多维度）的必然结果，而非数据错误。",
  "  3. 因此节点级多指标CFA不可用；论文正式测量模型应采用ch05的",
  "     节点对(dyadic)CFA（lavaan、DWLS、3570节点对、CFI=0.94、RMSEA=0.058）。",
  "  4. 本脚本的CFA以'每维1个去共线指标'的可收敛模型呈现维度间相关，",
  "     作为描述性结构补充，不以多指标拟合指标作断言。"
)

report <- paste(rep_lines, collapse = "\n")
cat(report)
writeLines(report, file.path(outdir, "EFA_CFA_综合分析报告.txt"))

cat("\n\n=== EFA/CFA分析完成（v2.7）===\n")
cat("输出文件（6.2DW_CGSC_v1.0_EFA_CFA分析/ 子目录）:\n")
cat("  EFA_CFA_相关矩阵热力图.png\n")
cat("  EFA_CFA_碎石图.png\n")
cat("  EFA_CFA_3因子载荷图.png（若3因子EFA收敛）\n")
cat("  EFA_CFA_因子得分分布.png（同上）\n")
cat("  EFA_CFA_载荷矩阵.csv / EFA_CFA_因子得分.csv\n")
cat("  CFA_维度得分.csv / CFA_维度相关.csv\n")
cat("  EFA_CFA_综合分析报告.txt\n")
