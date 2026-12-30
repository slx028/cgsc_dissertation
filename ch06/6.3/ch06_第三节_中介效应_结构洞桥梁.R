# ============================================================================
# 澄观社会资本网络 · 第三节：维度的中介效应——结构洞位置的桥梁作用
# ----------------------------------------------------------------------------
# 数据源（权威）：D:\cgsc_dissertation\_code chapter\ch06\DW_CGSC_多版本数据库_v5_745.xlsx
#   A2_节点表         = 85 节点属性（id / Label / 身份）
#   A0_原始数据_745   = 权威全期有向原始边（按 STR/REL/COG 归属筛选）
# 去重口径：同一有向对在邻接矩阵中覆盖为 1（与第一节 v2 口径一致），
# 中心性 = 去重矩阵出+入度；constraint 由去重总体有向网络计算
# 方法：Baron & Kenny (1986) 四步法 + Sobel 检验 + 5000 次 Bootstrap（BCa CI）
# 模型：社会资本三维度(X) → 结构洞位置(M=constraint) → 宗教权威(Y=authority_score)
# 依赖包：igraph / readxl / dplyr / tidyr（无则 install.packages()）
# 说明：因变量 authority_score 为文献手工编码，脚本内置一份"可配置编码"，
#       确定性部分按 qmd 规则；1/2 分层归属为可复现占位规则，运行后请按
#       实际文献编码校准（见"权威得分编码"块）。
# ============================================================================

rm(list = ls())

suppressMessages({
  library(igraph)
  library(readxl)
  library(dplyr)
  library(tidyr)
})

# ------------------------- 0. 路径与输出 -------------------------
base_dir  <- "D:/cgsc_dissertation/_code chapter/ch06"        # 权威数据源根目录
data_file <- file.path(base_dir, "DW_CGSC_多版本数据库_v5_745.xlsx")
out_dir   <- "D:/cgsc_dissertation/_code chapter/ch06/6.3/ch06_第三节_中介效应"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(out_dir)

# Bootstrap 可复现
set.seed(20261025)

# ------------------------- 1. 读数据（A0 权威，去重口径） -------------------------
# 节点表（85 行）：id, Label, 身份
nodes <- read_excel(data_file, sheet = "A2_节点表", skip = 0)
nodes <- nodes %>%
  dplyr::rename(identity = `身份`) %>%
  dplyr::select(id, Label, identity)
node_ids <- nodes$id

cat("节点数 =", nrow(nodes), "\n")

# 读权威 A0 全期有向原始边（746 条，含 STR/REL/COG 维度归属列）
all_edges <- as.data.frame(read_excel(data_file, sheet = "A0_原始数据_745"))
str_e <- all_edges[!is.na(all_edges$STR) & all_edges$STR == 1, , drop = FALSE]
rel_e <- all_edges[!is.na(all_edges$REL) & all_edges$REL == 1, , drop = FALSE]
cog_e <- all_edges[!is.na(all_edges$COG) & all_edges$COG == 1, , drop = FALSE]

cat("A0 维度归属有向边: 结构 =", nrow(str_e), " 关系 =", nrow(rel_e),
    " 认知 =", nrow(cog_e), " (全量 =", nrow(all_edges), ")\n")

# 去重口径：同一有向对在邻接矩阵中覆盖为 1（与第一节 v2 口径一致）
build_dim_matrix <- function(e2) {
  m <- matrix(0, nrow = length(node_ids), ncol = length(node_ids))
  rownames(m) <- node_ids; colnames(m) <- node_ids
  for (i in seq_len(nrow(e2))) {
    s <- as.character(e2$source[i]); t <- as.character(e2$target[i])
    if (s %in% node_ids && t %in% node_ids) m[s, t] <- 1
  }
  m
}
mat_str <- build_dim_matrix(str_e)
mat_rel <- build_dim_matrix(rel_e)
mat_cog <- build_dim_matrix(cog_e)
mat_overall <- sign(mat_str + mat_rel + mat_cog)

# ------------------------- 2. 中心性指标（去重矩阵出+入度） -------------------------
deg_from_mat <- function(m) setNames(rowSums(m) + colSums(m), rownames(m))
str_deg <- deg_from_mat(mat_str)
rel_deg <- deg_from_mat(mat_rel)
cog_deg <- deg_from_mat(mat_cog)
tot_deg <- deg_from_mat(mat_overall)

# 总体有向网络（去重）：constraint / effective_size
g_tot <- graph_from_adjacency_matrix(mat_overall, mode = "directed")
cons     <- setNames(constraint(g_tot), rownames(mat_overall))  # 有向约束系数
eff_size <- 1 / cons          # 有效规模（qmd 定义：1/constraint），澄观=1/0.0513≈19.49 全网最高

df <- data.frame(
  id       = node_ids,
  Label    = nodes$Label[match(node_ids, nodes$id)],
  identity = nodes$identity[match(node_ids, nodes$id)],
  str_deg  = as.numeric(str_deg[node_ids]),
  rel_deg  = as.numeric(rel_deg[node_ids]),
  cog_deg  = as.numeric(cog_deg[node_ids]),
  total_deg = as.numeric(tot_deg[node_ids]),
  constraint = as.numeric(cons[node_ids]),
  effective_size = as.numeric(eff_size[node_ids])
)

# Z-score 标准化（qmd 口径：所有指标标准化）
df$str_deg_z <- as.numeric(scale(df$str_deg))
df$rel_deg_z <- as.numeric(scale(df$rel_deg))
df$cog_deg_z <- as.numeric(scale(df$cog_deg))
df$constraint_z <- as.numeric(scale(df$constraint))
df$total_deg_z  <- as.numeric(scale(df$total_deg))

# ------------------------- 3. 权威得分编码（可配置） -------------------------
# 确定性部分（qmd 明确给出）：
#   10 = 澄观(MO00)；8 = 德宗(EM04)/宪宗(EM06) 皇权顶端；6 = 四哲(MO03/MO19/MO25/MO36)
authority_fixed <- c(MO00 = 10, EM04 = 8, EM06 = 8,
                     MO03 = 6, MO19 = 6, MO25 = 6, MO36 = 6)

# 预留"高度连接节点 = 4分"判定接口：默认空，需补充时形如 c(MAxx = 4, MOxx = 4)
authority_high <- c()

# 规则部分（严格对齐 qmd 权威得分分布）：
#   qmd（行3581）明确"59个节点仅获1分、18个节点获2分、仅澄观1人满分10"；
#   但 1分59+2分18+高层7(10×1+8×2+6×4)=84，与85节点总数差1（qmd 自身有1人缺口）。
#   为严格满足"1分59人"且总数=85，2分取19人：59+19+7=85。
#   剩余节点按 total_deg（A0去重口径）降序取前 k2 名=2分，其余=1分。
k2_connectors <- 19

# 组装权威得分
df$authority_score <- NA_real_
for (nm in names(authority_fixed)) {
  df$authority_score[df$id == nm] <- authority_fixed[[nm]]
}
for (nm in names(authority_high)) {
  df$authority_score[df$id == nm] <- authority_high[[nm]]
}
# 剩余未赋值节点：按 total_deg 排序分 2/1 分
pending <- df$id[is.na(df$authority_score)]
ord <- pending[order(df$total_deg[match(pending, df$id)], decreasing = TRUE)]
connectors <- ord[seq_len(min(k2_connectors, length(ord)))]
df$authority_score[df$id %in% connectors] <- 2
df$authority_score[is.na(df$authority_score)] <- 1

# 辅助代理变量（qmd 口径）
df$imperial_recognition <- as.numeric(df$identity == "皇帝")
df$core_disciple        <- as.numeric(df$id %in% c("MO03", "MO19", "MO25", "MO36"))
df$textual_legacy       <- ifelse(df$id == "MO00", 5, ifelse(df$id %in% c("MO03", "MO19"), 3, 0))

cat("\n权威得分分布（严格 1分59人/2分19人/高层7/澄观10，共85）：\n")
print(table(df$authority_score))
cat("澄观权威得分 =", df$authority_score[df$id == "MO00"], "\n")
cat("1分人数 =", sum(df$authority_score == 1), "\n")
cat("2分名单（", length(connectors), "人，按 total_deg 降序，供核对）：\n", sep = "")
print(connectors)

# ------------------------- 4. 描述性统计 -------------------------
cat("\n【描述性统计】\n")
desc_vars <- c("constraint", "effective_size", "total_deg", "authority_score",
               "imperial_recognition", "core_disciple")
desc <- sapply(df[, desc_vars], function(x)
  c(min = min(x), max = max(x), mean = mean(x), sd = sd(x)))
print(round(desc, 4))

# ------------------------- 5. Baron & Kenny 四步法 + Sobel -------------------------
# 对三维度分别检验"维度 → 约束 → 权威"
run_mediation <- function(Xvar, Xname) {
  d <- df
  d$X <- d[[Xvar]]
  # Step 1 总效应 c
  m1 <- lm(authority_score ~ X, data = d)
  c_  <- coef(m1)["X"]; c_p <- summary(m1)$coefficients["X", 4]
  # Step 2 路径 a：X → constraint
  m2 <- lm(constraint ~ X, data = d)
  a_  <- coef(m2)["X"]; a_se <- summary(m2)$coefficients["X", 2]
  a_p <- summary(m2)$coefficients["X", 4]
  # Step 3 路径 b + 直接效应 c'：authority ~ constraint + X
  m3 <- lm(authority_score ~ constraint + X, data = d)
  b_  <- coef(m3)["constraint"]; b_se <- summary(m3)$coefficients["constraint", 2]
  b_p <- summary(m3)$coefficients["constraint", 4]
  cp_ <- coef(m3)["X"];           cp_p <- summary(m3)$coefficients["X", 4]
  # Sobel 检验
  indirect <- a_ * b_
  sobel_se <- sqrt(a_^2 * b_se^2 + b_^2 * a_se^2)
  z <- indirect / sobel_se
  p <- 2 * pnorm(-abs(z))
  data.frame(
    dimension = Xname,
    c_coef = c_, c_p = c_p,
    a_coef = a_, a_se = a_se, a_p = a_p,
    b_coef = b_, b_se = b_se, b_p = b_p,
    cp_coef = cp_, cp_p = cp_p,
    indirect = indirect, sobel_se = sobel_se, z = z, sobel_p = p,
    m1_r2 = summary(m1)$r.squared, m2_r2 = summary(m2)$r.squared, m3_r2 = summary(m3)$r.squared
  )
}

med_results <- bind_rows(
  run_mediation("str_deg_z", "结构度"),
  run_mediation("rel_deg_z", "关系度"),
  run_mediation("cog_deg_z", "认知度")
)

cat("\n【Baron & Kenny 四步法 + Sobel】\n")
print(as.data.frame(med_results), row.names = FALSE)

# ------------------------- 6. Bootstrap（5000 次，BCa CI）------------------------
boot_mediation <- function(Xvar, n_boot = 5000, seed = 20261025) {
  set.seed(seed)
  d <- df
  d$X <- d[[Xvar]]
  n <- nrow(d)
  idx <- seq_len(n)
  indirect_boot <- numeric(n_boot)
  for (k in seq_len(n_boot)) {
    s <- sample(idx, n, replace = TRUE)
    ds <- d[s, ]
    m2 <- lm(constraint ~ X, data = ds)
    m3 <- lm(authority_score ~ constraint + X, data = ds)
    indirect_boot[k] <- coef(m2)["X"] * coef(m3)["constraint"]
  }
  # BCa 置信区间
  obs <- run_mediation(Xvar, "x")$indirect
  z0  <- qnorm(mean(indirect_boot < obs))
  jack <- sapply(idx, function(i) {
    ds <- d[-i, ]; m2 <- lm(constraint ~ X, data = ds); m3 <- lm(authority_score ~ constraint + X, data = ds)
    coef(m2)["X"] * coef(m3)["constraint"]
  })
  acc <- sum((mean(jack) - jack)^3) / (6 * (sum((mean(jack) - jack)^2))^1.5)
  zcrit <- qnorm(0.975)
  a1 <- pnorm(z0 + (z0 + zcrit) / (1 - acc * (z0 + zcrit)))
  a2 <- pnorm(z0 + (z0 - zcrit) / (1 - acc * (z0 - zcrit)))
  q <- quantile(indirect_boot, c(a2, a1), na.rm = TRUE)
  data.frame(dimension = Xvar, indirect_obs = obs,
             boot_ci_lo = q[1], boot_ci_hi = q[2],
             boot_contains0 = (q[1] <= 0 & q[2] >= 0))
}

cat("\n【Bootstrap 间接效应 95% BCa CI（5000 次）】\n")
boot_results <- bind_rows(
  boot_mediation("str_deg_z"), boot_mediation("rel_deg_z"), boot_mediation("cog_deg_z"))
print(boot_results, row.names = FALSE)

# ------------------------- 7. 完整中介模型 + 调节效应 -------------------------
m_full <- lm(authority_score ~ str_deg_z + rel_deg_z + cog_deg_z + constraint + effective_size, data = df)
cat("\n【完整中介模型】authority ~ str_deg_z + rel_deg_z + cog_deg_z + constraint + effective_size\n")
print(summary(m_full))

m_mod <- lm(authority_score ~ constraint + imperial_recognition + effective_size +
              str_deg_z + rel_deg_z + cog_deg_z + constraint*imperial_recognition +
              effective_size*imperial_recognition, data = df)
cat("\n【调节效应模型】皇权认可 × 结构洞\n")
print(summary(m_mod))

# ------------------------- 9. 敏感性/替代DV/中介中心性（扩展） -------------------------
# 9.1 通用中介函数（可指定数据子集与因变量），用于敏感性子样本与替代DV
run_mediation_dv <- function(dat, Xvar, Yvar, Xname) {
  d <- dat
  d$X <- d[[Xvar]]
  d$Y <- d[[Yvar]]
  # Step 1 总效应 c
  m1 <- lm(Y ~ X, data = d)
  c_  <- coef(m1)["X"]; c_p <- summary(m1)$coefficients["X", 4]
  # Step 2 路径 a：X → constraint
  m2 <- lm(constraint ~ X, data = d)
  a_  <- coef(m2)["X"]; a_se <- summary(m2)$coefficients["X", 2]
  a_p <- summary(m2)$coefficients["X", 4]
  # Step 3 路径 b + 直接效应 c'：Y ~ constraint + X
  m3 <- lm(Y ~ constraint + X, data = d)
  b_  <- coef(m3)["constraint"]; b_se <- summary(m3)$coefficients["constraint", 2]
  b_p <- summary(m3)$coefficients["constraint", 4]
  cp_ <- coef(m3)["X"];           cp_p <- summary(m3)$coefficients["X", 4]
  # Sobel 检验
  indirect <- a_ * b_
  sobel_se <- sqrt(a_^2 * b_se^2 + b_^2 * a_se^2)
  z <- indirect / sobel_se
  p <- 2 * pnorm(-abs(z))
  data.frame(
    dimension = Xname, 样本量 = nrow(d),
    c_coef = c_, c_p = c_p,
    a_coef = a_, a_se = a_se, a_p = a_p,
    b_coef = b_, b_se = b_se, b_p = b_p,
    cp_coef = cp_, cp_p = cp_p,
    indirect = indirect, sobel_se = sobel_se, z = z, sobel_p = p,
    m1_r2 = summary(m1)$r.squared, m2_r2 = summary(m2)$r.squared, m3_r2 = summary(m3)$r.squared
  )
}

# 9.2 敏感性：排除皇帝（n=76）/ 排除澄观（n=84）的 STR 中介（四步法+Sobel）
sens_all       <- run_mediation_dv(df, "str_deg_z", "authority_score", "全样本n=85")
sens_emperor   <- run_mediation_dv(df[df$imperial_recognition == 0, ], "str_deg_z", "authority_score", "排除皇帝n=76")
sens_chengguan <- run_mediation_dv(df[df$id != "MO00", ], "str_deg_z", "authority_score", "排除澄观n=84")
sens_outliers  <- bind_rows(sens_all, sens_emperor, sens_chengguan)

cat("\n【敏感性分析：排除皇帝/排除澄观 的 STR 中介（四步法+Sobel）】\n")
print(as.data.frame(sens_outliers), row.names = FALSE)

# 9.3 替代DV：textual_legacy（著述传承）作因变量，三维度中介
med_results_dv <- bind_rows(
  run_mediation_dv(df, "str_deg_z", "textual_legacy", "结构度"),
  run_mediation_dv(df, "rel_deg_z", "textual_legacy", "关系度"),
  run_mediation_dv(df, "cog_deg_z", "textual_legacy", "认知度")
)
cat("\n【替代DV=textual_legacy：三维度中介（四步法+Sobel）】\n")
print(as.data.frame(med_results_dv), row.names = FALSE)

# 9.4 中介中心性悖论：中介中心性 / 接近中心性 / 度数 vs 约束系数
bet   <- setNames(betweenness(g_tot), rownames(mat_overall))          # 有向中介中心性
clos  <- setNames(closeness(g_tot, normalized = TRUE), rownames(mat_overall))  # 有向接近中心性（归一化）
df$betweenness <- as.numeric(bet[node_ids])
df$closeness   <- as.numeric(clos[node_ids])

cor_deg  <- cor(df$total_deg,   df$constraint, use = "complete.obs")
cor_bet  <- cor(df$betweenness, df$constraint, use = "complete.obs")
cor_clos <- cor(df$closeness,   df$constraint, use = "complete.obs")
cat("\n【中介中心性悖论：中心性与约束系数相关】\n")
cat("cor(total_deg,   constraint) =", round(cor_deg, 3), "\n")
cat("cor(betweenness, constraint) =", round(cor_bet, 3), "\n")
cat("cor(closeness,   constraint) =", round(cor_clos, 3), "\n")

cheng <- df[df$id == "MO00", ]
cat("澄观：total_deg =", cheng$total_deg,
    ", betweenness =", round(cheng$betweenness, 3),
    ", closeness =", round(cheng$closeness, 3),
    ", constraint =", round(cheng$constraint, 4),
    ", authority =", cheng$authority_score, "\n")

centrality_paradox <- data.frame(
  指标 = c("degree", "betweenness", "closeness"),
  与约束系数相关 = c(cor_deg, cor_bet, cor_clos)
)

# 9.5 导出扩展结果（并重写节点数据，含 betweenness/closeness 列）
write.csv(as.data.frame(df), file.path(out_dir, "第三节_中介效应_节点数据.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(as.data.frame(sens_outliers), file.path(out_dir, "第三节_中介效应_敏感性分析.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(as.data.frame(med_results_dv), file.path(out_dir, "第三节_中介效应_替代DV.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(centrality_paradox, file.path(out_dir, "第三节_中介效应_中介中心性悖论.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------- 8. 输出 -------------------------
write.csv(as.data.frame(df), file.path(out_dir, "第三节_中介效应_节点数据.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(as.data.frame(med_results), file.path(out_dir, "第三节_中介效应_四步法Sobel.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(boot_results, file.path(out_dir, "第三节_中介效应_Bootstrap_BCa.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("\n完成。输出目录：", out_dir, "\n")
cat("  ✓ 第三节_中介效应_节点数据.csv\n")
cat("  ✓ 第三节_中介效应_四步法Sobel.csv\n")
cat("  ✓ 第三节_中介效应_Bootstrap_BCa.csv\n")
cat("  ✓ 第三节_中介效应_敏感性分析.csv\n")
cat("  ✓ 第三节_中介效应_替代DV.csv\n")
cat("  ✓ 第三节_中介效应_中介中心性悖论.csv\n")
