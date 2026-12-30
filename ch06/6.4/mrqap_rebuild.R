# ============================================================================
# MRQAP 重建脚本（基于权威数据源 DW_CGSC_多版本数据库_v5_745.xlsx：
#   A2_节点表 + T1-T4 有向四期，746 有向权威口径）
# 方法论依据：修改后_第四节_帝网之体_结构决定因素_85节点.md "变量操作化"
#   Y  = 关系矩阵（有向加权 / 无向加权 / 有向无加权）
#   X1 = 身份同质性（对称 0/1）
#   X2 = 时间邻近性 = 1/(|birth_i - birth_j| + 1)，缺失用中位数填补
#   X3 = 澄观连接（i 或 j 为 MO00）
# ============================================================================

rm(list = ls())
out_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.4/mrqap_rebuild"
if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(out_dir)
options(stringsAsFactors = FALSE)

library(readxl)
library(sna)

set.seed(20261025)

f <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"  # 权威数据源（746）
nodes <- as.data.frame(read_excel(f, sheet = "A2_节点表"))
# 四期有向边表（T1-T4，v5_745 权威）
edges_sheets <- list(
  P1 = "T1_745_P1_有向",
  P2 = "T2_745_P2_有向",
  P3 = "T3_745_P3_有向",
  P4 = "T4_745_P4_有向"
)

n <- nrow(nodes)
ids <- nodes$id
idx <- setNames(1:n, ids)
cg <- which(ids == "MO00")
cat("n =", n, "澄观 index =", cg, "\n")

# ---- 身份向量 ----
identity <- nodes$身份
cat("身份分布:\n"); print(table(identity))

# ---- 出生年（中位数填补） ----
birth <- nodes$birth_year
birth_med <- median(birth, na.rm = TRUE)
cat("birth median =", birth_med, " NA count =", sum(is.na(birth)), "\n")
birth[is.na(birth)] <- birth_med

# ---- 构建四期有向邻接（0/1），读取 T1-T4 有向四期 ----
period_levels <- c("P1", "P2", "P3", "P4")
period_mats <- list()
for (p in period_levels) {
  m <- matrix(0, n, n)
  sub <- as.data.frame(read_excel(f, sheet = edges_sheets[[p]]))
  for (i in seq_len(nrow(sub))) {
    s <- sub$source[i]; t <- sub$target[i]
    if (s %in% ids && t %in% ids) {
      m[idx[s], idx[t]] <- 1
    }
  }
  period_mats[[p]] <- m
  cat(p, "edges =", sum(m), "\n")
}

# ---- Y: 有向加权 = 边出现的期数（1-4） ----
Y_dir_w <- period_mats[[1]] + period_mats[[2]] + period_mats[[3]] + period_mats[[4]]
cat("Y_dir_w total edge-periods =", sum(Y_dir_w), "\n")

# ---- Y: 有向无加权 = 任一期出现 ----
Y_dir_uw <- (Y_dir_w > 0) * 1
cat("Y_dir_uw total edges =", sum(Y_dir_uw), "\n")

# ---- Y: 无向加权 = 合并双向，取最大期数 ----
Y_und_w <- matrix(0, n, n)
for (i in 1:n) for (j in 1:n) {
  Y_und_w[i, j] <- max(Y_dir_w[i, j], Y_dir_w[j, i])
}
diag(Y_und_w) <- 0
cat("Y_und_w total (upper triangle) =", sum(Y_und_w[upper.tri(Y_und_w)]), "\n")

# ---- X1: 身份同质性 ----
X1 <- outer(identity, identity, "==") * 1
diag(X1) <- 0

# ---- X2: 时间邻近性 ----
bdiff <- abs(outer(birth, birth, "-"))
X2 <- 1 / (bdiff + 1)
diag(X2) <- 0

# ---- X3: 澄观连接（i 或 j 为 MO00） ----
X3 <- matrix(0, n, n)
X3[cg, ] <- 1; X3[, cg] <- 1
diag(X3) <- 0

# ---- 子群 X3 分解 ----
# 法脉：与僧人相连（MO00 自身除外）
# 文化：与官员相连
# 政教：与皇帝相连
is_monk <- identity == "僧人"
is_off  <- identity == "官员"
is_emp  <- identity == "皇帝"

X3_monk <- matrix(0, n, n)
X3_off  <- matrix(0, n, n)
X3_emp  <- matrix(0, n, n)

# i=MO00, j=other
for (j in 1:n) {
  if (j == cg) next
  if (is_monk[j]) { X3_monk[cg, j] <- 1; X3_monk[j, cg] <- 1 }
  if (is_off[j])  { X3_off[cg, j]  <- 1; X3_off[j, cg]  <- 1 }
  if (is_emp[j])  { X3_emp[cg, j]  <- 1; X3_emp[j, cg]  <- 1 }
}
cat("X3_monk dyads =", sum(X3_monk[upper.tri(X3_monk)]),
    " X3_off =", sum(X3_off[upper.tri(X3_off)]),
    " X3_emp =", sum(X3_emp[upper.tri(X3_emp)]), "\n")

# ---- 工具：自写 MRQAP 置换检验（避免 sna::netlm 的模式约束） ----
# 对有向网络：用所有 i≠j 的有向对；对无向网络：用上三角 i<j
run_mrqap <- function(Ymat, Xarray, mode = "digraph", reps = 500, label = "",
                       var_names = NULL) {
  p <- dim(Xarray)[3]
  if (is.null(var_names)) {
    nm <- dimnames(Xarray)[[3]]
    if (is.null(nm) || length(nm) != p) nm <- paste0("X", 1:p)
  } else {
    nm <- var_names
  }
  n <- nrow(Ymat)

  # 选择回归使用的索引
  if (mode == "digraph") {
    idx <- which(row(Ymat) != col(Ymat))
  } else {
    idx <- which(upper.tri(Ymat))
  }
  yv <- as.vector(Ymat)[idx]
  Xv <- matrix(NA, length(idx), p)
  if (length(nm) == p) colnames(Xv) <- nm else {
    cat("DEBUG nm length =", length(nm), "p =", p, "nm =", nm, "\n")
    colnames(Xv) <- paste0("V", 1:p)
  }
  for (k in 1:p) Xv[, k] <- as.vector(Xarray[, , k])[idx]

  # 观测 OLS
  df <- data.frame(y = yv, Xv)
  fit <- lm(y ~ ., data = df)
  obs <- coef(summary(fit))
  all_names <- c("(Intercept)", nm)
  # 按位置对齐：lm 返回顺序恒为 (Intercept) + 预测变量
  ncoef <- length(coef(fit))
  obs_beta <- rep(NA_real_, length(all_names))
  obs_t <- rep(NA_real_, length(all_names))
  obs_beta[1:ncoef] <- obs[, "Estimate"][1:ncoef]
  obs_t[1:ncoef] <- obs[, "t value"][1:ncoef]

  # QAP 置换：同时置换 Y 的行与列（节点重标），X 保持不变
  perm_beta <- matrix(NA, reps, p + 1)
  colnames(perm_beta) <- c("(Intercept)", nm)
  for (r in 1:reps) {
    perm <- sample(n)
    Yp <- Ymat[perm, perm]
    yv_perm <- as.vector(Yp)[idx]
    dfp <- data.frame(y = yv_perm, Xv)
    fp <- lm(y ~ ., data = dfp)
    cf <- coef(fp)
    # 按位置对齐
    perm_beta[r, 1:length(cf)] <- cf
  }

  # 置换 p 值（双侧：|perm| >= |obs|）
  qap_p <- rep(NA, p + 1)
  for (k in 1:(p + 1)) {
    if (is.na(obs_beta[k])) { qap_p[k] <- NA; next }
    qap_p[k] <- mean(abs(perm_beta[, k]) >= abs(obs_beta[k]), na.rm = TRUE)
  }

  out <- data.frame(
    model = rep(label, length(all_names)),
    variable = as.character(all_names),
    beta = round(as.numeric(obs_beta), 4),
    t_ols = round(as.numeric(obs_t), 3),
    p_qap = round(as.numeric(qap_p), 4),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
  out$sig <- ifelse(is.na(out$p_qap), "—",
             ifelse(out$p_qap < 0.001, "***",
             ifelse(out$p_qap < 0.01, "**",
             ifelse(out$p_qap < 0.05, "*", "ns"))))
  attr(out, "rsq") <- summary(fit)$r.squared
  attr(out, "adj.rsq") <- summary(fit)$adj.r.squared
  return(out)
}

# ---- 三重设定 ----
cat("\n===== 三重设定 MRQAP =====\n")

Xall <- array(c(X1, X2, X3), dim = c(n, n, 3),
              dimnames = list(NULL, NULL, c("身份同质性", "时间邻近性", "澄观连接")))

# M1: 有向加权
m1 <- run_mrqap(Y_dir_w, Xall, mode = "digraph", reps = 500, label = "有向加权")
print(m1); cat("R² =", round(attr(m1, "rsq"), 4), "\n")

# M2: 无向加权（mode="graph"）
m2 <- run_mrqap(Y_und_w, Xall, mode = "graph", reps = 500, label = "无向加权")
print(m2); cat("R² =", round(attr(m2, "rsq"), 4), "\n")

# M3: 有向无加权
m3 <- run_mrqap(Y_dir_uw, Xall, mode = "digraph", reps = 500, label = "有向无加权")
print(m3); cat("R² =", round(attr(m3, "rsq"), 4), "\n")

three_models <- rbind(m1, m2, m3)
write.csv(three_models, "_mrqap_three_models.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---- 三子群分解（总体，有向加权） ----
cat("\n===== 三子群分解（有向加权） =====\n")
Xsub <- array(c(X1, X2, X3_monk, X3_off, X3_emp),
              dim = c(n, n, 5),
              dimnames = list(NULL, NULL,
                c("身份同质性", "时间邻近性", "澄观·法脉", "澄观·文化", "澄观·政教")))
sub_res <- run_mrqap(Y_dir_w, Xsub, mode = "digraph", reps = 500, label = "三子群分解")
print(sub_res); cat("R² =", round(attr(sub_res, "rsq"), 4), "\n")
write.csv(sub_res, "_mrqap_subgroup.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---- 四期分时期 MRQAP ----
cat("\n===== 四期分时期 MRQAP =====\n")
period_results <- list()
period_sub_results <- list()

for (p in period_levels) {
  Yp <- period_mats[[p]]
  active <- which(rowSums(Yp) + colSums(Yp) > 0)
  nact <- length(active)
  cat("\n---", p, "active nodes =", nact, "edges =", sum(Yp), "---\n")

  Ys <- Yp[active, active]
  ids_s <- ids[active]
  id_s <- identity[active]
  br_s <- birth[active]
  cg_s <- which(ids_s == "MO00")

  # X1, X2, X3 on subnetwork
  X1s <- outer(id_s, id_s, "==") * 1
  diag(X1s) <- 0
  bdiff_s <- abs(outer(br_s, br_s, "-"))
  X2s <- 1 / (bdiff_s + 1); diag(X2s) <- 0
  X3s <- matrix(0, nact, nact)
  if (length(cg_s) > 0) { X3s[cg_s, ] <- 1; X3s[, cg_s] <- 1; diag(X3s) <- 0 }

  Xall_s <- array(c(X1s, X2s, X3s), dim = c(nact, nact, 3),
                  dimnames = list(NULL, NULL, c("身份同质性", "时间邻近性", "澄观连接")))

  # 主模型（澄观总效应）
  if (sum(Ys) > 5 && nact > 5) {
    r <- run_mrqap(Ys, Xall_s, mode = "digraph", reps = 500, label = p)
    period_results[[p]] <- r
    print(r)
    cat("R² =", round(attr(r, "rsq"), 4), "\n")

    # 子群分解
    is_m <- id_s == "僧人"; is_o <- id_s == "官员"; is_e <- id_s == "皇帝"
    Xm <- matrix(0, nact, nact); Xo <- matrix(0, nact, nact); Xe <- matrix(0, nact, nact)
    if (length(cg_s) > 0) {
      for (j in 1:nact) {
        if (j == cg_s) next
        if (is_m[j]) { Xm[cg_s, j] <- 1; Xm[j, cg_s] <- 1 }
        if (is_o[j]) { Xo[cg_s, j] <- 1; Xo[j, cg_s] <- 1 }
        if (is_e[j]) { Xe[cg_s, j] <- 1; Xe[j, cg_s] <- 1 }
      }
    }
    Xsub_s <- array(c(X1s, X2s, Xm, Xo, Xe),
                    dim = c(nact, nact, 5),
                    dimnames = list(NULL, NULL,
                      c("身份同质性", "时间邻近性", "法脉", "文化", "政教")))
    rs <- run_mrqap(Ys, Xsub_s, mode = "digraph", reps = 500, label = paste0(p, "_sub"))
    period_sub_results[[p]] <- rs
    print(rs)
  } else {
    cat("  网络过小，跳过 MRQAP\n")
  }
}

# 汇总四期澄观系数
cat("\n===== 四期澄观系数汇总 =====\n")
cg_betas <- sapply(period_results, function(r) {
  i <- which(r$variable == "澄观连接")
  c(beta = r$beta[i], p = r$p[i], sig = r$sig[i])
})
print(cg_betas)

# 写出四期结果
all_period <- do.call(rbind, period_results)
write.csv(all_period, "_mrqap_periods.csv", row.names = FALSE, fileEncoding = "UTF-8")
all_period_sub <- do.call(rbind, period_sub_results)
write.csv(all_period_sub, "_mrqap_periods_sub.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---- 澄观四期出入度（从 period_mats 直接算） ----
cat("\n===== 澄观四期出入度 =====\n")
deg_table <- data.frame(period = character(), total = integer(),
                        in_deg = integer(), out_deg = integer(),
                        active_nodes = integer(), edges = integer())
for (p in period_levels) {
  Yp <- period_mats[[p]]
  act <- which(rowSums(Yp) + colSums(Yp) > 0)
  deg_table <- rbind(deg_table, data.frame(
    period = p,
    total = sum(Yp[cg, ]) + sum(Yp[, cg]),
    in_deg = sum(Yp[, cg]),
    out_deg = sum(Yp[cg, ]),
    active_nodes = length(act),
    edges = sum(Yp)
  ))
}
print(deg_table)
write.csv(deg_table, "_chengguan_degree_periods.csv", row.names = FALSE, fileEncoding = "UTF-8")

# ---- Jaccard ----
cat("\n===== Jaccard 相似性 =====\n")
jac_table <- data.frame(transition = character(), common = integer(),
                        union = integer(), jaccard = numeric(),
                        retention = numeric())
for (i in 1:3) {
  a <- period_mats[[i]]; b <- period_mats[[i+1]]
  common <- sum((a > 0) & (b > 0))
  union <- sum((a > 0) | (b > 0))
  jac <- common / union
  ret <- common / sum(a > 0)
  jac_table <- rbind(jac_table, data.frame(
    transition = paste0(period_levels[i], "->", period_levels[i+1]),
    common = common, union = union,
    jaccard = round(jac, 4), retention = round(ret, 4)
  ))
}
print(jac_table)
write.csv(jac_table, "_jaccard_stability.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("\n===== 全部完成 =====\n")
