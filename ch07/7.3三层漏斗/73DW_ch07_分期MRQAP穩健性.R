# ============================================================
# 73DW_ch07_分期MRQAP穩健性.R
# 第四节「分期稳健性」补充计算
# ------------------------------------------------------------
# 目的：检验第四节三层漏斗结论对「分期」处理的敏感性
#   (1) 逐期 QAP 相关（描述性：每期 M1 仅 2–4 对，p 值不可靠，故只报 r 与样本量）
#   (2) 逐期 MRQAP（netlm）：考察分期后模型能否识别
#   (3) 留一期法（drop-one-period）：去一期、合其余三期重估，看 β 与 R² 是否稳
# 输入：D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx
# 口径：与 73DW_ch07_三层漏斗MRQAP_第三节.R 完全一致（无向化加权、M1 1.00/M2 0.80/
#       M3 0.85、M23=pmax、置换 1000 次 seed 42、sna::netlm(nullhyp="qap")）
# ============================================================

DIR_HERE <- "D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗"
DIR_OUT  <- file.path(DIR_HERE, "_output")
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)
SEED <- 42L
REPS <- 1000L

suppressPackageStartupMessages({
  library(readxl); library(sna)
})

DATA_FILE <- Sys.getenv("DATA73",
  "D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx")
nd <- as.data.frame(readxl::read_excel(DATA_FILE, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(DATA_FILE, sheet = "edges_746"))
nd$id <- as.character(nd$id); nd$Label <- as.character(nd$Label)
ed$source <- as.character(ed$source); ed$target <- as.character(ed$target)
ed$relationship_type <- as.character(ed$relationship_type)
ed$period <- as.character(ed$period)

n <- nrow(nd); ids <- nd$id
cg <- ids[nd$Label == "澄观"]
ego <- ed[(ed$source == cg) | (ed$target == cg), ]

layer_types <- list(
  M1 = c("遇恩得度", "历九朝", "召译不空译场", "七帝门师", "诏译赐号"),
  M2 = c("请法", "请法作序", "奉勅译经", "留住", "请法护法", "迎请"),
  M3 = c("结交最深", "《华严纲要》", "或从戒训", "为其撰著", "为其作序")
)
layer_w <- c(M1 = 1.00, M2 = 0.80, M3 = 0.85)

build_M <- function(lyr, rows) {
  M <- matrix(0, n, n, dimnames = list(ids, ids))
  w <- layer_w[[lyr]]
  r <- rows[rows$relationship_type %in% layer_types[[lyr]], ]
  if (nrow(r)) {
    ii <- match(r$source, ids); jj <- match(r$target, ids)
    keep <- !is.na(ii) & !is.na(jj)
    for (k in which(keep)) { M[ii[k], jj[k]] <- w; M[jj[k], ii[k]] <- w }
  }
  M
}
npair <- function(M) sum(M[lower.tri(M, diag = FALSE)] > 0)
mk3 <- function(rows) {
  L <- lapply(names(layer_types), function(x) build_M(x, rows))
  names(L) <- names(layer_types)
  L$M23 <- pmax(L$M2, L$M3)
  L
}
get_rsq <- function(m) {
  y <- m$fitted.values + m$residuals
  1 - sum(m$residuals^2) / sum((y - mean(y))^2)
}
qap_cor <- function(m1, m2, reps = REPS, seed = SEED) {
  set.seed(seed)
  idx <- lower.tri(m1, diag = TRUE)
  v1 <- m1[idx]; v2 <- m2[idx]
  obs <- cor(v1, v2)
  perm <- replicate(reps, cor(v1, sample(v2)))
  list(obs = obs, p = mean(abs(perm) >= abs(obs)))
}

cat("【全期基线】\n")
A <- mk3(ego)
cat(sprintf("  M1 %d 对 / M2 %d 对 / M3 %d 对 / M23 %d 对\n",
            npair(A$M1), npair(A$M2), npair(A$M3), npair(A$M23)))

# ── 1. 逐期 QAP（描述性） ───────────────────────────────────
PER <- c("P1", "P2", "P3", "P4")
rows_per <- list()
for (p in PER) {
  L <- mk3(ego[ego$period == p, ])
  q12 <- qap_cor(L$M1, L$M2); q23 <- qap_cor(L$M2, L$M3); q13 <- qap_cor(L$M1, L$M3)
  rows_per[[p]] <- data.frame(
    时期 = p,
    M1对 = npair(L$M1), M2对 = npair(L$M2), M3对 = npair(L$M3),
    r12 = round(q12$obs, 4), p12 = round(q12$p, 3),
    r23 = round(q23$obs, 4), p23 = round(q23$p, 3),
    r13 = round(q13$obs, 4), p13 = round(q13$p, 3),
    stringsAsFactors = FALSE)
}
per_tab <- do.call(rbind, rows_per)
write.csv(per_tab, file.path(DIR_OUT, "tbl-s7-3-period-qap.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n【逐期 QAP】（描述性；M1 每期仅 2–4 对）\n"); print(per_tab, row.names = FALSE)

# ── 2. 逐期 MRQAP（考察可否识别） ───────────────────────────
per_mod <- list()
for (p in PER) {
  L <- mk3(ego[ego$period == p, ])
  if (npair(L$M1) < 6 || npair(L$M2) < 6) {
    per_mod[[p]] <- data.frame(时期 = p, 模型 = "M2 ~ M1", 项 = "M1",
      系数 = NA, t值 = NA, p值 = NA, R2 = NA, 备注 = "自变量非零格过少，不作估计",
      stringsAsFactors = FALSE)
    next
  }
  set.seed(SEED); f1 <- netlm(L$M2, list(L$M1), nullhyp = "qap", reps = REPS)
  per_mod[[p]] <- data.frame(时期 = p, 模型 = "M2 ~ M1", 项 = "M1",
    系数 = round(as.numeric(f1$coefficients)[2], 3),
    t值 = round(as.numeric(f1$tstat)[2], 2),
    p值 = round(as.numeric(f1$pgreqabs)[2], 3),
    R2 = round(get_rsq(f1), 4), 备注 = "", stringsAsFactors = FALSE)
}
pm_tab <- do.call(rbind, per_mod)
write.csv(pm_tab, file.path(DIR_OUT, "tbl-s7-3-period-mrqap.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n【逐期 MRQAP：M2 ~ M1】\n"); print(pm_tab, row.names = FALSE)

# ── 3. 留一期法（drop-one-period） ──────────────────────────
doo <- list()
for (k in PER) {
  keep <- ego$period != k
  L <- mk3(ego[keep, ])
  set.seed(SEED)
  f1 <- netlm(L$M2, list(L$M1), nullhyp = "qap", reps = REPS)
  f2 <- netlm(L$M3, list(L$M2, L$M1), nullhyp = "qap", reps = REPS)
  doo[[k]] <- data.frame(
    剔除 = k, 边数 = sum(keep),
    M1对 = npair(L$M1), M2对 = npair(L$M2), M3对 = npair(L$M3),
    b_M2M1 = round(as.numeric(f1$coefficients)[2], 3),
    p_M2M1 = round(as.numeric(f1$pgreqabs)[2], 3),
    R2_M2M1 = round(get_rsq(f1), 4),
    b_M3_M2 = round(as.numeric(f2$coefficients)[2], 3),
    p_M3_M2 = round(as.numeric(f2$pgreqabs)[2], 3),
    b_M3_M1 = round(as.numeric(f2$coefficients)[3], 3),
    p_M3_M1 = round(as.numeric(f2$pgreqabs)[3], 3),
    R2_M3 = round(get_rsq(f2), 4),
    stringsAsFactors = FALSE)
}
doo_tab <- do.call(rbind, doo)
write.csv(doo_tab, file.path(DIR_OUT, "tbl-s7-3-dropone.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n【留一期法】\n"); print(doo_tab, row.names = FALSE)

cat("\n完成。\n")
