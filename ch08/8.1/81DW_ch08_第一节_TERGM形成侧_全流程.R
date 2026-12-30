# ============================================================
# 81DW_ch08_第一节_TERGM形成侧_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第一章第一节「帝网之成」唯一出口
#
# 用途：为 ch08 第一节（形成机制与节点属性驱动）全部表、图与正文数字提供唯一出口。
#   阶段 A —— 由权威 85 节点簿重算四期网络与期间基本指标，写 CSV；
#   阶段 B —— 按「形成侧 / 消解侧」两侧二部 MPLE 估计五模型，bootstrap 求 SE 与 95% CI；
#   阶段 C —— 由 M5 拟合值模拟网络，做 Bootstrap GOF；
#   阶段 D —— 导出出版级图（澄观效应跨模型比较、GOF 四统计量）。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份（僧人 46、官员 30、皇帝 9）
#     · edges_746   ：746 行有向记录，source / target / period（P1 45、P2 219、P3 253、P4 229）
#   旧数据（TERGM1 81 节点、TERGM2 686 条）一律不用。
#
# 口径说明（务必与正文一致）：
#   1. 顶点集固定为 nodes_total 之 85 人；四期各建 85×85 有向邻接阵，非当期出现者记孤立点。
#      故 P1 密度 = 45 / (85×84) = 0.0063，与正文相符。
#   2. 同期内 (source,target) 重复记录先折为一条「有边」，不按关系类型加权（加权另见第三节方案 B）。
#   3. 形成侧：仅取 t−1 期无边的 dyad，因变量为 t 期是否新成边；
#      消解侧：仅取 t−1 期有边的 dyad，因变量为 t 期是否延续。
#      两侧分别估计，互不污染，此即正文「形成侧分离于消解侧」之实现。
#   4. edges 项在 dyad 层面即截距项（每条 dyad 的 edges 变更统计量恒为 1）。
#   5. nodecov(x) 之 dyad 统计量取 x_i + x_j（ergm 定义）；isCG 为澄观标识（MO00），
#      isOff 为官员标识，isMonk 为僧人标识（含澄观）。
#   6. 标准误与置信区间取「dyad 聚类 bootstrap」：以 (i,j) 为簇，含跨期全部观测，
#      有放回抽 R 次；SE 取 bootstrap 系数标准差，95% CI 取 2.5/97.5 百分位。
#   7. AIC 为 MPLE 尺度（同一 dyad 样本，模型间可比），非完整似然 AIC，正文须注明。
#   8. GOF：由 M5 两侧拟合概率逐 dyad 抽样生成 t 期网络，重复 R_GOF 次，
#      比较边数/平均度/三角数/传递性与观测值；ppp 为双侧后验预测 p 值。
#
# 产出：本目录 _output/ 下 tbl-s8-1-*.csv、_output/图表/fig-s8-1-*.png、日志 _run.log
# 运行：Rscript --encoding=UTF-8 "81DW_ch08_第一节_TERGM形成侧_全流程.R"
# 依赖：readxl、igraph、network（btergm 仅用于对照，非必需）
# ============================================================

suppressPackageStartupMessages({ library(readxl); library(igraph) })

BASE  <- "D:/cgsc_dissertation/_code chapter/ch08/8.1"
OUT   <- file.path(BASE, "_output")
FIG   <- file.path(OUT, "图表")
XLSX  <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"
DATA85 <- XLSX

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

## ---- 参数：小样本速验时可改 R_BOOT = 50、R_GOF = 20 ----
R_BOOT <- as.integer(Sys.getenv("R_BOOT", "500"))
R_GOF  <- as.integer(Sys.getenv("R_GOF", "100"))
SEED   <- 20261116L
PERIOD <- c("P1", "P2", "P3", "P4")
set.seed(SEED)

say <- function(...) cat(..., "\n")
wr <- function(df, name) {
  write.csv(df, file.path(OUT, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("写出：", name, ".csv  ", nrow(df), " 行 x ", ncol(df), " 列")
}

# ============================================================
# 0. 读数据，校口径
# ============================================================
nd <- as.data.frame(readxl::read_excel(DATA85, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(DATA85, sheet = "edges_746"))
names(nd)[1:2] <- c("id", "label")
names(ed)[1:2] <- c("source", "target")

stopifnot(nrow(nd) == 85, all(c("id", "label", "身份") %in% names(nd)))
stopifnot(all(ed$source %in% nd$id), all(ed$target %in% nd$id))
stopifnot(!any(ed$source == ed$target))

ids <- nd$id
ntot <- length(ids)
say("节点 ", ntot, "；边 ", nrow(ed), "；身份：",
    paste(names(table(nd$身份)), as.integer(table(nd$身份)), sep = "=", collapse = " / "))

# 节点属性
nd$isCG   <- as.integer(nd$id == "MO00")
nd$isOff  <- as.integer(nd$身份 == "官员")
nd$isMonk <- as.integer(nd$身份 == "僧人")
CG_ID <- nd$id[nd$isCG == 1]
say("澄观标识：", CG_ID, "（", nd$label[nd$isCG == 1], "）")

# ============================================================
# 1. 四期网络（85 顶点固定，同期内重复记录折为一条有边）
# ============================================================
edge_tbl <- list()
A <- list()
for (p in PERIOD) {
  e <- ed[ed$period == p, c("source", "target")]
  e <- unique(e)
  edge_tbl[[p]] <- e
  m <- matrix(0L, ntot, ntot, dimnames = list(ids, ids))
  m[cbind(match(e$source, ids), match(e$target, ids))] <- 1L
  A[[p]] <- m
  say(p, "：边 ", nrow(e), "，密度 ", sprintf("%.4f", nrow(e) / (ntot * (ntot - 1))))
}

# 期间基本指标（含澄观出/入度与中介中心性）
basic <- data.frame()
for (p in PERIOD) {
  m <- A[[p]]
  g <- graph_from_adjacency_matrix(m, mode = "directed", diag = FALSE)
  deg_out <- rowSums(m); deg_in <- colSums(m)
  bp <- betweenness(g, directed = TRUE, normalized = TRUE)
  cl <- closeness(g, v = CG_ID, mode = "all", normalized = TRUE)
  nbr <- sum(m[CG_ID, ] > 0 | m[, CG_ID] > 0)
  basic <- rbind(basic, data.frame(
    期 = p,
    节点数 = ntot,
    有边节点数 = sum(deg_out + deg_in > 0),
    边数 = sum(m),
    密度 = round(sum(m) / (ntot * (ntot - 1)), 4),
    平均度 = round(mean(deg_out + deg_in), 3),
    三角数 = sum(count_triangles(as_undirected(g, mode = "collapse"))) / 3,
    传递性 = round(transitivity(as_undirected(g, mode = "collapse"), type = "global"), 4),
    澄观唯一邻居数 = nbr,
    澄观出度 = sum(m[CG_ID, ]),
    澄观入度 = sum(m[, CG_ID]),
    澄观中介中心性 = round(bp[[CG_ID]], 4),
    澄观接近中心性 = round(cl, 4)
  ))
}
wr(basic, "tbl-s8-1-period-basic")

# 澄观四期指标单表（供第一节正文或附录直接引用，与上表同一口径）
wr(basic[, c("期", "澄观唯一邻居数", "澄观出度", "澄观入度",
             "澄观中介中心性", "澄观接近中心性", "平均度", "密度")],
   "tbl-s8-1-chengguan-period")

# ============================================================
# 2. 两侧 dyad 样本（t = P2,P3,P4，各含一次转移）
# ============================================================
ij <- expand.grid(i = seq_len(ntot), j = seq_len(ntot), KEEP.OUT.ATTRS = FALSE)
ij <- ij[ij$i != ij$j, , drop = FALSE]
ij$id_i <- ids[ij$i]; ij$id_j <- ids[ij$j]
ij$dyad <- paste(ij$id_i, ij$id_j, sep = "->")

# 节点属性与期间度数（按当期网络计算，作可选控制变量）
attr_i <- function(v) nd[[v]][ij$i]
attr_j <- function(v) nd[[v]][ij$j]
ij$cg   <- attr_i("isCG")   + attr_j("isCG")
ij$off  <- attr_i("isOff")  + attr_j("isOff")
ij$monk <- attr_i("isMonk") + attr_j("isMonk")

deg_by_p <- lapply(PERIOD, function(p) { m <- A[[p]]; rowSums(m) + colSums(m) })
names(deg_by_p) <- PERIOD

mk_trans <- function(t) {           # t = 2,3,4
  prev <- A[[t - 1]]; cur <- A[[t]]
  d <- ij
  d$t      <- t
  d$prev   <- prev[cbind(d$i, d$j)]
  d$y      <- cur[cbind(d$i, d$j)]
  d$deg_i  <- deg_by_p[[t - 1]][d$i]
  d$deg_j  <- deg_by_p[[t - 1]][d$j]
  d$degsum <- d$deg_i + d$deg_j
  d
}
TR <- lapply(2:4, mk_trans)
dat_all <- do.call(rbind, TR)

dat_form <- dat_all[dat_all$prev == 0, ]   # 形成侧
dat_diss <- dat_all[dat_all$prev == 1, ]   # 消解侧

say("转移样本：合计 ", nrow(dat_all), " dyad-期；形成侧 ", nrow(dat_form),
    "，其中新成边 ", sum(dat_form$y), "（", sprintf("%.3f", mean(dat_form$y)), "）；消解侧 ",
    nrow(dat_diss), "，其中延续 ", sum(dat_diss$y), "（", sprintf("%.3f", mean(dat_diss$y)), "）")

# 样本构成表，供方法节核对
wr(data.frame(
  期 = c(paste0("P", 2:4), "合计"),
  转移 = c("P1→P2", "P2→P3", "P3→P4", ""),
  形成侧dyad = c(sapply(2:4, function(t) sum(dat_form$t == t)), nrow(dat_form)),
  形成侧新边 = c(sapply(2:4, function(t) sum(dat_form$y[dat_form$t == t])), sum(dat_form$y)),
  消解侧dyad = c(sapply(2:4, function(t) sum(dat_diss$t == t)), nrow(dat_diss)),
  消解侧延续 = c(sapply(2:4, function(t) sum(dat_diss$y[dat_diss$t == t])), sum(dat_diss$y))
), "tbl-s8-1-sample")

# ============================================================
# 3. 五模型设定
# ============================================================
MODELS <- list(
  M1 = list(label = "M1 基准",   terms = character(0)),
  M2 = list(label = "M2 澄观",   terms = "cg"),
  M3 = list(label = "M3 官员",   terms = "off"),
  M4 = list(label = "M4 僧人",   terms = "monk"),
  M5 = list(label = "M5 完整",   terms = c("cg", "off"))
)
TERM_LAB <- c(cg = "nodecov_isChengguan", off = "nodecov_isOfficial",
              monk = "nodecov_isMonk", degsum = "nodecov_YDegree")

# 设计矩阵直取，不经过公式环境：在 RStudio 全局环境里若有同名对象
# （如 off、cg、y），glm(y ~ cg + off) 会去找它而报错，故改用 glm.fit。
design_X <- function(dat, terms) {
  if (!length(terms)) {
    X <- matrix(1, nrow(dat), 1, dimnames = list(NULL, "(Intercept)"))
  } else {
    X <- cbind(`(Intercept)` = rep(1, nrow(dat)),
               as.matrix(dat[, terms, drop = FALSE]))
  }
  X
}

fit_side <- function(dat, terms) {
  X <- design_X(dat, terms)
  suppressWarnings(glm.fit(x = X, y = as.numeric(dat$y), family = binomial()))
}

ll_of  <- function(fit, yv) sum(dbinom(yv, 1, fit$fitted.values, log = TRUE))
aic_of <- function(fit, yv) -2 * ll_of(fit, yv) + 2 * length(fit$coefficients)

coefs_of <- function(fit, side_label) {
  cf <- fit$coefficients
  nm <- names(cf)
  nm[nm == "(Intercept)"] <- "edges"
  nm[nm %in% names(TERM_LAB)] <- TERM_LAB[nm[nm %in% names(TERM_LAB)]]
  data.frame(侧 = side_label, 项 = nm, 系数 = as.numeric(cf),
             stringsAsFactors = FALSE)
}

# dyad 聚类 bootstrap（两侧样本各自抽样，同一模型两侧共用一套抽样簇）
cluster_boot <- function(dat, terms, B = R_BOOT, seed = SEED) {
  idx_by_cl <- split(seq_len(nrow(dat)), dat$dyad)   # 预分簇，避免逐次字符串比较
  nc <- length(idx_by_cl)
  set.seed(seed)
  out <- matrix(NA_real_, B, 1 + length(terms))
  for (b in seq_len(B)) {
    if (b %% 50L == 0L) say("    bootstrap ", b, " / ", B)
    pick <- sample.int(nc, nc, replace = TRUE)
    idx <- unlist(idx_by_cl[pick], use.names = FALSE)
    sub <- dat[idx, ]
    if (length(unique(sub$y)) < 2) next
    fit <- try(fit_side(sub, terms), silent = TRUE)
    if (inherits(fit, "try-error")) next
    out[b, ] <- coefs_of(fit, "boot")$系数[seq_len(1 + length(terms))]
  }
  out
}

# ============================================================
# 4. 逐模型估计（全样本）＋ bootstrap
# ============================================================
res_side <- data.frame()
res_sum  <- data.frame()
boot_store <- list()

for (mk in names(MODELS)) {
  say("====== ", MODELS[[mk]]$label, "（", if (length(MODELS[[mk]]$terms)) paste(MODELS[[mk]]$terms, collapse = "+") else "仅截距", "）====== ")
  tm <- MODELS[[mk]]$terms
  # 形成侧
  fit_f <- fit_side(dat_form, tm)
  cf_f <- coefs_of(fit_f, "formation")
  aic_f <- aic_of(fit_f, dat_form$y)
  ll_f <- ll_of(fit_f, dat_form$y)
  bf <- cluster_boot(dat_form, tm)
  boot_store[[paste(mk, "form", sep = "_")]] <- bf
  # 消解侧（恒为 edges）
  fit_d <- fit_side(dat_diss, character(0))
  cf_d <- coefs_of(fit_d, "dissolution")
  aic_d <- aic_of(fit_d, dat_diss$y)
  bd <- cluster_boot(dat_diss, character(0))
  boot_store[[paste(mk, "diss", sep = "_")]] <- bd

  # 两侧合并明细（含 bootstrap SE、CI、p、OR）
  for (sd in c("formation", "dissolution")) {
    cf <- if (sd == "formation") cf_f else cf_d
    bt <- if (sd == "formation") bf else bd
    for (k in seq_len(nrow(cf))) {
      est <- cf$系数[k]
      bs <- if (!is.null(bt) && ncol(bt) >= k) bt[, k] else NA_real_
      se <- if (all(is.na(bs))) NA_real_ else sd(bs, na.rm = TRUE)
      lo <- if (all(is.na(bs))) NA_real_ else as.numeric(quantile(bs, 0.025, na.rm = TRUE))
      hi <- if (all(is.na(bs))) NA_real_ else as.numeric(quantile(bs, 0.975, na.rm = TRUE))
      p  <- if (all(is.na(bs))) NA_real_ else
        2 * min(mean(bs <= 0, na.rm = TRUE), mean(bs >= 0, na.rm = TRUE))
      res_side <- rbind(res_side, data.frame(
        模型 = MODELS[[mk]]$label, 侧 = sd, 项 = cf$项[k],
        系数 = round(est, 3), bootstrap_SE = round(se, 3),
        CI_2.5 = round(lo, 3), CI_97.5 = round(hi, 3),
        p_bootstrap = round(min(p, 1), 3),
        比值比_OR = round(exp(est), 2),
        显著 = ifelse(!is.na(lo) && (lo > 0 | hi < 0), "*", "ns"),
        AIC_MPLE = round(if (sd == "formation") aic_f else aic_d, 2),
        N_dyad = if (sd == "formation") nrow(dat_form) else nrow(dat_diss),
        有效bootstrap = sum(!is.na(bs))
      ))
    }
  }

  # 汇总行（五模型比较表之底稿）
  g <- function(nm) {
    v <- cf_f$系数[match(nm, cf_f$项)]
    if (is.na(v)) NA_real_ else round(v, 3)
  }
  marked <- function(nm) {
    i <- match(nm, cf_f$项)
    if (is.na(i)) return(NA_character_)
    bt <- bf[, i]
    lo <- quantile(bt, 0.025, na.rm = TRUE); hi <- quantile(bt, 0.975, na.rm = TRUE)
    if (lo > 0 | hi < 0) sprintf("%.3f*", cf_f$系数[i]) else sprintf("%.3f (ns)", cf_f$系数[i])
  }
  res_sum <- rbind(res_sum, data.frame(
    模型 = MODELS[[mk]]$label,
    Form_edges = marked("edges"),
    澄观效应 = if ("nodecov_isChengguan" %in% cf_f$项) marked("nodecov_isChengguan") else NA_character_,
    官员效应 = if ("nodecov_isOfficial" %in% cf_f$项) marked("nodecov_isOfficial") else NA_character_,
    僧人效应 = if ("nodecov_isMonk" %in% cf_f$项) marked("nodecov_isMonk") else NA_character_,
    Diss_edges = {
      bt <- bd[, 1]; lo <- quantile(bt, 0.025, na.rm = TRUE); hi <- quantile(bt, 0.975, na.rm = TRUE)
      if (lo > 0 | hi < 0) sprintf("%.3f*", cf_d$系数[1]) else sprintf("%.3f (ns)", cf_d$系数[1])
    },
    AIC_形成侧 = round(aic_f, 1),
    AIC_消解侧 = round(aic_d, 1),
    logLik_形成侧 = round(ll_f, 1),
    新成边数 = sum(dat_form$y),
    延续边数 = sum(dat_diss$y)
  ))
}

wr(res_side, "tbl-s8-1-coef-detail")
wr(res_sum,  "tbl-s8-1-tergm-compare")
say("五模型估算完成；bootstrap R = ", R_BOOT, "（dyad 聚类）")

# 澄观 / 官员 / 僧人 OR 专表
or_tbl <- res_side[res_side$项 %in% c("nodecov_isChengguan", "nodecov_isOfficial", "nodecov_isMonk") &
                     res_side$侧 == "formation", ]
or_tbl <- or_tbl[, c("模型", "项", "系数", "bootstrap_SE", "CI_2.5", "CI_97.5", "显著", "比值比_OR")]
names(or_tbl)[names(or_tbl) == "项"] <- "变量"
or_tbl$变量 <- c(nodecov_isChengguan = "isChengguan", nodecov_isOfficial = "isOfficial",
                 nodecov_isMonk = "isMonk")[or_tbl$变量]
wr(or_tbl, "tbl-s8-1-attr-or")

# 附：加度数控制之稳健性模型（不入正文主表，供审稿备查）
tm_deg <- c("cg", "off", "degsum")
fit_deg <- fit_side(dat_form, tm_deg)
bd_deg <- cluster_boot(dat_form, tm_deg)
aux <- data.frame()
for (k in seq_len(nrow(coefs_of(fit_deg, "formation")))) {
  cfk <- coefs_of(fit_deg, "formation")
  bs <- if (!is.null(bd_deg)) bd_deg[, k] else NA_real_
  aux <- rbind(aux, data.frame(
    项 = cfk$项[k], 系数 = round(cfk$系数[k], 3),
    bootstrap_SE = round(sd(bs, na.rm = TRUE), 3),
    CI_2.5 = round(quantile(bs, .025, na.rm = TRUE), 3),
    CI_97.5 = round(quantile(bs, .975, na.rm = TRUE), 3),
    比值比_OR = round(exp(cfk$系数[k]), 2)
  ))
}
aux$模型 <- "M5+度控制"
wr(aux, "tbl-s8-1-aux-degree")

# ============================================================
# 4B. 联合 TERGM：结构项 + 记忆项
#     分侧表回答「谁更容易成边」，联合模型回答「三角闭合与跨期记忆各占多少」。
#     二者口径不同、不可互相换算，正文须分别标明。
# ============================================================
suppressPackageStartupMessages({ library(network); library(ergm); library(btergm) })

nets <- list()
for (p in PERIOD) {
  nt <- network(A[[p]], directed = TRUE)
  network::set.vertex.attribute(nt, "isCG", nd$isCG)
  network::set.vertex.attribute(nt, "isOff", nd$isOff)
  network::set.vertex.attribute(nt, "isMonk", nd$isMonk)
  nets[[p]] <- nt
}
memory <- list(matrix(0, ntot, ntot, dimnames = list(ids, ids)))
for (t in 2:4) memory[[t]] <- as.matrix(nets[[t - 1]][, ])
names(memory) <- PERIOD

fit_joint <- btergm(nets ~ edges + mutual + gwesp(0.5, fixed = TRUE) +
                      nodecov("isCG") + nodecov("isOff") + edgecov(memory),
                    R = R_BOOT, verbose = FALSE)
# 澄观仅一人，重抽样本若未含 MO00 则 nodecov 退化，btergm 会给出 NA；
# 故不经 summary()，直接由 bootstrap 矩阵取可用重抽计算 CI。
est <- coef(fit_joint)
bt  <- fit_joint@boot$t
joint_tbl <- data.frame(
  项 = names(est),
  系数 = round(est, 3),
  bootstrap均值 = round(colMeans(bt, na.rm = TRUE), 3),
  CI_2.5 = round(apply(bt, 2, quantile, 0.025, na.rm = TRUE), 3),
  CI_97.5 = round(apply(bt, 2, quantile, 0.975, na.rm = TRUE), 3),
  有效bootstrap = apply(!is.na(bt), 2, sum),
  比值比_OR = round(exp(est), 2)
)
rownames(joint_tbl) <- NULL
wr(joint_tbl, "tbl-s8-1-joint")
say("联合模型记忆项（edgecov.memory）= ", round(coef(fit_joint)["edgecov.memory[[i]]"], 3))

# ============================================================
# 5. Bootstrap GOF（两侧 M5 拟合概率，逐 dyad 条件独立抽样）
# ============================================================
m5_f <- fit_side(dat_form, MODELS$M5$terms)
m5_d <- fit_side(dat_diss, character(0))
p_form <- plogis(as.vector(design_X(dat_form, MODELS$M5$terms) %*% m5_f$coefficients))
p_diss <- plogis(rep(m5_d$coefficients[[1]], nrow(dat_diss)))

# 观测统计量（逐期）
gstats <- function(m) {
  g <- graph_from_adjacency_matrix(m, mode = "directed", diag = FALSE)
  do <- rowSums(m); di <- colSums(m)
  gu <- as_undirected(g, mode = "collapse")
  list(edges = sum(m), meandeg = mean(do + di),
       tri = sum(count_triangles(gu)) / 3,
       trans = transitivity(gu, type = "global"))
}
obs <- do.call(rbind, lapply(2:4, function(t) {
  s <- gstats(A[[t]])
  data.frame(期 = paste0("P", t), 统计量 = c("边数", "平均度", "三角数", "传递性"),
             观测值 = round(unlist(s), 3))
}))

auc_pr <- function(y, p) {
  if (length(unique(y)) < 2) return(c(auc = NA, pr = NA))
  r <- rank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  auc <- (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  o <- order(p, decreasing = TRUE)
  yy <- y[o]; pp <- p[o]
  tp <- cumsum(yy); fp <- cumsum(1 - yy)
  prec <- tp / (tp + fp); rec <- tp / n1
  pr <- sum(diff(c(0, rec)) * prec)
  c(auc = auc, pr = pr)
}

# 观测 AUC / PR（两侧合并，按 prev 选用对应概率）
p_hat_all <- rep(NA_real_, nrow(dat_all))
p_hat_all[dat_all$prev == 0] <- p_form
p_hat_all[dat_all$prev == 1] <- p_diss
dat_all$p <- p_hat_all
obs_auc <- auc_pr(dat_all$y, p_hat_all)

set.seed(SEED)
sims <- vector("list", R_GOF)
for (b in seq_len(R_GOF)) {
  rows <- list()
  for (t in 2:4) {
    d <- dat_all[dat_all$t == t, ]
    ysim <- rbinom(nrow(d), 1, pmin(pmax(d$p, 1e-8), 1 - 1e-8))
    m <- matrix(0L, ntot, ntot)
    m[cbind(d$i, d$j)] <- ysim
    s <- gstats(m)
    rows[[length(rows) + 1]] <- data.frame(期 = paste0("P", t),
                                           统计量 = c("边数", "平均度", "三角数", "传递性"),
                                           模拟值 = round(unlist(s), 3))
  }
  sims[[b]] <- do.call(rbind, rows)
}
sim_all <- do.call(rbind, sims)

gof_tbl <- data.frame()
for (p in paste0("P", 2:4)) {
  for (st in c("边数", "平均度", "三角数", "传递性")) {
    o <- obs$观测值[obs$期 == p & obs$统计量 == st]
    s <- sim_all$模拟值[sim_all$期 == p & sim_all$统计量 == st]
    mean_s <- mean(s, na.rm = TRUE); sd_s <- sd(s, na.rm = TRUE)
    z <- (o - mean_s) / sd_s
    ppp <- 2 * min(mean(s >= o), mean(s <= o))
    gof_tbl <- rbind(gof_tbl, data.frame(
      期 = p, 统计量 = st, 观测值 = o, 模拟均值 = round(mean_s, 3),
      模拟标准差 = round(sd_s, 3), 标准化偏差 = round(z, 2),
      ppp = round(min(ppp, 1), 3),
      判定 = ifelse(ppp >= 0.05 & abs(z) < 1.96, "通过", "偏离")
    ))
  }
}
# 判别力两项单列
gof_tbl <- rbind(gof_tbl, data.frame(
  期 = "四期合计", 统计量 = "ROC-AUC", 观测值 = round(obs_auc["auc"], 3),
  模拟均值 = NA, 模拟标准差 = NA, 标准化偏差 = NA, ppp = NA, 判定 = "判别力"
))
gof_tbl <- rbind(gof_tbl, data.frame(
  期 = "四期合计", 统计量 = "PR-AUC", 观测值 = round(obs_auc["pr"], 3),
  模拟均值 = NA, 模拟标准差 = NA, 标准化偏差 = NA, ppp = NA, 判定 = "判别力"
))
wr(gof_tbl, "tbl-s8-1-gof")
say("GOF 完成：模拟 ", R_GOF, " 次；通过项 ",
    sum(gof_tbl$判定 == "通过"), " / ", sum(gof_tbl$判定 %in% c("通过", "偏离")))

# ============================================================
# 6. 出版级图
# ============================================================
## 6.1 澄观效应跨模型比较（M2 与 M5）
plot_cg <- res_side[res_side$侧 == "formation" & res_side$项 == "nodecov_isChengguan", ]
png(file.path(FIG, "fig-s8-1-chengguan.png"), width = 1800, height = 1200, res = 220)
par(mar = c(5, 6, 4, 2), family = "sans")
xs <- seq_len(nrow(plot_cg))
plot(xs, plot_cg$系数, type = "n", xlim = c(0.5, nrow(plot_cg) + 0.5),
     ylim = c(0, max(plot_cg$CI_97.5) * 1.15), xaxt = "n",
     xlab = "", ylab = "澄观效应（形成侧系数）", main = "澄观效应跨模型稳健性（95% bootstrap CI）")
axis(1, at = xs, labels = plot_cg$模型, tick = FALSE, cex.axis = 0.9)
abline(h = 0, lty = 2, col = "grey50")
segments(xs, plot_cg$CI_2.5, xs, plot_cg$CI_97.5, lwd = 2, col = "grey30")
points(xs, plot_cg$系数, pch = 19, cex = 1.6, col = "black")
text(xs, plot_cg$CI_97.5, labels = sprintf("%.3f (OR %.1f)", plot_cg$系数, plot_cg$比值比_OR),
     pos = 3, cex = 0.85, xpd = TRUE)
dev.off()

## 6.2 GOF 四统计量：观测 vs 模拟分布
png(file.path(FIG, "fig-s8-1-gof.png"), width = 2400, height = 1800, res = 220)
par(mfrow = c(2, 2), mar = c(4, 4.5, 3, 1), family = "sans")
sts <- c("边数", "平均度", "三角数", "传递性")
for (st in sts) {
  s <- sim_all[sim_all$统计量 == st, ]
  o <- obs[obs$统计量 == st, ]
  yl <- range(c(s$模拟值, o$观测值), na.rm = TRUE)
  yl <- yl + c(-0.04, 0.04) * diff(yl)
  boxplot(模拟值 ~ 期, data = s, col = "grey90", border = "grey55", ylim = yl,
          main = paste0(st, "（箱为 ", R_GOF, " 次模拟，红点为观测）"),
          ylab = "统计量取值", xlab = "期")
  points(seq_len(nrow(o)), o$观测值, pch = 19, col = "red", cex = 1.5)
}
dev.off()

## 6.3 四期规模与密度演化（研究设计之四期框架，一图交代）
png(file.path(FIG, "fig-s8-1-scale.png"), width = 1800, height = 1100, res = 220)
par(mar = c(4.5, 5, 3.5, 5), las = 1, family = "sans")
bps <- barplot(basic$边数, names.arg = basic$期, col = "grey86", border = "grey45",
               ylim = c(0, max(basic$边数) * 1.25),
               ylab = "有向边数", xlab = "期", main = "四期网络规模与密度演化")
text(bps, basic$边数, labels = basic$边数, pos = 3, cex = 0.9)
par(new = TRUE)
plot(bps, basic$密度, type = "b", pch = 19, lwd = 2, axes = FALSE,
     xlab = "", ylab = "", ylim = c(0, max(basic$密度) * 1.3))
axis(4, line = 0)
mtext("密度", side = 4, line = 3)
legend("topleft", bty = "n", legend = c("柱：有向边数（左轴）", "线：密度（右轴）"),
       fill = c("grey86", NA), border = c("grey45", NA), lty = c(NA, 1),
       pch = c(NA, 19), lwd = c(NA, 2), cex = 0.9)
dev.off()

## 6.4 澄观四期度数与中心性（对全网平均度作参照）
png(file.path(FIG, "fig-s8-1-chengguan-period.png"), width = 2400, height = 1100, res = 220)
par(mfrow = c(1, 2), mar = c(4.5, 5, 3.5, 1.5), las = 1, family = "sans")
xs <- seq_len(nrow(basic))
yl1 <- range(c(basic$澄观出度, basic$澄观入度, basic$平均度), na.rm = TRUE)
plot(xs, basic$澄观出度, type = "b", pch = 19, lwd = 2, xaxt = "n",
     xlim = c(0.7, nrow(basic) + 0.3), ylim = c(0, yl1[2] * 1.2),
     xlab = "", ylab = "度数", main = "澄观出/入度与全网平均度")
axis(1, at = xs, labels = basic$期)
lines(xs, basic$澄观入度, type = "b", pch = 17, lwd = 2, lty = 2)
lines(xs, basic$平均度, type = "b", pch = 15, lwd = 1.5, lty = 3, col = "grey40")
legend("topleft", bty = "n", cex = 0.85, lty = c(1, 2, 3),
       pch = c(19, 17, 15), col = c("black", "black", "grey40"),
       legend = c("澄观出度", "澄观入度", "全网平均度"))
yl2 <- range(c(basic$澄观中介中心性, basic$澄观接近中心性), na.rm = TRUE)
plot(xs, basic$澄观中介中心性, type = "b", pch = 19, lwd = 2, xaxt = "n",
     xlim = c(0.7, nrow(basic) + 0.3), ylim = c(0, yl2[2] * 1.2),
     xlab = "", ylab = "标准化中心性", main = "澄观中介与接近中心性")
axis(1, at = xs, labels = basic$期)
lines(xs, basic$澄观接近中心性, type = "b", pch = 17, lwd = 2, lty = 2)
legend("topleft", bty = "n", cex = 0.85, lty = c(1, 2), pch = c(19, 17),
       legend = c("中介中心性", "接近中心性"))
dev.off()

## 6.5 五模型 AIC 比较（形成侧，MPLE 尺度；差值仅数十，故用点图不用柱）
png(file.path(FIG, "fig-s8-1-aic.png"), width = 1700, height = 1100, res = 220)
par(mar = c(4.5, 5, 4, 1.5), family = "sans")
aic <- res_sum$AIC_形成侧
xa <- seq_along(aic)
plot(xa, aic, type = "n", xaxt = "n", xlim = c(0.5, length(aic) + 0.5),
     ylim = c(min(aic) - 40, max(aic) + 40), las = 1,
     xlab = "", ylab = "AIC（MPLE 尺度）", main = "五模型形成侧 AIC 比较")
axis(1, at = xa, labels = res_sum$模型, tick = FALSE, cex.axis = 0.85)
abline(h = min(aic), lty = 2, col = "grey55")
segments(xa, min(aic), xa, aic, col = "grey65")
points(xa, aic, pch = 19, cex = 1.5)
text(xa, aic, labels = sprintf("%.1f", aic), pos = 3, cex = 0.85, xpd = TRUE)
mtext(sprintf("最小 AIC：%s（%.1f）", res_sum$模型[which.min(aic)], min(aic)),
      side = 3, line = 0.4, cex = 0.85)
dev.off()
say("图已写出：fig-s8-1-chengguan.png、fig-s8-1-gof.png、fig-s8-1-scale.png、",
    "fig-s8-1-chengguan-period.png、fig-s8-1-aic.png")

# ============================================================
# 7. 控制台摘要
# ============================================================
say("\n=== 五模型比较（形成侧 | 消解侧） ===")
print(res_sum, row.names = FALSE)
say("\n=== 澄观效应明细 ===")
print(res_side[res_side$项 == "nodecov_isChengguan" & res_side$侧 == "formation",
               c("模型", "系数", "bootstrap_SE", "CI_2.5", "CI_97.5", "p_bootstrap", "比值比_OR", "显著")],
    row.names = FALSE)
say("\n=== GOF ===")
print(gof_tbl, row.names = FALSE)
say("\n完成。CSV 在：", OUT)
