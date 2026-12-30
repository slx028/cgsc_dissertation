# ============================================================
# 71DW_ch07_四期ERGM形成悖论_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第七章第一节「主珠效应与制度稀释」唯一出口
#
# 用途：为 ch07 第一节之全部表、图与正文数字提供唯一出口。
#   阶段 A —— 由权威 85 节点簿建四期有向网络，算网络指标，写 CSV；
#   阶段 B —— 六模型（M0—M5）× 四期，MCMLE（MLE）为主口径，失败则回退 MPLE 并标注；
#   阶段 C —— M5 四期 GOF：由拟合值模拟 R_GOF 个网络，比出度分布、入度分布、互惠数；
#   阶段 D —— 导出出版级图：四期主网络、澄观 ego、身份同心圆、GOF、OR 追踪。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份（僧人 46、官员 30、皇帝 9）
#     · edges_746   ：746 行有向记录，source / target / period（P1 45、P2 219、P3 253、P4 229）
#
# 口径说明（务必与正文一致）：
#   1. 顶点集固定为 nodes_total 之 85 人；四期各建 85×85 有向邻接阵，非当期出现者记孤立点。
#      故 P1 密度 = 45 / (85×84) = 0.0063，与正文相符。
#   2. 同期内 (source,target) 重复记录先折为一条「有边」，不按关系类型加权（加权见 ch08 第三节方案 B）。
#   3. 六模型：M0 edges；M1 edges+mutual；M2 edges+gwesp(0.5,fixed)；M3 edges+nodematch("身份")；
#      M4 edges+nodecov("isCG")；M5 edges+mutual+nodematch("身份")+nodecov("isCG")。
#   4. M2 之 gwesp 与 edges 在密集期近共线（ergm 报 linear dependence），故 M2 一律只作 MPLE
#      单期描述，不入 M5；此即正文「P2—P4 期因模型冲突未入综合模型」之实现。
#   5. MCMLE 主口径：control.ergm(MCMLE.maxit=30, MCMC.burnin=3000, MCMC.interval=600,
#      MCMC.samplesize=600)；不收敛或报错者回退 MPLE，并在「口径」列标注，正文引用时须一并注明。
#   6. OR = exp(系数)；AIC 为同一拟合之 AIC（MLE 与 MPLE 尺度不同，跨口径不可比）。
#   7. GOF：以 M5 拟合值 simulate 出 R_GOF 个网络，比出度分布／入度分布／互惠数；
#      ppp 为双侧后验预测 p 值 = 2·min{P(sim ≤ obs), P(sim ≥ obs)}，上限截为 1。
#      有向网不得用 degree 项（ergm 报错），故一律取 odegree／idegree。
#
# 产出：本目录 _output/ 下
#   tbl-s7-1-network.csv       四期网络指标
#   tbl-s7-1-models.csv        六模型 × 四期长表（系数、SE、z、p、OR、AIC、口径）
#   tbl-s7-1-m5.csv            M5 四期比较
#   tbl-s7-1-or.csv            M4／M5 澄观效应与稀释比
#   tbl-s7-1-gof.csv           GOF 汇总（互惠数、出度分布、入度分布之 ppp）
#   tbl-s7-1-gof-degree.csv    GOF 度分布逐点对照（出度／入度）
#   gof_m5.rds                 GOF 原始矩阵（重绘不必重跑）
#   _output/图表/fig-s7-1-*.png
# 运行：Rscript --encoding=UTF-8 "71DW_ch07_四期ERGM形成悖论_全流程.R"
# 依赖：readxl、network、ergm、igraph
# ============================================================

suppressPackageStartupMessages({
  library(readxl); library(network); library(ergm); library(igraph)
})

BASE   <- "D:/cgsc_dissertation/_code chapter/ch07/7.1"
OUT    <- file.path(BASE, "_output")
FIG    <- file.path(OUT, "图表")
DATA85 <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

## ---- 参数：速验时可 R_GOF=20；正式出图用 100 ----
R_GOF   <- as.integer(Sys.getenv("R_GOF", "100"))
RUN_MLE <- Sys.getenv("RUN_MLE", "1") == "1"
SEED    <- 20261117L
PERIOD  <- c("P1", "P2", "P3", "P4")
PLAB    <- c(P1 = "P1（738—768）", P2 = "P2（768—805）",
             P3 = "P3（805—811）", P4 = "P4（811—839）")
set.seed(SEED)

say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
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

stopifnot(nrow(nd) == 85, all(c("id", "label", "身份") %in% names(nd)),
          nrow(ed) == 746, "period" %in% names(ed))

nd$身份  <- as.character(nd$身份)
nd$label <- as.character(nd$label)
nd$isCG  <- as.integer(nd$id == "MO00")
stopifnot(sum(nd$isCG) == 1)

say("节点 85：僧人 ", sum(nd$身份 == "僧人"), "、官员 ", sum(nd$身份 == "官员"),
    "、皇帝 ", sum(nd$身份 == "皇帝"), "；澄观 id = ", nd$id[nd$isCG == 1L])

A <- setNames(lapply(PERIOD, function(pp) {
  e <- unique(ed[ed$period == pp, c("source", "target")])
  m <- matrix(0L, 85, 85, dimnames = list(nd$id, nd$id))
  m[cbind(match(e$source, nd$id), match(e$target, nd$id))] <- 1L
  m
}), PERIOD)

for (pp in PERIOD) {
  nm <- sum(A[[pp]])
  if (pp == "P1") stopifnot(nm == 45)
  say("  ", pp, " 折重后有向边 ", nm, "；密度 ", sprintf("%.4f", nm / (85 * 84)))
}

NETS <- setNames(lapply(PERIOD, function(pp) {
  n <- network(A[[pp]], directed = TRUE, vertices = data.frame(
    id = nd$id, label = nd$label, isCG = nd$isCG, stringsAsFactors = FALSE))
  n %v% "身份" <- nd$身份
  n %v% "isCG" <- nd$isCG
  n
}), PERIOD)
say("四期 network 对象已建（85 顶点固定框，孤立点保留）")

# ============================================================
# 1. 四期网络指标（表之底稿）
# ============================================================
net_stats <- do.call(rbind, lapply(PERIOD, function(pp) {
  a   <- A[[pp]]
  g   <- graph_from_adjacency_matrix(a, mode = "directed", diag = FALSE)
  cg  <- which(nd$isCG == 1L)
  act <- which(rowSums(a) + colSums(a) > 0)
  data.frame(
    期 = pp, 起止 = PLAB[[pp]],
    边数 = sum(a), 有边节点 = length(act),
    密度 = round(sum(a) / (85 * 84), 4),
    平均度 = round(sum(a) / 85, 3),
    互惠对 = sum(a * t(a)) / 2,
    三角数 = sum(count_triangles(g)) / 3,
    澄观出度 = sum(a[cg, ]), 澄观入度 = sum(a[, cg]),
    澄观中介中心性 = round(centr_betw(g, directed = TRUE)$res[cg], 4),
    澄观接近中心性 = round(centr_clo(g, mode = "all")$res[cg], 4),
    澄观度 = sum(a[cg, ]) + sum(a[, cg]),
    stringsAsFactors = FALSE)
}))
wr(net_stats, "tbl-s7-1-network")

# ============================================================
# 2. 六模型设定
# ============================================================
MODELS <- list(
  M0 = list(label = "M0 空模型", rhs = "edges"),
  M1 = list(label = "M1 互惠",   rhs = "edges + mutual"),
  M2 = list(label = "M2 传递",   rhs = "edges + gwesp(0.5, fixed = TRUE)"),
  M3 = list(label = "M3 同质性", rhs = "edges + nodematch(\"身份\")"),
  M4 = list(label = "M4 澄观",   rhs = "edges + nodecov(\"isCG\")"),
  M5 = list(label = "M5 综合",   rhs = "edges + mutual + nodematch(\"身份\") + nodecov(\"isCG\")"))
MPLE_ONLY <- c("M2")   # gwesp 与 edges 近共线，只作单期描述、不作 MCMLE

est_one <- function(netobj, rhs, mcmle = TRUE) {
  f <- as.formula(paste("netobj ~", rhs))
  if (mcmle && RUN_MLE) {
    ctl <- control.ergm(seed = SEED, MCMLE.maxit = 30, MCMC.burnin = 3000,
                        MCMC.interval = 600, MCMC.samplesize = 600)
    fit <- try(ergm(f, control = ctl), silent = TRUE)
    if (!inherits(fit, "try-error")) {
      s  <- summary(fit)$coefficients
      cf <- s[, "Estimate"]; se <- s[, "Std. Error"]; pv <- s[, "Pr(>|z|)"]
      names(cf) <- names(se) <- names(pv) <- rownames(s)
      return(list(coef = cf, se = se, p = pv, aic = summary(fit)$aic,
                  how = "MCMLE", fit = fit))
    }
    say("    MCMLE 未成，回退 MPLE")
  }
  fit <- try(ergm(f, estimate = "MPLE"), silent = TRUE)
  if (inherits(fit, "try-error")) return(NULL)
  s  <- summary(fit)$coefficients
  cf <- s[, "Estimate"]; se <- s[, "Std. Error"]; pv <- s[, "Pr(>|z|)"]
  names(cf) <- names(se) <- names(pv) <- rownames(s)
  list(coef = cf, se = se, p = pv, aic = summary(fit)$aic, how = "MPLE", fit = fit)
}

# ============================================================
# 3. 逐期逐模型估计（带缓存：fits_all.rds 存在则复用，免重跑 3 分钟）
# ============================================================
CACHE <- file.path(OUT, "fits_all.rds")
REUSE <- Sys.getenv("REUSE", "1") == "1"
if (REUSE && file.exists(CACHE)) {
  FITS <- readRDS(CACHE); say("复用既有拟合对象：", CACHE)
} else {
  FITS <- setNames(vector("list", 4), PERIOD)
  for (pp in PERIOD) {
    FITS[[pp]] <- list()
    for (mk in names(MODELS)) {
      t0 <- Sys.time()
      r  <- est_one(NETS[[pp]], MODELS[[mk]]$rhs, mcmle = !(mk %in% MPLE_ONLY))
      el <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
      if (is.null(r)) { say("  ", pp, " ", mk, " 失败（", el, " s）"); next }
      FITS[[pp]][[mk]] <- r$fit
      say(sprintf("  %s %s  %-5s %5.1fs  AIC=%s", pp, mk, r$how, el,
                  format(round(r$aic, 1), nsmall = 1)))
    }
  }
  saveRDS(FITS, CACHE)
}

# 由拟合对象统一整理系数表（缓存复用与现跑同路）
tab_fits <- function(FITS) {
  out <- data.frame()
  for (pp in PERIOD) for (mk in names(FITS[[pp]])) {
    fit <- FITS[[pp]][[mk]]; if (is.null(fit)) next
    s   <- summary(fit)$coefficients
    how <- if (identical(as.character(fit$estimate), "MPLE")) "MPLE" else "MCMLE"
    for (k in seq_len(nrow(s))) {
      out <- rbind(out, data.frame(
        期 = pp, 模型 = mk, 项 = rownames(s)[k],
        系数 = round(s[k, "Estimate"], 4),
        标准误 = round(s[k, "Std. Error"], 4),
        z值 = round(s[k, "Estimate"] / s[k, "Std. Error"], 3),
        p值 = round(s[k, "Pr(>|z|)"], 4),
        OR = round(exp(s[k, "Estimate"]), 2),
        AIC = round(summary(fit)$aic, 1),
        口径 = how,
        备注 = ifelse(mk %in% MPLE_ONLY, "gwesp 与 edges 近共线，不入综合模型", ""),
        stringsAsFactors = FALSE))
    }
  }
  out
}
res <- tab_fits(FITS)
wr(res, "tbl-s7-1-models")

# ============================================================
# 4. 两表：M5 四期比较、M4/M5 澄观效应追踪
# ============================================================
getc <- function(pp, mk, term) {
  v <- res$系数[res$期 == pp & res$模型 == mk & res$项 == term]
  if (!length(v)) NA_real_ else v[1]
}
m5_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  data.frame(
    时期 = PLAB[[pp]],
    边密度 = getc(pp, "M5", "edges"),
    互惠性 = getc(pp, "M5", "mutual"),
    同质性 = getc(pp, "M5", "nodematch.身份"),
    澄观效应 = getc(pp, "M5", "nodecov.isCG"),
    澄观OR = round(exp(getc(pp, "M5", "nodecov.isCG")), 2),
    AIC = res$AIC[res$期 == pp & res$模型 == "M5"][1],
    口径 = res$口径[res$期 == pp & res$模型 == "M5"][1],
    stringsAsFactors = FALSE)
}))
wr(m5_tab, "tbl-s7-1-m5")

or_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  c4 <- getc(pp, "M4", "nodecov.isCG"); c5 <- getc(pp, "M5", "nodecov.isCG")
  data.frame(
    时期 = PLAB[[pp]],
    澄观系数_M4 = c4, OR_M4 = round(exp(c4), 1),
    澄观系数_M5 = c5, OR_M5 = round(exp(c5), 2),
    稀释比_OR = round(exp(c4) / exp(c5), 2),
    stringsAsFactors = FALSE)
}))
wr(or_tab, "tbl-s7-1-or")

# ============================================================
# 5. GOF（M5 四期）：由拟合值模拟，比出度分布／入度分布／互惠数
# ============================================================
pad  <- function(v, len) { length(v) <- len; v[is.na(v)] <- 0; v }
ppp2 <- function(sim, obs) min(1, 2 * min(mean(sim <= obs), mean(sim >= obs)))
mmean <- function(v) sum((seq_along(v) - 1) * v)   # 度分布之均值（用于 ppp）

GOFC <- file.path(OUT, "gof_m5.rds")
gof_sum <- data.frame(); gof_deg <- data.frame(); GOF <- list()
if (REUSE && file.exists(GOFC)) {
  GOF <- readRDS(GOFC); say("复用既有 GOF 矩阵：", GOFC)
} else {
  for (pp in PERIOD) {
    fit <- FITS[[pp]][["M5"]]
    if (is.null(fit)) { say("  ", pp, " M5 无拟合，GOF 略"); next }
    t0 <- Sys.time()
    sm <- try(simulate(fit, nsim = R_GOF, seed = SEED,
                       control = control.simulate.ergm(MCMC.burnin = 2000,
                                                       MCMC.interval = 500)), silent = TRUE)
    if (inherits(sm, "try-error")) { say("  ", pp, " 模拟失败：", as.character(sm)); next }

    # 度分布直接由邻接阵统计（ergm 4 无 degreedist 类项，degree 项仅限无向网）
    smat <- lapply(sm, function(s) as.matrix(s, matrix.type = "adjacency"))
    A0 <- A[[pp]]
    Lo <- max(c(length(tabulate(rowSums(A0))),
                vapply(smat, function(M) length(tabulate(rowSums(M))), numeric(1))))
    Li <- max(c(length(tabulate(colSums(A0))),
                vapply(smat, function(M) length(tabulate(colSums(M))), numeric(1))))
    obs_out <- pad(tabulate(rowSums(A0)), Lo); obs_in <- pad(tabulate(colSums(A0)), Li)
    obs_mut <- as.numeric(summary(NETS[[pp]] ~ mutual))[1]
    sim_out <- t(vapply(smat, function(M) pad(tabulate(rowSums(M)), Lo), numeric(Lo)))
    sim_in  <- t(vapply(smat, function(M) pad(tabulate(colSums(M)), Li), numeric(Li)))
    sim_mut <- vapply(sm, function(s) as.numeric(summary(s ~ mutual)), numeric(1))

    # 标量诊断：平均度、孤立节点占比（度分布之外另作 ppp，避开口径截断失真）
    iso <- function(M) mean(rowSums(M) + colSums(M) == 0)
    mout <- function(M) mean(rowSums(M)); min_ <- function(M) mean(colSums(M))
    GOF[[pp]] <- list(
      obs_out = obs_out, sim_out = sim_out, obs_in = obs_in, sim_in = sim_in,
      obs_mut = obs_mut, sim_mut = sim_mut,
      obs_mout = mout(A0), sim_mout = vapply(smat, mout, numeric(1)),
      obs_min = min_(A0),  sim_min = vapply(smat, min_, numeric(1)),
      obs_iso = iso(A0),   sim_iso = vapply(smat, iso, numeric(1)))
    say(sprintf("  %s GOF 完成（%d 次模拟，%.1f s）", pp, R_GOF,
                as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  saveRDS(GOF, GOFC)
}

for (pp in names(GOF)) {
  g <- GOF[[pp]]
  gof_sum <- rbind(gof_sum, data.frame(
    期 = pp,
    互惠数_观测 = g$obs_mut, 互惠数_模拟均值 = round(mean(g$sim_mut), 2),
    互惠数_ppp = round(ppp2(g$sim_mut, g$obs_mut), 4),
    平均出度_观测 = round(g$obs_mout, 3),
    平均出度_ppp = round(ppp2(g$sim_mout, g$obs_mout), 4),
    平均入度_观测 = round(g$obs_min, 3),
    平均入度_ppp = round(ppp2(g$sim_min, g$obs_min), 4),
    孤立节点占比_观测 = round(g$obs_iso, 3),
    孤立节点占比_ppp = round(ppp2(g$sim_iso, g$obs_iso), 4),
    模拟次数 = nrow(g$sim_out), stringsAsFactors = FALSE))

  for (d in seq_along(g$obs_out) - 1) {
    gof_deg <- rbind(gof_deg, data.frame(
      期 = pp, 方向 = "出度", 度 = d, 观测频数 = g$obs_out[d + 1],
      模拟均值 = round(mean(g$sim_out[, d + 1]), 2),
      模拟2.5 = round(as.numeric(quantile(g$sim_out[, d + 1], .025)), 2),
      模拟97.5 = round(as.numeric(quantile(g$sim_out[, d + 1], .975)), 2),
      stringsAsFactors = FALSE))
  }
  for (d in seq_along(g$obs_in) - 1) {
    gof_deg <- rbind(gof_deg, data.frame(
      期 = pp, 方向 = "入度", 度 = d, 观测频数 = g$obs_in[d + 1],
      模拟均值 = round(mean(g$sim_in[, d + 1]), 2),
      模拟2.5 = round(as.numeric(quantile(g$sim_in[, d + 1], .025)), 2),
      模拟97.5 = round(as.numeric(quantile(g$sim_in[, d + 1], .975)), 2),
      stringsAsFactors = FALSE))
  }
}
if (nrow(gof_sum)) wr(gof_sum, "tbl-s7-1-gof")
if (nrow(gof_deg)) wr(gof_deg, "tbl-s7-1-gof-degree")

# ============================================================
# 6. 出图
# ============================================================
COL <- c(皇帝 = "#C62828", 官员 = "#1565C0", 僧人 = "#2E7D32")
VCOL <- function() unname(COL[nd$身份])
open_png <- function(path, w, h) {
  png(path, width = w, height = h, res = 150, type = "windows")
  windowsFonts(zh = windowsFont("SimSun"))
  par(family = "zh")
}
ig <- function(pp) graph_from_adjacency_matrix(A[[pp]], mode = "directed", diag = FALSE)

# 6.1 四期主网络（FR 布局，2×2；只绘有边节点，孤立者于标题注明人数）
set.seed(SEED)
ACT <- setNames(lapply(PERIOD, function(pp) which(rowSums(A[[pp]]) + colSums(A[[pp]]) > 0)), PERIOD)
LAYS <- setNames(lapply(PERIOD, function(pp) {
  k <- ACT[[pp]]
  co <- layout_with_fr(graph_from_adjacency_matrix(A[[pp]][k, k], mode = "directed",
                                                  diag = FALSE), niter = 2000)
  rownames(co) <- nd$id[k]; co
}), PERIOD)
open_png(file.path(FIG, "fig-s7-1-network-four.png"), 2600, 2200)
par(mfrow = c(2, 2), mar = c(0.6, 0.6, 2.4, 0.6), family = "zh")
for (pp in PERIOD) {
  k  <- ACT[[pp]]
  g  <- graph_from_adjacency_matrix(A[[pp]][k, k], mode = "directed", diag = FALSE)
  dg <- degree(mode = "all", graph = g)
  vc <- VCOL()[k]; vc[nd$isCG[k] == 1L] <- "#FFD54F"
  plot(g, layout = LAYS[[pp]], rescale = TRUE, axes = FALSE,
       vertex.size = 4.2 + 2.2 * sqrt(dg), vertex.color = vc,
       vertex.frame.color = ifelse(nd$isCG[k] == 1L, "#B71C1C", "#9E9E9E"),
       vertex.frame.width = ifelse(nd$isCG[k] == 1L, 3, 1),
       vertex.label = ifelse(nd$isCG[k] == 1L, "澄观", NA),
       vertex.label.cex = 1.2, vertex.label.color = "black",
       edge.color = "#9E9E9E", edge.arrow.size = 0.45, edge.width = 0.9,
       edge.curved = 0.16, margin = 0.03)
  title(main = sprintf("%s　边 %d／有边节点 %d（其余 %d 人孤立，未绘）", PLAB[[pp]],
                       sum(A[[pp]]), length(k), 85 - length(k)),
        cex.main = 1.2, font.main = 1)
  legend("bottomright", legend = c("皇帝", "官员", "僧人", "澄观（主珠）"),
         pch = 21, pt.bg = c(COL[["皇帝"]], COL[["官员"]], COL[["僧人"]], "#FFD54F"),
         pt.cex = 1.8, bty = "n", cex = 1.0)
}
dev.off(); say("图：fig-s7-1-network-four.png")

# 6.2 澄观 ego 网络（2×2）
open_png(file.path(FIG, "fig-s7-1-ego-four.png"), 2600, 2200)
par(mfrow = c(2, 2), mar = c(0.4, 0.4, 2.2, 0.4), family = "zh")
for (pp in PERIOD) {
  a  <- A[[pp]]; cg <- which(nd$isCG == 1L)
  nb <- which(a[cg, ] + a[, cg] > 0)
  k  <- c(cg, nb)
  ga <- graph_from_adjacency_matrix(a[k, k], mode = "directed", diag = FALSE)
  co <- layout_in_circle(ga); co[1, ] <- c(0, 0)
  vc <- VCOL()[k]; vc[1] <- "#FFD54F"
  dg <- degree(mode = "all", graph = ga)
  plot(ga, layout = co, rescale = TRUE, axes = FALSE,
       vertex.size = 3 + 2 * sqrt(dg), vertex.color = vc,
       vertex.frame.color = ifelse(seq_along(k) == 1, "#B71C1C", "#9E9E9E"),
       vertex.frame.width = ifelse(seq_along(k) == 1, 3, 1),
       vertex.label = ifelse(seq_along(k) == 1, "澄观",
                             ifelse(dg >= 4, nd$label[k], NA)),
       vertex.label.cex = 0.85, vertex.label.dist = 0.6,
       edge.color = "#9E9E9E", edge.arrow.size = 0.3, main = "")
  title(main = sprintf("%s　澄观直接邻居 %d 人（皇帝 %d／官员 %d／僧人 %d）",
                       PLAB[[pp]], length(nb),
                       sum(nd$身份[nb] == "皇帝"), sum(nd$身份[nb] == "官员"),
                       sum(nd$身份[nb] == "僧人")), cex.main = 1.15, font.main = 1)
}
dev.off(); say("图：fig-s7-1-ego-four.png")

# 6.3 身份同心圆（皇帝外·官员中·僧内，澄观居中）
open_png(file.path(FIG, "fig-s7-1-layers-four.png"), 2400, 2400)
par(mfrow = c(2, 2), mar = c(0.8, 0.8, 2.6, 0.8), family = "zh")
for (pp in PERIOD) {
  cg <- which(nd$isCG == 1L)
  r  <- c(僧人 = 1.0, 官员 = 2.1, 皇帝 = 3.2)
  co <- matrix(0, 85, 2)
  for (idn in names(r)) {
    v <- setdiff(which(nd$身份 == idn), cg)
    if (!length(v)) next
    th <- seq(0, 2 * pi, length.out = length(v) + 1)[-(length(v) + 1)] + pi / 2
    co[v, ] <- cbind(r[[idn]] * cos(th), r[[idn]] * sin(th))
  }
  g  <- ig(pp); dg <- degree(mode = "all", graph = g)
  vc <- VCOL(); vc[cg] <- "#FFD54F"
  plot(g, layout = co, rescale = FALSE, xlim = c(-3.6, 3.6), ylim = c(-3.6, 3.6),
       axes = FALSE, asp = 1,
       vertex.size = 3.6 + 1.6 * sqrt(dg), vertex.color = vc,
       vertex.frame.color = ifelse(nd$isCG == 1L, "#B71C1C", "#9E9E9E"),
       vertex.frame.width = ifelse(nd$isCG == 1L, 3, 1),
       vertex.label = ifelse(nd$isCG == 1L, "澄观", NA),
       edge.color = "#CCCCCC", edge.arrow.size = 0.18, edge.width = 0.5)
  for (rr in r) symbols(0, 0, circles = rr, inches = FALSE, add = TRUE, fg = "#D0D0D0", lty = 3)
  rl <- c(sprintf("僧 %d", sum(nd$身份 == "僧人") - 1),
          sprintf("官 %d", sum(nd$身份 == "官员")),
          sprintf("帝 %d", sum(nd$身份 == "皇帝")))
  for (i in seq_along(r)) text(r[[i]] * 0.62, r[[i]] * 0.62 + 0.18, rl[i], cex = 0.9, col = c("#2E7D32","#1565C0","#C62828")[i])
  title(main = sprintf("%s　内圈僧 %d／中圈官 %d／外圈帝 %d", PLAB[[pp]],
                       sum(nd$身份 == "僧人") - 1, sum(nd$身份 == "官员"),
                       sum(nd$身份 == "皇帝")), cex.main = 1.2, font.main = 1)
}
dev.off(); say("图：fig-s7-1-layers-four.png")

# 6.4 GOF 度分布（2×2，出度为主、入度同图叠浅色）
if (length(GOF)) {
  open_png(file.path(FIG, "fig-s7-1-gof.png"), 2400, 2000)
  par(mfrow = c(2, 2), mar = c(4.6, 4.4, 2.4, 0.9), family = "zh", cex.axis = 0.9)
  for (pp in PERIOD) {
    g <- GOF[[pp]]
    if (is.null(g)) { plot.new(); title(main = paste0(pp, "：无 GOF")); next }
    smo <- g$sim_out; obo <- g$obs_out
    smi <- g$sim_in;  obi <- g$obs_in
    xs  <- seq_len(max(length(obo), length(obi))) - 1
    mo <- colMeans(smo); lo <- apply(smo, 2, quantile, .025); hi <- apply(smo, 2, quantile, .975)
    mi <- colMeans(smi); li <- apply(smi, 2, quantile, .025); hii <- apply(smi, 2, quantile, .975)
    pout <- ppp2(g$sim_mout, g$obs_mout)
    pin  <- ppp2(g$sim_min,  g$obs_min)
    piso <- ppp2(g$sim_iso,  g$obs_iso)
    plot(NA, xlim = range(xs), ylim = c(0, max(c(hi, hii, obo, obi))),
         ylab = "节点频数", xlab = "度（出度／入度）",
         main = sprintf("%s　GOF（平均出度 ppp=%.3f／孤立占比 ppp=%.3f）", PLAB[[pp]], pout, piso))
    polygon(c(seq_along(hi) - 1, rev(seq_along(hi) - 1)), c(lo, rev(hi)), col = "#CFE8F3", border = NA)
    polygon(c(seq_along(hii) - 1, rev(seq_along(hii) - 1)), c(li, rev(hii)), col = "#FBE0C8", border = NA)
    lines(seq_along(mo) - 1, mo, col = "#1976D2", lwd = 1.6)
    lines(seq_along(obo) - 1, obo, col = "#C62828", lwd = 1.8, type = "b", pch = 16, cex = 0.55)
    lines(seq_along(mi) - 1, mi, col = "#00897B", lwd = 1.6, lty = 2)
    lines(seq_along(obi) - 1, obi, col = "#6A1B9A", lwd = 1.6, lty = 2, type = "b", pch = 2, cex = 0.5)
    legend("topright", legend = c("出度观测", "出度模拟均值", "出度 95% 区间",
                                  "入度观测", "入度模拟均值"),
           lty = c(1, 1, 1, 2, 2), pch = c(16, NA, NA, 2, NA), lwd = c(1.8, 1.6, 8, 1.6, 1.6),
           col = c("#C62828", "#1976D2", "#CFE8F3", "#6A1B9A", "#00897B"),
           bty = "n", cex = 0.62, ncol = 1, inset = c(0.01, 0.02), y.intersp = 1.15)
  }
  dev.off(); say("图：fig-s7-1-gof.png")
}

# 6.5 澄观 OR 追踪（M4 vs M5）
open_png(file.path(FIG, "fig-s7-1-or-tracking.png"), 2200, 1500)
par(mar = c(4.2, 4.8, 2.6, 0.8), family = "zh", cex.axis = 0.95)
xs <- 1:4
yr <- range(c(or_tab$OR_M4, or_tab$OR_M5))
plot(NA, xlim = c(0.8, 4.2), ylim = yr * c(0.82, 1.14), xaxt = "n",
     xlab = "", ylab = "澄观效应之 OR",
     main = "澄观效应四期追踪：M4（仅控密度）与 M5（控互惠·同质性）")
axis(1, at = xs, labels = PERIOD, tick = FALSE)
lines(xs, or_tab$OR_M4, col = "#1565C0", lwd = 2, type = "b", pch = 17)
lines(xs, or_tab$OR_M5, col = "#C62828", lwd = 2, type = "b", pch = 16)
text(xs, or_tab$OR_M4, sprintf("%.1f", or_tab$OR_M4), pos = 3, cex = 0.85, col = "#1565C0")
text(xs, or_tab$OR_M5, sprintf("%.2f", or_tab$OR_M5), pos = 1, cex = 0.85, col = "#C62828")
legend("topright", legend = c("M4　edges + nodecov(isCG)",
                              "M5　edges + mutual + nodematch + nodecov(isCG)"),
       col = c("#1565C0", "#C62828"), lty = 1, pch = c(17, 16), lwd = 2,
       bty = "n", cex = 0.9)
dev.off(); say("图：fig-s7-1-or-tracking.png")

say("全部完成。产出目录：", OUT)
