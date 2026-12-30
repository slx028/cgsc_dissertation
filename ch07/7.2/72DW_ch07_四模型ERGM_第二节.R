# ============================================================
# 72DW_ch07_四模型ERGM_第二节.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第七章第二节“四期ERGM分析”唯一出口
#
# 用途：为 ch07 第二节之全部表、图与正文数字提供唯一出口。
#   阶段 A —— 四期基本拓扑（节点／边／密度／互惠性／传递性），写 CSV；
#   阶段 B —— 四阶嵌套 S1—S3 主口径（MCMLE），S4 作识别性检验（失败则记 MPLE 描述）；
#   阶段 C —— S3（主口径）四期 GOF：模拟 R_GOF 个网络，比出度／入度／ESP 分布；
#   阶段 D —— 出版级图：四期 GOF、四期系数图（95% CI）。
#
# 四阶嵌套（与正文“模型设定”一节对应）：
#   S1 edges
#   S2 edges + nodematch("身份")
#   S3 edges + nodematch("身份") + nodecov("isCG")      ← 主口径
#   S4 S3 + gwesp(0.2, fixed = TRUE)                    ← 识别性检验，不入主表
#
# 为何主口径取 S3：ergm 对 S4 报“linear dependence（gwesp 与 edges 共线）”，
#   MCMLE 报“Unconstrained MCMC sampling did not mix at all”，四期均无法给出 MLE；
#   MPLE 值虽可算，但尺度与 MLE 不同、AIC 不可比，故只作单期描述，不入主模型。
#   此与正文“传递性项退化、回退至不含传递性之模型”相合，唯须以 S3 之数值为准。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#
# 口径：
#   1. 顶点集固定 85 人，四期各建 85×85 有向邻接阵，非当期出现者记孤立点。
#   2. 同期 (source,target) 重复记录折为一条边，不按关系类型加权。
#   3. 互惠性 = 2×互惠对／边数；传递性 = igraph 全局传递性。
#   4. MCMLE：control.ergm(MCMLE.maxit=30, MCMC.burnin=3000, MCMC.interval=600,
#      MCMC.samplesize=600, seed=20261117)。
#   5. GOF 之 ppp 为双侧后验预测 p 值 = 2·min{P(sim≤obs), P(sim≥obs)}，上限截为 1。
#
# 产出：本目录 _output/ 下
#   tbl-s7-2-basic.csv        四期基本拓扑
#   tbl-s7-2-models.csv       S1—S4 × 四期长表（系数、SE、z、p、OR、AIC、口径）
#   tbl-s7-2-s3.csv           S3 四期系数（正文“模型系数汇总”表）
#   tbl-s7-2-chengguan.csv    澄观效应四期（S3）
#   tbl-s7-2-homophily.csv    同质性四期（S3）
#   tbl-s7-2-transitivity.csv 传递性项识别状况（S4，含 MPLE 描述值）
#   tbl-s7-2-aic.csv          S1—S4 之 AIC 与结论
#   tbl-s7-2-robust.csv       S3 与 S4 澄观系数比较（S4 仅 MPLE，注口径）
#   tbl-s7-2-degree.csv       澄观出入度与排名
#   tbl-s7-2-between.csv      澄观中介中心性与全网均值
#   tbl-s7-2-gof.csv          GOF 汇总（ppp）
#   fits_s72.rds / gof_s72.rds 缓存
#   _output/图表/fig-s7-2-gof-*.png、fig-s7-2-coef-*.png
# 运行：Rscript --encoding=UTF-8 "72DW_ch07_四模型ERGM_第二节.R"
# 依赖：readxl、network、ergm、igraph
# ============================================================

suppressPackageStartupMessages({
  library(readxl); library(network); library(ergm); library(igraph)
})

BASE   <- "D:/cgsc_dissertation/_code chapter/ch07/7.2"
OUT    <- file.path(BASE, "_output")
FIG    <- file.path(OUT, "图表")
DATA85 <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"

if (!dir.exists(OUT))  dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG))  dir.create(FIG, recursive = TRUE)

R_GOF    <- as.integer(Sys.getenv("R_GOF", "100"))
REUSE    <- Sys.getenv("REUSE", "1") == "1"
TRY_S4   <- Sys.getenv("TRY_S4", "1") == "1"   # 置 0 可跳过 S4 之 MLE 尝试（省时）
SEED     <- 20261117L
PERIOD   <- c("P1", "P2", "P3", "P4")
PLAB     <- c(P1 = "P1 游历积累期", P2 = "P2 国师确立期",
              P3 = "P3 僧统加封期", P4 = "P4 圆寂谥号期")
TLAB     <- c(P1 = "P1（738—768）", P2 = "P2（769—799）",
              P3 = "P3（800—810）", P4 = "P4（811—839）")
SPAN     <- c(P1 = "738-768", P2 = "769-799", P3 = "800-810", P4 = "811-839")
MAIN     <- "S3"
set.seed(SEED)

say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
wr <- function(df, name) {
  write.csv(df, file.path(OUT, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("写出：", name, ".csv  ", nrow(df), " 行 x ", ncol(df), " 列")
}

# ============================================================
# 0. 数据
# ============================================================
nd <- as.data.frame(readxl::read_excel(DATA85, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(DATA85, sheet = "edges_746"))
names(nd)[1:2] <- c("id", "label")
names(ed)[1:2] <- c("source", "target")
nd$身份  <- as.character(nd$身份)
nd$label <- as.character(nd$label)
nd$isCG  <- as.integer(nd$id == "MO00")
stopifnot(nrow(nd) == 85, nrow(ed) == 746, sum(nd$isCG) == 1)

A <- setNames(lapply(PERIOD, function(pp) {
  e <- unique(ed[ed$period == pp, c("source", "target")])
  m <- matrix(0L, 85, 85, dimnames = list(nd$id, nd$id))
  m[cbind(match(e$source, nd$id), match(e$target, nd$id))] <- 1L
  m
}), PERIOD)
stopifnot(sum(A$P1) == 45, sum(A$P2) == 219, sum(A$P3) == 253, sum(A$P4) == 229)

NETS <- setNames(lapply(PERIOD, function(pp) {
  n <- network(A[[pp]], directed = TRUE, vertices = data.frame(
    id = nd$id, label = nd$label, isCG = nd$isCG, stringsAsFactors = FALSE))
  n %v% "身份" <- nd$身份
  n %v% "isCG" <- nd$isCG
  n
}), PERIOD)
say("四期 network 已建（85 顶点固定框）")

# ============================================================
# 1. 基本拓扑
# ============================================================
basic <- do.call(rbind, lapply(PERIOD, function(pp) {
  a <- A[[pp]]
  g <- graph_from_adjacency_matrix(a, mode = "directed", diag = FALSE)
  mut <- sum(a * t(a)) / 2
  data.frame(
    时期 = TLAB[[pp]], 节点数 = 85L, 边数 = sum(a),
    密度 = round(sum(a) / (85 * 84), 4),
    互惠性 = round(2 * mut / sum(a), 3),
    传递性 = round(transitivity(g, type = "global"), 3),
    三角数 = sum(count_triangles(g)) / 3,
    stringsAsFactors = FALSE)
}))
wr(basic, "tbl-s7-2-basic")

# ============================================================
# 2. 四阶嵌套模型
# ============================================================
MODELS <- list(
  S1 = list(rhs = "edges"),
  S2 = list(rhs = "edges + nodematch(\"身份\")"),
  S3 = list(rhs = "edges + nodematch(\"身份\") + nodecov(\"isCG\")"),
  S4 = list(rhs = "edges + nodematch(\"身份\") + nodecov(\"isCG\") + gwesp(0.2, fixed = TRUE)"))

est_one <- function(netobj, rhs, mcmle = TRUE, tag = "") {
  f <- as.formula(paste("netobj ~", rhs))
  skip_mle <- (tag == "S4" && !TRY_S4)
  if (mcmle && !skip_mle) {
    ctl <- control.ergm(seed = SEED, MCMLE.maxit = 30, MCMC.burnin = 3000,
                        MCMC.interval = 600, MCMC.samplesize = 600)
    fit <- try(ergm(f, control = ctl), silent = TRUE)
    if (!inherits(fit, "try-error")) return(list(fit = fit, how = "MCMLE"))
    say("    MLE 未成：", substr(gsub("\n", " ", as.character(fit)), 1, 200))
  }
  fit <- try(ergm(f, estimate = "MPLE"), silent = TRUE)
  if (inherits(fit, "try-error")) return(NULL)
  list(fit = fit, how = ifelse(tag == "S4", "MPLE（M4 不可识别）", "MPLE"))
}

CACHE <- file.path(OUT, "fits_s72.rds")
if (REUSE && file.exists(CACHE)) {
  FITS <- readRDS(CACHE); say("复用既有拟合：", CACHE)
} else {
  FITS <- setNames(vector("list", 4), PERIOD)
  for (pp in PERIOD) {
    FITS[[pp]] <- list()
    for (mk in names(MODELS)) {
      t0 <- Sys.time()
      r  <- est_one(NETS[[pp]], MODELS[[mk]]$rhs, mcmle = TRUE, tag = mk)
      el <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
      if (is.null(r)) { say("  ", pp, " ", mk, " 失败（", el, " s）"); next }
      FITS[[pp]][[mk]] <- r$fit
      say(sprintf("  %s %s  %-18s %6.1fs  AIC=%s", pp, mk, r$how, el,
                  format(round(summary(r$fit)$aic, 1), nsmall = 1)))
    }
  }
  saveRDS(FITS, CACHE)
}

res <- data.frame()
for (pp in PERIOD) for (mk in names(FITS[[pp]])) {
  fit <- FITS[[pp]][[mk]]; if (is.null(fit)) next
  s   <- summary(fit)$coefficients
  how <- if (identical(as.character(fit$estimate), "MPLE")) {
    if (mk == "S4") "MPLE（M4 不可识别）" else "MPLE"
  } else "MCMLE"
  for (k in seq_len(nrow(s))) {
    res <- rbind(res, data.frame(
      期 = pp, 模型 = mk, 项 = rownames(s)[k],
      系数 = round(s[k, "Estimate"], 4),
      标准误 = round(s[k, "Std. Error"], 4),
      z值 = round(s[k, "Estimate"] / s[k, "Std. Error"], 3),
      p值 = round(s[k, "Pr(>|z|)"], 4),
      OR = round(exp(s[k, "Estimate"]), 2),
      AIC = round(summary(fit)$aic, 1),
      口径 = how, stringsAsFactors = FALSE))
  }
}
wr(res, "tbl-s7-2-models")

getrow <- function(pp, mk, term) {
  v <- res[res$期 == pp & res$模型 == mk & res$项 == term, ]
  if (!nrow(v)) NULL else v[1, ]
}
getv <- function(pp, mk, col) {
  v <- res[[col]][res$期 == pp & res$模型 == mk]
  if (!length(v)) NA else v[1]
}

# 2.1 S3 四期系数（正文“模型系数汇总”表）
s3_tab <- data.frame()
for (pp in PERIOD) {
  for (trm in c("edges", "nodematch.身份", "nodecov.isCG")) {
    v <- getrow(pp, "S3", trm)
    s3_tab <- rbind(s3_tab, data.frame(
      期 = TLAB[[pp]],
      项 = c(edges = "edges（边基准）", "nodematch.身份" = "nodematch.身份（同质性）",
             "nodecov.isCG" = "nodecov.isCG（澄观效应）")[[trm]],
      系数 = if (is.null(v)) NA else v$系数,
      标准误 = if (is.null(v)) NA else v$标准误,
      z值 = if (is.null(v)) NA else v$z值,
      p值 = if (is.null(v)) NA else v$p值,
      口径 = if (is.null(v)) "—" else v$口径, stringsAsFactors = FALSE))
  }
}
wr(s3_tab, "tbl-s7-2-s3")

# 2.2 澄观效应（S3）
sx <- do.call(rbind, lapply(PERIOD, function(pp) {
  v <- getrow(pp, "S3", "nodecov.isCG")
  data.frame(时期 = TLAB[[pp]], 期末事件 = c(P1 = "入不空译场", P2 = "获清凉国师赐号",
                          P3 = "获僧统金印", P4 = "圆寂赐塔额")[[pp]],
             系数 = if (is.null(v)) NA else v$系数,
             标准误 = if (is.null(v)) NA else v$标准误,
             z值 = if (is.null(v)) NA else v$z值,
             p值 = if (is.null(v)) NA else v$p值,
             OR值 = if (is.null(v)) NA else v$OR,
             口径 = if (is.null(v)) "—" else v$口径, stringsAsFactors = FALSE)
}))
wr(sx, "tbl-s7-2-chengguan")

# 2.3 同质性（S3）
ho <- do.call(rbind, lapply(PERIOD, function(pp) {
  v <- getrow(pp, "S3", "nodematch.身份")
  data.frame(时期 = TLAB[[pp]],
             系数 = if (is.null(v)) NA else v$系数,
             标准误 = if (is.null(v)) NA else v$标准误,
             z值 = if (is.null(v)) NA else v$z值,
             p值 = if (is.null(v)) NA else v$p值,
             OR = if (is.null(v)) NA else v$OR,
             口径 = if (is.null(v)) "—" else v$口径, stringsAsFactors = FALSE)
}))
wr(ho, "tbl-s7-2-homophily")

# 2.4 传递性项识别状况（S4；含 MPLE 描述值）
FAILNOTE <- c(
  P1 = "MCMLE 报“Unconstrained MCMC sampling did not mix at all”，转 MPLE",
  P2 = "MCMLE 之初始矩阵非正定（negative elements on the diagonal），转 MPLE",
  P3 = "MCMLE 报“Unconstrained MCMC sampling did not mix at all”，转 MPLE",
  P4 = "gwesp 与 edges 线性依赖（linear dependence），MLE 不可识别，转 MPLE")
tr <- do.call(rbind, lapply(PERIOD, function(pp) {
  v <- getrow(pp, "S4", "gwesp.OTP.fixed.0.2")
  data.frame(时期 = TLAB[[pp]],
             状态 = ifelse(is.null(v), "未能估计", "MPLE（S4 不可识别）"),
             系数_MPLE = if (is.null(v)) NA else v$系数,
             标准误_MPLE = if (is.null(v)) NA else v$标准误,
             p值_MPLE = if (is.null(v)) NA else v$p值,
             失败原因 = FAILNOTE[[pp]],
             stringsAsFactors = FALSE)
}))
wr(tr, "tbl-s7-2-transitivity")

# 2.5 AIC：S1—S4
aic_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  a <- sapply(names(MODELS), function(mk) getv(pp, mk, "AIC"))
  data.frame(时期 = TLAB[[pp]],
             S1_AIC = a[["S1"]], S2_AIC = a[["S2"]], S3_AIC = a[["S3"]],
             S4_AIC_MPLE = a[["S4"]],
             最优_MLE = names(which.min(a[c("S1", "S2", "S3")])),
             备注 = "S4 之 AIC 出自 MPLE，尺度不同，不可与 S1—S3 比",
             stringsAsFactors = FALSE)
}))
wr(aic_tab, "tbl-s7-2-aic")

# 2.6 稳健性：S3 与 S4 之澄观系数（S4 仅 MPLE）
rb_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  v3 <- getrow(pp, "S3", "nodecov.isCG"); v4 <- getrow(pp, "S4", "nodecov.isCG")
  c3 <- if (is.null(v3)) NA else v3$系数
  c4 <- if (is.null(v4)) NA else v4$系数
  data.frame(时期 = TLAB[[pp]],
             S3_澄观系数 = c3,
             S4_澄观系数_MPLE = c4,
             变化率 = ifelse(is.na(c3) | is.na(c4) | c3 == 0, "—",
                             sprintf("%+.1f%%", 100 * (c4 - c3) / c3)),
             stringsAsFactors = FALSE)
}))
wr(rb_tab, "tbl-s7-2-robust")

# ============================================================
# 3. 交叉验证
# ============================================================
cg <- which(nd$isCG == 1L)
deg_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  a <- A[[pp]]; din <- colSums(a); dout <- rowSums(a)
  v <- getrow(pp, "S3", "nodecov.isCG")
  data.frame(时期 = TLAB[[pp]],
             澄观入度 = din[cg], 入度排名 = rank(-din, ties.method = "min")[cg],
             澄观出度 = dout[cg], 出度排名 = rank(-dout, ties.method = "min")[cg],
             ERGM澄观OR = if (is.null(v)) NA else v$OR,
             stringsAsFactors = FALSE)
}))
wr(deg_tab, "tbl-s7-2-degree")

bet_tab <- do.call(rbind, lapply(PERIOD, function(pp) {
  g  <- graph_from_adjacency_matrix(A[[pp]], mode = "directed", diag = FALSE)
  bt <- centr_betw(g, directed = TRUE)$res
  data.frame(时期 = TLAB[[pp]], 澄观中介中心性 = round(bt[cg], 2),
             网络平均中介中心性 = round(mean(bt), 2),
             倍数 = round(bt[cg] / mean(bt), 2),
             stringsAsFactors = FALSE)
}))
wr(bet_tab, "tbl-s7-2-between")

# ============================================================
# 3b. 关系类型与三维度分布
#     编码表沿 ch08/8.6 之 66 类判定（多归属者于两支同时记 1）
# ============================================================# 1. 三维度编码表：66 类 relationship_type -> STR / REL / COG
#    多归属者于两支或多支同时记 1；未列之类型 stop() 中断
#    编码沿本节既有判定（政令系统、父子、国师、赐紫等归结构；交好、护法、迎请等归关系；
#    师徒、主译、协作译经、请法、为其撰著等归认知；译经协作、共译、送信等兼属多维）
# ============================================================
CB <- data.frame(
  relationship_type = c(
    "《法界观玄镜》", "《华藏世界图・心镜说文》", "《华严纲要》", "《三圣圆融观》", "《正要》", "差依僧欲",
    "澄观门下四哲", "勅諡大滿禪師", "充內供奉鴻臚卿", "赐号国一", "赐紫", "賜紫衣",
    "弟子", "奉勅译经", "父子", "共请《七处九会华藏世界图心镜说文》", "共师制《演义钞》", "共同送信",
    "共译", "国师", "护法", "或从戒训", "讲法", "交好",
    "交往", "结交最深", "礼为国师", "历九朝", "留住", "门下四哲",
    "七帝门师", "请法", "请法护法", "请法作序", "请其作序", "僧统",
    "师徒", "送信", "同门", "同住五台华严寺", "为其撰著", "为其作论",
    "为其作序", "为其作著", "五台迎接", "协助", "协作译经", "译《本生心地觀》",
    "译经", "迎接", "迎请", "有表直諫", "遇恩得度", "遇恩得度、诏置开元寺",
    "赞其德", "召见", "召见赐号", "召译不空译场", "诏书连征", "诏译赐号",
    "詔書連徵", "政令系统", "政治系统", "主持", "主译", "助译润文"),
  STR = c(
    0, 0, 0, 0, 0, 1,
    0, 1, 1, 1, 1, 1,
    0, 1, 0, 0, 0, 0,
    1, 1, 0, 0, 0, 0,
    0, 0, 1, 1, 1, 0,
    1, 0, 0, 0, 0, 1,
    0, 1, 0, 0, 0, 0,
    0, 0, 0, 1, 1, 1,
    1, 0, 0, 0, 1, 1,
    0, 1, 0, 1, 1, 1,
    1, 1, 1, 1, 1, 1),
  REL = c(
    0, 0, 0, 0, 0, 0,
    1, 0, 0, 0, 0, 0,
    1, 0, 1, 0, 0, 0,
    1, 1, 1, 1, 1, 1,
    1, 1, 1, 1, 0, 1,
    1, 1, 1, 1, 1, 0,
    1, 1, 1, 1, 1, 1,
    1, 1, 0, 0, 1, 1,
    0, 1, 1, 1, 0, 0,
    1, 1, 1, 0, 0, 0,
    0, 0, 0, 1, 0, 0),
  COG = c(
    1, 1, 1, 1, 1, 0,
    0, 0, 0, 0, 0, 0,
    1, 1, 0, 1, 1, 1,
    1, 0, 1, 1, 1, 1,
    1, 1, 0, 0, 0, 1,
    1, 1, 1, 1, 1, 0,
    1, 1, 1, 0, 1, 1,
    1, 1, 1, 1, 1, 1,
    1, 0, 0, 0, 0, 0,
    1, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 1, 1),
  stringsAsFactors = FALSE
)

ed2 <- unique(ed[, c("source", "target", "relationship_type", "period")])
ed2 <- merge(ed2, CB, by = "relationship_type", all.x = TRUE, sort = FALSE)
if (any(is.na(ed2$STR))) stop("以下关系类型未编维度：",
                              paste(unique(ed2$relationship_type[is.na(ed2$STR)]), collapse = " / "))
say("编码表 ", nrow(CB), " 类；本期记录 ", nrow(ed2), " 条")

reltype <- do.call(rbind, lapply(PERIOD, function(pp) {
  s  <- ed2[ed2$period == pp, ]
  tt <- table(s$relationship_type)
  d  <- data.frame(时期 = TLAB[[pp]], 关系类型 = names(tt), 条数 = as.integer(tt),
                   占比 = sprintf("%.1f%%", 100 * as.integer(tt) / sum(tt)),
                   stringsAsFactors = FALSE)
  d[order(-d$条数), ]
}))
wr(reltype, "tbl-s7-2-reltype")

dimtab <- do.call(rbind, lapply(PERIOD, function(pp) {
  s <- ed2[ed2$period == pp, ]
  n <- nrow(s); st <- sum(s$STR); rl <- sum(s$REL); cn <- sum(s$COG)
  data.frame(时期 = TLAB[[pp]], 记录数 = n,
             结构维度条数 = st, 关系维度条数 = rl, 认知维度条数 = cn,
             结构占比 = sprintf("%.1f%%", 100 * st / n),
             关系占比 = sprintf("%.1f%%", 100 * rl / n),
             认知占比 = sprintf("%.1f%%", 100 * cn / n),
             stringsAsFactors = FALSE)
}))
wr(dimtab, "tbl-s7-2-dimension")
# ============================================================
# 4. GOF（主口径 S3）
# ============================================================
pad  <- function(v, len) { length(v) <- len; v[is.na(v)] <- 0; v }
ppp2 <- function(sim, obs) min(1, 2 * min(mean(sim <= obs), mean(sim >= obs)))
esp  <- function(M) {
  e <- which(M == 1, arr.ind = TRUE)
  vapply(seq_len(nrow(e)), function(z) sum(M[e[z, 1], ] * M[, e[z, 2]]), numeric(1))
}
esp_dist <- function(M, L) pad(tabulate(esp(M) + 1, nbins = L), L)

GOFC <- file.path(OUT, "gof_s72.rds")
GOF <- list()
if (REUSE && file.exists(GOFC)) { GOF <- readRDS(GOFC); say("复用既有 GOF：", GOFC) } else {
  for (pp in PERIOD) {
    fit <- FITS[[pp]][[MAIN]]
    if (is.null(fit)) { say("  ", pp, " 主口径无拟合，GOF 略"); next }
    t0 <- Sys.time()
    sm <- try(simulate(fit, nsim = R_GOF, seed = SEED,
                       burnin = 1000, interval = 300), silent = TRUE)
    if (inherits(sm, "try-error")) { say("  ", pp, " 模拟失败"); next }
    smat <- lapply(sm, function(s) as.matrix(s, matrix.type = "adjacency"))
    A0 <- A[[pp]]
    Lo <- max(c(length(tabulate(rowSums(A0))),
                vapply(smat, function(M) length(tabulate(rowSums(M))), numeric(1))))
    Li <- max(c(length(tabulate(colSums(A0))),
                vapply(smat, function(M) length(tabulate(colSums(M))), numeric(1))))
    Le <- max(c(max(esp(A0)) + 1, vapply(smat, function(M) max(esp(M)) + 1, numeric(1))))
    GOF[[pp]] <- list(
      obs_out = pad(tabulate(rowSums(A0)), Lo),
      sim_out = t(vapply(smat, function(M) pad(tabulate(rowSums(M)), Lo), numeric(Lo))),
      obs_in  = pad(tabulate(colSums(A0)), Li),
      sim_in  = t(vapply(smat, function(M) pad(tabulate(colSums(M)), Li), numeric(Li))),
      obs_esp = esp_dist(A0, Le),
      sim_esp = t(vapply(smat, function(M) esp_dist(M, Le), numeric(Le))),
      obs_mut = as.numeric(summary(NETS[[pp]] ~ mutual))[1],
      sim_mut = vapply(sm, function(s) as.numeric(summary(s ~ mutual)), numeric(1)),
      obs_tri = sum(count_triangles(graph_from_adjacency_matrix(A0, mode = "directed", diag = FALSE))) / 3,
      sim_tri = vapply(smat, function(M)
        sum(count_triangles(graph_from_adjacency_matrix(M, mode = "directed", diag = FALSE))) / 3,
        numeric(1)))
    say(sprintf("  %s GOF 完成（%d 次，%.1f s）", pp, R_GOF,
                as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  saveRDS(GOF, GOFC)
}

gof_sum <- data.frame()
for (pp in names(GOF)) {
  g <- GOF[[pp]]
  gof_sum <- rbind(gof_sum, data.frame(
    时期 = TLAB[[pp]],
    互惠数_观测 = g$obs_mut, 互惠数_模拟均值 = round(mean(g$sim_mut), 1),
    互惠数_ppp = round(ppp2(g$sim_mut, g$obs_mut), 3),
    三角数_观测 = round(g$obs_tri, 1), 三角数_模拟均值 = round(mean(g$sim_tri), 1),
    三角数_ppp = round(ppp2(g$sim_tri, g$obs_tri), 3),
    ESP观测峰 = which.max(g$obs_esp) - 1,
    ESP模拟峰 = which.max(colMeans(g$sim_esp)) - 1,
    模拟次数 = nrow(g$sim_out), stringsAsFactors = FALSE))
}
if (nrow(gof_sum)) wr(gof_sum, "tbl-s7-2-gof")

# ============================================================
# 5. 出图
# ============================================================
open_png <- function(path, w, h) {
  png(path, width = w, height = h, res = 150, type = "windows")
  windowsFonts(zh = windowsFont("SimSun"))
  par(family = "zh")
}

# 5.1 四期 GOF（各期一图）
if (length(GOF)) for (pp in names(GOF)) {
  g <- GOF[[pp]]
  open_png(file.path(FIG, sprintf("fig-s7-2-gof-%s.png", tolower(pp))), 2200, 1700)
  par(mfrow = c(1, 2), mar = c(4.4, 4.4, 3.4, 0.9), oma = c(0, 0, 2.4, 0), cex.axis = 0.92)
  xs <- seq_len(max(length(g$obs_out), length(g$obs_in))) - 1
  mo <- colMeans(g$sim_out); lo <- apply(g$sim_out, 2, quantile, .025); hi <- apply(g$sim_out, 2, quantile, .975)
  mi <- colMeans(g$sim_in);  li <- apply(g$sim_in, 2, quantile, .025); hii <- apply(g$sim_in, 2, quantile, .975)
  plot(NA, xlim = range(xs), ylim = c(0, max(c(hi, hii, g$obs_out, g$obs_in))),
       xlab = "度", ylab = "节点频数", main = sprintf("%s　出／入度分布", PLAB[[pp]]))
  polygon(c(seq_along(hi) - 1, rev(seq_along(hi) - 1)), c(lo, rev(hi)), col = "#CFE8F3", border = NA)
  polygon(c(seq_along(hii) - 1, rev(seq_along(hii) - 1)), c(li, rev(hii)), col = "#FBE0C8", border = NA)
  lines(seq_along(mo) - 1, mo, col = "#1976D2", lwd = 1.6)
  lines(seq_along(g$obs_out) - 1, g$obs_out, col = "#C62828", lwd = 1.8, type = "b", pch = 16, cex = 0.55)
  lines(seq_along(mi) - 1, mi, col = "#00897B", lwd = 1.5, lty = 2)
  lines(seq_along(g$obs_in) - 1, g$obs_in, col = "#6A1B9A", lwd = 1.5, lty = 2, type = "b", pch = 2, cex = 0.5)
  legend("topright", legend = c("出度观测", "出度模拟", "出度95%", "入度观测", "入度模拟"),
         lty = c(1, 1, 1, 2, 2), pch = c(16, NA, NA, 2, NA), lwd = c(1.8, 1.6, 8, 1.5, 1.5),
         col = c("#C62828", "#1976D2", "#CFE8F3", "#6A1B9A", "#00897B"),
         bty = "n", cex = 0.6, y.intersp = 1.1)
  xe <- seq_along(g$obs_esp) - 1
  me <- colMeans(g$sim_esp); le <- apply(g$sim_esp, 2, quantile, .025); he <- apply(g$sim_esp, 2, quantile, .975)
  plot(NA, xlim = range(xe), ylim = c(0, max(c(he, g$obs_esp))),
       xlab = "边的共享伙伴数", ylab = "边频数", main = sprintf("%s　ESP 分布", PLAB[[pp]]))
  polygon(c(seq_along(he) - 1, rev(seq_along(he) - 1)), c(le, rev(he)), col = "#D8EEDC", border = NA)
  lines(xe, me, col = "#2E7D32", lwd = 1.6)
  lines(xe, g$obs_esp, col = "#C62828", lwd = 1.8, type = "b", pch = 16, cex = 0.55)
  legend("topright", legend = c("观测", "模拟均值", "模拟95%"),
         lty = 1, pch = c(16, NA, NA), lwd = c(1.8, 1.6, 8),
         col = c("#C62828", "#2E7D32", "#D8EEDC"), bty = "n", cex = 0.62)
  legend("bottomright", legend = sprintf("互惠 ppp=%.3f　三角 ppp=%.3f",
                ppp2(g$sim_mut, g$obs_mut), ppp2(g$sim_tri, g$obs_tri)),
         bty = "n", cex = 0.62, text.col = "#555555", inset = c(0.03, 0.10))
  mtext(sprintf("主口径 S3　模拟 %d 次", nrow(g$sim_out)),
        side = 3, line = 0.6, outer = TRUE, cex = 0.8, col = "#555555")
  dev.off(); say("图：fig-s7-2-gof-", tolower(pp), ".png")
}

# 5.2 四期系数图（S3，95% CI；四期合一 2×2）
TRM <- c("edges" = "边基准", "nodematch.身份" = "同质性", "nodecov.isCG" = "澄观效应")
open_png(file.path(FIG, "fig-s7-2-coef-four.png"), 3000, 2000)
par(mfrow = c(2, 2), oma = c(0, 0, 1.9, 0),
    mar = c(3.8, 8.8, 3.4, 1.6), cex.axis = 0.92)
for (pp in PERIOD) {
  d <- res[res$期 == pp & res$模型 == MAIN, ]
  if (!nrow(d)) { plot.new(); next }
  d  <- d[match(names(TRM), d$项), ]; d <- d[!is.na(d$项), ]
  y  <- rev(seq_len(nrow(d)))
  xr <- range(c(0, d$系数 - 1.96 * d$标准误, d$系数 + 1.96 * d$标准误)) * 1.12
  plot(NA, xlim = xr, ylim = c(0.4, nrow(d) + 0.6), yaxt = "n",
       xlab = "系数估计（log-odds）", ylab = "",
       main = PLAB[[pp]], cex.main = 1.0)
  abline(v = 0, lty = 2, col = "#9E9E9E")
  axis(2, at = y, labels = TRM[d$项], las = 1, cex.axis = 0.9)
  segments(d$系数 - 1.96 * d$标准误, y, d$系数 + 1.96 * d$标准误, y, lwd = 2.0, col = "#1565C0")
  points(d$系数, y, pch = 16, cex = 1.35, col = "#C62828")
  text(d$系数, y, sprintf("%.3f", d$系数), pos = 3, offset = 0.85, cex = 0.78, col = "#333333")
  mtext(sprintf("AIC=%.1f　%s", d$AIC[1], d$口径[1]),
        side = 3, line = 0.25, cex = 0.74, col = "#555555")
}
mtext("主口径 S3（edges＋同质性＋澄观效应）　95% CI",
      outer = TRUE, side = 3, line = 0.5, cex = 0.86, col = "#333333")
dev.off(); say("图：fig-s7-2-coef-four.png")
say("全部完成。产出目录：", OUT)

