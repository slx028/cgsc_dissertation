# ============================================================
# 75DW_ch07_多阶网络ERGM_第五节.R
# 第五节「多阶网络形成机制的ERGM检验」全流程
# ------------------------------------------------------------
# 输入：D:/cgsc_dissertation/_code chapter/ch07/_input/多阶(1335n+2385e)边表.xlsx
#       （sheets: nodes1335 = id|label|ego_layer|data_source；
#                edges2385 = id_source|id_target|source|target）
# 输出：_output/   表 CSV + fits_s75.rds
#       _output/图表/  PNG
# 用法：Rscript --encoding=UTF-8 "75DW_ch07_多阶网络ERGM_第五节.R" ["数据文件"]
#       环境变量：OUT_DIR（隔离输出） REUSE=1（复用 fits_s75.rds）
#                 R_GOF（模拟次数，默认 100） EST=MPLE|MLE（默认 MPLE）
# ------------------------------------------------------------
# 估计法说明：本网 1335 节点、2385 边，密度 0.001338。
#   M1（edges+mutual）、M2（+nodecov+absdiff）皆为二元独立项，
#   其 MPLE 与 MLE 在数值上等价，故 MPLE 即精确估计。
#   M3、M4 含 gwesp/gwdsp 几何项，MPLE 为伪似然近似（有偏、偏保守）；
#   本规模下 MLE（MCMLE）实测十余分钟未出首轮结果，全节不取。
#   故本节一律 MPLE，四模型 AIC 同法可比；几何项系数只作方向与
#   相对强弱之参照，不作精确点估计。
# ============================================================

# ── 0. 路径与全局设置 ─────────────────────────────────────
DIR_HERE <- "D:/cgsc_dissertation/_code chapter/ch07/7.5"
DIR_OUT  <- Sys.getenv("OUT_DIR", file.path(DIR_HERE, "_output"))
DIR_FIG  <- file.path(DIR_OUT, "图表")
for (d in c(DIR_OUT, DIR_FIG)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

SEED  <- 20261119L
NSIM  <- as.integer(Sys.getenv("R_GOF", "100"))
REUSE <- Sys.getenv("REUSE", "0") == "1"
EST   <- Sys.getenv("EST", "MPLE")
FITS_RDS <- file.path(DIR_OUT, "fits_s75.rds")

windowsFonts(zh = windowsFont("SimSun"))

wr <- function(df, name) {
  f <- file.path(DIR_OUT, paste0(name, ".csv"))
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  cat("  表 →", basename(f), "\n")
  invisible(f)
}

# 两行标题：主标题 + 副题（替代 title()，避免与副题挤在一行）
fig_head <- function(main, sub = "", cex.main = 1.5, cex.sub = 0.95) {
  mtext(main, side = 3, line = 2.1, cex = cex.main, font = 2, family = "zh")
  if (nzchar(sub)) mtext(sub, side = 3, line = 0.6, cex = cex.sub, family = "zh")
}

suppressPackageStartupMessages({
  library(readxl); library(network); library(ergm); library(igraph)
})

cat("=== 75DW_ch07 多阶网络 ERGM（第五节）===\n")
cat("估计法：", EST, "｜模拟次数：", NSIM, "｜种子：", SEED, "\n\n")

# ── 1. 读数据 ─────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)
DATA_FILE <- if (length(args) >= 1) args[1] else
  "D:/cgsc_dissertation/_code chapter/ch07/_input/多阶(1335n+2385e)边表.xlsx"
if (!grepl("^[A-Za-z]:|^/", DATA_FILE)) DATA_FILE <- file.path(DIR_HERE, DATA_FILE)
if (!file.exists(DATA_FILE)) stop("找不到数据文件：", DATA_FILE)
cat("【数据】", DATA_FILE, "\n")

read_blocks <- function(path) {
  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    d <- read.csv(path, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    list(list(name = "csv", data = d))
  } else {
    sh <- excel_sheets(path)
    lapply(sh, function(s) list(name = s,
      data = as.data.frame(read_excel(path, sheet = s, .name_repair = "minimal"),
                           stringsAsFactors = FALSE)))
  }
}
blocks <- read_blocks(DATA_FILE)
for (b in blocks)
  cat(sprintf("  [%s] %d 行 × %d 列 : %s\n", b$name, nrow(b$data), ncol(b$data),
              paste(names(b$data), collapse = " | ")))

gl <- function(d, cand) {
  hit <- names(d)[tolower(names(d)) %in% tolower(cand)]
  if (length(hit)) hit[1] else NA_character_
}

# 节点表：有 id 类列与 label 类列，且不含边端点列
is_node <- function(b) {
  nms <- tolower(names(b$data))
  any(nms %in% c("id", "节点id", "节点编号", "node")) &&
    any(nms %in% c("label", "法号", "姓名", "name")) &&
    !any(nms %in% c("source", "target", "id_source", "id_target"))
}
# 边表：source/target 或 id_source/id_target 或 from/to
is_edge <- function(b) {
  nms <- tolower(names(b$data))
  (all(c("id_source", "id_target") %in% nms)) ||
    (all(c("source", "target") %in% nms)) ||
    (all(c("from", "to") %in% nms))
}
nd_tab <- Filter(is_node, blocks); ed_tab <- Filter(is_edge, blocks)
if (!length(nd_tab) || !length(ed_tab)) stop("未能判定节点表／边表，请核对列名。")
nd <- nd_tab[[1]]$data; ed <- ed_tab[[1]]$data
cat("判定：节点表 = [", nd_tab[[1]]$name, "]；边表 = [", ed_tab[[1]]$name, "]\n", sep = "")

# ── 2. 统一列名与层级 ─────────────────────────────────────
id_c  <- gl(nd, c("id", "节点id", "节点编号", "node"))
nm_c  <- gl(nd, c("label", "法号", "姓名", "name"))
lyr_c <- gl(nd, c("ego_layer", "layer", "层级", "阶"))
is_c  <- gl(ed, c("id_source", "source", "from"))
it_c  <- gl(ed, c("id_target", "target", "to"))
if (any(is.na(c(id_c, nm_c, is_c, it_c))))
  stop("节点表或边表缺少 id／label／端点列。")

nodes <- data.frame(
  id = as.character(nd[[id_c]]),
  nm = if (!is.na(nm_c)) as.character(nd[[nm_c]]) else as.character(nd[[id_c]]),
  stringsAsFactors = FALSE
)

# 层级：优先取数值列；否则从 "0-阶(澄观)" 一类字符串取首位数字
lyr_raw <- if (!is.na(lyr_c)) nd[[lyr_c]] else NULL
if (is.null(lyr_raw)) stop("节点表无层级列（ego_layer/layer/层级），无法检验命题2。")
layer <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*$", "\\1", as.character(lyr_raw))))
if (all(is.na(layer))) layer <- suppressWarnings(as.integer(lyr_raw))
if (all(is.na(layer))) stop("层级列无法解析为 0/1/2/3。")
nodes$layer <- layer
src_c <- gl(nd, c("data_source", "来源"))
if (!is.na(src_c)) nodes$src <- as.character(nd[[src_c]])

# ── 3. 建网络（有向） ─────────────────────────────────────
ed$..s <- as.character(ed[[is_c]]); ed$..t <- as.character(ed[[it_c]])
miss <- setdiff(unique(c(ed$..s, ed$..t)), nodes$id)
if (length(miss)) cat("警告：", length(miss), " 个端点不在节点表中，将补为孤立点：",
                      paste(head(miss, 6), collapse = "、"), "\n")
extra <- data.frame(id = miss, nm = miss, layer = rep(NA_integer_, length(miss)),
                    stringsAsFactors = FALSE)
if (nrow(extra)) nodes <- rbind(nodes, extra)

pair <- paste(ed$..s, ed$..t, sep = "->")
dup <- sum(duplicated(pair)); slf <- sum(ed$..s == ed$..t)
cat(sprintf("边表 %d 行；重复边 %d；自环 %d\n", nrow(ed), dup, slf))
ed_u <- ed[!duplicated(pair) & ed$..s != ed$..t, ]
cat(sprintf("去重后边数：%d\n", nrow(ed_u)))

ids <- nodes$id
A <- matrix(0L, length(ids), length(ids),
            dimnames = list(ids, ids))
A[cbind(match(ed_u$..s, ids), match(ed_u$..t, ids))] <- 1L
net <- network::network(A, directed = TRUE, loops = FALSE,
                        vertex.attr = list(layer = nodes$layer, 法号 = nodes$nm),
                        matrix.type = "adjacency")
cat(sprintf("网络：%d 节点 / %d 边 / 密度 %.6f\n",
            net$gal$n, network.edgecount(net),
            network.edgecount(net) / (net$gal$n * (net$gal$n - 1))))

# igraph 副本（算传递性、距离）
g <- graph_from_adjacency_matrix(A, mode = "directed", diag = FALSE)

# ── 4. 描述性统计 ─────────────────────────────────────────
n <- net$gal$n
m <- network.edgecount(net)
dens <- m / (n * (n - 1))
od <- as.numeric(rowSums(A)); idg <- as.numeric(colSums(A))
mut_pairs <- sum(A == 1 & t(A) == 1) / 2
trans <- transitivity(g, type = "global")
lyr_tab <- table(factor(nodes$layer, levels = 0:3))

basic <- data.frame(
  指标 = c("节点总数", "有向边总数", "网络密度", "互惠边对数", "互惠比例",
           "传递性（Transitivity）", "平均出度", "平均入度",
           "出度最大值", "出度最大者", "入度最大值", "入度最大者",
           "零出度节点占比", "层级构成"),
  数值 = c(
    format(n),
    format(m),
    sprintf("%.6f", dens),
    format(mut_pairs),
    sprintf("%.4f", (2 * mut_pairs) / m),
    sprintf("%.4f", trans),
    sprintf("%.3f", mean(od)),
    sprintf("%.3f", mean(idg)),
    format(max(od)),
    nodes$nm[which.max(od)][1],
    format(max(idg)),
    nodes$nm[which.max(idg)][1],
    sprintf("%.1f%%", 100 * mean(od == 0)),
    paste(sprintf("%d阶 %d", 0:3, as.integer(lyr_tab)), collapse = "／")
  ),
  说明 = c(
    paste0("0阶", lyr_tab[1], " + 1阶", lyr_tab[2], " + 2阶", lyr_tab[3], " + 3阶", lyr_tab[4]),
    "有向边（含双向）",
    "实际边数 / 可能边数 n(n−1)",
    "i→j 与 j→i 并存之对数",
    "成对之边（互惠对×2）占全部边之比",
    "igraph::transitivity(type=\"global\")",
    "边数 / 节点数",
    "边数 / 节点数",
    "出度最大之数",
    "出度最大者之名号",
    "入度最大之数",
    "入度最大者之名号",
    "只出不进者所占",
    "ego_layer 解析所得"
  ),
  stringsAsFactors = FALSE
)
wr(basic, "tbl-s7-5-basic")

# 层级 × 层级：连边数与连边概率（观测，非模型推算）
L <- 0:3
cnt <- matrix(0L, 4, 4, dimnames = list(paste0(L, "阶"), paste0(L, "阶")))
for (i in L) for (j in L) {
  si <- which(nodes$layer == i); sj <- which(nodes$layer == j)
  if (length(si) && length(sj)) cnt[i + 1, j + 1] <- sum(A[si, sj, drop = FALSE])
}
den <- outer(as.integer(lyr_tab), as.integer(lyr_tab))
diag(den) <- as.integer(lyr_tab) * (as.integer(lyr_tab) - 1)
prob <- cnt / den
layer_tab <- data.frame(
  出发点层级 = rep(paste0(L, "阶"), each = 4),
  到达点层级 = rep(paste0(L, "阶"), times = 4),
  节点数_出发 = rep(as.integer(lyr_tab), each = 4),
  节点数_到达 = rep(as.integer(lyr_tab), times = 4),
  边数 = as.vector(t(cnt)),
  连边概率 = as.vector(t(prob)),
  stringsAsFactors = FALSE
)
wr(layer_tab, "tbl-s7-5-layer")
cat(sprintf("  层级构成：0阶%d 1阶%d 2阶%d 3阶%d\n",
            lyr_tab[1], lyr_tab[2], lyr_tab[3], lyr_tab[4]))

# ── 5. 四模型估计 ─────────────────────────────────────────
mp <- function(x) ergm(x, estimate = EST, control = control.ergm(seed = SEED))

fmls <- list(
  M1 = net ~ edges + mutual,
  M2 = net ~ edges + mutual + nodecov("layer") + absdiff("layer"),
  M3 = net ~ edges + mutual + nodecov("layer") +
             gwesp(0.25, fixed = TRUE, type = "OTP") +
             gwdsp(0.25, fixed = TRUE, type = "OTP"),
  M4 = net ~ edges + mutual + nodecov("layer") + absdiff("layer") +
             gwesp(0.25, fixed = TRUE, type = "OTP")
)

fits <- list()
if (REUSE && file.exists(FITS_RDS)) {
  fits <- readRDS(FITS_RDS); cat("  复用 fits_s75.rds\n")
} else {
  for (k in names(fmls)) {
    cat("  拟合", k, "...\n")
    fits[[k]] <- mp(fmls[[k]])
  }
  saveRDS(fits, FITS_RDS); cat("  RDS →", basename(FITS_RDS), "\n")
}

fmt <- function(x, d = 3) {
  out <- formatC(ifelse(is.na(x), 0, x), format = "f", digits = d)
  out[is.na(x)] <- "—"
  out
}
f3 <- function(x) fmt(x, 3)

sig_lab <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***",
                ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))

fit_rows <- function(fit, label) {
  s <- summary(fit)$coefficients
  cn <- colnames(s)
  est <- s[, 1]
  se  <- s[, grep("Std\\. Error", cn)[1]]
  z   <- s[, grep("z value", cn)[1]]
  p   <- s[, grep("Pr\\(", cn)[1]]
  data.frame(
    模型 = label,
    参数 = rownames(s),
    估计值 = est,
    标准误 = se,
    z值 = z,
    p值 = p,
    显著性 = sig_lab(p),
    OR = exp(est),
    方向 = ifelse(est > 0, "正", "负"),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

par_names <- c(
  edges = "edges（边数基准）",
  mutual = "mutual（互惠效应）",
  "nodecov.layer" = "nodecov.layer（层级协变量）",
  "absdiff.layer" = "absdiff.layer（层级差异）",
  "gwesp.OTP.fixed.0.25" = "gwesp.OTP（传递性闭合）",
  "gwdsp.OTP.fixed.0.25" = "gwdsp.OTP（星型结构）"
)

all_fit <- do.call(rbind, lapply(names(fits), function(k) fit_rows(fits[[k]], k)))
# 宽表：参数 × 模型
wide <- reshape(all_fit[, c("模型", "参数", "估计值")],
                idvar = "参数", timevar = "模型", direction = "wide")
names(wide) <- sub("^估计值\\.", "", names(wide))
wide <- wide[match(names(par_names), wide$参数)[!is.na(match(names(par_names), wide$参数))], ]
wr(wide, "tbl-s7-5-coef-all")

# 每模型一表（供正文逐表引用）
for (k in names(fits)) {
  d <- all_fit[all_fit$模型 == k, ]
  d$参数中文 <- ifelse(d$参数 %in% names(par_names), par_names[d$参数], d$参数)
  d <- d[, c("参数中文", "估计值", "标准误", "z值", "p值", "显著性", "OR")]
  wr(d, paste0("tbl-s7-5-model", substr(k, 2, 2)))
}

# ── 6. 模型比较与信息准则 ─────────────────────────────────
cmp <- do.call(rbind, lapply(names(fits), function(k) {
  f <- fits[[k]]
  data.frame(模型 = k, 参数个数 = length(coef(f)),
             LogLik = as.numeric(logLik(f)),
             AIC = AIC(f), BIC = BIC(f), stringsAsFactors = FALSE)
}))
cmp$ΔAIC <- cmp$AIC - min(cmp$AIC)
w <- exp(-0.5 * cmp$ΔAIC); cmp$Akaike权重 <- round(w / sum(w), 4)
cmp$ΔAIC <- round(cmp$ΔAIC, 1)
cmp$AIC <- round(as.numeric(cmp$AIC), 1)
cmp$BIC <- round(as.numeric(cmp$BIC), 1)
cmp$LogLik <- round(as.numeric(cmp$LogLik), 2)
cmp$包含项 <- c("edges + mutual",
               "+ nodecov.layer + absdiff.layer",
               "+ nodecov.layer + gwesp + gwdsp",
               "+ nodecov.layer + absdiff.layer + gwesp")[match(cmp$模型, c("M1", "M2", "M3", "M4"))]
cmp <- cmp[, c("模型", "包含项", "参数个数", "LogLik", "AIC", "BIC", "ΔAIC", "Akaike权重")]
wr(cmp, "tbl-s7-5-comparison")
best <- cmp$模型[which.min(cmp$AIC)]
cat(sprintf("  最优模型：%s（AIC %.2f）\n", best, min(cmp$AIC)))

# ── 7. Odds Ratio 汇总（各模型全部系数） ──────────────────
or_tab <- all_fit[, c("模型", "参数", "估计值", "OR", "显著性")]
or_tab$参数中文 <- ifelse(or_tab$参数 %in% names(par_names),
                          par_names[or_tab$参数], or_tab$参数)
or_tab$OR_2 <- fmt(or_tab$OR, 2)
or_tab$OR_3 <- fmt(or_tab$OR, 3)
or_tab$OR_4 <- fmt(or_tab$OR, 4)
or_tab$降幅 <- fmt(100 * (1 - or_tab$OR), 1)
or_tab$解释 <- ifelse(grepl("^mutual", or_tab$参数),
                sprintf("互惠 odds 为 %s 倍", or_tab$OR_2),
                ifelse(grepl("^nodecov", or_tab$参数),
                  sprintf("层级每升一阶 odds 为 %s 倍（降 %s%%）", or_tab$OR_3, or_tab$降幅),
                  ifelse(grepl("^absdiff", or_tab$参数),
                    sprintf("层级差增大 odds 为 %s 倍", or_tab$OR_3),
                    ifelse(grepl("^gwesp", or_tab$参数),
                      sprintf("传递闭合 odds 为 %s 倍", or_tab$OR_3),
                      ifelse(grepl("^gwdsp", or_tab$参数),
                        sprintf("共享伙伴 odds 为 %s 倍", or_tab$OR_4),
                        sprintf("odds 为 %s 倍", or_tab$OR_3))))))
or_tab <- or_tab[, c("模型", "参数中文", "估计值", "OR", "显著性", "解释")]
wr(or_tab, "tbl-s7-5-or")

# ── 8. 命题验证汇总（数字全取自上面系数） ────────────────
getp <- function(k, p) {
  d <- all_fit[all_fit$模型 == k & all_fit$参数 == p, ]
  if (!nrow(d)) return(list(est = NA, or = NA, p = NA, lab = ""))
  list(est = d$估计值, or = d$OR, p = d$p值, lab = d$显著性)
}

hyp <- data.frame(
  命题 = c("命题1：互惠规范", "命题2：层级衰减", "命题2：层级衰减（辅助）",
           "命题3：帝网交光", "命题4：多中心韧性"),
  ERGM项 = c("mutual", "nodecov.layer", "absdiff.layer", "gwesp.OTP", "gwdsp.OTP"),
  模型与系数 = c(
    sprintf("M3 %s%s", f3(getp("M3", "mutual")$est), getp("M3", "mutual")$lab),
    sprintf("M3 %s%s", f3(getp("M3", "nodecov.layer")$est), getp("M3", "nodecov.layer")$lab),
    sprintf("M4 %s%s", f3(getp("M4", "absdiff.layer")$est), getp("M4", "absdiff.layer")$lab),
    sprintf("M3 %s%s", f3(getp("M3", "gwesp.OTP.fixed.0.25")$est), getp("M3", "gwesp.OTP.fixed.0.25")$lab),
    sprintf("M3 %s%s", f3(getp("M3", "gwdsp.OTP.fixed.0.25")$est), getp("M3", "gwdsp.OTP.fixed.0.25")$lab)
  ),
  Odds_Ratio = c(
    f3(getp("M3", "mutual")$or), f3(getp("M3", "nodecov.layer")$or),
    f3(getp("M4", "absdiff.layer")$or), f3(getp("M3", "gwesp.OTP.fixed.0.25")$or),
    f3(getp("M3", "gwdsp.OTP.fixed.0.25")$or)
  ),
  判定 = c(
    ifelse(getp("M3", "mutual")$est > 0 && getp("M3", "mutual")$p < .05, "成立", "不成立"),
    ifelse(getp("M3", "nodecov.layer")$est < 0 && getp("M3", "nodecov.layer")$p < .05, "成立", "不成立"),
    ifelse(getp("M4", "absdiff.layer")$est > 0 && getp("M4", "absdiff.layer")$p < .05, "成立", "不成立"),
    ifelse(getp("M3", "gwesp.OTP.fixed.0.25")$est > 0 && getp("M3", "gwesp.OTP.fixed.0.25")$p < .05, "成立", "不成立"),
    ifelse(getp("M3", "gwdsp.OTP.fixed.0.25")$est < 0 && getp("M3", "gwdsp.OTP.fixed.0.25")$p < .05, "成立", "不成立")
  ),
  stringsAsFactors = FALSE
)
wr(hyp, "tbl-s7-5-hypothesis")

# ── 9. 模拟验证（钉边数） ────────────────────────────────
# simulate() 于 MPLE 拟合须加 constraints = ~edges，否则边数暴涨
gof_file <- file.path(DIR_OUT, "gof-sim.rds")
binlab <- c("0", "1", "2", "3–5", "6–10", "≥11")
bin0 <- function(x) {
  cut(x, breaks = c(-1, 0, 1, 2, 5, 10, Inf), labels = binlab, right = TRUE)
}
sim <- NULL
if (REUSE && file.exists(gof_file)) {
  sim <- readRDS(gof_file); cat("  复用 gof-sim.rds\n")
} else {
  cat("  模拟", NSIM, "次（", best, "，constraints = ~edges）...\n")
  sm <- simulate(fits[[best]], nsim = NSIM, seed = SEED,
                 constraints = ~edges,
                 control = control.simulate.ergm(MCMC.burnin = 2000, MCMC.interval = 300))
  calc <- function(x) {
    a <- as.matrix(as.matrix.network(x))
    gg <- graph_from_adjacency_matrix(a, mode = "directed", diag = FALSE)
    c(edges = network.edgecount(x),
      density = network.edgecount(x) / (x$gal$n * (x$gal$n - 1)),
      transitivity = transitivity(gg, type = "global"),
      mutual = sum(a == 1 & t(a) == 1) / 2,
      od0 = mean(rowSums(a) == 0),
      id0 = mean(colSums(a) == 0))
  }
  st <- t(sapply(seq_len(NSIM), function(i) calc(sm[[i]])))
  odh <- t(sapply(seq_len(NSIM), function(i) {
    a <- as.matrix(as.matrix.network(sm[[i]]))
    as.integer(table(bin0(rowSums(a)))[binlab]) / net$gal$n
  }))
  idh <- t(sapply(seq_len(NSIM), function(i) {
    a <- as.matrix(as.matrix.network(sm[[i]]))
    as.integer(table(bin0(colSums(a)))[binlab]) / net$gal$n
  }))
  sim <- list(stats = st, od = odh, id = idh, binlab = binlab)
  saveRDS(sim, gof_file)
  cat("  原始模拟 →", basename(gof_file), "\n")
}
sims <- sim$stats

keys <- c("edges", "density", "transitivity", "mutual", "od0", "id0")
obs <- c(edges = m, density = dens, transitivity = trans, mutual = mut_pairs,
         od0 = mean(od == 0), id0 = mean(idg == 0))
gof <- data.frame(
  指标 = c("边数", "密度", "传递性", "互惠边对数", "零出度节点占比", "零入度节点占比"),
  观测值 = as.numeric(obs),
  模拟均值 = colMeans(sims)[keys],
  模拟2.5 = apply(sims, 2, quantile, .025)[keys],
  模拟97.5 = apply(sims, 2, quantile, .975)[keys],
  ppp = sapply(keys, function(k) mean(sims[, k] <= obs[k])),
  评估 = ifelse(as.numeric(obs) >= apply(sims, 2, quantile, .025)[keys] &
                as.numeric(obs) <= apply(sims, 2, quantile, .975)[keys],
                "落于模拟区间", "落于区间之外"),
  stringsAsFactors = FALSE
)
wr(gof, "tbl-s7-5-gof")

# ── 10. 图 ───────────────────────────────────────────────
cat("\n绘图中...\n")

# 10.1 层级 × 层级 连边概率热力图
png(file.path(DIR_FIG, "fig-s7-5-layer-heatmap.png"),
    width = 2600, height = 2200, res = 150, type = "windows")
par(family = "zh", mar = c(5.4, 6.4, 4.6, 3.2), pty = "s")
pmax <- max(prob, na.rm = TRUE)
pal <- hcl.colors(100, "YlOrRd", rev = TRUE)
plot.new(); plot.window(xlim = c(0.5, 4.5), ylim = c(0.5, 4.5))
for (i in 1:4) for (j in 1:4) {
  v <- prob[i, j]
  yb <- 4 - j + 0.5                 # j=1 位于最上格（0阶）
  fill <- if (is.na(v)) "grey92" else
    pal[max(1, min(100, round(v / pmax * 99) + 1))]
  rect(i - 0.5, yb, i + 0.5, yb + 1, col = fill, border = "white", lwd = 2)
  lab <- if (is.na(v)) "—\n(无从出边)" else sprintf("%.4f\n(%d 边)", v, cnt[i, j])
  text(i, yb + 0.5, lab, cex = 0.92,
       col = if (!is.na(v) && v > 0.45 * pmax) "white" else "grey15")
}
box(col = "grey55", lwd = 1.6)
axis(1, 1:4, paste0(0:3, "阶"), cex.axis = 1.15, tick = FALSE)
axis(2, 4:1, paste0(0:3, "阶"), cex.axis = 1.15, las = 1, tick = FALSE)
mtext("出发点层级", side = 1, line = 2.2, cex = 1.0)
mtext("到达点层级", side = 2, line = 4.4, cex = 1.0)
fig_head("多阶网络层级间连边概率",
         "观测网络：格内为 连边数／可能连边数，括注实际边数")
mtext("注：对角格以 ni(ni−1) 为分母，非对角以 ni·nj 为分母。",
      side = 1, line = 4.2, cex = 0.8, col = "grey35")
dev.off()

# 10.2 各层出／入度分布（0阶仅1节点，以虚线标其值）
png(file.path(DIR_FIG, "fig-s7-5-layer-decay.png"),
    width = 3000, height = 1800, res = 150, type = "windows")
par(family = "zh", mar = c(4.6, 5.0, 4.8, 1.8), mfrow = c(1, 2), las = 1)
for (vv in list(list(x = od, lab = "出度", ttl = "各层节点出度分布"),
                list(x = idg, lab = "入度", ttl = "各层节点入度分布"))) {
  sp <- split(vv$x, nodes$layer)
  boxplot(sp[-1], names = paste0(1:3, "阶"), outline = FALSE,
          col = "#CFD8DC", border = "grey50", ylab = vv$lab, xlab = "节点层级",
          ylim = range(c(unlist(sp), 0), na.rm = TRUE))
  abline(h = sp[[1]], lty = 2, col = "#C62828", lwd = 1.5)
  legend("topright", bty = "n", cex = 0.85,
         legend = sprintf("0阶（澄观）%d", sp[[1]]), text.col = "#C62828")
  fig_head(vv$ttl, "箱线不含离群点；红线为0阶（唯一节点）之值", cex.main = 1.25)
}
dev.off()

# 10.3 四模型核心系数（含 95% CI）
png(file.path(DIR_FIG, "fig-s7-5-coef.png"),
    width = 3000, height = 2000, res = 150, type = "windows")
par(family = "zh", mar = c(4.2, 11.2, 4.4, 2.4))
ords <- c("edges", "mutual", "nodecov.layer", "absdiff.layer",
          "gwesp.OTP.fixed.0.25", "gwdsp.OTP.fixed.0.25")
labs <- c("edges", "mutual", "nodecov.layer", "absdiff.layer", "gwesp.OTP", "gwdsp.OTP")
mk <- c("M1", "M2", "M3", "M4")
cols <- c("#37474F", "#1565C0", "#2E7D32", "#C62828")
plot(NA, xlim = c(-7.6, 6.6), ylim = c(0.4, length(ords) + 0.9), axes = FALSE,
     xlab = "系数估计（95% CI）", ylab = "")
axis(1, cex.axis = 1); abline(v = 0, lty = 3, col = "grey55")
for (i in seq_along(ords)) {
  yy <- length(ords) - i + 1
  for (k in seq_along(mk)) {
    d <- all_fit[all_fit$模型 == mk[k] & all_fit$参数 == ords[i], ]
    if (!nrow(d)) next
    off <- (k - 2.5) * 0.18
    segments(d$估计值 - 1.96 * d$标准误, yy + off,
             d$估计值 + 1.96 * d$标准误, yy + off, col = cols[k], lwd = 1.7)
    points(d$估计值, yy + off, pch = 19, col = cols[k], cex = 0.9)
  }
}
axis(2, length(ords):1, labs, las = 1, cex.axis = 1.05)
legend("bottomright", legend = mk, col = cols, pch = 19, lwd = 1.7,
       bty = "n", cex = 1.05, horiz = TRUE)
fig_head("四模型核心系数估计与 95% 置信区间",
         "MPLE；点＝估计值，横线＝±1.96 SE")
dev.off()

# 10.4 模拟验证：传递性／互惠分布 + 出度／入度分布
png(file.path(DIR_FIG, "fig-s7-5-gof.png"),
    width = 3200, height = 2400, res = 150, type = "windows")
par(family = "zh", mar = c(4.4, 5.6, 4.8, 1.8), mfrow = c(2, 2))

x <- sims[, "transitivity"]
hist(x, breaks = 22, col = "#B0BEC5", border = "white", main = "",
     xlab = "传递性", cex.lab = 1.05)
abline(v = trans, col = "#C62828", lwd = 2.2, lty = 2)
legend("topleft", inset = 0.05, bty = "n", cex = 1.1, legend = sprintf("观测 %.4f", trans),
       text.col = "#C62828")
fig_head("传递性", sprintf("%s 模拟 %d 次；模拟均值 %.4f", best, NSIM, mean(x)),
         cex.main = 1.25)

x <- sims[, "mutual"]
hist(x, breaks = 22, col = "#B0BEC5", border = "white", main = "",
     xlab = "互惠边对数", cex.lab = 1.05)
abline(v = mut_pairs, col = "#C62828", lwd = 2.2, lty = 2)
legend("topleft", inset = 0.05, bty = "n", cex = 1.1,
       legend = sprintf("观测 %d", mut_pairs), text.col = "#C62828")
fig_head("互惠边对数", sprintf("%s 模拟 %d 次；模拟均值 %.1f", best, NSIM, mean(x)),
         cex.main = 1.25)

# 出度分布：观测 vs 模拟均值
odc <- as.numeric(table(bin0(od))[binlab]) / net$gal$n
bm <- rbind(观测 = odc, 模拟 = colMeans(sim$od))
colnames(bm) <- binlab
barplot(bm, beside = TRUE, col = c("#546E7A", "#B0BEC5"), border = "white",
        ylab = "节点占比", xlab = "出度", cex.names = 0.95)
legend("topright", inset = c(0.05, 0.05), legend = rownames(bm),
       fill = c("#546E7A", "#B0BEC5"), border = "white", bty = "n", cex = 1.05)
fig_head("出度分布", "观测（深）与模拟均值（浅）", cex.main = 1.25)

idc <- as.numeric(table(bin0(idg))[binlab]) / net$gal$n
bm2 <- rbind(观测 = idc, 模拟 = colMeans(sim$id))
colnames(bm2) <- binlab
barplot(bm2, beside = TRUE, col = c("#546E7A", "#B0BEC5"), border = "white",
        ylab = "节点占比", xlab = "入度", cex.names = 0.95)
legend("topright", inset = c(0.05, 0.05), legend = rownames(bm2),
       fill = c("#546E7A", "#B0BEC5"), border = "white", bty = "n", cex = 1.05)
fig_head("入度分布", "观测（深）与模拟均值（浅）", cex.main = 1.25)
dev.off()

# 10.5 AIC 比较
png(file.path(DIR_FIG, "fig-s7-5-aic.png"),
    width = 2600, height = 1800, res = 150, type = "windows")
par(family = "zh", mar = c(4.2, 6.0, 4.4, 1.8))
daic <- as.numeric(cmp$ΔAIC); aic_vec <- as.numeric(cmp$AIC)
bp2 <- barplot(daic, names.arg = as.character(cmp$模型),
               col = ifelse(cmp$模型 == best, "#C62828", "#B0BEC5"),
               border = "white", ylab = "ΔAIC（最优模型为 0）", xlab = "模型")
mtext(sprintf("AIC %.0f", aic_vec), side = 3, at = bp2, line = -0.8, cex = 0.9)
fig_head("四模型 AIC 比较", sprintf("最优模型 %s（ΔAIC 权重 %.3f）", best, max(cmp$Akaike权重)))
dev.off()

# 10.6 机制概念图（base R 手绘）
png(file.path(DIR_FIG, "fig-s7-5-mechanism.png"),
    width = 3200, height = 1900, res = 150, type = "windows")
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(0, 160), ylim = c(0, 96))
bx <- function(x0, y0, x1, y1, fill, border = "grey45", lwd = 1.2)
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
bx(18, 86, 142, 94, "#EDE7F6", "#7E57C2", 1.6)
text(80, 90, "因陀罗网：珠珠交映，光光相入", cex = 1.5, font = 2)
text(80, 82.6, "四机制 → 网络结构 → 系统属性", cex = 1.0, font = 3, col = "grey30")

mech <- list(
  list(x = 8,  t = "命题1 互惠规范", s = c("mutual", "双向绑定"),
       d = sprintf("OR %.1f", getp("M3", "mutual")$or), f = "#E3F2FD", b = "#1565C0"),
  list(x = 46, t = "命题2 层级衰减", s = c("nodecov.layer", "逐层递减"),
       d = sprintf("OR %.3f", getp("M3", "nodecov.layer")$or), f = "#E8F5E9", b = "#2E7D32"),
  list(x = 84, t = "命题3 帝网交光", s = c("gwesp.OTP", "三角闭合"),
       d = sprintf("OR %.3f", getp("M3", "gwesp.OTP.fixed.0.25")$or), f = "#FFF3E0", b = "#EF6C00"),
  list(x = 122, t = "命题4 多中心韧性", s = c("gwdsp.OTP", "共享伙伴为正"),
       d = sprintf("β %+.3f / OR %.3f（未立）", getp("M3", "gwdsp.OTP.fixed.0.25")$est,
                   getp("M3", "gwdsp.OTP.fixed.0.25")$or), f = "#FCE4EC", b = "#AD1457",
       dash = TRUE)
)
for (mm in mech) {
  bx(mm$x, 50, mm$x + 30, 76, mm$f, mm$b, 1.3)
  text(mm$x + 15, 71.6, mm$t, cex = 1.05, font = 2, col = mm$b)
  text(mm$x + 15, 65.4, mm$s[1], cex = 0.92)
  text(mm$x + 15, 61.2, mm$s[2], cex = 0.88, col = "grey30")
  text(mm$x + 15, 55.4, mm$d, cex = 0.95, col = "grey20")
  arrows(mm$x + 15, 49.4, 80, 38.6, length = 0.06, angle = 20, col = mm$b, lwd = 1.2,
         lty = if (isTRUE(mm$dash)) 3 else 1)
}
bx(34, 26, 126, 38, "#ECEFF1", "#546E7A", 1.4)
text(80, 34.4, "多阶网络结构", cex = 1.2, font = 2)
text(80, 30.2, sprintf("1335 节点 / %d 边 / 密度 %.6f / 传递性 %.4f",
                        m, dens, trans), cex = 0.9)
bx(46, 10, 114, 22, "#FFFDE7", "#F9A825", 1.4)
text(80, 18.6, "系统涌现：位置降而权威维持", cex = 1.1, font = 2)
text(80, 14.2, "层级漏斗 ＋ 弱横连（非多中心）", cex = 0.9, col = "grey25")
arrows(80, 25.6, 80, 22.4, length = 0.07, angle = 22, col = "#37474F", lwd = 1.6)
text(4, 4.2, "注：OR 取自模型3（MPLE）；命题4之正号示“同门相往来”，非抑制星型，故虚线一支判为未立。",
     cex = 0.82, col = "grey40", adj = 0)
dev.off()

cat("\n完成。输出目录：", DIR_OUT, "\n")
cat("  表：", length(list.files(DIR_OUT, "\\.csv$")), "个；图：",
    length(list.files(DIR_FIG, "\\.png$")), "个\n")
