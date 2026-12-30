# ============================================================
# 83DW_ch08_第三节_维度主导权转移_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第三节「帝网之转」唯一出口
#
# 用途：为 ch08 第三节（维度主导权转移与称性互摄）全部表、图与正文数字提供唯一出口。
#   阶段 A —— 由 edges_746 之 relationship_type 建四列权重（认知／政教／师承／交往），
#              逐类列出并校对，供正文「加权规则」表直接引用；
#   阶段 B —— 四期加权维度占比与主导维度；另出互斥口径（每边归主维度）子网边数，
#              两者并列，用以说明「加权连续谱」与「互斥划分」之别；
#   阶段 C —— 方案B：加权三维度 btergm（edges + 三个 edgecov），bootstrap 求 SE 与 CI；
#   阶段 D —— 同一 dyad-期样本之合并 logit（MPLE 尺度），出 AIC、AUC，并为饱和诊断提供拟合概率；
#   阶段 E —— 模型饱和诊断：以 MPLE 拟合概率生成网络，看边数变异（CV）；
#   阶段 F —— 互斥口径之完全分离诊断（四维哑变量对 y 之决定性）；
#   阶段 G —— 出版级图四张；
#   阶段 G2 —— 校核表四件（第四节、第五节正文只读此四件），
#              含分离断言、饱和 CV 重算、与 8.1／8.2 之三轮对读。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份
#     · edges_746   ：746 行有向记录，source / target / relationship_type / period
#
# 口径说明（与 8.1、8.2 同源）：
#   1. 顶点集固定 85 人；四期各建 85×85 有向邻接阵；同期同 (source,target) 之重复记录折为一条边。
#   2. 边之维度权重：以 relationship_type 为单位，四列（认知／政教／师承／交往）权重之和恒为 1。
#      同一 dyad 若有多条不同类型之记录，先按类型加权求和，再归一到 1，故「加权边数」之和
#      恒等于该期边数（P1 45 / P2 219 / P3 253 / P4 229），占比可与总边数直接对读。
#   3. 主维度取归一后四列之最大者；平手时按 政教 > 认知 > 师承 > 交往 取先。
#   4. 方案B 之协变量为逐期加权矩阵（edgecov 传 list，每期一矩阵），非四期共用一矩阵；
#      因边集逐期变动，固定矩阵无从反映当期属性。
#   5. 方案B 之系数以 btergm 之 MPLE 估计为准；AIC 取同一 dyad-期样本之合并 logit（MPLE 尺度），
#      与 8.1 之 AIC 同尺度，可对照而不可跨模型混比。
#   6. 模型饱和之判据：模拟网络边数之标准差与均值之比（CV）；CV→0 即退化为确定性过程。
#   7. 完全分离之判据：互斥口径下四维哑变量对 y 为决定性预测，MPLE 系数发散、拟合概率趋 0/1。
#
# 产出：本目录 _output/ 下 tbl-s8-3-*.csv（含校核表四件）、_output/图表/fig-s8-3-*.png
# 运行：Rscript --encoding=UTF-8 "83DW_ch08_第三节_维度主导权转移_全流程.R"
# 依赖：readxl、igraph、network、ergm、btergm
# ============================================================

suppressPackageStartupMessages({
  library(readxl); library(igraph); library(network); library(ergm); library(btergm)
})

BASE  <- "D:/cgsc_dissertation/_code chapter/ch08/8.3"
OUT   <- file.path(BASE, "_output")
FIG   <- file.path(OUT, "图表")
DATA85 <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

## ---- 参数：速验时改 R_BOOT = 10、R_SIM = 20 ----
R_BOOT <- as.integer(Sys.getenv("R_BOOT", "500"))
R_SIM  <- as.integer(Sys.getenv("R_SIM",  "200"))
SEED   <- 20261116L
PERIOD <- c("P1", "P2", "P3", "P4")
PNAME  <- c(P1 = "P1 光色初照（738-768）", P2 = "P2 光影互映（769-799）",
            P3 = "P3 网罗密布（800-810）", P4 = "P4 珠光常住（811-839）")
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
stopifnot(all(c("relationship_type", "period") %in% names(ed)))

ids <- nd$id; ntot <- length(ids)
say("节点 ", ntot, "；记录 ", nrow(ed), "；期：",
    paste(names(table(ed$period)), as.integer(table(ed$period)), sep = "=", collapse = " / "))
say("关系类型 ", length(unique(ed$relationship_type)), " 种")

# ============================================================
# 1. 权重表：relationship_type -> 认知／政教／师承／交往
#    四列之和恒为 1；未列之类型将报错中断，故无「漏编」
# ============================================================
W <- list()
add <- function(types, cog = 0, pol = 0, lin = 0, soc = 0) {
  for (ty in types) W[[ty]] <<- c(cog = cog, pol = pol, lin = lin, soc = soc)
}

## 政教：皇权、诏勅、赐号、僧职、恩度
add(c("政令系统", "政治系统", "国师", "礼为国师", "僧统", "召见", "诏书连征", "詔書連徵",
      "賜紫衣", "赐紫", "赐号国一", "召见赐号", "勅諡大滿禪師", "充內供奉鴻臚卿",
      "历九朝", "遇恩得度", "遇恩得度、诏置开元寺", "召译不空译场", "有表直諫", "差依僧欲"),
    pol = 1)
add("诏译赐号", cog = 0.3, pol = 0.7)
add("奉勅译经", cog = 0.4, pol = 0.6)
add("七帝门师", pol = 0.8, lin = 0.2)

## 认知：译、著、论、序、讲法、文本类
add(c("协作译经", "共译", "主译", "译经", "助译润文", "译《本生心地觀》",
      "为其作著", "为其撰著", "为其作论", "为其作序", "请其作序", "请法作序",
      "《华藏世界图・心镜说文》", "《华严纲要》", "《三圣圆融观》", "《正要》", "《法界观玄镜》",
      "共请《七处九会华藏世界图心镜说文》", "共师制《演义钞》"),
    cog = 1)
add("请法", cog = 0.8, lin = 0.2)
add("讲法", cog = 0.8, lin = 0.2)
add("请法护法", cog = 0.4, pol = 0.3, soc = 0.3)
add("赞其德", cog = 0.5, soc = 0.5)

## 师承：师徒、弟子、门下、戒训
add(c("师徒", "弟子", "门下四哲", "澄观门下四哲", "或从戒训"), lin = 1)
add("同门", cog = 0.2, lin = 0.8)

## 交往：交好、送信、迎接、留住等纯关系记录
add(c("交往", "交好", "结交最深", "送信", "共同送信", "迎接", "迎请", "五台迎接",
      "留住", "主持", "同住五台华严寺"), soc = 1)
add("协助", cog = 0.5, soc = 0.5)
add("护法", pol = 0.6, soc = 0.4)
add("父子", pol = 0.4, lin = 0.3, soc = 0.3)

# 校对：所有类型皆有权重，且四列之和为 1
miss <- setdiff(unique(ed$relationship_type), names(W))
if (length(miss)) stop("以下关系类型未编权重，请补：", paste(miss, collapse = "、"))
invisible(sapply(W, function(v) stopifnot(abs(sum(v) - 1) < 1e-9)))
say("权重表已建：", length(W), " 种类型，四列之和均为 1")

DIM <- c("认知", "政教", "师承", "交往")
pick_dim <- function(r) DIM[which.max(r + c(0, 1e-6, 0, 0))[1]]   # 平手时政教优先

wdf <- do.call(rbind, lapply(names(W), function(ty) {
  v <- W[[ty]]
  data.frame(类型 = ty, 认知 = v[["cog"]], 政教 = v[["pol"]],
             师承 = v[["lin"]], 交往 = v[["soc"]], stringsAsFactors = FALSE)
}))
wdf$主维度 <- apply(wdf[, DIM], 1, pick_dim)
cnt <- as.data.frame(table(ed$relationship_type, ed$period))
cnt <- reshape(cnt, idvar = "Var1", timevar = "Var2", direction = "wide")
names(cnt) <- c("类型", paste0(PERIOD, "_n"))
cnt[is.na(cnt)] <- 0
wdf <- merge(wdf, cnt, by = "类型", all.x = TRUE)
wdf[is.na(wdf)] <- 0
for (p in PERIOD) wdf[[p]] <- as.integer(wdf[[paste0(p, "_n")]])
wdf$合计 <- rowSums(wdf[, PERIOD])
wdf <- wdf[order(-wdf$合计), c("类型", "认知", "政教", "师承", "交往", "主维度", PERIOD, "合计")]
wr(wdf, "tbl-s8-3-weight-rules")

# ============================================================
# 2. 四期网络、加权矩阵、占比与互斥子网
# ============================================================
A <- list(); MAT <- list()
SHARE <- data.frame(); MUT <- data.frame()

for (p in PERIOD) {
  e <- ed[ed$period == p, c("source", "target", "relationship_type")]
  e$cog <- vapply(e$relationship_type, function(ty) W[[ty]][["cog"]], numeric(1))
  e$pol <- vapply(e$relationship_type, function(ty) W[[ty]][["pol"]], numeric(1))
  e$lin <- vapply(e$relationship_type, function(ty) W[[ty]][["lin"]], numeric(1))
  e$soc <- vapply(e$relationship_type, function(ty) W[[ty]][["soc"]], numeric(1))
  e$dyad <- paste(e$source, e$target, sep = "->")

  agg <- aggregate(cbind(cog, pol, lin, soc) ~ dyad, data = e, FUN = sum)
  tot <- agg$cog + agg$pol + agg$lin + agg$soc
  agg[, c("cog", "pol", "lin", "soc")] <- agg[, c("cog", "pol", "lin", "soc")] / tot
  agg$src <- sub("->.*", "", agg$dyad); agg$dst <- sub(".*->", "", agg$dyad)
  agg$主维度 <- apply(agg[, c("cog", "pol", "lin", "soc")], 1, pick_dim)

  m <- matrix(0L, ntot, ntot, dimnames = list(ids, ids))
  m[cbind(match(agg$src, ids), match(agg$dst, ids))] <- 1L
  A[[p]] <- m
  stopifnot(sum(m) == nrow(agg))

  mk <- function(v) {
    mm <- matrix(0, ntot, ntot, dimnames = list(ids, ids))
    mm[cbind(match(agg$src, ids), match(agg$dst, ids))] <- v
    mm
  }
  MAT[[p]] <- list(cog = mk(agg$cog), pol = mk(agg$pol),
                   lin = mk(agg$lin), soc = mk(agg$soc))

  sh <- c(cog = mean(agg$cog), pol = mean(agg$pol), lin = mean(agg$lin), soc = mean(agg$soc))
  SHARE <- rbind(SHARE, data.frame(
    期 = p, 时期 = PNAME[[p]], 总边数 = sum(m),
    认知加权 = round(sum(agg$cog), 2), 认知占比 = round(sh[["cog"]], 4),
    政教加权 = round(sum(agg$pol), 2), 政教占比 = round(sh[["pol"]], 4),
    师承加权 = round(sum(agg$lin), 2), 师承占比 = round(sh[["lin"]], 4),
    交往加权 = round(sum(agg$soc), 2), 交往占比 = round(sh[["soc"]], 4),
    主导维度 = DIM[which.max(sh)]
  ))
  MUT <- rbind(MUT, data.frame(
    期 = p,
    认知 = sum(agg$主维度 == "认知"), 政教 = sum(agg$主维度 == "政教"),
    师承 = sum(agg$主维度 == "师承"), 交往 = sum(agg$主维度 == "交往"),
    合计 = nrow(agg)
  ))
  say(p, "：边 ", sum(m), "；认知 ", sprintf("%.3f", sh[["cog"]]),
      "／政教 ", sprintf("%.3f", sh[["pol"]]),
      "／师承 ", sprintf("%.3f", sh[["lin"]]),
      "／交往 ", sprintf("%.3f", sh[["soc"]]), "；主导 ", DIM[which.max(sh)])
}
wr(SHARE, "tbl-s8-3-dim-share")
MUT$三维小计 <- MUT$认知 + MUT$政教 + MUT$师承
wr(MUT, "tbl-s8-3-mutual-counts")

# ============================================================
# 3. 方案B：加权三维度 TERGM（btergm）
# ============================================================
say("阶段C：方案B btergm 开始（R_BOOT = ", R_BOOT, "）")
nets <- lapply(PERIOD, function(p) network(A[[p]], directed = TRUE,
                                           vertices = data.frame(id = ids)))
cov_cog <- lapply(PERIOD, function(p) MAT[[p]]$cog)
cov_pol <- lapply(PERIOD, function(p) MAT[[p]]$pol)
cov_lin <- lapply(PERIOD, function(p) MAT[[p]]$lin)

t0 <- Sys.time()
fit_b <- tryCatch(
  suppressWarnings(btergm(nets ~ edges + edgecov(cov_cog) + edgecov(cov_pol) +
                            edgecov(cov_lin), R = R_BOOT, verbose = FALSE)),
  error = function(e) { say("btergm 失败：", conditionMessage(e)); NULL }
)
say("btergm 用时 ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2), " 分钟")

coef_b <- NULL; boot_b <- NULL
if (!is.null(fit_b)) {
  coef_b <- coef(fit_b); boot_b <- fit_b@boot
  names(coef_b) <- c("edges", "认知（加权）", "政教（加权）", "师承（加权）")
  say("方案B 系数：", paste(names(coef_b), sprintf("%.3f", coef_b), sep = "=", collapse = " / "))
}

# ============================================================
# 4. dyad-期样本与合并 logit（MPLE 尺度）
# ============================================================
say("阶段D：建 dyad-期样本（t = 2,3,4）")
ij <- expand.grid(i = seq_len(ntot), j = seq_len(ntot))
ij <- ij[ij$i != ij$j, ]
dy <- do.call(rbind, lapply(2:4, function(t) {
  p <- PERIOD[t]
  cc <- cbind(MAT[[p]]$cog[cbind(ij$i, ij$j)], MAT[[p]]$pol[cbind(ij$i, ij$j)],
              MAT[[p]]$lin[cbind(ij$i, ij$j)], MAT[[p]]$soc[cbind(ij$i, ij$j)])
  data.frame(t = t, i = ij$i, j = ij$j, y = A[[p]][cbind(ij$i, ij$j)],
             cog = cc[, 1], pol = cc[, 2], lin = cc[, 3], soc = cc[, 4],
             主维度 = apply(cc, 1, pick_dim), stringsAsFactors = FALSE)
}))
dy$主维度[dy$y == 0] <- "无边"
say("样本 ", nrow(dy), " dyad-期；有边 ", sum(dy$y), "（", sprintf("%.4f", mean(dy$y)), "）")

fit_mple <- glm(y ~ cog + pol + lin, family = binomial, data = dy)
auc <- function(p, y) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
p_hat <- fitted(fit_mple)
aic_b <- AIC(fit_mple)
ext_n <- sum(p_hat < 1e-6 | p_hat > 1 - 1e-6)
say("MPLE：AIC = ", sprintf("%.1f", aic_b),
    "；AUC = ", sprintf("%.3f", auc(p_hat, dy$y)),
    "；极端拟合概率 ", ext_n, " / ", nrow(dy))

coef_tbl <- data.frame(
  项 = c("edges（基准密度）", "认知（加权）", "政教（加权）", "师承（加权）"),
  系数 = NA_real_, bootstrap均值 = NA_real_, bootstrap_SE = NA_real_,
  CI_2.5 = NA_real_, CI_97.5 = NA_real_, 有效bootstrap = NA_integer_
)
if (!is.null(coef_b)) {
  bs <- boot_b
  if (is.list(bs) && !is.null(bs$t)) bs <- bs$t
  bs <- as.matrix(bs)
  if (ncol(bs) != length(coef_b)) bs <- bs[, seq_along(coef_b), drop = FALSE]
  coef_tbl$系数         <- round(as.numeric(coef_b), 3)
  coef_tbl$bootstrap均值 <- round(colMeans(bs, na.rm = TRUE), 3)
  coef_tbl$bootstrap_SE  <- round(apply(bs, 2, sd, na.rm = TRUE), 3)
  coef_tbl$CI_2.5        <- round(apply(bs, 2, quantile, 0.025, na.rm = TRUE), 3)
  coef_tbl$CI_97.5       <- round(apply(bs, 2, quantile, 0.975, na.rm = TRUE), 3)
  coef_tbl$有效bootstrap <- as.integer(apply(!is.na(bs), 2, sum))
  coef_tbl$估计方式 <- "btergm"
} else {
  coef_tbl$系数[2:4] <- round(as.numeric(coef(fit_mple)[c("cog", "pol", "lin")]), 3)
  coef_tbl$估计方式 <- "MPLE（btergm 未收敛）"
}
coef_tbl$MPLE系数 <- round(c(NA, as.numeric(coef(fit_mple)[c("cog", "pol", "lin")])), 2)[1:4]
coef_tbl$AIC <- round(aic_b, 1)
coef_tbl$样本数 <- nrow(dy)
wr(coef_tbl, "tbl-s8-3-weighted-coef")

# ============================================================
# 5. 互斥口径之完全分离：先拟合，兼作饱和之上限对照
# ============================================================
say("阶段E：互斥四维 MPLE（完全分离）")
sep <- dy
sep$d_cog <- as.integer(sep$主维度 == "认知")
sep$d_pol <- as.integer(sep$主维度 == "政教")
sep$d_lin <- as.integer(sep$主维度 == "师承")
sep$d_soc <- as.integer(sep$主维度 == "交往")
fit_sep <- suppressWarnings(
  glm(y ~ d_cog + d_pol + d_lin + d_soc, family = binomial, data = sep)
)
ph <- fitted(fit_sep)
sep_coef <- coef(fit_sep)[c("d_cog", "d_pol", "d_lin", "d_soc")]
sep_ext <- sum(ph < 1e-6 | ph > 1 - 1e-6)
say("四维模型：最大|系数| ", sprintf("%.1f", max(abs(sep_coef))),
    "；极端拟合概率 ", sep_ext, " / ", nrow(sep))

# ============================================================
# 6. 模型饱和：以拟合概率生成 P4 网络，看边数变异
# ============================================================
say("阶段E：模拟 ", R_SIM, " 次（方案B 与互斥四维各一套），检查边数变异")
p_list <- list("方案B（三维度）" = p_hat, "互斥四维（饱和上限）" = ph)
sim_stat <- array(NA_real_, dim = c(R_SIM, 4, 2),
                  dimnames = list(NULL, c("边数", "平均度", "聚类", "密度"), names(p_list)))
for (mi in seq_along(p_list)) {
  set.seed(SEED)
  pp <- p_list[[mi]]
  for (b in seq_len(R_SIM)) {
    idx <- which(dy$t == 4)
    yy <- rbinom(length(idx), 1, pp[idx])
    m <- matrix(0L, ntot, ntot)
    if (any(yy == 1)) m[cbind(dy$i[idx][yy == 1], dy$j[idx][yy == 1])] <- 1L
    g <- graph_from_adjacency_matrix(m, mode = "directed", diag = FALSE)
    sim_stat[b, , mi] <- c(sum(m), mean(degree(g, mode = "all")),
                           transitivity(g, type = "global"),
                           sum(m) / (ntot * (ntot - 1)))
    if (b %% 50 == 0) say("  ", names(p_list)[mi], " 模拟 ", b, " / ", R_SIM)
  }
}

g4 <- graph_from_adjacency_matrix(A[["P4"]], mode = "directed", diag = FALSE)
obs_stat <- c(sum(A[["P4"]]), mean(degree(g4, mode = "all")),
              transitivity(g4, type = "global"),
              sum(A[["P4"]]) / (ntot * (ntot - 1)))

gof_tbl <- do.call(rbind, lapply(seq_along(p_list), function(mi) {
  S <- sim_stat[, , mi]
  mn <- colMeans(S); sd_ <- apply(S, 2, sd)
  data.frame(
    模型 = names(p_list)[mi],
    统计量 = c("边数", "平均度", "聚类系数", "密度"),
    观测值 = c(sprintf("%.1f", obs_stat[1]), sprintf("%.2f", obs_stat[2]),
               sprintf("%.3f", obs_stat[3]), sprintf("%.4f", obs_stat[4])),
    模拟均值 = c(sprintf("%.1f", mn[1]), sprintf("%.2f", mn[2]),
               sprintf("%.3f", mn[3]), sprintf("%.4f", mn[4])),
    模拟标准差 = c(sprintf("%.4f", sd_[1]), sprintf("%.4f", sd_[2]),
                sprintf("%.4f", sd_[3]), sprintf("%.4f", sd_[4])),
    CV百分比 = c(sprintf("%.2f", 100 * sd_[1] / mn[1]), sprintf("%.2f", 100 * sd_[2] / mn[2]),
               sprintf("%.2f", 100 * sd_[3] / mn[3]), sprintf("%.2f", 100 * sd_[4] / mn[4])),
    偏差百分比 = sprintf("%+.1f", 100 * (mn - obs_stat) / obs_stat)
  )
}))
wr(gof_tbl, "tbl-s8-3-gof-saturation")
for (mi in seq_along(p_list)) {
  S <- sim_stat[, , mi]
  say(names(p_list)[mi], "：P4 模拟边数均值 ", sprintf("%.1f", mean(S[, 1])),
      "；SD ", sprintf("%.4f", sd(S[, 1])),
      "；CV ", sprintf("%.2f%%", 100 * sd(S[, 1]) / mean(S[, 1])))
}

# ============================================================
# 6b. 互斥口径之完全分离诊断（表）
# ============================================================
say("阶段F：完全分离诊断")
sep_tbl <- data.frame(
  指标 = c("互斥四维哑变量之和（应等于总边数）", "有边 dyad 数",
           "MPLE 最大|系数|（对数几率）", "拟合概率趋 0 或 1 之观测数",
           "拟合概率趋 0 或 1 之占比", "AIC", "AUC",
           "各维系数：认知 / 政教 / 师承 / 交往"),
  取值 = c(sprintf("%d", sum(sep$d_cog + sep$d_pol + sep$d_lin + sep$d_soc)),
           sprintf("%d", sum(sep$y)),
           sprintf("%.1f", max(abs(sep_coef))),
           sprintf("%d", sep_ext),
           sprintf("%.4f", sep_ext / nrow(sep)),
           sprintf("%.1f", AIC(fit_sep)),
           sprintf("%.3f", auc(ph, sep$y)),
           paste(sprintf("%.1f", unname(sep_coef)), collapse = " / "))
)
wr(sep_tbl, "tbl-s8-3-separation")
say("分离诊断：最大|系数| ", sprintf("%.1f", max(abs(sep_coef))),
    "；极端拟合概率 ", sep_ext, " / ", nrow(sep))

# ============================================================
# 7. 出版级图
# ============================================================
## 7.1 四期维度占比（堆叠柱）
png(file.path(FIG, "fig-s8-3-dim-share.png"), width = 2000, height = 1300, res = 220)
par(mar = c(4.6, 5, 3.6, 1.6), las = 1, family = "sans")
sm <- t(as.matrix(SHARE[, c("认知占比", "政教占比", "师承占比", "交往占比")])) * 100
colnames(sm) <- sub(" .*", "", SHARE$时期)
bp <- barplot(sm, col = c("grey90", "grey45", "grey70", "grey82"), border = "grey35",
              ylim = c(0, 128), ylab = "占比（%）", xlab = "",
              main = "四期维度占比与主导维度")
text(bp, rep(106, ncol(sm)), labels = paste0("主导：", SHARE$主导维度), cex = 0.8)
for (j in seq_len(ncol(sm))) {
  yy <- cumsum(c(0, sm[, j]))[-5] + sm[, j] / 2
  text(bp[j], yy, labels = sprintf("%.1f", sm[, j]), cex = 0.7, col = "black")
}
legend("top", horiz = TRUE, bty = "n", cex = 0.8, fill = c("grey90", "grey45", "grey70", "grey82"),
       border = "grey35", legend = c("认知（影）", "政教（光）", "师承（脉）", "交往"))
dev.off()

## 7.2 三维度占比之逐期折线
png(file.path(FIG, "fig-s8-3-dim-transfer.png"), width = 1900, height = 1200, res = 220)
par(mar = c(4.6, 5, 3.4, 1.6), las = 1, family = "sans")
xl <- seq_len(nrow(SHARE))
yl <- c(0, max(SHARE[, c("认知占比", "政教占比", "师承占比")]) * 135)
plot(xl, 100 * SHARE$认知占比, type = "b", pch = 19, lwd = 2.2, col = "grey25",
     xaxt = "n", xlim = c(0.7, nrow(SHARE) + 0.5), ylim = yl,
     xlab = "", ylab = "占比（%）", main = "三维度占比之逐期转移")
axis(1, at = xl, labels = PERIOD)
lines(xl, 100 * SHARE$政教占比, type = "b", pch = 17, lwd = 2, lty = 2)
lines(xl, 100 * SHARE$师承占比, type = "b", pch = 15, lwd = 2, lty = 3, col = "grey45")
text(xl, 100 * SHARE$认知占比, sprintf("%.1f", 100 * SHARE$认知占比), pos = 3, cex = 0.8)
text(xl, 100 * SHARE$政教占比, sprintf("%.1f", 100 * SHARE$政教占比), pos = 3, cex = 0.8)
text(xl, 100 * SHARE$师承占比, sprintf("%.1f", 100 * SHARE$师承占比), pos = 1, cex = 0.8)
legend("topleft", bty = "n", cex = 0.85, lty = c(1, 2, 3), pch = c(19, 17, 15),
       lwd = c(2.2, 2, 2), col = c("grey25", "black", "grey45"),
       legend = c("认知（影）", "政教（光）", "师承（脉）"))
dev.off()

## 7.3 方案B 系数与 95% CI（示趋同）
png(file.path(FIG, "fig-s8-3-weighted-coef.png"), width = 1900, height = 1200, res = 220)
par(mar = c(4.6, 6.2, 3.4, 1.6), las = 1, family = "sans")
ct <- coef_tbl[2:4, ]
yr <- range(c(ct$CI_2.5, ct$CI_97.5, ct$系数), na.rm = TRUE)
if (!all(is.na(yr))) {
  plot(ct$系数, 1:3, xlim = yr + c(-0.05, 0.05) * diff(yr), ylim = c(0.6, 3.4),
       pch = 19, cex = 1.4, axes = FALSE, xlab = "系数（对数几率）", ylab = "",
       main = "方案B：三维度加权系数（95% bootstrap CI）")
  axis(1); axis(2, at = 1:3, labels = ct$项, cex.axis = 0.85)
  abline(v = 0, lty = 3, col = "grey55")
  segments(ct$CI_2.5, 1:3, ct$CI_97.5, 1:3, lwd = 1.8)
  text(ct$系数, 1:3, sprintf("%.2f", ct$系数), pos = 3, cex = 0.85, offset = 0.7)
} else {
  plot.new(); title(main = "方案B：btergm 未收敛，无系数可绘")
}
dev.off()

## 7.4 饱和诊断：两套模型之模拟边数分布并列
png(file.path(FIG, "fig-s8-3-gof-saturation.png"), width = 2100, height = 1100, res = 220)
par(mfrow = c(1, 2), mar = c(4.6, 5, 3.6, 1.2), las = 1, family = "sans")
for (mi in seq_along(p_list)) {
  S <- sim_stat[, , mi]
  ed_sim <- S[, 1]
  mn <- mean(ed_sim); sdd <- sd(ed_sim)
  rr <- range(c(ed_sim, obs_stat[1]))
  rr <- if (diff(rr) < 1) rr + c(-3, 3) else rr + c(-0.05, 0.05) * diff(rr)
  h <- hist(ed_sim, breaks = 30, plot = FALSE)
  plot(h, col = "grey88", border = "grey55", ylim = c(0, max(h$counts) * 1.7),
       main = if (mi == 1) "方案B（三维度）" else "互斥四维（饱和上限）",
       xlab = "模拟网络边数", ylab = "频数")
  abline(v = obs_stat[1], lty = 2, lwd = 1.8, col = "red")
  abline(v = mn, lty = 4, lwd = 1.6, col = "darkgreen")
  legend("topleft", bty = "o", bg = "white", box.col = "white", cex = 0.78, lty = c(2, 4), lwd = c(1.8, 1.6),
         col = c("red", "darkgreen"),
         legend = c(sprintf("观测 P4 边数 = %.0f", obs_stat[1]),
                    sprintf("模拟均值 = %.1f（SD %.4f，CV %.2f%%）",
                            mn, sdd, 100 * sdd / mn)))
}
dev.off()

say("图已写出：fig-s8-3-dim-share.png、fig-s8-3-dim-transfer.png、",
    "fig-s8-3-weighted-coef.png、fig-s8-3-gof-saturation.png")

# ============================================================
# 8. 校核表四件：第四节、第五节正文只读此四件，不再于正文现算
#    · tbl-s8-3-separation-claims ：完全分离之五项断言与代码判定
#    · tbl-s8-3-saturation-cv     ：饱和模拟之变异系数（记录值对重算值）
#    · tbl-s8-3-cross-check       ：三支脚本四期边数之逐处对读
#    · tbl-s8-3-cross-counts      ：转移样本、延续、有边 dyad 之三项对读
#    前二件由本脚本内存对象直接计算；后二件须读 8.1、8.2 之 _output，
#    故跑本脚本前须先跑 8.1、8.2（缺则跳过并告警，不中断）。
# ============================================================
say("阶段G2：校核表四件")
comma <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

## 8.1 完全分离之五项断言
claims_tbl <- data.frame(
  断言 = c("四支系数同为一值", "四支哑变量之和等于有边 dyad 数",
           "拟合概率尽归 0 或 1", "AIC", "AUC"),
  判据 = c(
    paste(sprintf("%.1f", unname(sep_coef)), collapse = " / "),
    sprintf("%s 对 %s", comma(sum(sep$d_cog + sep$d_pol + sep$d_lin + sep$d_soc)),
            comma(sum(sep$y))),
    sprintf("占 %.4f（共 %s 观测）", sep_ext / nrow(sep), comma(sep_ext)),
    sprintf("%.1f", AIC(fit_sep)),
    sprintf("%.3f", auc(ph, sep$y))
  ),
  结果 = c(
    ifelse(length(unique(round(unname(sep_coef), 1))) == 1, "成立", "不成立"),
    ifelse(sum(sep$d_cog + sep$d_pol + sep$d_lin + sep$d_soc) == sum(sep$y), "成立", "不成立"),
    ifelse(sep_ext == nrow(sep), "成立", "不成立"),
    "数值可读，不可用于择优",
    "1.000 由完全分离所致，非判别力"
  ),
  check.names = FALSE
)
wr(claims_tbl, "tbl-s8-3-separation-claims")

## 8.2 饱和模拟之变异系数：以内存 sim_stat 重算，与 gof_tbl 所记对读
cv_tbl <- do.call(rbind, lapply(seq_along(p_list), function(mi) {
  S  <- sim_stat[, , mi]
  mn <- colMeans(S); sd_ <- apply(S, 2, sd)
  cv_re <- 100 * sd_ / mn
  idx4  <- ((mi - 1) * 4 + 1):(mi * 4)
  cv_rec <- as.numeric(gof_tbl$CV百分比[idx4])
  data.frame(
    模型 = names(p_list)[mi],
    统计量 = c("边数", "平均度", "聚类系数", "密度"),
    观测值 = sprintf("%.4f", obs_stat),
    模拟均值 = sprintf("%.4f", mn),
    模拟标准差 = sprintf("%.4f", sd_),
    CV记录 = sprintf("%.2f", cv_rec),
    CV重算 = sprintf("%.2f", cv_re),
    偏差记录 = gof_tbl$偏差百分比[idx4],
    偏差重算 = sprintf("%+.2f", 100 * (mn - obs_stat) / obs_stat),
    判定 = ifelse(abs(cv_re - cv_rec) <= 0.1, "相符", "差逾0.1点"),
    check.names = FALSE
  )
}))
wr(cv_tbl, "tbl-s8-3-saturation-cv")

## 8.3 / 8.4 跨脚本对读：须 8.1、8.2 之 _output
O81 <- "D:/cgsc_dissertation/_code chapter/ch08/8.1/_output"
O82 <- "D:/cgsc_dissertation/_code chapter/ch08/8.2/_output"
have81 <- file.exists(file.path(O81, "tbl-s8-1-period-basic.csv")) &&
          file.exists(file.path(O81, "tbl-s8-1-sample.csv"))
have82 <- file.exists(file.path(O82, "tbl-s8-2-transition.csv"))

if (have81 && have82) {
  p81 <- read.csv(file.path(O81, "tbl-s8-1-period-basic.csv"),
                  fileEncoding = "UTF-8", check.names = FALSE)
  s81 <- read.csv(file.path(O81, "tbl-s8-1-sample.csv"),
                  fileEncoding = "UTF-8", check.names = FALSE)
  t82 <- read.csv(file.path(O82, "tbl-s8-2-transition.csv"),
                  fileEncoding = "UTF-8", check.names = FALSE)

  ## 8.3 四期边数逐处对读
  ck <- data.frame(
    期 = PERIOD,
    第一节_形成侧 = p81$边数[match(PERIOD, p81$期)],
    第二节_消解侧 = c(NA_integer_, t82$当期边数),
    第三节_加权 = SHARE$总边数,
    check.names = FALSE
  )
  ck$判定 <- ifelse(
    is.na(ck$第二节_消解侧),
    ifelse(ck$第一节_形成侧 == ck$第三节_加权, "两处一致", "不一致"),
    ifelse(ck$第一节_形成侧 == ck$第二节_消解侧 &
           ck$第一节_形成侧 == ck$第三节_加权, "三处一致", "不一致")
  )
  ck <- rbind(ck, data.frame(
    期 = "合计",
    第一节_形成侧 = sum(p81$边数),
    第二节_消解侧 = NA_integer_,
    第三节_加权 = sum(SHARE$总边数),
    判定 = ifelse(sum(p81$边数) == sum(SHARE$总边数), "一致", "不一致"),
    check.names = FALSE
  ))
  wr(ck, "tbl-s8-3-cross-check")

  ## 8.4 三项计数对读
  new81  <- sum(s81$形成侧新边[s81$期 != "合计"])
  keep81 <- sum(s81$消解侧延续[s81$期 != "合计"])
  dyad81 <- sum(s81$形成侧dyad[s81$期 != "合计"]) +
            sum(s81$消解侧dyad[s81$期 != "合计"])
  ck2 <- data.frame(
    校核项 = c("转移样本（dyad-期）", "延续 dyad", "有边 dyad"),
    第一节 = c(paste0(comma(sum(s81$形成侧dyad[s81$期 != "合计"])), " ＋ ",
                     comma(sum(s81$消解侧dyad[s81$期 != "合计"]))),
               comma(keep81),
               paste0(comma(new81), " ＋ ", comma(keep81))),
    第二节 = c("—", comma(sum(t82$延续边数)), "—"),
    第三节 = c(comma(nrow(dy)), "—", comma(sum(sep$y))),
    判定 = c(
      ifelse(dyad81 == nrow(dy), "一致", "不一致"),
      ifelse(keep81 == sum(t82$延续边数), "一致", "不一致"),
      ifelse(new81 + keep81 == sum(sep$y), "一致", "不一致")
    ),
    check.names = FALSE
  )
  wr(ck2, "tbl-s8-3-cross-counts")
} else {
  say("未觅得 8.1 或 8.2 之 _output，tbl-s8-3-cross-check / cross-counts 跳过；",
      "先跑 8.1、8.2 再跑本脚本即可补齐")
}

# ============================================================
# 9. 汇总
# ============================================================
say("阶段G 完毕。产出目录：", OUT)
say("表：tbl-s8-3-weight-rules / dim-share / mutual-counts / weighted-coef / gof-saturation / separation")
say("校核表：tbl-s8-3-separation-claims / saturation-cv / cross-check / cross-counts")
say("图：fig-s8-3-dim-share / dim-transfer / weighted-coef / gof-saturation")
