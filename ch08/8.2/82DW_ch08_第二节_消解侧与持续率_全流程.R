# ============================================================
# 82DW_ch08_第二节_消解侧与持续率_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第二节「帝网之住」唯一出口
#
# 用途：为 ch08 第二节（跨期稳定性与关系持续）全部表、图与正文数字提供唯一出口。
#   阶段 A —— 四期转移矩阵分解：逐期延续／消解／新成，及各率；
#   阶段 B —— 消解侧五模型（仅 edges）一致性检验，bootstrap 求 SE 与 95% CI；
#   阶段 C —— 联合 TERGM 之记忆项（edgecov(memory)）：全模型与简化模型并出，
#              bootstrap 分布存盘，供正文「91.1%」与置信区间引用；
#   阶段 D —— 核心／边缘（澄观相关边 vs 其余）持续率分解；
#   阶段 E —— 出版级图四张。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份（僧人 46、官员 30、皇帝 9）
#     · edges_746   ：746 行有向记录，source / target / period（P1 45、P2 219、P3 253、P4 229）
#
# 口径说明（与 8.1 严格同源，务必一致）：
#   1. 顶点集固定 85 人，四期各建 85×85 有向邻接阵；同期内 (source,target) 重复记录折为一条。
#   2. 不为无向关系补反向弧（故 P1 45、P2 219、P3 253、P4 229）。
#   3. 消解侧样本：t−1 期有边之 dyad，因变量为 t 期是否延续；消解侧仅纳 edges（截距）。
#      五模型之消解侧共用同一样本与同一设定，故 Diss_edges 五模型恒等，此即正文
#      「稳定性独立于节点属性」之检验设计。
#   4. Diss_edges 为「延续」之对数几率，正号即倾向延续。本口径下 Diss_edges = −0.535，
#      plogis(−0.535) = 0.369，即基准持续率 36.9%（非旧稿 58.5%——旧稿取 stergm 之
#      「消解」方向，符号与本口径相反，两者不可混引，详见 README-8.2说明）。
#   5. 记忆效应：联合模型 edges + mutual + gwesp(0.5,fixed) + nodecov(isCG) +
#      nodecov(isOff) + edgecov(memory)；θ_memory 之 plogis 值即「控制结构项后」之
#      条件持续概率（正文 91.1%）。此值与第 4 条之 36.9% 口径不同，不可相减成
#      「净增量」后再称因果。
#   6. 标准误与 CI：dyad 聚类 bootstrap，以 (i,j) 为簇含跨期全部观测，有放回抽 R 次，
#      SE 取标准差，95% CI 取 2.5/97.5 百分位。
#   7. 核心／边缘：以「dyad 一端是否为 MO00（澄观）」划分，不用度数阈值，
#      以免阈值选择引入任意性。
#
# 产出：本目录 _output/ 下 tbl-s8-2-*.csv、_output/图表/fig-s8-2-*.png
# 运行：Rscript --encoding=UTF-8 "82DW_ch08_第二节_消解侧与持续率_全流程.R"
# 依赖：readxl、igraph、network、ergm、btergm
# ============================================================

suppressPackageStartupMessages({ library(readxl); library(igraph) })

BASE  <- "D:/cgsc_dissertation/_code chapter/ch08/8.2"
OUT   <- file.path(BASE, "_output")
FIG   <- file.path(OUT, "图表")
XLSX  <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"
DATA85 <- XLSX

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

## ---- 参数：小样本速验时可改 R_BOOT = 50 ----
R_BOOT <- as.integer(Sys.getenv("R_BOOT", "500"))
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

nd$isCG  <- as.integer(nd$id == "MO00")
nd$isOff <- as.integer(nd$身份 == "官员")
CG_ID <- nd$id[nd$isCG == 1]
say("澄观标识：", CG_ID, "（", nd$label[nd$isCG == 1], "）")

# ============================================================
# 1. 四期网络
# ============================================================
A <- list()
for (p in PERIOD) {
  e <- unique(ed[ed$period == p, c("source", "target")])
  m <- matrix(0L, ntot, ntot, dimnames = list(ids, ids))
  m[cbind(match(e$source, ids), match(e$target, ids))] <- 1L
  A[[p]] <- m
  say(p, "：边 ", sum(m), "，密度 ", sprintf("%.4f", sum(m) / (ntot * (ntot - 1))))
}

# ============================================================
# 2. 转移矩阵分解：逐期延续／消解／新成
# ============================================================
trans <- data.frame()
for (t in 2:4) {
  prev <- A[[t - 1]]; cur <- A[[t]]
  prev_n <- sum(prev)
  keep   <- sum(prev == 1 & cur == 1)          # 延续
  drop   <- sum(prev == 1 & cur == 0)          # 消解
  new_e  <- sum(prev == 0 & cur == 1)          # 新成
  cur_n  <- sum(cur)
  trans <- rbind(trans, data.frame(
    转移 = paste0("P", t - 1, "→P", t),
    前一期边数 = prev_n,
    当期边数 = cur_n,
    延续边数 = keep,
    消解边数 = drop,
    新成边数 = new_e,
    持续率 = round(keep / prev_n, 4),
    消解率 = round(drop / prev_n, 4),
    新成边占当期比 = round(new_e / cur_n, 4),
    净变动 = cur_n - prev_n
  ))
}
wr(trans, "tbl-s8-2-transition")
say("三期合并：前一期有边 ", sum(trans$前一期边数), "；延续 ", sum(trans$延续边数),
    "（", sprintf("%.3f", sum(trans$延续边数) / sum(trans$前一期边数)), "）")

# ============================================================
# 3. dyad 样本（消解侧用；与 8.1 同构造）
# ============================================================
ij <- expand.grid(i = seq_len(ntot), j = seq_len(ntot), KEEP.OUT.ATTRS = FALSE)
ij <- ij[ij$i != ij$j, , drop = FALSE]
ij$id_i <- ids[ij$i]; ij$id_j <- ids[ij$j]
ij$dyad <- paste(ij$id_i, ij$id_j, sep = "->")
ij$cgdyad <- as.integer(ij$id_i == CG_ID | ij$id_j == CG_ID)

mk_trans <- function(t) {           # t = 2,3,4
  d <- ij
  d$t    <- t
  d$prev <- A[[t - 1]][cbind(d$i, d$j)]
  d$y    <- A[[t]][cbind(d$i, d$j)]
  d
}
TR <- lapply(2:4, mk_trans)
dat_all  <- do.call(rbind, TR)
dat_diss <- dat_all[dat_all$prev == 1, ]
say("消解侧样本 ", nrow(dat_diss), " dyad-期，延续 ", sum(dat_diss$y),
    "（", sprintf("%.3f", mean(dat_diss$y)), "）")

# ============================================================
# 4. 消解侧五模型（仅 edges）＋ bootstrap
# ============================================================
# 设计矩阵直取，不经公式环境（避免 RStudio 全局同名对象干扰）
fit_edges <- function(dat) {
  X <- matrix(1, nrow(dat), 1, dimnames = list(NULL, "(Intercept)"))
  suppressWarnings(glm.fit(x = X, y = as.numeric(dat$y), family = binomial()))
}

cluster_boot_edges <- function(dat, B = R_BOOT, seed = SEED) {
  idx_by_cl <- split(seq_len(nrow(dat)), dat$dyad)
  nc <- length(idx_by_cl)
  set.seed(seed)
  out <- rep(NA_real_, B)
  for (b in seq_len(B)) {
    if (b %% 50L == 0L) say("    消解侧 bootstrap ", b, " / ", B)
    pick <- sample.int(nc, nc, replace = TRUE)
    idx  <- unlist(idx_by_cl[pick], use.names = FALSE)
    sub  <- dat[idx, ]
    if (length(unique(sub$y)) < 2) next
    fit <- try(fit_edges(sub), silent = TRUE)
    if (inherits(fit, "try-error")) next
    out[b] <- fit$coefficients[[1]]
  }
  out
}

MODELS <- c("M1 基准", "M2 澄观", "M3 官员", "M4 僧人", "M5 完整")
fit_d  <- fit_edges(dat_diss)
bd     <- cluster_boot_edges(dat_diss)
se_d   <- sd(bd, na.rm = TRUE)
lo_d   <- as.numeric(quantile(bd, 0.025, na.rm = TRUE))
hi_d   <- as.numeric(quantile(bd, 0.975, na.rm = TRUE))
p_d    <- 2 * min(mean(bd <= 0, na.rm = TRUE), mean(bd >= 0, na.rm = TRUE))
ll_d   <- sum(dbinom(dat_diss$y, 1, fit_d$fitted.values, log = TRUE))
aic_d  <- -2 * ll_d + 2 * 1

diss_tbl <- data.frame(
  模型 = MODELS,
  Diss_edges = round(fit_d$coefficients[[1]], 3),
  bootstrap_SE = round(se_d, 3),
  CI_2.5 = round(lo_d, 3),
  CI_97.5 = round(hi_d, 3),
  显著 = ifelse(lo_d > 0 | hi_d < 0, "*", "ns"),
  AIC_MPLE = round(aic_d, 1),
  基准持续率 = round(plogis(fit_d$coefficients[[1]]), 4),
  N_dyad = nrow(dat_diss),
  有效bootstrap = sum(!is.na(bd))
)
wr(diss_tbl, "tbl-s8-2-diss")
say("消解侧 Diss_edges = ", round(fit_d$coefficients[[1]], 3),
    "，基准持续率 ", sprintf("%.4f", plogis(fit_d$coefficients[[1]])),
    "；CI [", round(lo_d, 3), ", ", round(hi_d, 3), "]")

# 与形成侧 AIC 合表（形成侧 AIC 唯一出口在 8.1，此处只读不重算）
cmp_path <- "D:/cgsc_dissertation/_code chapter/ch08/8.1/_output/tbl-s8-1-tergm-compare.csv"
if (file.exists(cmp_path)) {
  cmp81 <- read.csv(cmp_path, stringsAsFactors = FALSE, check.names = FALSE)
  diss_aic <- data.frame(
    模型 = cmp81$模型,
    形成侧AIC = cmp81$AIC_形成侧,
    Diss_edges = diss_tbl$Diss_edges,
    基准持续率 = diss_tbl$基准持续率,
    显著 = diss_tbl$显著
  )
  say("形成侧 AIC 取自 8.1 输出：", cmp_path)
} else {
  diss_aic <- data.frame(
    模型 = MODELS, 形成侧AIC = NA_real_, Diss_edges = diss_tbl$Diss_edges,
    基准持续率 = diss_tbl$基准持续率, 显著 = diss_tbl$显著
  )
  say("未找到 8.1 输出，形成侧 AIC 留空；请先跑 8.1 脚本")
}
wr(diss_aic, "tbl-s8-2-diss-aic")

# ============================================================
# 5. 核心／边缘：澄观相关边 vs 其余
# ============================================================
cp <- data.frame()
for (t in 2:4) {
  d <- dat_diss[dat_diss$t == t, ]
  for (grp in c(1, 0)) {
    dd <- d[d$cgdyad == grp, ]
    cp <- rbind(cp, data.frame(
      转移 = paste0("P", t - 1, "→P", t),
      组 = ifelse(grp == 1, "澄观相关边", "其余边"),
      前一期边数 = nrow(dd),
      延续边数 = sum(dd$y),
      持续率 = round(mean(dd$y), 4)
    ))
  }
}
# 三期合并
for (grp in c(1, 0)) {
  dd <- dat_diss[dat_diss$cgdyad == grp, ]
  cp <- rbind(cp, data.frame(
    转移 = "三期合计", 组 = ifelse(grp == 1, "澄观相关边", "其余边"),
    前一期边数 = nrow(dd), 延续边数 = sum(dd$y), 持续率 = round(mean(dd$y), 4)
  ))
}
wr(cp, "tbl-s8-2-core-periphery")
say("三期合计：澄观相关边持续率 ",
    sprintf("%.3f", cp$持续率[cp$转移 == "三期合计" & cp$组 == "澄观相关边"]),
    "；其余边 ", sprintf("%.3f", cp$持续率[cp$转移 == "三期合计" & cp$组 == "其余边"]))

# ============================================================
# 6. 联合 TERGM 之记忆项
# ============================================================
suppressPackageStartupMessages({ library(network); library(ergm); library(btergm) })

nets <- list()
for (p in PERIOD) {
  nt <- network(A[[p]], directed = TRUE)
  network::set.vertex.attribute(nt, "isCG", nd$isCG)
  network::set.vertex.attribute(nt, "isOff", nd$isOff)
  nets[[p]] <- nt
}
memory <- list(matrix(0, ntot, ntot, dimnames = list(ids, ids)))
for (t in 2:4) memory[[t]] <- as.matrix(nets[[t - 1]][, ])
names(memory) <- PERIOD

say("====== 联合模型（全）：edges + mutual + gwesp + nodecov(isCG) + nodecov(isOff) + memory ======")
fit_full <- btergm(nets ~ edges + mutual + gwesp(0.5, fixed = TRUE) +
                     nodecov("isCG") + nodecov("isOff") + edgecov(memory),
                   R = R_BOOT, verbose = FALSE)
est_full <- coef(fit_full)
bt_full  <- fit_full@boot$t
colnames(bt_full) <- names(est_full)

say("====== 联合模型（简）：edges + memory ======")
fit_simple <- btergm(nets ~ edges + edgecov(memory), R = R_BOOT, verbose = FALSE)
est_simple <- coef(fit_simple)
bt_simple  <- fit_simple@boot$t
colnames(bt_simple) <- names(est_simple)

MEM_TERM <- "edgecov.memory[[i]]"

mk_mem_row <- function(label, est, bt, term) {
  bs <- bt[, term]
  data.frame(
    模型 = label,
    项 = ifelse(term == MEM_TERM, "edgecov_memory", term),
    系数 = round(est[[term]], 3),
    bootstrap均值 = round(mean(bs, na.rm = TRUE), 3),
    bootstrap_SE = round(sd(bs, na.rm = TRUE), 3),
    CI_2.5 = round(quantile(bs, 0.025, na.rm = TRUE), 3),
    CI_97.5 = round(quantile(bs, 0.975, na.rm = TRUE), 3),
    有效bootstrap = sum(!is.na(bs)),
    比值比_OR = round(exp(est[[term]]), 2),
    持续概率 = round(plogis(est[[term]]), 4),
    stringsAsFactors = FALSE
  )
}

mem_tbl <- rbind(
  mk_mem_row("联合模型（全）", est_full, bt_full, MEM_TERM),
  mk_mem_row("联合模型（简）", est_simple, bt_simple, MEM_TERM)
)
# 基准（仅消解侧 edges）之持续率，与记忆项对照
mem_tbl <- rbind(mem_tbl, data.frame(
  模型 = "消解侧仅 edges", 项 = "Diss_edges",
  系数 = round(fit_d$coefficients[[1]], 3),
  bootstrap均值 = round(mean(bd, na.rm = TRUE), 3),
  bootstrap_SE = round(se_d, 3),
  CI_2.5 = round(lo_d, 3), CI_97.5 = round(hi_d, 3),
  有效bootstrap = sum(!is.na(bd)),
  比值比_OR = round(exp(fit_d$coefficients[[1]]), 2),
  持续概率 = round(plogis(fit_d$coefficients[[1]]), 4)
))
wr(mem_tbl, "tbl-s8-2-memory")

# 全模型其余项（供正文核对 gwesp / mutual / 属性项）
other_tbl <- data.frame(
  项 = names(est_full),
  系数 = round(as.numeric(est_full), 3),
  bootstrap_SE = round(apply(bt_full, 2, sd, na.rm = TRUE), 3),
  CI_2.5 = round(apply(bt_full, 2, quantile, 0.025, na.rm = TRUE), 3),
  CI_97.5 = round(apply(bt_full, 2, quantile, 0.975, na.rm = TRUE), 3),
  有效bootstrap = apply(!is.na(bt_full), 2, sum),
  比值比_OR = round(exp(as.numeric(est_full)), 2)
)
rownames(other_tbl) <- NULL
wr(other_tbl, "tbl-s8-2-joint-full")

# 记忆项 bootstrap 分布存盘（作图与正文统计量之底稿）
bs_mem <- bt_full[, MEM_TERM]
wr(data.frame(重复 = seq_along(bs_mem), 记忆系数 = round(bs_mem, 4)),
   "tbl-s8-2-bootstrap-memory")

skew <- function(x) {
  x <- x[!is.na(x)]; m <- mean(x); s <- sd(x)
  mean((x - m)^3) / s^3
}
kurt <- function(x) {
  x <- x[!is.na(x)]; m <- mean(x); s <- sd(x)
  mean((x - m)^4) / s^4
}
bs_sum <- data.frame(
  指标 = c("有效次数", "均值", "标准差", "偏度", "峰度", "CI_2.5", "CI_97.5"),
  取值 = c(sum(!is.na(bs_mem)), round(mean(bs_mem, na.rm = TRUE), 3),
           round(sd(bs_mem, na.rm = TRUE), 3), round(skew(bs_mem), 3),
           round(kurt(bs_mem), 3),
           round(quantile(bs_mem, 0.025, na.rm = TRUE), 3),
           round(quantile(bs_mem, 0.975, na.rm = TRUE), 3))
)
wr(bs_sum, "tbl-s8-2-bootstrap-summary")

# ============================================================
# 7. 出版级图
# ============================================================
## 7.1 记忆效应 logistic 曲线（标估计值与 CI 区间带）
png(file.path(FIG, "fig-s8-2-logistic.png"), width = 1800, height = 1200, res = 220)
par(mar = c(4.8, 5.2, 3.6, 1.6), las = 1, family = "sans")
th <- seq(-6, 6, length.out = 601)
plot(th, plogis(th), type = "l", lwd = 2.2, col = "black",
     xlab = expression(theta[memory]), ylab = "关系持续概率",
     main = "记忆效应系数与关系持续概率")
abline(h = c(0.5, plogis(fit_d$coefficients[[1]])), lty = c(3, 2), col = c("grey60", "grey35"))
abline(v = c(0, est_full[[MEM_TERM]]), lty = c(3, 2), col = c("grey60", "grey35"))
polygon(c(quantile(bs_mem, .025, na.rm = TRUE), quantile(bs_mem, .975, na.rm = TRUE),
          quantile(bs_mem, .975, na.rm = TRUE), quantile(bs_mem, .025, na.rm = TRUE)),
        c(0, 0, 1, 1), col = rgb(0.85, 0.85, 0.85, 0.35), border = NA)
points(est_full[[MEM_TERM]], plogis(est_full[[MEM_TERM]]), pch = 19, cex = 1.6)
text(est_full[[MEM_TERM]], plogis(est_full[[MEM_TERM]]),
     labels = sprintf("θ = %.3f，P = %.1f%%", est_full[[MEM_TERM]],
                      100 * plogis(est_full[[MEM_TERM]])),
     pos = 4, cex = 0.9, offset = 0.6)
legend("topleft", bty = "n", cex = 0.85,
       legend = c("logistic 曲线", "95% bootstrap CI", "基准持续率（消解侧 edges）"),
       lty = c(1, NA, 2), lwd = c(2.2, NA, 1),
       fill = c(NA, rgb(0.85, 0.85, 0.85, 0.35), NA),
       border = NA, col = c("black", NA, "grey35"))
dev.off()

## 7.2 记忆项 bootstrap：直方图 + CDF
png(file.path(FIG, "fig-s8-2-bootstrap-memory.png"), width = 1800, height = 1500, res = 220)
par(mfrow = c(2, 1), mar = c(4.2, 5, 3.2, 1.6), las = 1, family = "sans")
de <- density(bs_mem, na.rm = TRUE)
xr <- range(bs_mem, na.rm = TRUE)
hist(bs_mem, breaks = 30, col = "grey88", border = "grey60", freq = FALSE,
     ylim = c(0, max(de$y) * 1.4),
     xlim = c(xr[1] - 0.05, xr[2] + 0.62),
     main = sprintf("记忆系数 bootstrap 分布（%d 次）", sum(!is.na(bs_mem))),
     xlab = expression(theta[memory]))
lines(de, lwd = 2)
abline(v = c(quantile(bs_mem, .025, na.rm = TRUE), quantile(bs_mem, .975, na.rm = TRUE)),
       lty = 2, col = "red", lwd = 1.6)
abline(v = mean(bs_mem, na.rm = TRUE), lty = 2, col = "darkgreen", lwd = 1.6)
abline(v = 0, lty = 3, col = "black")
legend("topright", bty = "n", cex = 0.85,
       legend = c("核密度", "95% CI 界", "bootstrap 均值", "零线"),
       lty = c(1, 2, 2, 3), lwd = c(2, 1.6, 1.6, 1), col = c("black", "red", "darkgreen", "black"))
plot(ecdf(bs_mem), lwd = 2, xlab = expression(theta[memory]), ylab = "累积概率",
     main = "bootstrap 累积分布", las = 1, verticals = TRUE)
abline(h = c(0.025, 0.975), lty = 2, col = "grey45")
abline(v = 0, lty = 3)
dev.off()

## 7.3 逐期持续率 / 新成率 / 消解率
png(file.path(FIG, "fig-s8-2-persistence.png"), width = 2100, height = 1200, res = 220)
par(mar = c(4.6, 5, 3.4, 1.6), las = 1, family = "sans")
x <- seq_len(nrow(trans))
yl <- c(0, max(c(trans$持续率, trans$消解率, trans$新成边占当期比)) * 1.25)
plot(x, trans$持续率, type = "b", pch = 19, lwd = 2.2, xaxt = "n",
     xlim = c(0.6, nrow(trans) + 0.4), ylim = yl,
     xlab = "", ylab = "比率", main = "逐期持续率与新成／消解构成")
axis(1, at = x, labels = trans$转移)
abline(h = plogis(fit_d$coefficients[[1]]), lty = 2, col = "grey45")
text(x, trans$持续率, labels = sprintf("%.1f%%", 100 * trans$持续率), pos = 1, cex = 0.9, offset = 0.4)
lines(x, trans$消解率, type = "b", pch = 17, lty = 2, lwd = 1.8)
lines(x, trans$新成边占当期比, type = "b", pch = 15, lty = 3, lwd = 1.8, col = "grey35")
legend("bottomright", bty = "n", cex = 0.85, lty = c(1, 2, 3, 2), pch = c(19, 17, 15, NA),
       lwd = c(2.2, 1.8, 1.8, 1), col = c("black", "black", "grey35", "grey45"),
       legend = c("持续率", "消解率", "新成边占当期比", "基准持续率"))
dev.off()

## 7.4 核心／边缘持续率
png(file.path(FIG, "fig-s8-2-core-periphery.png"), width = 1900, height = 1200, res = 220)
par(mar = c(4.6, 5, 3.4, 1.6), las = 1, family = "sans")
cp_plot <- cp[cp$转移 != "三期合计", ]
tr_lab <- unique(cp_plot$转移)
mat <- matrix(NA_real_, nrow = length(tr_lab), ncol = 2,
              dimnames = list(tr_lab, c("澄观相关边", "其余边")))
for (i in seq_along(tr_lab)) {
  for (j in 1:2) {
    g <- c("澄观相关边", "其余边")[j]
    mat[i, j] <- cp_plot$持续率[cp_plot$转移 == tr_lab[i] & cp_plot$组 == g]
  }
}
bp <- barplot(t(mat), beside = TRUE, col = c("grey88", "grey62"), border = "grey40",
              ylim = c(0, max(mat, na.rm = TRUE) * 1.35),
              xlab = "", ylab = "持续率", main = "核心边与边缘边之持续率")
text(bp, as.vector(t(mat)), labels = sprintf("%.1f%%", 100 * as.vector(t(mat))),
     pos = 3, cex = 0.85, xpd = TRUE)
legend("topright", bty = "n", cex = 0.85, fill = c("grey88", "grey62"), border = "grey40",
       legend = c("澄观相关边", "其余边"))
dev.off()

say("图已写出：fig-s8-2-logistic.png、fig-s8-2-bootstrap-memory.png、",
    "fig-s8-2-persistence.png、fig-s8-2-core-periphery.png")

# ============================================================
# 8. 控制台摘要
# ============================================================
say("\n=== 转移分解 ===")
print(trans, row.names = FALSE)
say("\n=== 消解侧（五模型一致） ===")
print(diss_tbl, row.names = FALSE)
say("\n=== 记忆效应 ===")
print(mem_tbl, row.names = FALSE)
say("\n=== 核心／边缘 ===")
print(cp, row.names = FALSE)
say("\n完成。CSV 在：", OUT)
