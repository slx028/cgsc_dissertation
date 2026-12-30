# ============================================================
# 89DW_ch08_第九节_可分模型复核_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第八章第九节「帝网之动的方法复核」
#
# 用途：为 ch08 第九节（可分时序指数随机图模型 STERGM 复核）全部表、图与正文数字
#       提供唯一出口。本节不改前八节之数，只换模型族：把「形成」与「持续」
#       分作两个条件 ERGM，逐转移、逐维度重估一遍，看两侧是否各自成立。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份
#     · edges_746   ：746 行有向记录，source / target / relationship_type / period
#   维度编码沿用 8.6 已落盘之 66 类 codebook：
#     D:/cgsc_dissertation/_code chapter/ch08/8.6/_output/tbl-s8-6-dim-codebook.csv
#
# 口径说明（与 8.1／8.2 严格同源，务必一致）：
#   1. 顶点集固定 85 人；四期各建 85×85 有向邻接阵，非当期出现者记孤立点；
#      同期内 (source,target) 重复记录折为一条「有边」，不按类型加权。
#   2. 可分模型（STERGM, Krivitsky & Handcock 2014）之两侧：
#      形成侧 Y+ = Y_t ∪ Y_{t-1}，只在 t−1 空 dyad 上有变化；
#      持续侧 Y− = Y_t ∩ Y_{t-1}，只在 t−1 有边 dyad 上有变化。
#      故形成侧样本 = t−1 空 dyad（20,903），因变量 = t 期是否成边；
#      持续侧样本 = t−1 有边 dyad（517），因变量 = t 期是否延续。
#   3. 在 dyad 独立项（edges、nodecov）之下，两侧 MPLE 即该可分模型之精确 MLE
#      （似然按 dyad 分解）；凡引入 gwesp／mutual 等依赖项，MPLE 才降为近似。
#      本节只作独立项，故不标 CMLE，标「可分似然」。
#   4. 形成侧设定与 8.1 之 M5 同：edges + nodecov(isCG) + nodecov(isOff)。
#      全网合并估之，得 3.519／0.155，与 8.1 逐位相同——此即「本章二部 MPLE
#      本是可分模型」之证。持续侧基准仅 edges，得 −0.5346，plogis 0.369，
#      与 8.2 之 36.9% 逐位相同；另立一含 nodecov(isCG) 之持续模型，验澄观
#      相关边是否更耐久。
#   5. nodecov(x) 之 dyad 统计量取 x_i + x_j（ergm 定义）；isCG 为澄观标识，
#      isOff 为官员标识。
#   6. 「持续」之正号即倾向延续，与 8.2 之 Diss_edges 同向（非 stergm 旧稿
#      之「消解」方向）；持续概率由 plogis 换算，分母与 8.2 同。
#   7. 标准误与 CI：dyad 聚类 bootstrap，有放回抽 R 次；SE 取标准差，
#      95% CI 取 2.5/97.5 百分位。
#   8. 小格与分离：持续侧样本不足十、或某属性层因变量无变异、或 |系数|>10 者，
#      该项略去，退为截距模型，并在「可估性」列注明。
#
# 产出：本目录 _output/ 下 tbl-s8-9-*.csv、_output/图表/fig-s8-9-*.png
# 运行：Rscript --encoding=UTF-8 "89DW_ch08_第九节_可分模型复核_全流程.R"
# 依赖：readxl（独立项下 glm.fit 即精确解，不需 ergm／tergm）
# ============================================================

suppressPackageStartupMessages({ library(readxl) })

BASE <- "D:/cgsc_dissertation/_code chapter/ch08"
OUT  <- file.path(BASE, "8.9/_output")
FIG  <- file.path(OUT, "图表")
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
CBK  <- file.path(BASE, "8.6/_output/tbl-s8-6-dim-codebook.csv")

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

## ---- 参数：速验可改 R_BOOT = 50 ----
R_BOOT <- as.integer(Sys.getenv("R_BOOT", "500"))
SEED   <- 20261122L
PERIOD <- c("P1", "P2", "P3", "P4")
TRANS  <- c("P1→P2", "P2→P3", "P3→P4")
NETS   <- c("全网", "结构", "关系", "认知")
DCOL   <- c(全网 = "ALL", 结构 = "STR", 关系 = "REL", 认知 = "COG")
set.seed(SEED)

say <- function(...) cat(..., "\n")
wr <- function(df, name) {
  write.csv(df, file.path(OUT, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("写出：", name, ".csv  ", nrow(df), " 行 x ", ncol(df), " 列")
}
star <- function(est, lo, hi) {
  ifelse(is.na(lo) | is.na(hi), sprintf("%.3f", est),
         ifelse(lo > 0 | hi < 0, sprintf("%.3f*", est), sprintf("%.3f (ns)", est)))
}

# ============================================================
# 0. 读数据，校口径
# ============================================================
nd <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
names(nd)[1:2] <- c("id", "label")
names(ed)[1:2] <- c("source", "target")
stopifnot(nrow(nd) == 85, all(c("id", "label", "身份") %in% names(nd)))
stopifnot(all(ed$source %in% nd$id), all(ed$target %in% nd$id), !any(ed$source == ed$target))

ids  <- nd$id
ntot <- length(ids)
nd$isCG  <- as.integer(nd$id == "MO00")
nd$isOff <- as.integer(nd$身份 == "官员")
CG_ID <- nd$id[nd$isCG == 1]
say("节点 ", ntot, "；记录 ", nrow(ed), "；澄观 ", CG_ID, "（", nd$label[nd$isCG == 1], "）")

cb <- read.csv(CBK, fileEncoding = "UTF-8", check.names = FALSE)
stopifnot(all(c("relationship_type", "STR", "REL", "COG") %in% names(cb)))
ed <- merge(ed, cb, by = "relationship_type", all.x = TRUE, sort = FALSE)
if (any(is.na(ed$STR))) stop("以下类型未编维度：", paste(unique(ed$relationship_type[is.na(ed$STR)]), collapse = " / "))
say("三支旗标之和（可重叠）：结构 ", sum(ed$STR), " / 关系 ", sum(ed$REL), " / 认知 ", sum(ed$COG),
    "；记录 ", nrow(ed))

# ============================================================
# 1. 四网络 × 四期邻接阵
# ============================================================
A <- list()
for (nm in NETS) {
  d <- DCOL[[nm]]
  A[[nm]] <- list()
  for (p in PERIOD) {
    sel <- if (d == "ALL") rep(TRUE, nrow(ed)) else ed[[d]] == 1
    e <- unique(ed[ed$period == p & sel, c("source", "target")])
    m <- matrix(0L, ntot, ntot, dimnames = list(ids, ids))
    m[cbind(match(e$source, ids), match(e$target, ids))] <- 1L
    A[[nm]][[p]] <- m
  }
  say(sprintf("%s：边 %s", nm, paste(sapply(PERIOD, function(p) sum(A[[nm]][[p]])), collapse = "／")))
}

# dyad 全表（有向、去自环）：7,140 行
M <- matrix(TRUE, ntot, ntot); diag(M) <- FALSE
idx <- which(M, arr.ind = TRUE)
di <- idx[, 1]; dj <- idx[, 2]
n_dyad <- nrow(idx)
say("dyad 数 ", n_dyad, "（85×84）")

# ============================================================
# 2. 建两侧样本
# ============================================================
mk_rows <- function(net, k) {
  prev <- A[[net]][[PERIOD[k - 1]]][idx]
  cur  <- A[[net]][[PERIOD[k]]][idx]
  data.frame(
    net = net, trans = TRANS[k - 1], t = k, dyad = seq_len(n_dyad),
    i = di, j = dj, prev = prev, y = cur,
    cg  = nd$isCG[di]  + nd$isCG[dj],
    off = nd$isOff[di] + nd$isOff[dj],
    stringsAsFactors = FALSE
  )
}
rows_all <- do.call(rbind, lapply(NETS, function(nm) do.call(rbind, lapply(2:4, function(k) mk_rows(nm, k)))))
rows_form <- rows_all[rows_all$prev == 0, ]
rows_pers <- rows_all[rows_all$prev == 1, ]
rownames(rows_form) <- NULL; rownames(rows_pers) <- NULL
say("形成侧样本（全网三期）", sum(rows_form$net == "全网"), "（新成 ", sum(rows_form$y[rows_form$net == "全网"]),
    "）；持续侧样本 ", sum(rows_pers$net == "全网"), "（延续 ", sum(rows_pers$y[rows_pers$net == "全网"]), "）")

# ============================================================
# 3. 估计器：两侧各一 logit（dyad 独立项下即可分模型之精确 MLE）
# ============================================================
design <- function(d, side) {
  if (side == "form") cbind(edges = 1, cg = d$cg, off = d$off)
  else               cbind(edges = 1, cg = d$cg)
}
fit_glm <- function(X, y) suppressWarnings(glm.fit(x = X, y = y, family = binomial()))
ll_aic <- function(fit, y) {
  ll <- sum(dbinom(y, 1, fit$fitted.values, log = TRUE))
  c(ll = ll, aic = -2 * ll + 2 * length(fit$coefficients))
}
sep_terms <- function(d, coefs) {
  bad <- character(0)
  if (any(abs(coefs[-1]) > 10)) bad <- names(coefs)[-1][abs(coefs[-1]) > 10]
  for (v in c("cg", "off")) {
    for (lv in sort(unique(d[[v]]))) {
      yy <- d$y[d[[v]] == lv]
      if (length(yy) > 0 && length(unique(yy)) == 1L) bad <- c(bad, v)
    }
  }
  unique(bad)
}
boot_ci <- function(X, y, dyad, B = R_BOOT) {
  cl <- split(seq_along(y), dyad)
  nc <- length(cl)
  out <- matrix(NA_real_, B, ncol(X))
  for (b in seq_len(B)) {
    pick <- sample.int(nc, nc, replace = TRUE)
    ii <- unlist(cl[pick], use.names = FALSE)
    if (length(unique(y[ii])) < 2) next
    f <- try(fit_glm(X[ii, , drop = FALSE], y[ii]), silent = TRUE)
    if (inherits(f, "try-error")) next
    out[b, ] <- f$coefficients
  }
  out
}
est <- function(X, y, dyad, label, side) {
  terms <- colnames(X)
  f <- fit_glm(X, y); cf <- f$coefficients; names(cf) <- terms
  la <- ll_aic(f, y)
  bt <- boot_ci(X, y, dyad)
  se <- apply(bt, 2, sd, na.rm = TRUE)
  lo <- apply(bt, 2, quantile, 0.025, na.rm = TRUE)
  hi <- apply(bt, 2, quantile, 0.975, na.rm = TRUE)
  data.frame(设定 = label, 侧 = side, 项 = terms,
             系数 = as.numeric(cf), SE = as.numeric(se),
             CI_2.5 = as.numeric(lo), CI_97.5 = as.numeric(hi),
             比值比 = round(exp(as.numeric(cf)), 2),
             有效bootstrap = apply(!is.na(bt), 2, sum),
             AIC = round(la[["aic"]], 1), N = nrow(X),
             row.names = NULL, stringsAsFactors = FALSE)
}

# ============================================================
# 4. 全网合并：复现 8.1 之 M5 与 8.2 之基准
# ============================================================
pf <- rows_form[rows_form$net == "全网", ]
pp <- rows_pers[rows_pers$net == "全网", ]
pool_tbl <- rbind(
  est(design(pf, "form"), pf$y, pf$dyad, "全网·形成侧（M5 口径）", "form"),
  est(cbind(edges = rep(1, nrow(pp))), pp$y, pp$dyad, "全网·持续侧（仅 edges）", "persist"),
  est(design(pp, "persist"), pp$y, pp$dyad, "全网·持续侧（edges + 澄观）", "persist")
)
wr(pool_tbl, "tbl-s8-9-pooled")
say("形成侧 cg = ", round(pool_tbl$系数[pool_tbl$项 == "cg" & pool_tbl$侧 == "form"], 3),
    "；持续侧（仅 edges） = ", round(pool_tbl$系数[pool_tbl$设定 == "全网·持续侧（仅 edges）"], 3),
    "，plogis = ", round(plogis(pool_tbl$系数[pool_tbl$设定 == "全网·持续侧（仅 edges）"]), 3))

# ============================================================
# 5. 逐转移 × 逐网络
# ============================================================
cell_est <- function(d, side) {
  terms <- if (side == "form") c("edges", "cg", "off") else c("edges", "cg")
  note <- ""
  if (nrow(d) < 10 || length(unique(d$y)) < 2) {
    X <- cbind(edges = rep(1, nrow(d)))
    return(list(X = X, note = paste0("样本 ", nrow(d), "，仅截距")))
  }
  X <- design(d, side)[, terms, drop = FALSE]
  f <- try(fit_glm(X, d$y), silent = TRUE)
  bad <- if (inherits(f, "try-error")) terms[-1] else sep_terms(d, setNames(f$coefficients, terms))
  if (length(bad) > 0) {
    terms <- setdiff(terms, bad)
    note <- paste0("分离：", paste(bad, collapse = "/"), " 略去")
    X <- design(d, side)[, terms, drop = FALSE]
  }
  list(X = X, note = note)
}

detail <- data.frame()
cell_note <- data.frame()
for (nm in NETS) {
  for (tr in TRANS) {
    for (side in c("form", "persist")) {
      d <- rows_all[rows_all$net == nm & rows_all$trans == tr & rows_all$prev == (side == "persist"), ]
      ce <- cell_est(d, side)
      r <- est(ce$X, d$y, d$dyad, paste0(nm, "·", tr, "·", ifelse(side == "form", "形成", "持续")), side)
      r$网络 <- nm; r$转移 <- tr; r$可估性 <- ce$note
      detail <- rbind(detail, r)
      cell_note <- rbind(cell_note, data.frame(网络 = nm, 转移 = tr, 侧 = side, 可估性 = ce$note))
    }
  }
  say("完成：", nm)
}
wr(detail, "tbl-s8-9-detail")

# 5b. 设计表
design_tbl <- data.frame()
for (nm in NETS) {
  for (k in 2:4) {
    d <- rows_all[rows_all$net == nm & rows_all$t == k, ]
    pfk <- d[d$prev == 1, ]; pnk <- d[d$prev == 0, ]
    nt <- cell_note$可估性[cell_note$网络 == nm & cell_note$转移 == TRANS[k - 1] & cell_note$侧 == "persist"]
    design_tbl <- rbind(design_tbl, data.frame(
      网络 = nm, 转移 = TRANS[k - 1],
      期初有边 = nrow(pfk), 延续 = sum(pfk$y),
      观测持续率 = sprintf("%.1f%%", 100 * mean(pfk$y)),
      期初空dyad = nrow(pnk), 新成 = sum(pnk$y),
      形成率 = sprintf("%.2f%%", 100 * mean(pnk$y)),
      可估性 = if (length(nt)) nt[1] else "", stringsAsFactors = FALSE
    ))
  }
}
wr(design_tbl, "tbl-s8-9-design")

# ============================================================
# 6. 汇总表（宽）
# ============================================================
summ_wide <- function(nets, file) {
  out <- data.frame()
  for (nm in nets) {
    for (tr in TRANS) {
      f <- detail[detail$网络 == nm & detail$转移 == tr & detail$侧 == "form", ]
      p <- detail[detail$网络 == nm & detail$转移 == tr & detail$侧 == "persist", ]
      g <- function(df, term) {
        r <- df[df$项 == term, ]
        if (!nrow(r)) return("—")
        star(r$系数, r$CI_2.5, r$CI_97.5)
      }
      d <- design_tbl[design_tbl$网络 == nm & design_tbl$转移 == tr, ]
      out <- rbind(out, data.frame(
        网络 = nm, 转移 = tr,
        形成_edges = g(f, "edges"), 形成_澄观 = g(f, "cg"), 形成_官员 = g(f, "off"),
        持续_edges = g(p, "edges"), 持续_澄观 = g(p, "cg"),
        观测持续率 = d$观测持续率, 持续样本 = d$期初有边,
        可估性 = d$可估性, stringsAsFactors = FALSE, check.names = FALSE
      ))
    }
  }
  wr(out, file)
  out
}
w_all <- summ_wide("全网", "tbl-s8-9-transition")
w_dim <- summ_wide(c("结构", "关系", "认知"), "tbl-s8-9-dim")

# 6b. 由持续侧换算之条件持续概率
pers_prob <- data.frame()
for (nm in NETS) {
  for (tr in TRANS) {
    pe <- detail[detail$网络 == nm & detail$转移 == tr & detail$侧 == "persist" & detail$项 == "edges", ]
    pc <- detail[detail$网络 == nm & detail$转移 == tr & detail$侧 == "persist" & detail$项 == "cg", ]
    if (!nrow(pe) || is.na(pe$系数[1])) next
    b0 <- pe$系数[1]
    p_cg <- if (nrow(pc) && !is.na(pc$系数[1])) 100 * plogis(b0 + pc$系数[1]) else NA_real_
    pers_prob <- rbind(pers_prob, data.frame(
      网络 = nm, 转移 = tr, 持续_edges = round(b0, 3),
      模型持续概率 = sprintf("%.1f%%", 100 * plogis(b0)),
      澄观相关持续概率 = ifelse(is.na(p_cg), "—", sprintf("%.1f%%", p_cg)),
      stringsAsFactors = FALSE
    ))
  }
}
wr(pers_prob, "tbl-s8-9-persist-prob")

# ============================================================
# 7. 图
# ============================================================
## 7.1 全网三转移：形成侧与持续侧之澄观效应
png(file.path(FIG, "fig-s8-9-cg-forest.png"), width = 2000, height = 1250, res = 220)
par(mar = c(4.6, 6.4, 4, 2.4), las = 1, family = "sans")
fl <- detail[detail$网络 == "全网" & detail$项 == "cg", ]
fl$lab <- paste0(fl$转移, "·", ifelse(fl$侧 == "form", "形成侧", "持续侧"))
fl <- fl[order(fl$转移, fl$侧), ]
yy <- rev(seq_len(nrow(fl)))
xl <- range(c(fl$CI_2.5, 0, fl$CI_97.5), na.rm = TRUE)
plot(NA, xlim = xl + c(-0.35, 0.35), ylim = c(0.5, nrow(fl) + 0.5),
     yaxt = "n", xlab = "澄观效应（对数几率）", ylab = "",
     main = "可分模型两侧之澄观效应（全网，95% bootstrap CI）")
abline(v = 0, lty = 2, col = "grey50")
segments(fl$CI_2.5, yy, fl$CI_97.5, yy, lwd = 2, col = "grey35")
points(fl$系数, yy, pch = ifelse(fl$侧 == "form", 19, 17), cex = 1.5)
axis(2, at = yy, labels = fl$lab, tick = FALSE, cex.axis = 0.9)
text(fl$CI_97.5, yy, labels = sprintf("%.3f", fl$系数), pos = 4, cex = 0.8, xpd = TRUE)
legend("bottomright", bty = "n", pch = c(19, 17), legend = c("形成侧 Form", "持续侧 Persist"), cex = 0.9)
dev.off()

## 7.2 四网络 × 三转移：观测持续率与模型持续概率
png(file.path(FIG, "fig-s8-9-persist.png"), width = 2300, height = 1300, res = 220)
par(mar = c(4.6, 5, 4, 2), las = 1, family = "sans")
dd <- design_tbl
dd$obs <- as.numeric(sub("%", "", dd$观测持续率)) / 100
key <- paste(dd$网络, dd$转移)
mp <- pers_prob[match(key, paste(pers_prob$网络, pers_prob$转移)), ]
dd$mod <- as.numeric(sub("%", "", mp$模型持续概率)) / 100
mat <- rbind(dd$obs, dd$mod)
colnames(mat) <- paste0(dd$网络, "\n", dd$转移)
bp <- barplot(mat, beside = TRUE, col = c("grey88", "grey45"), border = c("grey55", "grey25"),
              ylim = c(0, 1), ylab = "持续概率", xlab = "",
              main = "四网络三转移之持续：观测率（浅）与模型概率（深）")
abline(h = seq(0.2, 0.8, 0.2), col = "grey92", lty = 3)
text(bp, mat, labels = sprintf("%.0f", 100 * mat), pos = 3, cex = 0.6, xpd = TRUE)
legend("topright", fill = c("grey88", "grey45"), border = c("grey55", "grey25"),
       legend = c("观测持续率", "模型条件持续概率"), cex = 0.82, bty = "n")
dev.off()
say("图二张：fig-s8-9-cg-forest / fig-s8-9-persist")

# ============================================================
# 8. 控制台摘要
# ============================================================
say("\n=== 全网合并 ===")
print(pool_tbl[, c("设定", "项", "系数", "CI_2.5", "CI_97.5", "比值比", "N")], row.names = FALSE)
say("\n=== 全网三转移 ===")
print(w_all, row.names = FALSE)
say("\n=== 三网络三转移 ===")
print(w_dim, row.names = FALSE)
say("\n完成。")
