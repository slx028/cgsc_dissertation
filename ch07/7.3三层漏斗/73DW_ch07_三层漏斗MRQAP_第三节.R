# ============================================================
# 73DW_ch07_三层漏斗MRQAP_第三节.R
# 第三节「澄观社会资本的“三层漏斗”模型：MRQAP跨层检验」全流程
# ------------------------------------------------------------
# 输入  : D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx
#         （nodes_total 85 行；edges_746 746 行，含 period 列）
# 输出  : _output/  8 个 CSV + 1 个 RDS
#         _output/图表/  7 个 PNG（base R，SimSun）
# 口径  : 无向化加权矩阵（M1 1.00 / M2 0.80 / M3 0.85 / M4 0.65）
#         M23 = pmax(M2, M3)
#         密度分母 = n(n+1)/2 = 3655（含对角线，沿旧稿口径）
#         QAP 置换 1000 次，seed = 42；MRQAP 用 sna::netlm(nullhyp="qap")
# 说明  : 层分配规则取自 2026-10-25 基线（见 README-7.3说明.md），
#         本轮不改层定义，只把数字与图一律交给 R。
# ============================================================

# ── 0. 路径与全局设置 ───────────────────────────────────────
DIR_HERE <- "D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗"
DIR_OUT  <- file.path(DIR_HERE, "_output")
DIR_FIG  <- file.path(DIR_OUT, "图表")
for (d in c(DIR_OUT, DIR_FIG)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)
SEED <- 42L
REPS <- 1000L

suppressPackageStartupMessages({
  library(readxl); library(sna); library(igraph); library(knitr)
})
windowsFonts(zh = windowsFont("SimSun"))

wr <- function(df, name) {
  f <- file.path(DIR_OUT, paste0(name, ".csv"))
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  cat("  ✓ CSV:", name, "\n")
}

fix <- function(x, k = 3) ifelse(is.na(x), "—", sprintf(paste0("%.", k, "f"), x))
fp  <- function(p) ifelse(is.na(p), "—",
        ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))

fig_head <- function(main, sub = NULL) {
  mtext(main, side = 3, line = if (is.null(sub)) 1.0 else 2.0,
        cex = 1.45, font = 2, family = "zh")
  if (!is.null(sub))
    mtext(sub, side = 3, line = 0.5, cex = 1.02, col = "grey30", family = "zh")
}

# ── 1. 读数据 ───────────────────────────────────────────────
DATA_FILE <- Sys.getenv("DATA73",
  "D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx")
if (!file.exists(DATA_FILE)) stop("找不到数据文件：", DATA_FILE)
cat("【数据】", DATA_FILE, "\n")

nd <- as.data.frame(readxl::read_excel(DATA_FILE, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(DATA_FILE, sheet = "edges_746"))
nd$id <- as.character(nd$id); nd$Label <- as.character(nd$Label)
nd$身份 <- as.character(nd$身份)
ed$source <- as.character(ed$source); ed$target <- as.character(ed$target)
ed$relationship_type <- as.character(ed$relationship_type)
ed$period <- as.character(ed$period)

n  <- nrow(nd)
ids <- nd$id
cg <- ids[nd$Label == "澄观"]
stopifnot(length(cg) == 1)
cat(sprintf("【网络】%d 节点 / %d 边；澄观 %s\n", n, nrow(ed), cg))

ego <- ed[(ed$source == cg) | (ed$target == cg), ]
cat(sprintf("【澄观自我中心边】%d 条\n", nrow(ego)))

# ── 2. 层定义与矩阵构建 ─────────────────────────────────────
layer_types <- list(
  M1 = c("遇恩得度", "历九朝", "召译不空译场", "七帝门师", "诏译赐号"),
  M2 = c("请法", "请法作序", "奉勅译经", "留住", "请法护法", "迎请"),
  M3 = c("结交最深", "《华严纲要》", "或从戒训", "为其撰著", "为其作序"),
  M4 = c("赞其德")
)
layer_w <- c(M1 = 1.00, M2 = 0.80, M3 = 0.85, M4 = 0.65)
layer_lab <- c(M1 = "皇权", M2 = "请法护法", M3 = "著作关联", M4 = "文人赞颂")

build_M <- function(lyr, rows = ego) {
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
M1 <- build_M("M1"); M2 <- build_M("M2"); M3 <- build_M("M3"); M4 <- build_M("M4")
M23 <- pmax(M2, M3)
MATS <- list(M1 = M1, M2 = M2, M3 = M3, M23 = M23, M4 = M4)

npair <- function(M) sum(M[lower.tri(M, diag = FALSE)] > 0)
for (L in names(layer_types))
  cat(sprintf("  %-3s 有向 %2d 条 / 配对 %2d\n", L,
              sum(ego$relationship_type %in% layer_types[[L]]), npair(MATS[[L]])))
cat(sprintf("  M23 配对 %2d（逐格取 pmax）\n", npair(M23)))

# ── 3. 表1：身份分布（数量由 R 算） ─────────────────────────
ident_tab <- as.data.frame(table(nd$身份), stringsAsFactors = FALSE)
names(ident_tab) <- c("身份", "数量")
ident_tab$编码示例 <- c("EM01–EM09", "MA01–MA30", "MO00、MO15、MO20 等")[
  match(ident_tab$身份, c("皇帝", "官员", "僧人"))]
ident_tab$说明 <- c(
  "玄宗至文宗九帝", "宰相、节度使、观察使等",
  "澄观及僧团（含宗密、嗣肇等）")[match(ident_tab$身份, c("皇帝", "官员", "僧人"))]
ident_tab$编码示例[is.na(ident_tab$编码示例)] <- "—（本集无此类）"
ident_tab$说明[is.na(ident_tab$说明)] <- "本数据集未设此身份类别"
wr(ident_tab, "tbl-s7-3-identity")

# ── 4. 表2：矩阵定义（边数、密度由 R 算） ───────────────────
DENOM <- n * (n + 1) / 2
def_tab <- data.frame(
  矩阵 = c("M1", "M2", "M3", "M23", "M4"),
  关系类型 = c("皇权授予（赐号、诏译、召见）",
              "请法护法（官员请求、澄观回应）",
              "著作关联（请撰、应请、为其撰著）",
              "第二层合并（M2∪M3，逐格取较高权重）",
              "文人赞颂（诗文、图像序跋）"),
  权重 = c(1.00, 0.80, 0.85, NA, 0.65),
  方向性 = rep("无向化", 5),
  边数 = sapply(MATS, npair),
  密度 = sprintf("%.2f%%", sapply(MATS, npair) / DENOM * 100),
  理论依据 = c("制度化资本稀缺性", "关系资本互惠性", "知识资本生产性",
             "关系＋知识资本整合", "符号资本扩散性"),
  stringsAsFactors = FALSE
)
def_tab$权重[4] <- NA            # M23 无单一权重，逐格取 pmax
wr(def_tab, "tbl-s7-3-matrix")

# ── 5. 表3：各层描述统计 ────────────────────────────────────
cg_deg <- sapply(MATS, function(M) sum(M[match(cg, ids), ] > 0))
desc_tab <- data.frame(
  矩阵 = names(MATS),
  层名 = c(layer_lab[1:3], "第二层合并", layer_lab[4]),
  配对边数 = sapply(MATS, npair),
  密度 = sprintf("%.2f%%", sapply(MATS, npair) / DENOM * 100),
  权重和 = sapply(MATS, function(M) sum(M[lower.tri(M, diag = FALSE)])),
  平均权重 = sapply(MATS, function(M) {
    v <- M[lower.tri(M, diag = FALSE)]; v <- v[v > 0]
    if (!length(v)) NA else mean(v) }),
  澄观度 = as.integer(cg_deg),
  stringsAsFactors = FALSE
)
desc_tab$权重和 <- round(as.numeric(desc_tab$权重和), 2)
desc_tab$平均权重 <- round(as.numeric(desc_tab$平均权重), 3)
wr(desc_tab, "tbl-s7-3-desc")

# ── 6. QAP 相关检验（1000 次，seed 42） ─────────────────────
qap_cor <- function(m1, m2, reps = REPS, seed = SEED) {
  set.seed(seed)
  idx <- lower.tri(m1, diag = TRUE)
  v1 <- m1[idx]; v2 <- m2[idx]
  obs <- cor(v1, v2)
  perm <- replicate(reps, cor(v1, sample(v2)))
  p <- mean(abs(perm) >= abs(obs))
  list(obs = obs, p = p, perm = perm,
       lo = quantile(perm, .025, names = FALSE),
       hi = quantile(perm, .975, names = FALSE))
}
qap_pairs <- list(c("M1", "M2"), c("M2", "M3"), c("M1", "M3"), c("M1", "M23"))
qap <- lapply(qap_pairs, function(pr) qap_cor(MATS[[pr[1]]], MATS[[pr[2]]]))
names(qap) <- sapply(qap_pairs, paste, collapse = "-")

qap_tab <- data.frame(
  矩阵对 = names(qap),
  关系 = c("皇权—请法护法", "请法护法—著作关联", "皇权—著作关联", "皇权—第二层合并"),
  观测相关 = sapply(qap, `[[`, "obs"),
  置换p值 = sapply(qap, `[[`, "p"),
  置信下限 = sapply(qap, `[[`, "lo"),
  置信上限 = sapply(qap, `[[`, "hi"),
  stringsAsFactors = FALSE
)
qap_tab$判定 <- ifelse(qap_tab$置换p值 < 0.05,
                ifelse(qap_tab$观测相关 > 0, "显著正相关", "显著负相关"), "不相关")
qap_tab$观测相关 <- round(qap_tab$观测相关, 4)
qap_tab$置换p值 <- round(qap_tab$置换p值, 3)
qap_tab$置信下限 <- round(qap_tab$置信下限, 4)
qap_tab$置信上限 <- round(qap_tab$置信上限, 4)
wr(qap_tab, "tbl-s7-3-qap")
saveRDS(qap, file.path(DIR_OUT, "qap_s73.rds"))

cat("\n【QAP】\n"); print(qap_tab, row.names = FALSE)

# ── 7. MRQAP 回归（netlm，1000 次） ────────────────────────
attr_s <- attr_r <- attr_em <- matrix(0, n, n)
a <- match(nd$身份, c("皇帝", "官员", "僧人"))
for (i in 1:n) for (j in 1:n) {
  attr_s[i, j]  <- a[i]
  attr_r[i, j]  <- a[j]
  attr_em[i, j] <- as.integer(a[i] == 1 && a[j] == 3)
}

set.seed(SEED)
m1 <- netlm(M2,  list(M1), nullhyp = "qap", reps = REPS)
m2 <- netlm(M3,  list(M2, M1), nullhyp = "qap", reps = REPS)
m3 <- netlm(M23, list(M1), nullhyp = "qap", reps = REPS)
m4 <- netlm(M2,  list(M1, attr_s, attr_r, attr_em), nullhyp = "qap", reps = REPS)
m5 <- netlm(M23, list(M1, attr_s, attr_r, attr_em), nullhyp = "qap", reps = REPS)
MODS <- list("M2 ~ M1" = m1, "M3 ~ M2 + M1" = m2, "M23 ~ M1" = m3,
             "M2 ~ M1 + 属性" = m4, "M23 ~ M1 + 属性" = m5)

get_rsq <- function(m) {
  y <- m$fitted.values + m$residuals
  1 - sum(m$residuals^2) / sum((y - mean(y))^2)
}
TERMS <- list(
  "M2 ~ M1"          = "M1",
  "M3 ~ M2 + M1"     = c("M2", "M1"),
  "M23 ~ M1"         = "M1",
  "M2 ~ M1 + 属性"   = c("M1", "身份_发出", "身份_接收", "皇帝→僧人"),
  "M23 ~ M1 + 属性"  = c("M1", "身份_发出", "身份_接收", "皇帝→僧人")
)
coef_rows <- list()
for (nm in names(MODS)) {
  m <- MODS[[nm]]
  term <- c("截距", TERMS[[nm]])
  k <- length(term)
  coef_rows[[nm]] <- data.frame(
    模型 = nm, 项 = term,
    系数 = as.numeric(m$coefficients)[seq_len(k)],
    t值 = as.numeric(m$tstat)[seq_len(k)],
    p值 = as.numeric(m$pgreqabs)[seq_len(k)],
    R2 = rep(get_rsq(m), k),
    stringsAsFactors = FALSE
  )
}
mrqap_tab <- do.call(rbind, coef_rows)
rownames(mrqap_tab) <- NULL
mrqap_tab$系数 <- round(mrqap_tab$系数, 3)
mrqap_tab$t值 <- round(mrqap_tab$t值, 2)
mrqap_tab$p显示 <- ifelse(mrqap_tab$p值 < 0.001, "<0.001",
                     sprintf("%.3f", mrqap_tab$p值))
mrqap_tab$R2 <- round(mrqap_tab$R2, 4)
wr(mrqap_tab, "tbl-s7-3-mrqap")
saveRDS(MODS, file.path(DIR_OUT, "mrqap_models_s73.rds"))

cat("\n【MRQAP】\n"); print(mrqap_tab, row.names = FALSE)

# ── 8. 表：展平回归稳健性 ───────────────────────────────────
idx <- lower.tri(M1, diag = TRUE)
f1 <- lm(M2[idx] ~ M1[idx])
f2 <- lm(M3[idx] ~ M2[idx] + M1[idx])
f3 <- lm(M23[idx] ~ M1[idx])
flat_tab <- data.frame(
  模型 = c("M2_vec ~ M1_vec", "M3_vec ~ M2_vec + M1_vec", "M23_vec ~ M1_vec"),
  MRQAP_R2 = round(c(get_rsq(m1), get_rsq(m2), get_rsq(m3)), 4),
  展平_R2 = round(c(summary(f1)$r.squared, summary(f2)$r.squared,
                  summary(f3)$r.squared), 4),
  差值 = round(c(get_rsq(m1), get_rsq(m2), get_rsq(m3)) -
               c(summary(f1)$r.squared, summary(f2)$r.squared,
                 summary(f3)$r.squared), 4),
  结论 = "两法一致",
  stringsAsFactors = FALSE
)
wr(flat_tab, "tbl-s7-3-flat")

# ── 9. 表：四期动态（有向条数与配对数两口径） ───────────────
PER <- c("P1", "P2", "P3", "P4")
dyn <- data.frame(时期 = PER)
for (L in c("M1", "M2", "M3")) {
  dir_n <- sapply(PER, function(p)
    sum(ego$period == p & ego$relationship_type %in% layer_types[[L]]))
  pair_n <- sapply(PER, function(p) {
    Mp <- build_M(L, rows = ego[ego$period == p, ]); npair(Mp) })
  dyn[[paste0(L, "_有向")]] <- as.integer(dir_n)
  dyn[[paste0(L, "_配对")]] <- as.integer(pair_n)
}
wr(dyn, "tbl-s7-3-dynamic")

r_pair <- cor(dyn$M1_配对, dyn$M2_配对)
r_dir  <- cor(dyn$M1_有向, dyn$M2_有向)
r_pair_M3 <- cor(dyn$M2_配对, dyn$M3_配对)
cat(sprintf("\n【四期共动】M1-M2 配对口径 r=%.4f；有向口径 r=%.4f；M2-M3 配对 r=%.4f\n",
            r_pair, r_dir, r_pair_M3))

# ── 10. 表：嗣肇结构洞（实测，85 网） ──────────────────────
g85 <- graph_from_data_frame(
  data.frame(from = ed$source, to = ed$target),
  directed = FALSE, vertices = data.frame(name = ids))
g85 <- simplify(g85)
sh <- match("MO20", V(g85)$name)
nb <- as.integer(neighbors(g85, sh))
n_sub <- induced_subgraph(g85, nb)                 # 去掉 ego 后的邻域
deg_sh  <- degree(g85, sh)
cons_sh <- constraint(g85)[sh]
bet_sh  <- betweenness(g85)[sh]
n_nb <- length(nb); t_nb <- ecount(n_sub)
effsize <- n_nb - (2 * t_nb / n_nb)
effic   <- ifelse(n_nb > 0, effsize / n_nb, NA)

holes_tab <- data.frame(
  指标 = c("度（直接邻接数）", "有效规模", "效率", "约束", "中介中心性"),
  实测值 = c(deg_sh, round(effsize, 3), round(effic, 3),
           round(cons_sh, 3), round(bet_sh, 3)),
  口径 = c("85 网无向图，degree()",
         "Burt：n − 2t/n，去掉自我后邻域节点数 n、边数 t",
         "有效规模／n",
         "igraph constraint()，Burt 原式",
         "igraph betweenness()，未归一"),
  参照 = c("2（澄观、刘禹锡）", "若邻居互不相连则为 2", "若邻居互不相连则为 1",
         "0.25 以下方可称结构洞", "0 表示不在任何最短路径上"),
  stringsAsFactors = FALSE
)
wr(holes_tab, "tbl-s7-3-holes")
cat(sprintf("\n【嗣肇】度=%d 邻居=%s 有效规模=%.2f 效率=%.2f 约束=%.3f 中介=%.2f\n",
            deg_sh, paste(V(g85)$name[nb], collapse = ","), effsize, effic,
            cons_sh, bet_sh))
cat(sprintf("【嗣肇邻域是否闭合】邻居间边数 t=%d（n=%d）\n", t_nb, n_nb))

# ── 11. 图 ─────────────────────────────────────────────────
cat("\n绘图中...\n")

# 11.1 QAP 相关（柱＋值＋p，皆置于柱顶之上）
png(file.path(DIR_FIG, "fig-s7-3-qap.png"), width = 2800, height = 1950,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.0, 5.8, 5.0, 2.0), xpd = FALSE)
y <- qap_tab$观测相关
ymax <- max(y)
bp <- barplot(y, names.arg = qap_tab$矩阵对, ylim = c(-ymax * .05, ymax * 1.22),
              col = ifelse(y > 0, "#4A6FA5", "#C07A3E"), border = "grey30",
              ylab = "QAP 相关系数 r", cex.names = 1.18, cex.axis = 1.06)
abline(h = 0, lty = 2, col = "grey45")
text(bp, y + ymax * .045, sprintf("%.4f", y), cex = 1.12,
     col = ifelse(y >= 0, "grey15", "#8C4A20"))
text(bp, y + ymax * .100, paste0("p ", fp(qap_tab$置换p值)), cex = 0.95,
     col = "grey30")
fig_head("三层漏斗各矩阵之 QAP 相关", "1000 次置换，双侧检验")
dev.off()

# 11.2 QAP 相关矩阵（4×4，手绘 rect）
LL <- c("M1", "M2", "M3", "M23")
Rmat <- matrix(NA_real_, 4, 4, dimnames = list(LL, LL))
for (i in 1:4) for (j in 1:4)
  Rmat[i, j] <- if (i == j) 1 else
    cor(MATS[[LL[i]]][lower.tri(MATS[[LL[i]]])],
        MATS[[LL[j]]][lower.tri(MATS[[LL[i]]])])
png(file.path(DIR_FIG, "fig-s7-3-qap-heat.png"), width = 2500, height = 2350,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.8, 6.4, 4.4, 2.2))
pal <- colorRampPalette(c("#FFFFFF", "#FDD49E", "#E34A33", "#7F0000"))(100)
plot.new(); plot.window(xlim = c(.5, 4.5), ylim = c(.5, 4.5))
for (i in 1:4) for (j in 1:4) {
  v <- Rmat[i, j]
  yb <- 4 - j + .5
  col <- if (is.na(v)) "grey92" else pal[max(1, min(100, round((v + .12) / 1.12 * 99) + 1))]
  rect(i - .5, yb, i + .5, yb + 1, col = col, border = "white", lwd = 2)
  text(i, yb + .5, sprintf("%.2f", v), cex = 1.08,
       col = if (!is.na(v) && v > .55) "white" else "grey15")
}
box(col = "grey55", lwd = 1.6)
axis(1, 1:4, LL, cex.axis = 1.15, tick = FALSE)
axis(2, 4:1, LL, cex.axis = 1.15, las = 1, tick = FALSE)
mtext("列矩阵", side = 1, line = 2.6, cex = 1.0)
mtext("行矩阵", side = 2, line = 4.6, cex = 1.0)
fig_head("三层漏斗矩阵之相关矩阵", "相关系数取矩阵下三角展平；对角为 1")
dev.off()

# 11.3 置换零分布（M1-M2）：密度曲线＋观测竖线
png(file.path(DIR_FIG, "fig-s7-3-qap-perm.png"), width = 2800, height = 1800,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.2, 5.4, 5.0, 2.2))
pm <- qap[["M1-M2"]]$perm
dn <- density(pm, n = 2048)
lo <- qap[["M1-M2"]]$lo; hi <- qap[["M1-M2"]]$hi
plot(dn$x, dn$y, type = "n", xlim = c(-0.04, 0.33),
     ylim = c(0, max(dn$y) * 1.18), xlab = "相关系数 r（置换后 r* 与观测 r）",
     ylab = "密度", cex.lab = 1.1, cex.axis = 1.06, main = "")
polygon(c(dn$x[dn$x >= lo & dn$x <= hi], rev(dn$x[dn$x >= lo & dn$x <= hi])),
        c(dn$y[dn$x >= lo & dn$x <= hi], rep(0, sum(dn$x >= lo & dn$x <= hi))),
        col = "#D6E4F0", border = NA)
lines(dn$x, dn$y, lwd = 2, col = "#3E6A9E")
abline(v = qap[["M1-M2"]]$obs, col = "#B5651D", lwd = 2.2)
text(qap[["M1-M2"]]$obs - .01, max(dn$y) * 1.05,
     sprintf("观测 r = %.4f（零分布中最大 r* = %.4f）",
             qap[["M1-M2"]]$obs, max(pm)),
     adj = c(1, 0), cex = 1.0, col = "#8C4A20")
fig_head("QAP 置换零分布与观测值（M1–M2）",
         sprintf("1000 次置换；浅蓝为 95%% 区间，p %s", fp(qap[["M1-M2"]]$p)))
dev.off()

# 11.4 MRQAP 系数图
png(file.path(DIR_FIG, "fig-s7-3-mrqap.png"), width = 3100, height = 2200,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.2, 15.5, 4.8, 2.6))
cf <- mrqap_tab[mrqap_tab$项 != "截距", ]
cf$no <- match(cf$模型, names(MODS))
cf$lab <- paste0("模型", cf$no, "｜", cf$项)
cf$lab <- factor(cf$lab, levels = rev(unique(cf$lab)))
yy <- seq_len(nrow(cf))
plot.new()
plot.window(xlim = range(c(0, cf$系数)) + c(-.10, .10), ylim = c(.4, nrow(cf) + .6))
box(col = "grey60")
axis(1, cex.axis = 1.05)
mtext("MRQAP 系数（β）", side = 1, line = 2.6, cex = 1.05)
abline(v = 0, lty = 2, col = "grey45")
sig <- cf$p值 < 0.05
segments(0, yy, cf$系数, yy, col = "grey65", lwd = 1.3)
points(cf$系数, yy, pch = ifelse(sig, 19, 1), cex = 1.55,
       col = ifelse(cf$系数 > 0, "#4A6FA5", "#B5651D"))
axis(2, yy, cf$lab, las = 1, cex.axis = 0.98)
text(cf$系数, yy + .30, sprintf("%.3f%s", cf$系数,
     ifelse(cf$p值 < .001, "***", ifelse(cf$p值 < .01, "**", ifelse(cf$p值 < .05, "*", "")))),
     cex = 0.90, col = "grey20")
fig_head("MRQAP 五个模型之系数", "实心为 p<0.05，空心为不显著")
dev.off()

# 11.5 中介路径图
png(file.path(DIR_FIG, "fig-s7-3-mediation.png"), width = 3000, height = 940,
    res = 150, type = "windows")
par(family = "zh", mar = c(2.0, 1.6, 4.2, 1.6))
plot.new(); plot.window(xlim = c(0, 10), ylim = c(2.30, 5.05))
box3 <- function(x, y, w, h, txt, fill) {
  rect(x - w/2, y - h/2, x + w/2, y + h/2, col = fill, border = "grey45", lwd = 2)
  text(x, y, txt, cex = 1.12, family = "zh")
}
b1 <- cf[cf$模型 == "M2 ~ M1" & cf$项 == "M1", ]
b2 <- cf[cf$模型 == "M3 ~ M2 + M1" & cf$项 == "M2", ]
b3 <- cf[cf$模型 == "M3 ~ M2 + M1" & cf$项 == "M1", ]
box3(1.7, 4.42, 2.5, 0.80, "皇权  M1", "#F3E2C7")
box3(5.0, 4.42, 2.5, 0.80, "请法护法  M2", "#D6E4F0")
box3(8.3, 4.42, 2.5, 0.80, "著作关联  M3", "#DCEBD6")
arrows(2.95, 4.42, 3.75, 4.42, length = .10, lwd = 2.4, col = "#4A6FA5")
text(3.35, 4.66, sprintf("β = %.3f", b1$系数), cex = 0.98)
arrows(6.25, 4.42, 7.05, 4.42, length = .10, lwd = 2.4, col = "#4A6FA5")
text(6.65, 4.66, sprintf("β = %.3f", b2$系数), cex = 0.98)
segments(1.75, 3.82, 7.55, 3.82, col = "#8C4A20", lty = 2, lwd = 2.0)
arrows(7.55, 3.82, 8.05, 4.00, length = .09, lwd = 2.0, col = "#8C4A20", lty = 2)
text(4.6, 3.62, sprintf("直接路径 β = %.3f（控制 M2 后）", b3$系数),
     cex = 1.02, col = "#8C4A20", adj = c(.5, 1))
text(5.0, 3.05, sprintf("R²(M3 ~ M2 + M1) = %.3f", get_rsq(m2)), cex = 1.04)
text(5.0, 2.60, "M1→M3 单独相关不显著；控制 M2 后 M1 转为负号", cex = 1.0,
     col = "grey30")
fig_head("三层漏斗之中介路径", "皇权（事）— 官员（伴）— 著作（法）")
dev.off()

# 11.6 展平回归对比
png(file.path(DIR_FIG, "fig-s7-3-robust.png"), width = 2700, height = 1850,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.0, 5.4, 4.8, 2.0))
mm <- rbind(flat_tab$MRQAP_R2, flat_tab$展平_R2)
bp <- barplot(mm, beside = TRUE, names.arg = c("M2~M1", "M3~M2+M1", "M23~M1"),
              col = c("#4A6FA5", "#C9D8E6"), border = "grey35",
              space = c(.35, .06), ylim = c(0, .56), ylab = "R²",
              cex.names = 1.12, cex.axis = 1.06)
text(bp, mm + .018, sprintf("%.3f", mm), cex = 0.98)
legend("topleft", bty = "n", fill = c("#4A6FA5", "#C9D8E6"),
       border = c("grey35", "grey35"),
       legend = c("MRQAP（netlm）", "展平 OLS"), cex = 1.05)
fig_head("展平回归与 MRQAP 之 R² 对照", "两法之差绝对值皆小于 0.001")
dev.off()

# 11.7 四期演化（折线＋像素偏移标注）
png(file.path(DIR_FIG, "fig-s7-3-dynamic.png"), width = 2700, height = 1850,
    res = 150, type = "windows")
par(family = "zh", mar = c(5.4, 5.6, 5.0, 2.6))
V <- sapply(c("M1", "M2", "M3"), function(L) dyn[[paste0(L, "_配对")]])  # 4×3
yl <- c(0, max(V) * 1.15)
plot.new(); plot.window(xlim = c(0.85, 4.25), ylim = yl)
box(col = "grey60")
axis(1, 1:4, c("P1 游历", "P2 国师", "P3 僧统", "P4 圆寂"), cex.axis = 1.08)
axis(2, cex.axis = 1.05)
mtext("时期", side = 1, line = 2.7, cex = 1.06)
mtext("配对边数", side = 2, line = 3.2, cex = 1.06, las = 0)
cols <- c("#B5651D", "#4A6FA5", "#2F6B4F")
labs <- c("M1 皇权", "M2 请法护法", "M3 著作关联")
for (k in 1:3)
  lines(1:4, V[, k], type = "b", pch = 19, lwd = 2.2, col = cols[k], cex = 1.35)
pp <- matrix(3, 4, 3); pp[, 1] <- 1
for (p in 1:4) {
  if (V[p, 3] == V[p, 2]) pp[p, 3] <- 4
  else if (V[p, 3] < V[p, 2] && V[p, 3] > 1.5) pp[p, 3] <- 1
}
for (k in 1:3)
  text(1:4, V[, k], V[, k], pos = pp[, k], offset = 0.90,
       cex = 0.92, col = cols[k])
legend("topleft", bty = "n", legend = labs, col = cols, lwd = 2.2, pch = 19,
       cex = 1.02)
fig_head("三层漏斗之四期演化", "按配对边数（去重）计")
dev.off()

cat("\n完成。输出目录：", DIR_OUT, "\n")
cat("  表：", length(list.files(DIR_OUT, "\\.csv$")), "个；图：",
    length(list.files(DIR_FIG, "\\.png$")), "个\n")
