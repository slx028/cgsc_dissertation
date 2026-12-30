# ============================================================
# 8.10 第八章 第十节 稳健性检验：换权、换种、换样本
# 输入：nodes85+edges(p1-p4).xlsx（只读）、8.1／8.3 之 _output CSV
# 输出：_output 下 5 件 CSV、图表 2 张
# 说明：本节不另建网络，只把第三至五节所用之权、种、样本三事逐一替换，
#       看哪几条结论会翻盘。凡涉随机者皆显式设种，可复现。
# ============================================================

# 0. 路径与环境 -----------------------------------------------------------
BASE <- "D:/cgsc_dissertation/_code chapter/ch08"
OUT  <- file.path(BASE, "8.10/_output")
FIG  <- file.path(OUT, "图表")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

suppressPackageStartupMessages({
  library(readxl); library(ggplot2)
})

wr <- function(x, name) {
  p <- file.path(OUT, paste0(name, ".csv"))
  utils::write.csv(x, p, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(x)
}
say <- function(...) cat(..., "\n", sep = "")

# 1. 读数据 ---------------------------------------------------------------
ed <- as.data.frame(read_excel(file.path(BASE, "nodes85+edges(p1-p4).xlsx"),
                               sheet = "edges_746"))
nd <- as.data.frame(read_excel(file.path(BASE, "nodes85+edges(p1-p4).xlsx"),
                               sheet = "nodes_total"))
names(ed) <- c("source", "target", "label_s", "label_t", "relationship_type",
               "relationship_dir", "period")
ed$period <- as.character(ed$period)
PERIOD <- c("P1", "P2", "P3", "P4")
say("记录 ", nrow(ed), "；类型 ", length(unique(ed$relationship_type)),
    "；期 ", paste(names(table(ed$period)), as.integer(table(ed$period)), sep = "=", collapse = " / "))

CG <- nd$id[grepl("澄观", nd$Label)][1]
say("澄观 id = ", CG)

# 权重规则（8.3 第八阶段落盘）
WP <- file.path(BASE, "8.3/_output/tbl-s8-3-weight-rules.csv")
DS <- file.path(BASE, "8.3/_output/tbl-s8-3-dim-share.csv")
MC <- file.path(BASE, "8.3/_output/tbl-s8-3-mutual-counts.csv")
for (f in c(WP, DS, MC)) if (!file.exists(f)) stop("缺 8.3 输出：", f)
wp <- read.csv(WP, fileEncoding = "UTF-8", check.names = FALSE)
ds3 <- read.csv(DS, fileEncoding = "UTF-8", check.names = FALSE)
mc3 <- read.csv(MC, fileEncoding = "UTF-8", check.names = FALSE)
DIM <- c("认知", "政教", "师承", "交往")

# 2. 三套权重：原权、主维度独热、均分 ---------------------------------------
ed <- merge(ed, wp[, c("类型", DIM, "主维度")], by.x = "relationship_type",
            by.y = "类型", all.x = TRUE, sort = FALSE)
if (any(is.na(ed$认知))) stop("有类型未见于权重表：",
                              paste(unique(ed$relationship_type[is.na(ed$认知)]), collapse = " / "))

kof <- function(r) sum(c(r[["认知"]], r[["政教"]], r[["师承"]], r[["交往"]]) > 0)
ed$k <- apply(ed[, DIM], 1, kof)
ed$wA <- lapply(1:nrow(ed), function(i) as.numeric(ed[i, DIM]))          # 原权
ed$wB <- lapply(1:nrow(ed), function(i) as.numeric(DIM == ed$主维度[i]))  # 独热
ed$wC <- lapply(1:nrow(ed), function(i) {                                # 均分
  v <- as.numeric(ed[i, DIM] > 0) / ed$k[i]; v
})

sumw <- function(w, per) {
  idx <- ed$period == per
  colSums(do.call(rbind, w[idx]))
}
shares <- function(v) round(100 * v / sum(v), 4)

LAB <- c(A = "原权", B = "主维度独热", C = "均分")
sch <- do.call(rbind, lapply(names(LAB), function(s) {
  w <- switch(s, A = ed$wA, B = ed$wB, C = ed$wC)
  do.call(rbind, lapply(PERIOD, function(p) {
    v <- sumw(w, p); ss <- shares(v)
    data.frame(方案 = LAB[[s]], 期 = p, t(ss), 主导维度 = DIM[which.max(ss)],
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}))
names(sch)[3:6] <- paste0(DIM, "占比")
wr(sch, "tbl-s8-10-weight-schemes")
say("三套权重之主导维度：",
    paste(unique(sch$方案), sapply(unique(sch$方案), function(s)
      paste(sch$主导维度[sch$方案 == s], collapse = "/")), sep = "→", collapse = "；"))

# 与原权之比对：方案 A 应与 8.3 dim-share 逐格相符
ds3p <- ds3
ds3p[, paste0(DIM, "占比")] <- 100 * as.matrix(ds3[, paste0(DIM, "占比")])
chk <- merge(sch[sch$方案 == "原权", ], ds3p[, c("期", paste0(DIM, "占比"))], by = "期")
dmax <- max(abs(as.matrix(chk[, paste0(DIM, "占比.x")]) - as.matrix(chk[, paste0(DIM, "占比.y")])))
say("方案A 与 8.3 之 dim-share 最大差 = ", sprintf("%.4f", dmax), " 个百分点")

# 3. 换种与换次数：bootstrap -------------------------------------------------
boot <- function(per, w, B, seed) {
  set.seed(seed)
  idx <- which(ed$period == per)
  W <- do.call(rbind, w[idx])
  n <- length(idx)
  out <- matrix(NA_real_, B, 4)
  for (b in 1:B) {
    s <- sample.int(n, n, replace = TRUE)
    v <- colSums(W[s, , drop = FALSE])
    out[b, ] <- 100 * v / sum(v)
  }
  out
}
SEEDS <- c(20261116, 20261117, 20261118)
BS <- c(200, 500, 1000)
full <- do.call(rbind, lapply(SEEDS, function(sd) do.call(rbind, lapply(BS, function(B)
  do.call(rbind, lapply(PERIOD, function(p) {
    m <- boot(p, ed$wA, B, sd)
    data.frame(种子 = sd, B = B, 期 = p, 维度 = DIM,
               均值 = round(colMeans(m), 4),
               标准差 = round(apply(m, 2, sd), 4),
               CI下 = round(apply(m, 2, quantile, 0.025), 4),
               CI上 = round(apply(m, 2, quantile, 0.975), 4),
               宽度 = round(apply(m, 2, quantile, 0.975) - apply(m, 2, quantile, 0.025), 4),
               stringsAsFactors = FALSE)
  }))))))
wr(full, "tbl-s8-10-boot-full")

bs <- do.call(rbind, lapply(PERIOD, function(p) do.call(rbind, lapply(DIM, function(d) {
  s <- full[full$期 == p & full$维度 == d, ]
  wd <- sapply(BS, function(B) mean(s$宽度[s$B == B]))
  rg <- tapply(s$均值, s$B, function(v) diff(range(v)))
  data.frame(期 = p, 维度 = d, B200 = round(wd[1], 3), B500 = round(wd[2], 3),
             B1000 = round(wd[3], 3), 种子极差 = round(max(rg), 4),
             最小均值 = round(min(s$均值), 2), 最大均值 = round(max(s$均值), 2),
             stringsAsFactors = FALSE)
}))))
wr(bs, "tbl-s8-10-boot-summary")
say("bootstrap：B=500 时认知占比 CI 宽度 ",
    paste(sprintf("%.2f", bs$B500[bs$维度 == "认知"]), collapse = " / "))

# 4. 去澄观：leave-one-out ------------------------------------------------
drop <- ed[!(ed$source == CG | ed$target == CG), ]
loo <- do.call(rbind, lapply(PERIOD, function(p) {
  a <- ed[ed$period == p, ]; b <- drop[drop$period == p, ]
  sa <- shares(colSums(do.call(rbind, a$wA)))
  sb <- shares(colSums(do.call(rbind, b$wA)))
  ca <- as.integer(table(factor(a$主维度, levels = DIM)))
  cb <- as.integer(table(factor(b$主维度, levels = DIM)))
  data.frame(期 = p,
             全样本记录 = nrow(a), 去澄观记录 = nrow(b),
             全样本主导 = DIM[which.max(sa)], 去澄观主导 = DIM[which.max(sb)],
             认知差 = round(sb[1] - sa[1], 2), 政教差 = round(sb[2] - sa[2], 2),
             师承差 = round(sb[3] - sa[3], 2), 交往差 = round(sb[4] - sa[4], 2),
             互斥认知 = cb[1], 互斥政教 = cb[2], 互斥师承 = cb[3], 互斥交往 = cb[4],
             判定 = ifelse(DIM[which.max(sa)] == DIM[which.max(sb)],
                           "主导不变", "主导翻转"),
             stringsAsFactors = FALSE)
}))
wr(loo, "tbl-s8-10-drop-chengguan")
say("去澄观：", paste(loo$期, loo$判定, sep = " ", collapse = " / "),
    "；P2 记录 ", loo$全样本记录[2], "→", loo$去澄观记录[2])

# 5. 两方案排序一致：加权 vs 互斥 -----------------------------------------
tw <- do.call(rbind, lapply(PERIOD, function(p) {
  a <- ds3[ds3$期 == p, paste0(DIM, "占比")]
  b <- as.numeric(mc3[mc3$期 == p, DIM]); b <- 100 * b / sum(b)
  data.frame(期 = p,
             加权主导 = DIM[which.max(a)], 互斥主导 = DIM[which.max(b)],
             加权_认知 = round(100 * a[1], 2), 加权_政教 = round(100 * a[2], 2),
             加权_师承 = round(100 * a[3], 2), 加权_交往 = round(100 * a[4], 2),
             互斥_认知 = round(b[1], 2), 互斥_政教 = round(b[2], 2),
             互斥_师承 = round(b[3], 2), 互斥_交往 = round(b[4], 2),
             Spearman = round(cor(as.numeric(a), b, method = "spearman"), 4),
             判定 = ifelse(DIM[which.max(a)] == DIM[which.max(b)], "同", "异"),
             stringsAsFactors = FALSE)
}))
wr(tw, "tbl-s8-10-two-schemes")
say("两方案：", paste(tw$期, tw$判定, sprintf("%.2f", tw$Spearman), sep = " ", collapse = " / "))

# 5b. 两套编码互校：8.3 之四支主维度 对 8.6 之三维旗标 ----------------
CB <- file.path(BASE, "8.6/_output/tbl-s8-6-dim-codebook.csv")
if (file.exists(CB)) {
  cb <- read.csv(CB, fileEncoding = "UTF-8", check.names = FALSE)
  names(cb)[1] <- "类型"
  m <- merge(cb, wp[, c("类型", "主维度")], by = "类型", all = FALSE)
  cc <- do.call(rbind, lapply(DIM, function(d) {
    s <- m[m$主维度 == d, ]
    data.frame(主维度 = d, 类型数 = nrow(s),
               结构内 = sum(s$STR), 关系内 = sum(s$REL), 认知内 = sum(s$COG),
               多归属 = sum(rowSums(s[, c("STR", "REL", "COG")]) > 1),
               全然不交 = sum(rowSums(s[, c("STR", "REL", "COG")]) == 0),
               stringsAsFactors = FALSE)
  }))
  wr(cc, "tbl-s8-10-code-cross")
  say("编码互校：66 类两套编码皆见；",
      paste(cc$主维度, "主维度", cc$类型数, "类中", cc$结构内, "入结构、", cc$关系内,
            "入关系、", cc$认知内, "入认知", sep = " ", collapse = "；"))
} else {
  say("告警：未见 8.6 之 codebook，编码互校跳过")
}

# 6. GOF 复核 -------------------------------------------------------------
GF <- file.path(BASE, "8.1/_output/tbl-s8-1-gof.csv")
gof <- read.csv(GF, fileEncoding = "UTF-8", check.names = FALSE)
g12 <- gof[gof$期 %in% c("P2", "P3", "P4"), ]
pass <- sum(g12$判定 == "通过"); fail <- sum(g12$判定 != "通过")
gr <- data.frame(
  检验 = c("结构项（边数、平均度）", "闭合项（三角数、传递性）", "合计（十二项）"),
  通过 = c(sum(g12$判定 == "通过" & g12$统计量 %in% c("边数", "平均度")),
           sum(g12$判定 == "通过" & g12$统计量 %in% c("三角数", "传递性")), pass),
  偏离 = c(sum(g12$判定 != "通过" & g12$统计量 %in% c("边数", "平均度")),
           sum(g12$判定 != "通过" & g12$统计量 %in% c("三角数", "传递性")), fail),
  合计 = c(6, 6, 12),
  备注 = c("三期末项皆在 2 个标准化偏差之内",
           "唯 P4 之三角数勉强及格；传递性三期皆偏",
           "判别力之外，闭合结构是主要短板"),
  stringsAsFactors = FALSE)
wr(gr, "tbl-s8-10-gof-recheck")
say("GOF：十二项过 ", pass, " 偏 ", fail)

# 7. 图 --------------------------------------------------------------------
GP <- c("grey15", "grey40", "grey60", "grey80")

# 7.1 bootstrap 均值与 95% CI（B=500，种子 20261116）
b5 <- full[full$B == 500 & full$种子 == 20261116, ]
png(file.path(FIG, "fig-s8-10-boot-ci.png"), width = 1900, height = 1250, res = 220)
par(mar = c(4.4, 5, 3.4, 1.4), las = 1, family = "sans")
xl <- 1:4
yl <- range(c(b5$CI下, b5$CI上))
plot(NA, xlim = c(0.7, 4.3), ylim = c(0, yl[2] * 1.18), xaxt = "n", xlab = "", ylab = "加权占比（%）",
     main = "四支占比之 bootstrap 均值与 95% 区间（B=500）")
axis(1, at = xl, labels = PERIOD)
for (k in seq_along(DIM)) {
  y <- b5$均值[b5$维度 == DIM[k]]
  arrows(xl, b5$CI下[b5$维度 == DIM[k]], xl, b5$CI上[b5$维度 == DIM[k]],
         angle = 90, code = 3, length = 0.045, col = GP[k], lwd = 2)
  lines(xl, y, type = "b", pch = 15 + k, col = GP[k], lwd = 2.2)
}
legend("topright", legend = DIM, col = GP, lty = 1, lwd = 2, pch = 16:19,
       bty = "n", cex = 0.92, horiz = TRUE)
dev.off()

# 7.2 三套权重之比对
png(file.path(FIG, "fig-s8-10-weight-schemes.png"), width = 1900, height = 1150, res = 220)
layout(matrix(1:4, nrow = 1), widths = c(1, 1, 1, 0.62))
par(mar = c(3.4, 2.6, 3.2, 0.8), las = 1, family = "sans", oma = c(1.6, 4.4, 0, 0))
for (s in unique(sch$方案)) {
  sub <- sch[sch$方案 == s, ]
  m <- t(as.matrix(sub[, paste0(DIM, "占比")]))
  barplot(m, beside = TRUE, names.arg = PERIOD, col = GP, border = NA,
          main = s, ylab = if (s == unique(sch$方案)[1]) "占比（%）" else "", cex.names = 0.95)
  abline(h = 0, col = "grey40")
}
plot.new(); par(mar = c(0, 0, 0, 0))
legend("center", legend = DIM, fill = GP, border = NA, bty = "n", cex = 1.0, title = "四支")
dev.off()
say("图二张：fig-s8-10-boot-ci / fig-s8-10-weight-schemes")

# 8. 汇总 ------------------------------------------------------------------
say("\n== 汇总 ==")
say("1 权重：三套方案之主导维度 ", paste(sch$方案, sch$主导维度, sep = "=", collapse = "，"))
say("2 种子：三粒种子 × 三次数，均值极差最大 ", sprintf("%.2f", max(bs$种子极差)), " 个百分点")
say("3 去澄观：P2 记录 ", loo$全样本记录[2], "→", loo$去澄观记录[2],
    "，主导 ", paste(loo$判定, collapse = "/"))
say("4 两方案：主导相合 ", sum(tw$判定 == "同"), "/4，Spearman 最低 ", sprintf("%.2f", min(tw$Spearman)))
say("5 GOF：十二项过 ", pass, " 偏 ", fail, "（闭合项为短板）")
say("\n完成。输出目录：", OUT)

