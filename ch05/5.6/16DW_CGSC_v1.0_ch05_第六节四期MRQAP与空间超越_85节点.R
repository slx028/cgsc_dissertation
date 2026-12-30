# =============================================================================
# 16DW_CGSC_v1.0_ch05_第六节四期MRQAP与空间超越_85节点.R
#   论文位置：ch05-GIS.qmd 第六节「制度性空间超越」（表1 四期拓扑、表2 MRQAP、
#             七张图 fig-four-periods-overview / fig-distance-evolution /
#             spatial_distribution_P1..P4 / fig-distance-boxplot）
#   方法依据：本节「三、研究设计」（史料四期重构、Haversine 地理矩阵、
#             MRQAP 模型 1-3），原文写明 sna::netlm、置换 500 次、digraph
#
#   单向流程：源数据（nodes85+edges(p1-p4).xlsx + 66to6 映射）
#             -> 本脚本 -> _output/tbl-h6-*.csv 与 _output/output_第六节MRQAP/*.png
#             -> qmd 用 read.csv / include_graphics 渲染
#
#   变量操作化（照本节原文，不另行发挥）：
#     Y      关系权重矩阵：见面 3 / 书信 2 / 同属译场 1；同一节点对多种关系累加
#             （六类映射的三档折算见下 WT）
#     Identity 身份同质性：同为僧人/官员/皇帝 = 1
#     Time     时间邻近性：1/(|出生年差|+1)，出生年缺失取全样本中位数
#     Chengguan 澄观连接：任一端点为 MO00（A001755）= 1
#     Geo      地理邻近性：Haversine 大圆距离（R=6371km），Geo=1/(d+1)，标准化至 [0,1]
#              坐标取出生地经纬度；缺失者以所属道治所经纬度替代
#     Circuit  同道同质性：同属唐代十道 = 1
#     CG_Geo   Chengguan×Geo 交互项
#
#   六类→三档权重（WT）：师承法脉/请法往来/政治系统/同门寺务 = 见面 3；
#                        文本著作 = 书信 2；译场协作 = 同属译场 1
#   输出（_output）：
#     tbl-h6-topology.csv   表1 四期网络拓扑
#     tbl-h6-mrqap.csv      表2 四期 × 模型1-3 的 MRQAP 系数与置换 p
#     tbl-h6-distance.csv   四期连接距离统计（全部 / 澄观）
#     output_第六节MRQAP/   七张图 + 运行日志.txt
# =============================================================================

rm(list = ls())
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.6"
if (!dir.exists(BASE)) BASE <- getwd()
OUT  <- file.path(BASE, "_output/output_第六节MRQAP")
TBL  <- file.path(BASE, "_output")
XL   <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
MAP  <- file.path(BASE, "ch01_关系类型_66to6_映射.csv")

dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
dir.create(TBL, recursive = TRUE, showWarnings = FALSE)

sink(file.path(OUT, "运行日志.txt"), split = TRUE)
say <- function(...) cat(..., "\n", sep = "")

suppressPackageStartupMessages({
  library(readxl); library(sna); library(igraph)
})
set.seed(20261114)

say("=== 16DW 第六节 四期 MRQAP 与制度性空间超越（85 节点口径）===")
say("源数据：", basename(XL), "；映射：", basename(MAP))
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))

# ---------- 1. 源数据 ----------
nd <- as.data.frame(readxl::read_excel(XL, sheet = "nodes_total"))
co <- as.data.frame(readxl::read_excel(XL, sheet = "nodes_坐标"))
mp <- read.csv(MAP, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)

PERIODS <- c("P1", "P2", "P3", "P4")
PYR     <- c(P1 = "738—768", P2 = "769—799", P3 = "800—810", P4 = "811—839")

say("\n节点表：", nrow(nd), " 行；坐标表：", nrow(co), " 行；映射表：", nrow(mp), " 类")

# 六类→三档权重
WT <- c(师承法脉 = 3, 请法往来 = 3, 政治系统 = 3, 同门寺务 = 3, 文本著作 = 2, 译场协作 = 1)
cls_of <- setNames(mp$归入类别, mp$原始关系类型)
stopifnot(all(cls_of %in% names(WT)))

# ---------- 2. 工具函数 ----------
hav <- function(lo1, la1, lo2, la2) {
  R <- 6371
  p1 <- la1 * pi / 180; p2 <- la2 * pi / 180
  dp <- (la2 - la1) * pi / 180; dl <- (lo2 - lo1) * pi / 180
  a <- sin(dp / 2)^2 + cos(p1) * cos(p2) * sin(dl / 2)^2
  2 * R * asin(pmin(1, sqrt(a)))
}

# 坐标：出生地优先，缺则所属道治所，再缺则该期有效坐标中位数
get_xy <- function(ids) {
  i <- match(ids, co$id)
  lon <- co$`出生地经度`[i]; lat <- co$`出生地纬度`[i]
  bad <- is.na(lon) | is.na(lat)
  lon[bad] <- co$`所属道_经度`[i][bad]; lat[bad] <- co$`所属道_纬度`[i][bad]
  bad2 <- is.na(lon) | is.na(lat)
  if (any(bad2)) { lon[bad2] <- median(lon[!bad2]); lat[bad2] <- median(lat[!bad2]) }
  list(lon = lon, lat = lat, imputed = sum(bad2), daofallback = sum(bad))
}

# 对照口径：一律用所属道治所经纬度
get_xy_dao <- function(ids) {
  i <- match(ids, co$id)
  lon <- co$`所属道_经度`[i]; lat <- co$`所属道_纬度`[i]
  bad <- is.na(lon) | is.na(lat)
  if (any(bad)) { lon[bad] <- median(lon[!bad]); lat[bad] <- median(lat[!bad]) }
  list(lon = lon, lat = lat, imputed = sum(bad))
}

# ---------- 3. 四期子网与变量矩阵 ----------
res_topo <- list(); res_mrqap <- list(); res_dist <- list()

for (pk in PERIODS) {
  say("\n---- ", pk, "（", PYR[[pk]], "）----")
  nsheet <- paste0(pk, "_nodes"); esheet <- paste0(pk, "_edges")
  nk <- as.data.frame(readxl::read_excel(XL, sheet = nsheet))
  ek <- as.data.frame(readxl::read_excel(XL, sheet = esheet))

  ids <- trimws(as.character(nk$id)); ids <- ids[!is.na(ids) & ids != ""]
  ek$source <- trimws(as.character(ek$source)); ek$target <- trimws(as.character(ek$target))
  keep <- ek$source %in% ids & ek$target %in% ids & ek$source != ek$target
  if (any(!keep)) say("  丢弃端点不在本期节点集的记录：", sum(!keep), " 条")
  ek <- ek[keep, , drop = FALSE]

  n <- length(ids)
  say("  节点 ", n, "；关系记录 ", nrow(ek))

  # Y：加权累加
  w <- WT[cls_of[ek$relationship_type]]
  if (any(is.na(w))) {
    say("  未映射关系类型：", paste(unique(ek$relationship_type[is.na(w)]), collapse = "、"))
    w[is.na(w)] <- 3
  }
  Y <- matrix(0, n, n, dimnames = list(ids, ids))
  for (i in seq_len(nrow(ek))) {
    if (w[i] > Y[ek$source[i], ek$target[i]]) Y[ek$source[i], ek$target[i]] <- w[i]
  }

  # 拓扑指标（表1）
  E <- sum(Y > 0)
  dens <- E / (n * (n - 1))
  meandeg <- 2 * E / n
  gu <- igraph::graph_from_adjacency_matrix((Y > 0) * 1, mode = "directed")
  cc <- igraph::transitivity(igraph::as_undirected(gu), type = "global")
  cg <- "MO00"
  cgdeg <- sum(Y[cg, ] > 0) + sum(Y[, cg] > 0)

  # 坐标与距离（两个口径并列：出生地经纬度 / 所属道治所）
  xy  <- get_xy(ids)          # 出生地优先，缺则道治所，再缺期中位数
  xy2 <- get_xy_dao(ids)      # 所属道治所优先，缺则期中位数
  if (xy$daofallback > 0) say("  出生地口径：以道治所补 ", xy$daofallback, " 人")
  if (xy$imputed > 0) say("  出生地口径：仍缺以期中位数补 ", xy$imputed, " 人")
  if (xy2$imputed > 0) say("  道治所口径：缺以期中位数补 ", xy2$imputed, " 人")
  look <- match(ids, co$id)
  circuit <- as.character(co$所属道[look]); circuit[is.na(circuit)] <- "未知"

  D1 <- matrix(0, n, n, dimnames = list(ids, ids))
  D2 <- matrix(0, n, n, dimnames = list(ids, ids))
  for (i in seq_len(n)) for (j in seq_len(n)) if (i != j) {
    D1[i, j] <- hav(xy$lon[i],  xy$lat[i],  xy$lon[j],  xy$lat[j])
    D2[i, j] <- hav(xy2$lon[i], xy2$lat[i], xy2$lon[j], xy2$lat[j])
  }
  D <- D1   # MRQAP 地理变量沿用出生地口径

  # 距离统计（有向记录，两口径）
  dcalc <- function(Dm) {
    de <- numeric(0); dcg <- numeric(0)
    for (i in seq_len(nrow(ek))) {
      s <- ek$source[i]; t <- ek$target[i]; d <- Dm[s, t]
      de <- c(de, d)
      if (s == cg || t == cg) dcg <- c(dcg, d)
    }
    list(de = de, dcg = dcg)
  }
  st1 <- dcalc(D1); st2 <- dcalc(D2)

  res_dist[[pk]] <- data.frame(
    时期 = pk, 区间 = PYR[[pk]], 连接数 = length(st1$de),
    平均距离km_出生地 = round(mean(st1$de)), 中位距离km_出生地 = round(median(st1$de)),
    平均距离km_道治所 = round(mean(st2$de)), 中位距离km_道治所 = round(median(st2$de)),
    澄观连接数 = length(st1$dcg),
    澄观平均距离km_出生地 = round(mean(st1$dcg)), 澄观中位距离km_出生地 = round(median(st1$dcg)),
    澄观平均距离km_道治所 = round(mean(st2$dcg)), 澄观中位距离km_道治所 = round(median(st2$dcg)),
    stringsAsFactors = FALSE)

  res_topo[[pk]] <- data.frame(
    时期 = pk, 区间 = PYR[[pk]], 节点数 = n, 关系记录数 = E,
    网络密度 = round(dens, 3), 平均度数 = round(meandeg, 2),
    全局聚类系数 = round(cc, 3),
    澄观度数 = cgdeg,
    澄观连接平均距离km_出生地 = round(mean(st1$dcg)),
    澄观连接平均距离km_道治所 = round(mean(st2$dcg)),
    stringsAsFactors = FALSE)
  say("  有向密度 ", sprintf("%.3f", dens), "；平均度 ", sprintf("%.2f", meandeg),
      "；全局聚类 ", sprintf("%.3f", cc), "；澄观度 ", cgdeg,
      "；澄观连接均距 出生地 ", round(mean(st1$dcg)), " km / 道治所 ",
      round(mean(st2$dcg)), " km")

  # 解释变量矩阵
  idn <- nd$身份[match(ids, nd$id)]; idn[is.na(idn)] <- "未知"
  X_Identity <- outer(idn, idn, "==") * 1; diag(X_Identity) <- 0
  birth <- nd$birth_year[match(ids, nd$id)]
  bmed <- median(birth, na.rm = TRUE); birth[is.na(birth)] <- bmed
  X_Time <- 1 / (abs(outer(birth, birth, "-")) + 1); diag(X_Time) <- 0
  X_Chengguan <- matrix(0, n, n, dimnames = list(ids, ids))
  X_Chengguan[cg, ] <- 1; X_Chengguan[, cg] <- 1; diag(X_Chengguan) <- 0
  Graw <- 1 / (D + 1); diag(Graw) <- NA
  rng <- range(Graw, na.rm = TRUE)
  X_Geo <- (Graw - rng[1]) / diff(rng); diag(X_Geo) <- 0
  X_Circuit <- outer(circuit, circuit, "==") * 1; diag(X_Circuit) <- 0
  X_CGGeo <- X_Chengguan * X_Geo

  XS <- list(Identity = X_Identity, Time = X_Time, Chengguan = X_Chengguan,
             Geo = X_Geo, Circuit = X_Circuit, CG_Geo = X_CGGeo)
  MODELS <- list(
    "模型1" = c("Identity", "Time", "Chengguan"),
    "模型2" = c("Identity", "Time", "Chengguan", "Geo", "Circuit"),
    "模型3" = c("Identity", "Time", "Chengguan", "Geo", "Circuit", "CG_Geo"))

  yv <- as.vector(Y); xv <- lapply(XS, as.vector)
  sdy <- sd(yv)

  for (mn in names(MODELS)) {
    vs <- MODELS[[mn]]
    Xl <- XS[vs]
    t0 <- Sys.time()
    fit <- sna::netlm(Y, Xl, mode = "digraph", diag = FALSE,
                      reps = 500, nullhyp = "qapspp")
    el <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    cf <- as.numeric(fit$coefficients)
    pv <- as.numeric(fit$pgreqabs)[-1]; names(pv) <- vs
    num <- cf[-1]; names(num) <- vs
    std <- num * sapply(Xl, function(m) sd(as.vector(m))) / sdy
    dfv <- data.frame(y = yv, as.data.frame(xv[vs]))
    r2 <- summary(stats::lm(y ~ ., data = dfv))$r.squared
    say("  ", mn, " (", el, "s) R2=", sprintf("%.4f", r2))
    for (v in vs) say("     ", v, " b=", sprintf("%.3f", num[v]),
                      " beta=", sprintf("%.3f", std[v]),
                      " p=", sprintf("%.3f", pv[v]))
    res_mrqap[[paste(pk, mn)]] <- data.frame(
      时期 = pk, 区间 = PYR[[pk]], 模型 = mn, 变量 = vs,
      系数b = round(num, 3), 标准化beta = round(std, 3),
      置换p = round(pv, 3), 常数项 = round(cf[1], 3),
      R2 = round(r2, 4), 二元组数 = n * (n - 1), 置换次数 = 500,
      stringsAsFactors = FALSE)
  }

  # ---------- 图：本期连接距离分布（红＝涉及澄观） ----------
  png(file.path(OUT, sprintf("spatial_distribution_%s.png", pk)),
      width = 1700, height = 1250, res = 200)
  par(mar = c(4.6, 4.6, 3.4, 2.2))
  top_d <- max(st1$de, st2$de, na.rm = TRUE)
  brk <- seq(0, ceiling(top_d / 100) * 100, by = 100)
  hi_all <- hist(st1$de, breaks = brk, plot = FALSE)
  hi_cg  <- hist(st1$dcg, breaks = brk, plot = FALSE)
  plot(hi_all, col = "grey88", border = "grey45",
       xlab = "连接地理距离（km）", ylab = "连接数",
       main = sprintf("%s 期（%s）连接距离分布：共 %d 条，其中涉及澄观 %d 条",
                      pk, PYR[[pk]], length(st1$de), length(st1$dcg)))
  plot(hi_cg, col = rgb(0.69, 0.23, 0.18, 0.65), border = "grey20", add = TRUE)
  abline(v = median(st1$de), col = "grey30", lty = 3, lwd = 1.4)
  abline(v = mean(st1$dcg), col = "#B03A2E", lty = 2, lwd = 1.6)
  legend("topright",
         legend = c("全部连接", "涉及澄观", "全网中位", "澄观均值"),
         fill = c("grey88", rgb(0.69, 0.23, 0.18, 0.65), NA, NA),
         border = c("grey45", "grey20", NA, NA),
         lty = c(NA, NA, 3, 2), lwd = c(NA, NA, 1.4, 1.6),
         col = c(NA, NA, "grey30", "#B03A2E"), bty = "n", cex = 0.85)
  dev.off()
}

`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

# ---------- 4. 汇总导出 ----------
topo <- do.call(rbind, res_topo); rownames(topo) <- NULL
mrq  <- do.call(rbind, res_mrqap); rownames(mrq) <- NULL
dtab <- do.call(rbind, res_dist); rownames(dtab) <- NULL

write.csv(topo, file.path(TBL, "tbl-h6-topology.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(mrq,  file.path(TBL, "tbl-h6-mrqap.csv"),     row.names = FALSE, fileEncoding = "UTF-8")
write.csv(dtab, file.path(TBL, "tbl-h6-distance.csv"),  row.names = FALSE, fileEncoding = "UTF-8")

say("\n=== 表1 四期网络拓扑 ==="); print(topo, row.names = FALSE)
say("\n=== 距离统计 ==="); print(dtab, row.names = FALSE)
say("\n=== 模型3 地理与交互项 ===")
print(mrq[mrq$模型 == "模型3" & mrq$变量 %in% c("Geo", "CG_Geo", "Chengguan"),
          c("时期", "变量", "系数b", "标准化beta", "置换p", "R2")], row.names = FALSE)

# ---------- 5. 图：四期总览 / 距离演化 / 距离箱线 ----------
# 5.1 四期总览（2×2 地理网络）
png(file.path(OUT, "fig_four_periods_overview.png"), width = 2100, height = 1600, res = 200)
par(mfrow = c(2, 2), mar = c(3.6, 4.0, 3.0, 1.6))
for (pk in PERIODS) {
  nk <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_nodes")))
  ek <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_edges")))
  ids <- trimws(as.character(nk$id))
  ek$source <- trimws(as.character(ek$source)); ek$target <- trimws(as.character(ek$target))
  ek <- ek[ek$source %in% ids & ek$target %in% ids & ek$source != ek$target, ]
  xy <- get_xy(ids)
  Y <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  for (i in seq_len(nrow(ek))) if (ek$source[i] != ek$target[i])
    Y[ek$source[i], ek$target[i]] <- 1
  deg <- rowSums(Y) + colSums(Y)
  plot(xy$lon, xy$lat, type = "n", xlim = range(xy$lon) + c(-3, 3),
       ylim = range(xy$lat) + c(-2, 2), xlab = "", ylab = "",
       main = sprintf("%s（%s）｜%d 节点｜%d 关系", pk, PYR[[pk]], length(ids), nrow(ek)))
  segments(xy$lon[match(ek$source, ids)], xy$lat[match(ek$source, ids)],
           xy$lon[match(ek$target, ids)], xy$lat[match(ek$target, ids)],
           col = "grey60", lwd = 0.55)
  points(xy$lon, xy$lat, pch = 21, bg = ifelse(ids == "MO00", "#B03A2E", "grey85"),
         col = "grey25", cex = 0.9 + 0.3 * sqrt(deg / max(deg) * 6))
}
dev.off()

# 5.2 距离演化
png(file.path(OUT, "fig_distance_evolution.png"), width = 1900, height = 1200, res = 200)
par(mar = c(5.2, 5.6, 3.6, 2.0))
ylab_rng <- range(c(dtab$平均距离km_出生地, dtab$澄观平均距离km_出生地,
                    dtab$澄观平均距离km_道治所)) + c(-120, 120)
plot(seq_along(PERIODS), dtab$澄观平均距离km_出生地, type = "b", pch = 17, lwd = 2.4,
     col = "#B03A2E", xaxt = "n", xlim = c(0.8, 4.2), ylim = ylab_rng,
     xlab = "时期", ylab = "连接地理距离（km）",
     main = "澄观连接地理距离的四期演化")
axis(1, at = seq_along(PERIODS),
     labels = sprintf("%s\n%s", PERIODS, PYR[PERIODS]), cex.axis = 0.9)
lines(seq_along(PERIODS), dtab$澄观平均距离km_道治所, type = "b", pch = 2, lwd = 1.8,
      col = "#B03A2E", lty = 2)
lines(seq_along(PERIODS), dtab$平均距离km_出生地, type = "b", pch = 19, lwd = 2, col = "grey35")
legend("bottomright",
       legend = c("澄观连接（出生地口径）", "澄观连接（道治所口径）", "全网连接（出生地口径）"),
       col = c("#B03A2E", "#B03A2E", "grey35"), pch = c(17, 2, 19),
       lty = c(1, 2, 1), bty = "n", cex = 0.95)
dev.off()

# 5.3 距离箱线
alld <- list()
for (pk in PERIODS) {
  ek <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_edges")))
  nk <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_nodes")))
  ids <- trimws(as.character(nk$id))
  ek$source <- trimws(as.character(ek$source)); ek$target <- trimws(as.character(ek$target))
  ek <- ek[ek$source %in% ids & ek$target %in% ids & ek$source != ek$target, ]
  xy <- get_xy(ids)
  alld[[pk]] <- hav(xy$lon[match(ek$source, ids)], xy$lat[match(ek$source, ids)],
                    xy$lon[match(ek$target, ids)], xy$lat[match(ek$target, ids)])
}
png(file.path(OUT, "fig_distance_boxplot.png"), width = 1700, height = 1200, res = 200)
par(mar = c(5.0, 5.4, 3.4, 2.0))
boxplot(alld, names = sprintf("%s\n%s", PERIODS, PYR[PERIODS]),
        col = "grey92", border = "grey30", ylab = "连接地理距离（km）",
        main = "四期连接距离分布")
cgd <- list()
for (pk in PERIODS) {
  ek <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_edges")))
  nk <- as.data.frame(readxl::read_excel(XL, sheet = paste0(pk, "_nodes")))
  ids <- trimws(as.character(nk$id))
  ek$source <- trimws(as.character(ek$source)); ek$target <- trimws(as.character(ek$target))
  ek <- ek[ek$source %in% ids & ek$target %in% ids & ek$source != ek$target, ]
  xy <- get_xy(ids)
  cgd[[pk]] <- hav(xy$lon[match(ek$source, ids)], xy$lat[match(ek$source, ids)],
                   xy$lon[match(ek$target, ids)], xy$lat[match(ek$target, ids)])
}
points(rep(seq_along(PERIODS), times = sapply(cgd, length)),
       unlist(cgd), pch = 16, cex = 0.5, col = "#B03A2E")
legend("topright", legend = c("全部连接（箱线）", "澄观相关连接（红点）"),
       pch = c(NA, 16), lty = c(1, NA), col = c("grey30", "#B03A2E"),
       lwd = 1, bty = "n", cex = 0.9)
dev.off()

say("\n=== 输出 ===")
say("表：", TBL, "（tbl-h6-topology.csv / tbl-h6-mrqap.csv / tbl-h6-distance.csv）")
say("图：", OUT, "（7 张）")
say("=== 16DW 完成 ===")
sink()
