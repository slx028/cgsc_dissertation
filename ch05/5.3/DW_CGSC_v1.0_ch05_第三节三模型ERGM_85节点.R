# ============================================================
# DW_CGSC_v1.0_ch05_第三节三模型ERGM_85节点
# ch05 第三节「政教网络：从非局域性到制度性空间突破」之 A/B/C 三嵌套模型
#
# 口径（与第四节 16 模型、第五节六类子网一致）：
#   节点 85（僧 46 / 官 30 / 皇 9），关系记录 746 条，累积静态网络
#   （四期记录合并，同一有序点对只保留一条弧；无向关系补反向弧）
#   节点表 5-子网络/chengguan_nodes_cleaned_85.csv（GB18030）
#   城市取 active_at（主要活动地），道取 Circuit
#
# 模型（沿用第三节原设定，未改结构，仅换数据口径）：
#   A = edges + mutual + gwesp(0.25, fixed) + nodematch(僧人) + geo_pol + cg_geo
#   B = A + 同城（city 二元矩阵）
#   C = B + 同道（circuit 二元矩阵）
#
# 输出：_output/output_三模型ERGM/
#   三模型AIC与拟合.csv、三模型系数.csv、网络描述.csv
# ============================================================

options(stringsAsFactors = FALSE)
pkgs <- c("ergm", "network", "sna", "geosphere", "readxl")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.3"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output/output_三模型ERGM")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

# ---- 1. 节点 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE, fileEncoding = "GB18030", check.names = FALSE)
stopifnot(nrow(nodes) == 85)
ids <- nodes$ID
cat("身份分布:\n"); print(table(nodes$身份))
cat("坐标缺失:", sum(is.na(nodes$Longitude) | is.na(nodes$Latitude)), "\n")

# ---- 2. 边与 id 桥 ----
nt <- readxl::read_excel(XLSX, sheet = "nodes_total")
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% ids) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% ids) nt$csv_id[i] <- nt$id[i]
}
bridge <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e <- readxl::read_excel(XLSX, sheet = "edges_746")
e$Source <- bridge$csv_id[match(e$source, bridge$MO)]
e$Target <- bridge$csv_id[match(e$target, bridge$MO)]
stopifnot(!any(is.na(e$Source)), !any(is.na(e$Target)))

# ---- 3. 矩阵 ----
n <- length(ids)
lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
d <- matrix(0, n, n)
for (i in 1:n) for (j in 1:n) if (i != j)
  d[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
d <- (d + t(d)) / 2
logd <- log(d + 1)
pol <- as.numeric(nodes$Political_Status)
polm <- outer(pol, pol, function(x, y) (x + y) / 2)
# 与第四节最优模型（log 设定）同一尺度：地理项取 ln(d+1)
geo <- logd * (1 - polm)
cg <- matrix(0, n, n)
cgidx <- which(ids == "A001755"); stopifnot(length(cgidx) == 1)
cg[cgidx, ] <- 1; cg[, cgidx] <- 1; cg[cgidx, cgidx] <- 0
cg_geo <- logd * cg

city <- as.character(nodes$active_at)
citym <- outer(city, city, function(x, y) as.numeric(!is.na(x) & !is.na(y) & x == y))
diag(citym) <- 0
circ <- as.character(nodes$Circuit)
circm <- outer(circ, circ, function(x, y) as.numeric(!is.na(x) & !is.na(y) & x == y))
diag(circm) <- 0
cat("同城点对数:", sum(citym) / 2, " 同道点对数:", sum(circm) / 2, "\n")

# ---- 4. 静态累积网络 ----
net <- network.initialize(n, directed = TRUE)
network.vertex.names(net) <- ids
set.vertex.attribute(net, "identity", nodes$身份)
set.vertex.attribute(net, "is_monk", as.numeric(nodes$身份 == "僧人"))
seen <- character(0)
for (i in seq_len(nrow(e))) {
  a <- e$Source[i]; b <- e$Target[i]
  if (is.na(a) || is.na(b) || a == b) next
  fi <- which(ids == a); ti <- which(ids == b)
  net[fi, ti] <- 1
  if (e$relationship_dir[i] == "Undirected") net[ti, fi] <- 1
}
set.network.attribute(net, "geo_pol", geo)
set.network.attribute(net, "cg_geo", cg_geo)
set.network.attribute(net, "city", citym)
set.network.attribute(net, "circuit", circm)

adj <- as.matrix(net)
desc <- data.frame(节点数 = n, 关系记录 = nrow(e), 有向弧数 = sum(adj),
                   密度 = round(sum(adj) / (n * (n - 1)), 4),
                   互惠对数 = unname(sna::mutuality(net)),
                   传递性 = round(unname(sna::gtrans(net)), 3),
                   同质性僧人弧比例 = round(mean(adj[cbind(rep(which(nodes$身份 == "僧人"), each = n),
                                                          rep(seq_len(n), times = sum(nodes$身份 == "僧人")))]) , 3))
write.csv(desc, file.path(OUT, "网络描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n网络描述:\n"); print(desc)

# ---- 5. 三模型 ----
forms <- list(
  A = function(nt) nt ~ edges + mutual + gwesp(0.25, fixed = TRUE) +
                      nodematch("is_monk") + edgecov("geo_pol") + edgecov("cg_geo"),
  B = function(nt) nt ~ edges + mutual + gwesp(0.25, fixed = TRUE) +
                      nodematch("is_monk") + edgecov("geo_pol") + edgecov("cg_geo") +
                      edgecov("city"),
  C = function(nt) nt ~ edges + mutual + gwesp(0.25, fixed = TRUE) +
                      nodematch("is_monk") + edgecov("geo_pol") + edgecov("cg_geo") +
                      edgecov("city") + edgecov("circuit")
)

rows <- list(); crows <- list()
for (k in seq_along(forms)) {
  nm <- names(forms)[k]
  fit <- tryCatch(
    ergm(forms[[k]](net), control = control.ergm(seed = 20261113 + k,
                                                 MCMC.burnin = 10000,
                                                 MCMC.interval = 100,
                                                 MCMC.samplesize = 2000)),
    error = function(err) { cat("  ERR", nm, conditionMessage(err), "\n"); NULL })
  if (is.null(fit)) next
  s <- summary(fit)
  rows[[length(rows) + 1]] <- data.frame(模型 = nm,
      AIC = round(s$aic, 1), BIC = round(s$bic, 1),
      logLik = round(as.numeric(logLik(fit)), 1),
      参数数 = length(coef(fit)), 收敛 = "成功")
  cf <- summary(fit)$coefficients
  # ergm 4 的 coefficients 有 5 列：Estimate, Std. Error, MCMC %, z value, Pr(>|z|)
  stopifnot(ncol(cf) >= 5)
  crows[[length(crows) + 1]] <- data.frame(模型 = nm, 项 = rownames(cf),
      估计值 = round(cf[, 1], 3), 标准误 = round(cf[, 2], 3),
      z值 = round(cf[, 4], 2), P值 = signif(cf[, 5], 4),
      MCMC百分比 = cf[, 3], stringsAsFactors = FALSE)
  cat(sprintf("模型%s 完成 AIC=%.1f BIC=%.1f\n", nm, s$aic, s$bic))
}
tab <- do.call(rbind, rows); write.csv(tab, file.path(OUT, "三模型AIC与拟合.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cf <- do.call(rbind, crows); write.csv(cf, file.path(OUT, "三模型系数.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\nAIC/BIC:\n"); print(tab)
cat("\n系数:\n"); print(cf)
cat("\n输出目录:", OUT, "\n")
