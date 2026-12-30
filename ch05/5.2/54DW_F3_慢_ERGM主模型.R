# F3 慢层（约 10 分钟）：ERGM 主模型与子样本拟合
# 由 21 个分段脚本归并而成；各段以 local() 包裹，互不污染命名空间。
# 依赖：同目录 nodes85+edges(p1-p4).xlsx、ch01_关系类型_66to6_映射.csv；输出至 _output
suppressPackageStartupMessages({library(readxl)})

# ========== 来源：05DW_CGSC_v1.0_ch05_子样本ERGM与社区密度_85节点.R ==========
local({
# ============================================================
# DW_CGSC_v1.0_ch05_子样本ERGM与社区密度_85节点.R
#
# 用途：复核 ch05 中两处尚无脚本的旧数——
#   (甲) “政治嵌入（nodecov(Political_Embed)）在皇帝/官员/僧人三个子样本中
#        均显著为正（0.35—0.45），官员0.45、僧人0.35、皇帝0.38”
#   (乙) “社区内部密度（0.100—0.333）远高于社区间密度（0.003—0.089）”
#
# 口径：85 节点（僧46/官30/皇9），746 条关系记录，四期合并之累积静态网络；
#       同一有序点对只留一弧，relationship_dir = Undirected 者补反向弧；
#       政治嵌入 pol_embed：全期无向图中与皇帝相邻计2、与官员相邻计1。
#
# 子样本二解（旧文未言明，故两存之，以备对照）：
#   A1 同身份诱导子网：只留该身份节点，及其相互间的边
#   A2 该身份一阶子网：该身份节点 + 其在全期网络中的直接邻居，及其间所有边
#   两解均拟合 edges + mutual + nodecov(pol_embed) + edgecov(dist_km)
#
# 社区密度：
#   按四期各自 Louvain 分区（种子 20261113），逐社区计
#     内部密度 = 社区内实际边 / 社区内可能点对
#     外部密度 = 该社区向外之边 / 该社区与外部可能点对
#   汇总四期全部社区（规模≥3 者）之最小值—最大值，与旧文区间对看。
#
# 输出：output_子样本与社区/
#   子样本ERGM系数.csv、子样本网络描述.csv、社区内外密度.csv、运行日志.txt
# ============================================================

options(stringsAsFactors = FALSE)
pkgs <- c("ergm", "network", "sna", "geosphere", "readxl", "igraph")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output/output_子样本与社区")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

LOG <- file.path(OUT, "运行日志.txt")
log_lines <- character(0)
say <- function(...) {
  txt <- paste0(...); log_lines <<- c(log_lines, txt); cat(txt, "\n")
}
say("========================================")
say("ch05 子样本 ERGM 与社区密度复核（85 节点 / 746 记录）")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("========================================")

# ---- 0. 数据 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
stopifnot(nrow(nodes) == 85)
ids <- as.character(nodes$ID)
nt <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% ids) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% ids) nt$csv_id[i] <- nt$id[i]
}
bridge <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
e$Source <- bridge$csv_id[match(e$source, bridge$MO)]
e$Target <- bridge$csv_id[match(e$target, bridge$MO)]
stopifnot(!any(is.na(e$Source)), !any(is.na(e$Target)))
e$period <- as.character(e$period)
say("边表行数：", nrow(e), "；身份分布：",
    paste(names(table(nodes$身份)), as.integer(table(nodes$身份)), sep = "=", collapse = "  "))

# 建图（可指定时期）
build_net <- function(period = NULL) {
  sub <- if (is.null(period)) e else e[e$period == period, ]
  net <- network::network.initialize(85, directed = TRUE)
  network::network.vertex.names(net) <- ids
  network::set.vertex.attribute(net, "identity", as.character(nodes$身份))
  for (i in seq_len(nrow(sub))) {
    a <- sub$Source[i]; b <- sub$Target[i]
    if (a == b) next
    fi <- which(ids == a); ti <- which(ids == b)
    net[fi, ti] <- 1
    if (sub$relationship_dir[i] == "Undirected") net[ti, fi] <- 1
  }
  net
}

# 距离矩阵（km）
lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
D <- matrix(0, 85, 85)
for (i in 1:85) for (j in 1:85) if (i != j)
  D[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
D <- (D + t(D)) / 2

# ---- 1. 全期网与节点属性 ----
net_all <- build_net(NULL)
adj <- as.matrix(net_all)
und <- ((adj + t(adj)) > 0) * 1; diag(und) <- 0
idn <- as.character(nodes$身份)
pol_embed <- as.numeric(und %*% (2 * as.numeric(idn == "皇帝") + 1 * as.numeric(idn == "官员")))
network::set.vertex.attribute(net_all, "pol_embed", pol_embed)
network::set.network.attribute(net_all, "dist_km", D)
say("全期：有向弧 ", sum(adj), "；互惠对 ", round(unname(sna::mutuality(net_all)), 1),
    "；政治嵌入 max = ", max(pol_embed), "（澄观 = ",
    pol_embed[which(ids == "A001755")], "），均值 ",
    round(mean(pol_embed), 2))

# ---- 2. 子样本（A1 / A2）----
sub_specs <- list(
  list(组 = "皇帝", 方式 = "A1同身份诱导", keep = function() which(idn == "皇帝")),
  list(组 = "官员", 方式 = "A1同身份诱导", keep = function() which(idn == "官员")),
  list(组 = "僧人", 方式 = "A1同身份诱导", keep = function() which(idn == "僧人")),
  list(组 = "皇帝", 方式 = "A2一阶子网",   keep = function() {
    v <- which(idn == "皇帝"); unique(c(v, which(rowSums(und[v, , drop = FALSE]) > 0)))
  }),
  list(组 = "官员", 方式 = "A2一阶子网",   keep = function() {
    v <- which(idn == "官员"); unique(c(v, which(rowSums(und[v, , drop = FALSE]) > 0)))
  }),
  list(组 = "僧人", 方式 = "A2一阶子网",   keep = function() {
    v <- which(idn == "僧人"); unique(c(v, which(rowSums(und[v, , drop = FALSE]) > 0)))
  })
)

desc_rows <- list(); coef_rows <- list()
for (k in seq_along(sub_specs)) {
  sp <- sub_specs[[k]]
  vid <- sp$keep()
  nm <- paste0(sp$组, "_", sp$方式)
  sn <- network::get.inducedSubgraph(net_all, v = vid)
  # 距离协变量须按子样本重新取子矩阵，否则 ergm 报 85×85 与 n×n 不符
  network::set.network.attribute(sn, "dist_sub", D[vid, vid, drop = FALSE])
  m <- as.matrix(sn)
  say("\n[", nm, "] 节点 ", length(vid), "；有向弧 ", sum(m),
      "；密度 ", round(if (length(vid) > 1) sum(m) / (length(vid) * (length(vid) - 1)) else 0, 4))
  desc_rows[[k]] <- data.frame(子样本 = nm, 组 = sp$组, 方式 = sp$方式,
                               节点数 = length(vid), 有向弧 = sum(m),
                               密度 = round(if (length(vid) > 1) sum(m) / (length(vid) * (length(vid) - 1)) else 0, 4),
                               政治嵌入_均值 = round(mean(pol_embed[vid]), 2),
                               政治嵌入_极差 = paste0(min(pol_embed[vid]), "—", max(pol_embed[vid])),
                               状态 = "成功", stringsAsFactors = FALSE)
  # 拟合：edges + mutual + nodecov + edgecov(dist)
  fit <- tryCatch(
    ergm(sn ~ edges + mutual + nodecov("pol_embed") + edgecov("dist_sub"),
         control = control.ergm(seed = 20261120 + k, MCMC.burnin = 5000,
                                MCMC.interval = 100, MCMC.samplesize = 1000)),
    error = function(err) { say("  拟合失败：", conditionMessage(err)); NULL })
  if (is.null(fit)) {
    desc_rows[[k]]$状态 <- "拟合失败"
    next
  }
  s <- summary(fit); cf <- s$coefficients; aic_val <- suppressWarnings(tryCatch(as.numeric(AIC(fit)), error = function(e) NA_real_))
  for (r in seq_len(nrow(cf))) {
    coef_rows[[length(coef_rows) + 1]] <- data.frame(
      子样本 = nm, 项 = rownames(cf)[r],
      估计值 = round(cf[r, 1], 4), 标准误 = round(cf[r, 2], 4),
      z值 = round(cf[r, 4], 2), P值 = signif(cf[r, 5], 4),
      AIC = round(aic_val, 1), stringsAsFactors = FALSE)
  }
  say("  AIC = ", round(aic_val, 1), "；nodecov = ",
      round(cf["nodecov.pol_embed", 1], 3),
      "（p = ", signif(cf["nodecov.pol_embed", 5], 3), "）")
}

desc_tab <- do.call(rbind, desc_rows)
write.csv(desc_tab, file.path(OUT, "子样本网络描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")
if (length(coef_rows)) {
  coef_tab <- do.call(rbind, coef_rows)
  write.csv(coef_tab, file.path(OUT, "子样本ERGM系数.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n子样本系数：\n"); print(coef_tab)
} else {
  say("\n子样本皆未能拟合。")
}
say("\n子样本描述：\n"); print(desc_tab)

# ---- 2b. 按表号导出 tbl-8_5（宽表，正文直接读入）----
if (exists("coef_tab")) {
  a1 <- coef_tab[grepl("A1", coef_tab$子样本), ]
  a1$组 <- sub("_.*", "", a1$子样本)
  星 <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***",
        ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))
  a1$显示 <- ifelse(!is.finite(a1$估计值), "不可估",
              ifelse(is.na(a1$P值), "无变异",
                     sprintf("%.4f%s", a1$估计值, 星(a1$P值))))
  项序 <- c(edges = "edges", mutual = "mutual",
            nodecov.pol_embed = "nodecov(政治嵌入)", edgecov.dist_sub = "edgecov(距离)")
  宽 <- data.frame(参数 = unname(项序), check.names = FALSE)
  for (gp in c("官员", "僧人", "皇帝")) {
    d <- a1[a1$组 == gp, ]
    宽[[gp]] <- vapply(names(项序), function(t) {
      v <- d$显示[d$项 == t]; if (length(v)) v[1] else "—" }, character(1))
  }
  aicv <- vapply(c("官员", "僧人", "皇帝"), function(gp) {
    v <- unique(a1$AIC[a1$组 == gp])
    if (length(v) && !is.na(v[1])) sprintf("%.1f", v[1]) else "—" }, character(1))
  宽 <- rbind(宽, data.frame(参数 = "AIC", 官员 = aicv[1], 僧人 = aicv[2], 皇帝 = aicv[3]))
  tbl_dir <- file.path(BASE, "_output")
  if (!dir.exists(tbl_dir)) dir.create(tbl_dir, recursive = TRUE)
  write.csv(宽, file.path(tbl_dir, "tbl-8_5.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n[tbl-8_5]\n"); print(宽)
}

# ---- 3. 社区内外密度（四期各自 Louvain）----
dens_rows <- list()
for (p in c("P1", "P2", "P3", "P4")) {
  gn <- build_net(p)
  # network 对象不能直接交 igraph；由其邻接矩阵重建无向图（对称化后即等价于 collapse）
  A0 <- as.matrix(gn)
  A0 <- ((A0 + t(A0)) > 0) * 1
  diag(A0) <- 0
  ug <- igraph::graph_from_adjacency_matrix(A0, mode = "undirected", diag = FALSE)
  ug <- igraph::delete_vertices(ug, igraph::V(ug)$name[igraph::degree(ug) == 0])  # 只留有边节点
  set.seed(20261113)
  cl <- try(igraph::cluster_louvain(ug), silent = TRUE)
  if (inherits(cl, "try-error")) { say(p, " Louvain 失败"); next }
  mem <- igraph::membership(cl)
  A <- as.matrix(igraph::as_adjacency_matrix(ug, sparse = FALSE))
  n <- nrow(A)
  for (cm in sort(unique(mem))) {
    inx <- which(mem == cm); sz <- length(inx)
    if (sz < 3) next
    e_in <- sum(A[inx, inx, drop = FALSE]) / 2
    poss_in <- sz * (sz - 1) / 2
    outx <- setdiff(seq_len(n), inx)
    e_out <- sum(A[inx, outx, drop = FALSE])
    poss_out <- sz * length(outx)
    dens_rows[[length(dens_rows) + 1]] <- data.frame(
      时期 = p, 社区 = cm, 规模 = sz, 该期有边节点 = n,
      内部边 = e_in, 内部密度 = round(e_in / poss_in, 3),
      外部边 = e_out, 外部密度 = round(e_out / poss_out, 3),
      模块度 = round(igraph::modularity(cl), 3),
      stringsAsFactors = FALSE)
  }
}
dens_tab <- do.call(rbind, dens_rows)
write.csv(dens_tab, file.path(OUT, "社区内外密度.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n[社区密度] 社区数（规模≥3）：", nrow(dens_tab))
say("内部密度区间：", min(dens_tab$内部密度), "—", max(dens_tab$内部密度))
say("外部密度区间：", min(dens_tab$外部密度), "—", max(dens_tab$外部密度))
say("按可能点对加权（分时期）：")
for (p in c("P1", "P2", "P3", "P4")) {
  d <- dens_tab[dens_tab$时期 == p, ]
  if (nrow(d) == 0) next
  n_p <- d$该期有边节点[1]
  w_in <- sum(d$内部边) / sum(d$规模 * (d$规模 - 1) / 2)
  w_out <- sum(d$外部边) / sum(d$规模 * (n_p - d$规模))
  say("  ", p, "：内部 ", round(w_in, 3), "；外部 ", round(w_out, 3),
      "；比值 ", round(w_in / w_out, 1))
}
print(head(dens_tab, 12))

# ---- 4. 所属道之内外密度（旧文另有“关内道0.333、跨道0.003—0.089”一数，须分道清算）----
dao <- as.character(nodes$Circuit)
dao_rows <- list()
for (d in sort(unique(dao))) {
  inx <- which(dao == d); sz <- length(inx)
  if (sz < 3) next
  e_in <- sum(und[inx, inx]) / 2
  poss_in <- sz * (sz - 1) / 2
  outx <- setdiff(seq_len(85), inx)
  e_out <- sum(und[inx, outx]) / 2
  poss_out <- sz * length(outx)
  dao_rows[[length(dao_rows) + 1]] <- data.frame(
    所属道 = d, 规模 = sz,
    内部密度 = round(e_in / poss_in, 3),
    跨道密度 = round(e_out / poss_out, 3),
    stringsAsFactors = FALSE)
}
dao_tab <- do.call(rbind, dao_rows)
write.csv(dao_tab, file.path(OUT, "所属道内外密度.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n[所属道密度] 道数（规模≥3）：", nrow(dao_tab))
say("道内密度区间：", min(dao_tab$内部密度), "—", max(dao_tab$内部密度))
say("跨道密度区间：", min(dao_tab$跨道密度), "—", max(dao_tab$跨道密度))
print(dao_tab)

say("\n输出目录：", OUT)
writeLines(log_lines, LOG, useBytes = TRUE)

})

# ========== 来源：06DW_CGSC_v1.0_ch05_时期与空间子样本ERGM_85节点.R ==========
local({
# ============================================================
# DW_CGSC_v1.0_ch05_时期与空间子样本ERGM_85节点.R
#
# 用途：复核 ch05 第六节 tbl-8_6、tbl-8_7 两张子样本表之旧数——
#   tbl-8_6：四时期各自独立拟合；旧称政治嵌入 P1 不显著（0.12）、P2—P4 显著（0.38—0.52）
#   tbl-8_7：核心区（关内+河南+河东，旧称 n=50）政治嵌入 0.48、空间 −0.0028；
#            边缘区（其余道，旧称 n=31）0.32、空间 −0.0045
#
# 口径：85 节点、746 条关系记录；同一有序点对只留一弧，relationship_dir=Undirected 者补反向弧。
#   政治嵌入 pol_embed：全期无向图中与皇帝相邻计 2、与官员相邻计 1（按全网络恒定）。
#   模型：edges + mutual + nodecov(pol_embed) + edgecov(距离 km)
#        （两张旧表均只列此四项，故不加 nodematch）
#
# 输出：output_时期与空间子样本/
#   时期子样本系数.csv、时期网络描述.csv、空间子样本系数.csv、空间子样本描述.csv、运行日志.txt
#   另按表号导出 _output/tbl-8_6.csv、tbl-8_7.csv（宽表，正文直接读入）
# ============================================================

options(stringsAsFactors = FALSE)
pkgs <- c("ergm", "network", "sna", "geosphere", "readxl", "igraph")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output/output_时期与空间子样本")
TBL <- file.path(BASE, "_output")
for (d in c(OUT, TBL)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

LOG <- file.path(OUT, "运行日志.txt")
log_lines <- character(0)
say <- function(...) { txt <- paste0(...); log_lines <<- c(log_lines, txt); cat(txt, "\n") }
say("========================================")
say("ch05 时期子样本与空间子样本 ERGM（85 节点 / 746 记录）")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("========================================")

# ---- 0. 数据 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
stopifnot(nrow(nodes) == 85)
ids <- as.character(nodes$ID)
idn <- as.character(nodes$身份)
dao <- as.character(nodes$Circuit); dao[is.na(dao)] <- ""

nt <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% ids) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% ids) nt$csv_id[i] <- nt$id[i]
}
bridge <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
e$Source <- bridge$csv_id[match(e$source, bridge$MO)]
e$Target <- bridge$csv_id[match(e$target, bridge$MO)]
stopifnot(!any(is.na(e$Source)), !any(is.na(e$Target)))
e$period <- as.character(e$period)
say("边表行数：", nrow(e))

lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
D <- matrix(0, 85, 85)
for (i in 1:85) for (j in 1:85) if (i != j)
  D[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
D <- (D + t(D)) / 2

build_net <- function(period = NULL) {
  sub <- if (is.null(period)) e else e[e$period == period, ]
  net <- network::network.initialize(85, directed = TRUE)
  network::network.vertex.names(net) <- ids
  network::set.vertex.attribute(net, "identity", idn)
  for (i in seq_len(nrow(sub))) {
    if (sub$Source[i] == sub$Target[i]) next
    fi <- which(ids == sub$Source[i]); ti <- which(ids == sub$Target[i])
    net[fi, ti] <- 1
    if (sub$relationship_dir[i] == "Undirected") net[ti, fi] <- 1
  }
  net
}

net_all <- build_net(NULL)
adj <- as.matrix(net_all)
und <- ((adj + t(adj)) > 0) * 1; diag(und) <- 0
pol_embed <- as.numeric(und %*% (2 * as.numeric(idn == "皇帝") + 1 * as.numeric(idn == "官员")))
network::set.vertex.attribute(net_all, "pol_embed", pol_embed)
say("全期：有向弧 ", sum(adj), "；政治嵌入 max = ", max(pol_embed),
    "（澄观 = ", pol_embed[which(ids == "A001755")], "），均值 ", round(mean(pol_embed), 2))

# ---- 1. 拟合函数 ----
星 <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***",
      ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))

fit_one <- function(vid, tag, seed_off, base = net_all) {
  vid <- sort(unique(vid))
  sn <- network::get.inducedSubgraph(base, v = vid)
  network::set.network.attribute(sn, "dist_sub", D[vid, vid, drop = FALSE])
  m <- as.matrix(sn); n <- length(vid)
  say("\n[", tag, "] 节点 ", n, "；有向弧 ", sum(m),
      "；密度 ", if (n > 1) round(sum(m) / (n * (n - 1)), 4) else 0)
  desc <- data.frame(子样本 = tag, 节点数 = n, 有向弧 = sum(m),
                     有边节点内密度 = if (n > 1) round(sum(m) / (n * (n - 1)), 4) else 0,
                     政治嵌入_均值 = round(mean(pol_embed[vid]), 2),
                     政治嵌入_极差 = paste0(min(pol_embed[vid]), "—", max(pol_embed[vid])),
                     状态 = "成功", stringsAsFactors = FALSE)
  fit <- tryCatch(
    ergm(sn ~ edges + mutual + nodecov("pol_embed") + edgecov("dist_sub"),
         control = control.ergm(seed = 20261130 + seed_off, MCMC.burnin = 5000,
                                MCMC.interval = 100, MCMC.samplesize = 1000)),
    error = function(err) { say("  拟合失败：", conditionMessage(err)); NULL })
  if (is.null(fit)) { desc$状态 <- "拟合失败"; return(list(desc = desc, coef = NULL)) }
  cf <- summary(fit)$coefficients
  aic_val <- suppressWarnings(tryCatch(as.numeric(AIC(fit)), error = function(e) NA_real_))
  coef <- data.frame(子样本 = tag, 项 = rownames(cf),
                     估计值 = round(cf[, 1], 4), 标准误 = round(cf[, 2], 4),
                     z值 = round(cf[, 4], 2), P值 = signif(cf[, 5], 4),
                     AIC = round(aic_val, 1), stringsAsFactors = FALSE)
  say("  AIC = ", round(aic_val, 1), "；nodecov = ",
      round(cf["nodecov.pol_embed", 1], 4), "（p = ", signif(cf["nodecov.pol_embed", 5], 3), "）")
  list(desc = desc, coef = coef)
}

# 宽表：行=项，列=子样本
to_wide <- function(coef_all, tags, label_map) {
  cf <- coef_all[coef_all$子样本 %in% tags, ]
  cf$显示 <- ifelse(!is.finite(cf$估计值), "不可估",
              ifelse(is.na(cf$P值), "无变异",
                     sprintf("%.4f%s", cf$估计值, 星(cf$P值))))
  项序 <- c(edges = "edges", mutual = "mutual",
            nodecov.pol_embed = "nodecov(政治嵌入)",
            edgecov.dist_sub = "edgecov(距离)")
  宽 <- data.frame(参数 = unname(项序), check.names = FALSE)
  for (tg in tags) {
    d <- cf[cf$子样本 == tg, ]
    宽[[label_map[[tg]]]] <- vapply(names(项序), function(t) {
      v <- d$显示[d$项 == t]; if (length(v)) v[1] else "—" }, character(1))
  }
  aicv <- vapply(tags, function(tg) {
    v <- unique(cf$AIC[cf$子样本 == tg])
    if (length(v) && !is.na(v[1])) sprintf("%.1f", v[1]) else "—" }, character(1))
  aicrow <- data.frame(参数 = "AIC", check.names = FALSE)
  for (k in seq_along(tags)) aicrow[[label_map[[tags[k]]]]] <- aicv[k]
  rbind(宽, aicrow)
}

# ---- 2. 时期子样本 ----
p_desc <- list(); p_coef <- list()
for (i in seq_along(c("P1", "P2", "P3", "P4"))) {
  p <- c("P1", "P2", "P3", "P4")[i]
  ei <- which(e$period == p)
  vid <- unique(c(e$Source[ei], e$Target[ei]))
  # 时期子样本须以“该期网络”为底，不可用全期网络截点：否则弧数、密度、系数皆失真
  net_p <- build_net(p)
  network::set.vertex.attribute(net_p, "pol_embed", pol_embed)
  r <- fit_one(which(ids %in% vid), paste0("时期_", p), i, base = net_p)
  p_desc[[i]] <- r$desc
  if (!is.null(r$coef)) p_coef[[i]] <- r$coef
}
p_desc_tab <- do.call(rbind, p_desc)
write.csv(p_desc_tab, file.path(OUT, "时期网络描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n时期网络描述：\n"); print(p_desc_tab)
if (length(p_coef)) {
  p_coef_tab <- do.call(rbind, p_coef)
  write.csv(p_coef_tab, file.path(OUT, "时期子样本系数.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  p_wide <- to_wide(p_coef_tab, paste0("时期_", c("P1", "P2", "P3", "P4")),
                    list(时期_P1 = "P1", 时期_P2 = "P2", 时期_P3 = "P3", 时期_P4 = "P4"))
  write.csv(p_wide, file.path(TBL, "tbl-8_6.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n[tbl-8_6]\n"); print(p_wide)
} else {
  say("\n时期子样本皆未能拟合。")
}

# ---- 3. 空间子样本 ----
core <- which(dao %in% c("关内道", "河南道", "河东道"))
edge <- setdiff(seq_len(85), core)
say("\n核心区节点：", length(core), "（关内 ", sum(dao == "关内道"), "、河南 ",
    sum(dao == "河南道"), "、河东 ", sum(dao == "河东道"), "）；边缘区节点：", length(edge))
s_desc <- list(); s_coef <- list()
r1 <- fit_one(core, "空间_核心区域", 5); s_desc[[1]] <- r1$desc; if (!is.null(r1$coef)) s_coef[[1]] <- r1$coef
r2 <- fit_one(edge, "空间_边缘区域", 6); s_desc[[2]] <- r2$desc; if (!is.null(r2$coef)) s_coef[[2]] <- r2$coef
s_desc_tab <- do.call(rbind, s_desc)
write.csv(s_desc_tab, file.path(OUT, "空间子样本描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\n空间网络描述：\n"); print(s_desc_tab)
if (length(s_coef)) {
  s_coef_tab <- do.call(rbind, s_coef)
  write.csv(s_coef_tab, file.path(OUT, "空间子样本系数.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  s_wide <- to_wide(s_coef_tab, c("空间_核心区域", "空间_边缘区域"),
                    list(空间_核心区域 = "核心区域", 空间_边缘区域 = "边缘区域"))
  write.csv(s_wide, file.path(TBL, "tbl-8_7.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n[tbl-8_7]\n"); print(s_wide)
} else {
  say("\n空间子样本皆未能拟合。")
}

say("\n输出目录：", OUT, "；按表号：", TBL)
writeLines(log_lines, LOG, useBytes = TRUE)

})
