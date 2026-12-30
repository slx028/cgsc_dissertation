##########################################################
# 23DW_CGSC_v1.0_ch05_第二节_全节一键复现.R
#
# 用途：第二节（跨越边界的帝网：同质性、结构洞与三维协同）全部展示表的
#       唯一入口。一个文件、一次运行，产出 41 张 tbl-*.csv 到 _output。
#
# 覆盖表：
#   表8-5  子样本ERGM（同身份诱导子网）        ← A 段（05DW 口径）
#   表8-6  时期子样本ERGM                      ← B 段（06DW 口径）
#   表8-7  空间子样本ERGM                      ← B 段（06DW 口径）
#   表8-11 空间距离替代指标检验                ← C 段
#   表8-24 空间尺度敏感性（道治所坐标重估）    ← C 段
#   表8-17 空间自相关检验                      ← C 段
#   表8-18 空间权重矩阵敏感性（三档半径）      ← C 段
#   表8-21 异常值敏感性分析                    ← D 段
#   表6-14 澄观 vs. 网络均值：三维度配置       ← D 段
#   表6-12 三维度协同效应检验                  ← E 段
#   表6-13 协同效应的时期演化                  ← E 段
#   表8-19 线性关系检验                        ← F 段
#   表8-22 Bootstrap稳健估计                   ← F 段
#   表6-4  关系→互惠→政治嵌入（中介）          ← G 段
#   表6-8  结构→中介中心性→有效规模（中介）    ← G 段
#   表8-12 核心效应量汇总                      ← H 段
#   表8-13 统计功效                            ← H 段
#   表8-14 多重比较校正                        ← H 段
#   表8-15 ERGM拟合优度                        ← I 段
#   表8-16 MCMC收敛诊断                        ← I 段
#   表6-2  星状子网内部结构                    ← J 段
#   表6-3  移除澄观的网络指标变化              ← J 段
#   表6-11 削减跨社区桥接边                    ← J 段
#   表8-20 遗漏变量敏感性（控制集替换）        ← K 段
#   表8-23 时期划分敏感性                      ← K 段
#   表8-27 张力机制的时期稳健性                ← K 段
#   表8-28 群体间同质性与结构洞价值            ← K 段
#   表8-25 四种坐标方案的网络规模              ← L 段
#   表8-26 四种方案下澄观核心指标              ← L 段
#
# 运行：Rscript 23DW_..._第二节_全节一键.R     或 RStudio 全选运行
# 依赖：ergm / network / sna / igraph / readxl / spdep / geosphere
# 产出：_output\tbl-8_5 / 8_6 / 8_7 / 8_11 / 8_17 / 8_18 / 8_21 / 8_24 / 6_14.csv
#       并在末尾打印本节自检（CSV 是否齐、与论文 read.csv 是否对齐）
#
# 说明：各段用 local({}) 隔离，同名 helper（say / rd / w / 星号函数）互不覆盖；
#       四段合并不改变任何取数逻辑与数值，仅去掉重复的目录创建与包加载。
##########################################################

options(stringsAsFactors = FALSE)
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
OUT  <- file.path(BASE, "_output")
QMD  <- "D:/cgsc_dissertation/ch05-GIS.qmd"
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

pkgs <- c("ergm", "network", "sna", "igraph", "readxl", "spdep", "geosphere")
for (p in pkgs) {
  if (!require(p, character.only = TRUE, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
    library(p, character.only = TRUE)
  }
}

cat("========================================\n")
cat("ch05 第二节 全节一键复现（41 张表）\n")
cat("BASE =", BASE, "\n")
cat("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("========================================\n\n")

##########################################################
# A. 子样本 ERGM（表8-5：官员/僧人/皇帝 同身份诱导子网）
# 源文件：05DW_CGSC_v1.0_ch05_子样本ERGM与社区密度_85节点.R
##########################################################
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

##########################################################
# B. 时期与空间子样本 ERGM（表8-6 / 表8-7）
# 源文件：06DW_CGSC_v1.0_ch05_时期与空间子样本ERGM_85节点.R
##########################################################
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

##########################################################
# C. 空间距离替代 / 道治所重估 / 空间自相关 / 权重敏感性（表8-11 / 8-24 / 8-17 / 8-18）
# 源文件：21DW_CGSC_v1.0_ch05_第二节首批表_空间距离与空间自相关口径.R
##########################################################
local({
##############################################################
# 21DW_CGSC_v1.0_ch05_第二节首批表_空间距离与空间自相关口径.R
#   源：output_第一节空间回归\ 四期OLS.csv / 四期OLS_距长安.csv /
#       四期OLS_道坐标补缺.csv / 四期空间依赖.csv
#   产出（_output\）：
#     tbl-8_11.csv  空间距离替代指标检验（距澄观/距长安/道治所）
#     tbl-8_24.csv  空间尺度敏感性：道治所坐标重估（含 N 与 R²）
#     tbl-8_17.csv  空间自相关检验（P1：Moran/SAR/SEM/LR）
#   原则：只做取数与格式化，不新增任何估计；三个口径的距离系数与 p 值
#         全部来自同一批 OLS/SAR/SEM 运行的输出文件。
##############################################################
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
SRC  <- file.path(BASE, "输入_第一节空间回归")
OUT  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE)

say <- function(...) cat(..., "\n", sep = "")
rd  <- function(f) read.csv(file.path(SRC, f), stringsAsFactors = FALSE,
                            check.names = FALSE, fileEncoding = "UTF-8")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

say("=== 21DW 第二节首批（空间距离 / 空间自相关）===")

ols  <- rd("四期OLS.csv")
xa   <- rd("四期OLS_距长安.csv")
dao  <- rd("四期OLS_道坐标补缺.csv")
dep  <- rd("四期空间依赖.csv")

P <- c("P1", "P2", "P3", "P4")

# 按列名取值，避免列序变化导致错位
col1 <- function(d, nm) d[[nm]][match(P, d[["时期"]])]
sg4  <- function(x) ifelse(is.na(x), "—", sprintf("%+.4f", x))
p3   <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x))

# ---------- 1. tbl-8_11 空间距离替代指标检验 ----------
t1 <- data.frame(
  时期     = P,
  距澄观   = sg4(col1(ols, "距离系数")),
  距澄观p  = p3(col1(ols, "距离p")),
  距长安   = sg4(col1(xa, "距长安系数")),
  距长安p  = p3(col1(xa, "距长安p")),
  道治所   = sg4(col1(dao, "距离系数")),
  道治所p  = p3(col1(dao, "距离p")),
  check.names = FALSE
)
wr(t1, "tbl-8_11.csv")

# ---------- 2. tbl-8_24 空间尺度敏感性：道治所坐标重估 ----------
t2 <- data.frame(
  时期       = P,
  样本N      = col1(dao, "N"),
  基准距离   = sg4(col1(ols, "距离系数")),
  基准p      = p3(col1(ols, "距离p")),
  道治所距离 = sg4(col1(dao, "距离系数")),
  道治所p    = p3(col1(dao, "距离p")),
  道治所R2   = sprintf("%.3f", col1(dao, "R2")),
  check.names = FALSE
)
wr(t2, "tbl-8_24.csv")

# ---------- 3. tbl-8_17 空间自相关检验（P1）----------
p1 <- dep[dep$时期 == "P1", ]
num <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x))
t3 <- data.frame(
  检验 = c("Moran's I（Degree残差）", "SAR ρ（滞后项）", "SEM λ（误差项）",
           "SAR 似然比", "SEM 似然比"),
  统计量 = c(num(p1$Moran_I), num(p1$SAR_rho),
             ifelse(is.na(p1$SEM_lambda), "未收敛", num(p1$SEM_lambda)),
             num(p1$SAR_LR), ifelse(is.na(p1$SEM_LR), "—", num(p1$SEM_LR))),
   p值 = c(p3(p1$Moran_p), p3(p1$SAR_rhoP), ifelse(is.na(p1$SEM_lamP), "—", p3(p1$SEM_lamP)),
           p3(p1$SAR_p), ifelse(is.na(p1$SEM_p), "—", p3(p1$SEM_p))),
  结论 = c(ifelse(p1$Moran_p < 0.05, "存在显著空间自相关", "P1无显著空间自相关"),
           ifelse(p1$SAR_rhoP < 0.05, "显著", "不显著"),
           ifelse(is.na(p1$SEM_lambda), "P1不可估", "可估"),
           ifelse(p1$SAR_p < 0.05, "显著", "不显著"),
           ifelse(is.na(p1$SEM_LR), "P1不可估", "可估")),
  check.names = FALSE
)
wr(t3, "tbl-8_17.csv")

# ---------- 4. tbl-8_18 空间权重矩阵敏感性（三档作用半径）----------
wt <- rd("空间权重敏感性_带宽.csv")
cell4 <- function(r, p, inr = TRUE) {
  if (is.na(r)) return("—")
  if (!inr) return(sprintf("%.3f（越界）", r))
  sprintf("%.3f（p=%.3f）", r, p)
}
t4 <- data.frame(
  时期        = P,
  `ρ 300km`   = mapply(cell4, col1(wt, "rho_300"), col1(wt, "rho_p_300"), rep(TRUE, 4)),
  `ρ 800km`   = mapply(cell4, col1(wt, "rho_800"), col1(wt, "rho_p_800"), rep(TRUE, 4)),
  `ρ 1500km`  = mapply(cell4, col1(wt, "rho_1500"), col1(wt, "rho_p_1500"), rep(TRUE, 4)),
  `λ 300km`   = mapply(cell4, col1(wt, "lam_300"), col1(wt, "lam_p_300"), as.logical(col1(wt, "lam_inrange_300"))),
  `λ 800km`   = mapply(cell4, col1(wt, "lam_800"), col1(wt, "lam_p_800"), as.logical(col1(wt, "lam_inrange_800"))),
  `λ 1500km`  = mapply(cell4, col1(wt, "lam_1500"), col1(wt, "lam_p_1500"), as.logical(col1(wt, "lam_inrange_1500"))),
  check.names = FALSE
)
wr(t4, "tbl-8_18.csv")

say("已生成 4 张：tbl-8_11 / tbl-8_24 / tbl-8_17 / tbl-8_18 → ", OUT)
say("核对 距澄观：", paste(t1$距澄观, collapse = " / "))
say("核对 距长安：", paste(t1$距长安, collapse = " / "))
say("核对 道治所：", paste(t1$道治所, collapse = " / "))
say("核对 P1 Moran：", t3$统计量[1], " p=", t3$p值[1])
say("核对 λ1500 P1：", t4[["λ 1500km"]][1])
})

##########################################################
# D. 异常值敏感性 / 澄观 vs 网络均值（表8-21 / 表6-14）
# 源文件：22DW_CGSC_v1.0_ch05_第二节异常值敏感性与三维度配置_85节点实测.R
##########################################################
local({
##############################################################
# 22DW_CGSC_v1.0_ch05_第二节 异常值敏感性 / 三维度配置
#   口径：85 节点全期网络（nodes85+edges(p1-p4).xlsx :: edges_746）
#   表：tbl-8_21（异常值敏感性）、tbl-6_14（澄观 vs 网络均值，三维度实测）
##############################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
OUT  <- file.path(BASE, "_output")
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
SEC  <- file.path(BASE, "_output")

say <- function(...) cat(..., "\n", sep = "")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

say("=== 22DW 第二节 异常值敏感性 / 三维度配置 ===")

## ---------- 读网络 ----------
ed <- as.data.frame(readxl::read_excel(XLS, sheet = "edges_746"))
ed$source <- as.character(ed$source); ed$target <- as.character(ed$target)

nd <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
nd$id <- as.character(nd$id)
nd$Label <- as.character(nd$Label)

g <- igraph::graph_from_data_frame(ed[, c("source", "target")], directed = TRUE,
                                   vertices = data.frame(name = nd$id))
gu <- igraph::simplify(igraph::as_undirected(g, mode = "collapse"), remove.multiple = TRUE, remove.loops = TRUE)

n  <- igraph::vcount(gu)
m  <- igraph::ecount(gu)
dens <- m / (n * (n - 1) / 2)
deg  <- igraph::degree(gu)
cgu  <- igraph::components(gu)
mx   <- max(cgu$csize) / n

CG <- nd$id[nd$Label == "澄观"]
say("全样本：n=", n, " 无向边=", m, " 密度=", sprintf("%.4f", dens),
    " 平均度=", sprintf("%.3f", mean(deg)), " 分量=", cgu$no, " 最大占比=", sprintf("%.2f%%", 100 * mx),
    " 澄观度=", deg[CG])

## ---------- 剔除澄观 ----------
g2  <- igraph::delete_vertices(gu, CG)
n2  <- igraph::vcount(g2)
m2  <- igraph::ecount(g2)
d2  <- m2 / (n2 * (n2 - 1) / 2)
c2  <- igraph::components(g2)
say("剔除澄观：n=", n2, " 无向边=", m2, " 密度=", sprintf("%.4f", d2),
    " 平均度=", sprintf("%.3f", mean(igraph::degree(g2))), " 分量=", c2$no,
    " 最大占比=", sprintf("%.2f%%", 100 * max(c2$csize) / n2))

t1 <- data.frame(
  分析方案        = c("全样本（含澄观）", "剔除澄观"),
  样本节点数      = c(n, n2),
  无向边数        = c(m, m2),
  澄观Degree      = c(deg[CG], "—"),
  网络均值Degree  = c(sprintf("%.3f", mean(deg)), sprintf("%.3f", mean(igraph::degree(g2)))),
  网络密度        = c(sprintf("%.4f", dens), sprintf("%.4f", d2)),
  连通分量数      = c(cgu$no, c2$no),
  最大分量占比    = c(sprintf("%.2f%%", 100 * mx), sprintf("%.2f%%", 100 * max(c2$csize) / n2))
)
wr(t1, "tbl-8_21.csv")

## ---------- 三维度配置（节点级实测，ALL 期） ----------
idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
all <- idx[idx$时期 == "ALL", ]
say("ALL 期节点数=", nrow(all), "；列：", paste(names(idx), collapse = " | "))

cg <- all[all$节点 == "MO00", ]
if (nrow(cg) == 0) stop("未找到 MO00 行")

mk <- function(col, label) {
  x <- all[[col]]; v <- cg[[col]]
  mu <- mean(x)
  rk <- sum(x >= v)
  data.frame(指标 = label,
             网络均值 = sprintf("%.2f", mu),
             澄观取值 = sprintf("%.0f", v),
             倍数     = sprintf("%.1f", v / mu),
             排名     = sprintf("%d/%d", as.integer(rk), as.integer(nrow(all))),
             check.names = FALSE)
}

t2 <- rbind(mk("STR边", "结构资本（期内唯一邻居数）"),
            mk("REL边", "关系资本（关系边数）"),
            mk("COG边", "认知资本（认知边数）"))
wr(t2, "tbl-6_14.csv")

say("三维度实测：", paste(t2$指标, t2$澄观取值, "倍", t2$倍数, t2$排名, sep = " ", collapse = " | "))
say("已写出 tbl-8_21.csv / tbl-6_14.csv → ", OUT)
})

##########################################################
# E. 三维度协同效应（表6-12 / 表6-13：中介中心性口径）
# 源文件：24DW_CGSC_v1.0_ch05_第二节三维度协同效应_中介中心性口径.R
##########################################################
local({
##########################################################
# 24DW_CGSC_v1.0_ch05_第二节三维度协同效应_中介中心性口径.R
#
# 用途：把原先无脚本的表6-12 / 表6-13 重建成可复现口径。
#
# 规格（本节统一口径，正文须写明）：
#   因变量  y = 中介中心性（节点级，按时期内 z 标准化）
#   自变量  x = 结构指数 / 关系指数 / 认知指数（均为节点级 z 值，源自
#               _output/三维度指数_节点级.csv）
#   样本    四期全部节点-期观测（P1 23 / P2 65 / P3 57 / P4 41 视数据而定）
#
#   模型 M1  y ~ STR + REL + COG
#   模型 M2  y ~ STR + REL + COG + STR:REL + STR:COG + REL:COG
#   模型 M3  y ~ M2 + STR:REL:COG
#
#   输出 tbl-6_12（三模型系数/R²/ΔR²/AIC）与 tbl-6_13（分时期主效应 R²、
#   总 R²、协同贡献占比、三重交互系数）
##########################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
SEC  <- file.path(BASE, "_output")
OUT  <- file.path(BASE, "_output")

say <- function(...) cat(..., "\n", sep = "")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")
st  <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***",
                    ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))
fmt <- function(b, s, p) sprintf("%.3f%s (%.3f)", b, st(p), s)

say("=== 24DW 三维度协同效应（中介中心性口径）===")

idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idx <- idx[idx$时期 != "ALL", ]
idx$时期 <- as.character(idx$时期)

met <- read.csv(file.path(SEC, "节点级指标_四期.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
met$时期 <- as.character(met$时期); met$节点 <- as.character(met$节点)

d <- merge(idx, met[, c("时期", "节点", "中介中心性")], by = c("时期", "节点"))
say("合并后观测数=", nrow(d), "；分时期：",
    paste(names(table(d$时期)), as.integer(table(d$时期)), sep = "=", collapse = "  "))

## 期内 z 标准化因变量
d$y <- ave(d$中介中心性, d$时期, FUN = function(v) as.numeric(scale(v)))

## 变量名简化
names(d)[names(d) == "结构指数"] <- "STR"
names(d)[names(d) == "关系指数"] <- "REL"
names(d)[names(d) == "认知指数"] <- "COG"

fit3 <- function(dat) {
  m1 <- lm(y ~ STR + REL + COG, data = dat)
  m2 <- lm(y ~ STR + REL + COG + STR:REL + STR:COG + REL:COG, data = dat)
  m3 <- lm(y ~ STR + REL + COG + STR:REL + STR:COG + REL:COG + STR:REL:COG, data = dat)
  list(m1 = m1, m2 = m2, m3 = m3)
}

m <- fit3(d)

r2 <- function(x) summary(x)$r.squared
aic <- function(x) AIC(x)

say("M1 R2=", sprintf("%.3f", r2(m$m1)), " M2 R2=", sprintf("%.3f", r2(m$m2)),
    " M3 R2=", sprintf("%.3f", r2(m$m3)))
say("M1 AIC=", sprintf("%.1f", aic(m$m1)), " M2 AIC=", sprintf("%.1f", aic(m$m2)),
    " M3 AIC=", sprintf("%.1f", aic(m$m3)))

coefs <- function(x) {
  s <- summary(x)$coefficients
  list(b = s[, 1], se = s[, 2], p = s[, 4])
}
c1 <- coefs(m$m1); c2 <- coefs(m$m2); c3 <- coefs(m$m3)

getf <- function(cc, term) {
  if (term %in% names(cc$b)) fmt(cc$b[[term]], cc$se[[term]], cc$p[[term]]) else "—"
}

terms <- c("STR", "REL", "COG", "STR:REL", "STR:COG", "REL:COG", "STR:REL:COG")

t1 <- data.frame(
  变量 = c("结构指数（STR）", "关系指数（REL）", "认知指数（COG）",
           "STR × REL", "STR × COG", "REL × COG", "STR × REL × COG",
           "R²", "ΔR²（较主效应）", "AIC"),
  主效应模型 = c(vapply(terms[1:3], getf, character(1), cc = c1),
                 rep("—", 4), sprintf("%.3f", r2(m$m1)), "—", sprintf("%.1f", aic(m$m1))),
  两两交互模型 = c(vapply(terms[1:6], getf, character(1), cc = c2),
                  "—", sprintf("%.3f", r2(m$m2)), sprintf("%.3f", r2(m$m2) - r2(m$m1)),
                  sprintf("%.1f", aic(m$m2))),
  三重交互模型 = c(vapply(terms, getf, character(1), cc = c3),
                  sprintf("%.3f", r2(m$m3)), sprintf("%.3f", r2(m$m3) - r2(m$m1)),
                  sprintf("%.1f", aic(m$m3))),
  check.names = FALSE
)
wr(t1, "tbl-6_12.csv")

## 三重交互的 F 检验
a3 <- anova(m$m2, m$m3)
p3 <- a3$`Pr(>F)`[2]
say("三重交互 F=", sprintf("%.2f", a3$`F`[2]), " p=", sprintf("%.4f", p3))
a2 <- anova(m$m1, m$m2)
say("两两交互 F=", sprintf("%.2f", a2$`F`[2]), " p=", sprintf("%.4f", a2$`Pr(>F)`[2]))

## 分时期
rows <- list()
for (p in c("P1", "P2", "P3", "P4")) {
  dp <- d[d$时期 == p, ]
  if (nrow(dp) < 8) next
  mm <- fit3(dp)
  r1 <- r2(mm$m1); r3 <- r2(mm$m3)
  s3 <- summary(mm$m3)$coefficients
  trow <- if ("STR:REL:COG" %in% rownames(s3)) s3["STR:REL:COG", ] else c(NA, NA, NA, NA)
  rows[[p]] <- data.frame(
    时期 = p,
    样本量 = nrow(dp),
    主效应R2 = sprintf("%.3f", r1),
    三重交互R2 = sprintf("%.3f", r3),
    协同贡献占比 = sprintf("%.1f%%", 100 * (r3 - r1) / r3),
    三重交互系数 = ifelse(is.na(trow[1]), "—", fmt(trow[1], trow[2], trow[4])),
    三重交互p值 = ifelse(is.na(trow[4]), "—",
                    ifelse(trow[4] < 0.001, "<0.001", sprintf("%.3f", trow[4]))),
    check.names = FALSE
  )
}
t2 <- do.call(rbind, rows)
wr(t2, "tbl-6_13.csv")

say("\n[tbl-6_12]"); print(t1)
say("\n[tbl-6_13]"); print(t2)
say("\n已写出 tbl-6_12.csv / tbl-6_13.csv → ", OUT)
})

##########################################################
# F. 线性形式检验与 Bootstrap（表8-19 / 表8-22：四期 OLS 口径）
# 源文件：25DW_CGSC_v1.0_ch05_第二节模型假设检验与Bootstrap_四期OLS口径.R
##########################################################
local({
##########################################################
# 25DW_CGSC_v1.0_ch05_第二节模型假设检验与Bootstrap_四期OLS口径.R
#
# 重建两张原先无脚本的表：
#   表8-19 线性关系检验（Tidwell 幂变换检验 + RESET 检验）
#   表8-22 Bootstrap 稳健估计（四期距离系数的 BCa 区间）
#
# 口径与第一节空间回归一致：
#   模型 Degree ~ dist_km + emperor (+ official)（期内）
#   Degree  = 期内唯一邻居数（无向）
#   dist_km = 出生地到澄观出生地的 haversine 距离（km）
#   因变量 Degree 为计数型核心度指标，本表只检验其与距离的线性形式是否成立，
#   不作因果解读。
##########################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
SRC  <- file.path(BASE, "输入_第一节空间回归")
OUT  <- file.path(BASE, "_output")
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")

say <- function(...) cat(..., "\n", sep = "")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

PERIODS <- c("P1", "P2", "P3", "P4")
say("=== 25DW 线性形式检验与 Bootstrap（四期 OLS 口径）===")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
coords <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_坐标"))
nodes <- merge(nodes[, c("id", "Label", "身份")],
               coords[, c("id", "出生地经度", "出生地纬度")], by = "id", all.x = TRUE)
names(nodes)[names(nodes) == "出生地经度"] <- "lon"
names(nodes)[names(nodes) == "出生地纬度"] <- "lat"

ego_lon <- nodes$lon[nodes$id == "MO00"]
ego_lat <- nodes$lat[nodes$id == "MO00"]

build_period <- function(p) {
  e  <- as.data.frame(readxl::read_excel(XLS, sheet = paste0(p, "_edges")))
  ids <- unique(c(as.character(e$source), as.character(e$target),
                  as.data.frame(readxl::read_excel(XLS, sheet = paste0(p, "_nodes")))$id))
  adj <- setNames(vector("list", length(ids)), ids)
  for (i in ids) adj[[i]] <- character(0)
  for (k in seq_len(nrow(e))) {
    s <- as.character(e$source[k]); t <- as.character(e$target[k])
    if (s == t) next
    adj[[s]] <- union(adj[[s]], t); adj[[t]] <- union(adj[[t]], s)
  }
  d <- data.frame(id = ids, Degree = vapply(adj, length, integer(1)), row.names = NULL)
  d <- merge(d, nodes, by = "id", all.x = TRUE, sort = FALSE)
  d$emperor  <- as.integer(d$身份 == "皇帝")
  d$official <- as.integer(d$身份 == "官员")
  d$dist_km  <- ifelse(is.na(d$lon), NA_real_,
                       geosphere::distHaversine(cbind(d$lon, d$lat), cbind(ego_lon, ego_lat)) / 1000)
  d$period <- p
  d
}

## ---------- 1. 线性形式检验 ----------
rows <- list()
for (p in PERIODS) {
  d <- build_period(p)
  d <- d[!is.na(d$dist_km), ]
  f <- if (all(d$official == 0)) Degree ~ dist_km + emperor else Degree ~ dist_km + emperor + official
  m <- lm(f, data = d)

  ## Tidwell 幂变换检验：在模型中加入 dist*log(dist) 项（即对幂次 p 的导数项），
  ## 该项不显著即表示 p=1（线性）不被拒绝。dist=0（澄观本人）以 0.1 km 计。
  d$dxl <- d$dist_km * log(pmax(d$dist_km, 0.1))
  m2 <- lm(update(f, . ~ . + dxl), data = d)
  bt_p <- summary(m2)$coefficients["dxl", 4]

  rs <- tryCatch(lmtest::resettest(m, power = 2:3, type = "fitted"), error = function(e) NULL)
  rs_p <- if (is.null(rs)) NA_real_ else rs$p.value

  rows[[p]] <- data.frame(
    时期 = p, 样本量 = nrow(d),
    Tidwell_p值 = ifelse(is.na(bt_p), "—", sprintf("%.3f", bt_p)),
    RESET_p值   = ifelse(is.na(rs_p), "—", sprintf("%.3f", rs_p)),
    结论 = ifelse(is.na(bt_p) | is.na(rs_p), "检验未能完成",
             ifelse(bt_p >= 0.05 & rs_p >= 0.05, "线性形式成立",
             ifelse(bt_p < 0.05 & rs_p < 0.05, "两者均拒绝线性", "部分拒绝线性"))),
    check.names = FALSE
  )
}
t1 <- do.call(rbind, rows)
wr(t1, "tbl-8_19.csv")

## ---------- 2. Bootstrap（复用第一节已跑的 BCa 结果） ----------
bs <- read.csv(file.path(SRC, "四期Bootstrap.csv"), stringsAsFactors = FALSE,
               check.names = FALSE, fileEncoding = "UTF-8")
bsc <- read.csv(file.path(SRC, "四期OLS.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")

t2 <- data.frame(
  时期 = bs$时期,
  距离系数 = sprintf("%.4f", bsc$距离系数[match(bs$时期, bsc$时期)]),
  Bootstrap_CI下限 = sprintf("%.4f", as.numeric(bs$距离CI下限)),
  Bootstrap_CI上限 = sprintf("%.4f", as.numeric(bs$距离CI上限)),
  区间是否含零 = ifelse(bs$距离包含零, "是", "否"),
  结论 = ifelse(bs$距离包含零, "区间跨零，距离效应不稳健", "区间不跨零，距离效应可判读"),
  check.names = FALSE
)
wr(t2, "tbl-8_22.csv")

say("\n[tbl-8_19]"); print(t1)
say("\n[tbl-8_22]"); print(t2)
say("\n已写出 tbl-8_19.csv / tbl-8_22.csv → ", OUT)
})

##########################################################
# G. 中介效应（表6-4 / 表6-8：可测指标替换口径）
# 源文件：26DW_CGSC_v1.0_ch05_第二节中介效应_可测指标替换口径.R
##########################################################
local({
##########################################################
# 26DW_CGSC_v1.0_ch05_第二节中介效应_可测指标替换口径.R
#
# 背景：原表6-4「关系维度→互惠强度→皇权庇护」与表6-8「结构维度→信息控制
#       →网络控制」中的 M、Y 在全部脚本与数据中均无定义，故按下表替换为可测
#       指标（口径见下，正文须同步写明）：
#
#   表6-4   X = 关系指数 REL（节点级 z 值）
#           M = 互惠边数（该节点在期内的双向边对数）
#           Y = 政治嵌入 pol_embed（与皇帝相邻计 2、与官员相邻计 1；05DW 口径）
#
#   表6-8   X = 结构指数 STR（节点级 z 值）
#           M = 中介中心性（期内归一化）
#           Y = 有效规模 Effective Size（n − 2t/n，t 为诱导子图边数）
#
#   估计：逐期 OLS 路径系数 a（X→M）、b（M→Y|X）、c'（X→Y|M），
#         间接效应 a*b 用 500 次百分位 Bootstrap 取 95% 区间，另报 Sobel z。
##########################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
SEC  <- file.path(BASE, "_output")
OUT  <- file.path(BASE, "_output")
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")

say <- function(...) cat(..., "\n", sep = "")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

PERIODS <- c("P1", "P2", "P3", "P4")
set.seed(20261113)

## ---------- 节点级底表 ----------
idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idx <- idx[idx$时期 != "ALL", ]

met <- read.csv(file.path(SEC, "节点级指标_四期.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
nodes$id <- as.character(nodes$id); nodes$身份 <- as.character(nodes$身份)

## 每期：互惠边数与政治嵌入
mutual_pol <- function(p) {
  e <- as.data.frame(readxl::read_excel(XLS, sheet = paste0(p, "_edges")))
  e$source <- as.character(e$source); e$target <- as.character(e$target)
  dd <- e[e$source != e$target, ]
  key <- paste(pmin(dd$source, dd$target), pmax(dd$source, dd$target), sep = "|")
  cnt <- table(key)
  mut <- names(cnt)[cnt >= 2]
  ids <- nodes$id
  mut_n <- setNames(integer(length(ids)), ids)
  if (length(mut)) {
    s <- sub("\\|.*", "", mut); t <- sub(".*\\|", "", mut)
    for (i in seq_along(s)) {
      mut_n[s[i]] <- mut_n[s[i]] + 1L
      mut_n[t[i]] <- mut_n[t[i]] + 1L
    }
  }
  nb <- setNames(vector("list", length(ids)), ids)
  for (i in ids) nb[[i]] <- character(0)
  for (k in seq_len(nrow(dd))) {
    nb[[dd$source[k]]] <- union(nb[[dd$source[k]]], dd$target[k])
    nb[[dd$target[k]]] <- union(nb[[dd$target[k]]], dd$source[k])
  }
  pol <- vapply(ids, function(i) {
    nbs <- nb[[i]]
    if (!length(nbs)) return(0)
    sum(nodes$身份[match(nbs, nodes$id)] == "皇帝", na.rm = TRUE) * 2 +
      sum(nodes$身份[match(nbs, nodes$id)] == "官员", na.rm = TRUE)
  }, numeric(1))
  data.frame(时期 = p, 节点 = ids, 互惠边数 = as.integer(mut_n[ids]),
             政治嵌入 = as.numeric(pol[ids]), check.names = FALSE)
}

mp <- do.call(rbind, lapply(PERIODS, mutual_pol))

d <- merge(idx[, c("时期", "节点", "结构指数", "关系指数", "认知指数")], mp,
           by = c("时期", "节点"))
d <- merge(d, met[, c("时期", "节点", "中介中心性", "有效规模")], by = c("时期", "节点"))
say("节点-期观测=", nrow(d), "；分时期：",
    paste(names(table(d$时期)), as.integer(table(d$时期)), sep = "=", collapse = "  "))

## ---------- 中介函数 ----------
mediate <- function(dat, X, M, Y, B = 500) {
  f_a <- as.formula(paste(M, "~", X))
  f_b <- as.formula(paste(Y, "~", X, "+", M))
  ma <- lm(f_a, data = dat); mb <- lm(f_b, data = dat)
  a  <- coef(ma)[X]; b <- coef(mb)[M]; cp <- coef(mb)[X]
  sa <- summary(ma)$coefficients[X, 2]; sb <- summary(mb)$coefficients[M, 2]
  se_cp <- summary(mb)$coefficients[X, 2]
  ind <- a * b
  se_sobel <- sqrt(b^2 * sa^2 + a^2 * sb^2)
  z_sobel <- ind / se_sobel
  p_sobel <- 2 * pnorm(-abs(z_sobel))
  bs <- replicate(B, {
    i <- sample(nrow(dat), replace = TRUE)
    aa <- tryCatch(coef(lm(f_a, data = dat[i, ]))[X], error = function(e) NA)
    bb <- tryCatch(coef(lm(f_b, data = dat[i, ]))[M], error = function(e) NA)
    aa * bb
  })
  ci <- quantile(bs, c(0.025, 0.975), na.rm = TRUE)
  pa <- summary(ma)$coefficients[X, 4]; pb <- summary(mb)$coefficients[M, 4]
  pcp <- summary(mb)$coefficients[X, 4]
  data.frame(a = a, se_a = sa, p_a = pa, b = b, se_b = sb, p_b = pb,
             cp = cp, se_cp = se_cp, p_cp = pcp, ind = ind,
             z_sobel = z_sobel, sobel_p = p_sobel,
             lo = ci[1], hi = ci[2], n = nrow(dat), check.names = FALSE)
}

mk_tab <- function(dat, X, M, Y, label_x, label_m, label_y) {
  r <- mediate(dat, X, M, Y)
  fmt <- function(v, p = NULL, dp = 3)
    if (dp == 4) sprintf("%.4f%s", v, "") else sprintf("%.3f", v)
  pp <- function(p) ifelse(is.na(p), "—", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
  data.frame(
    路径 = c(paste0(label_x, " → ", label_m, "（a）"),
             paste0(label_m, " → ", label_y, "（b，控制 X）"),
             paste0(label_x, " → ", label_y, "（c′，直接效应）"),
             "间接效应（a×b）", "Sobel z"),
    估计 = c(sprintf("%.4f", r$a), sprintf("%.4f", r$b), sprintf("%.4f", r$cp),
             sprintf("%.4f", r$ind), sprintf("%.2f", r$z_sobel)),
    标准误 = c(sprintf("%.4f", r$se_a), sprintf("%.4f", r$se_b),
              sprintf("%.4f", r$se_cp), "—", "—"),
    p值 = c(pp(r$p_a), pp(r$p_b), pp(r$p_cp), pp(r$sobel_p), pp(r$sobel_p)),
    Bootstrap区间 = c("—", "—", "—", sprintf("[%.4f, %.4f]", r$lo, r$hi), "—"),
    样本量 = r$n,
    check.names = FALSE)
}

say("== 表6-4 关系维度 → 互惠 → 政治嵌入 ==")
t4 <- mk_tab(d, "关系指数", "互惠边数", "政治嵌入", "关系指数", "互惠边数", "政治嵌入")
wr(t4, "tbl-6_4.csv")

say("== 表6-8 结构维度 → 中介中心性 → 有效规模 ==")
t8 <- mk_tab(d, "结构指数", "中介中心性", "有效规模", "结构指数", "中介中心性", "有效规模")
wr(t8, "tbl-6_8.csv")

say("\n[tbl-6_4]"); print(t4)
say("\n[tbl-6_8]"); print(t8)
say("\n已写出 tbl-6_4.csv / tbl-6_8.csv → ", OUT)
})

##########################################################
# H. 效应量、功效与多重比较（表8-12 / 8-13 / 8-14）
# 源文件：27DW_CGSC_v1.0_ch05_第二节_效应量汇总_功效_多重比较.R
##########################################################
local({
##########################################################
# 27DW_CGSC_v1.0_ch05_第二节_效应量汇总_功效_多重比较.R
#   目的：表8-12（核心效应量汇总）、表8-13（统计功效）、表8-14（多重比较校正）
#         全部改由本脚本按实测口径生成
#
#   口径：
#   - 节点-期合并样本 n=189（四期 × 期内出现且有坐标之节点，含澄观）
#   - 标准化系数：所有连续变量先 z 化后再拟合，系数即标准化 beta
#   - 效应等级：|beta|<0.10 小、0.10–0.30 中、>0.30 大
#   - 功效：给定 n、|beta|、α=0.05 的双侧 t 检验事后功效（非中心 t）
#   - 多重比较家族：第二节全部主效应与机制检验共 15 项（逐项列明）
##########################################################

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
SEC  <- file.path(BASE, "_output")
SR   <- file.path(BASE, "输入_第一节空间回归")
OUT  <- file.path(BASE, "_output")
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")

say <- function(...) cat(..., "\n", sep = "")
wr  <- function(df, f) write.csv(df, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")
P   <- c("P1", "P2", "P3", "P4")
set.seed(20261113)

## ---- 节点-期合并底表（与 26DW 同源）----
idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idx <- idx[idx$时期 != "ALL", ]
met <- read.csv(file.path(SEC, "节点级指标_四期.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
nodes$id <- as.character(nodes$id); nodes$身份 <- as.character(nodes$身份)

pol_fun <- function(p) {
  e <- as.data.frame(readxl::read_excel(XLS, sheet = paste0(p, "_edges")))
  e$source <- as.character(e$source); e$target <- as.character(e$target)
  dd <- e[e$source != e$target, ]
  key <- paste(pmin(dd$source, dd$target), pmax(dd$source, dd$target), sep = "|")
  cnt <- table(key); mut <- names(cnt)[cnt >= 2]
  ids <- nodes$id
  mut_n <- setNames(integer(length(ids)), ids)
  if (length(mut)) {
    s <- sub("\\|.*", "", mut); t <- sub(".*\\|", "", mut)
    for (i in seq_along(s)) { mut_n[s[i]] <- mut_n[s[i]] + 1L; mut_n[t[i]] <- mut_n[t[i]] + 1L }
  }
  nb <- setNames(vector("list", length(ids)), ids)
  for (i in ids) nb[[i]] <- character(0)
  for (k in seq_len(nrow(dd))) {
    nb[[dd$source[k]]] <- union(nb[[dd$source[k]]], dd$target[k])
    nb[[dd$target[k]]] <- union(nb[[dd$target[k]]], dd$source[k])
  }
  pol <- vapply(ids, function(i) {
    z <- nb[[i]]; if (!length(z)) return(0)
    sum(nodes$身份[match(z, nodes$id)] == "皇帝", na.rm = TRUE) * 2 +
      sum(nodes$身份[match(z, nodes$id)] == "官员", na.rm = TRUE)
  }, numeric(1))
  data.frame(时期 = p, 节点 = ids, 互惠边数 = as.integer(mut_n[ids]),
             政治嵌入 = as.numeric(pol[ids]), check.names = FALSE)
}
d <- merge(idx[, c("时期", "节点", "结构指数", "关系指数", "认知指数")],
           do.call(rbind, lapply(P, pol_fun)), by = c("时期", "节点"))
d <- merge(d, met[, c("时期", "节点", "中介中心性", "有效规模", "约束", "邻居数")],
           by = c("时期", "节点"))
say("合并样本 n=", nrow(d))

z <- function(x) as.numeric(scale(x))
dz <- d
for (v in c("结构指数", "关系指数", "认知指数", "互惠边数", "政治嵌入",
            "中介中心性", "有效规模", "邻居数")) dz[[v]] <- z(dz[[v]])

beta_row <- function(f, data = dz, term) {
  m <- lm(f, data = data)
  cf <- summary(m)$coefficients
  p  <- cf[term, 4]
  list(b = cf[term, 1], se = cf[term, 2], p = p, r2 = summary(m)$r.squared,
       n = nobs(m), df = m$df.residual)
}

## ---- 1. 表8-12 核心效应量汇总 ----
spec <- list(
  list("关系指数→政治嵌入（总效应）", "政治嵌入 ~ 关系指数", "关系指数"),
  list("关系指数→互惠边数", "互惠边数 ~ 关系指数", "关系指数"),
  list("互惠边数→政治嵌入", "政治嵌入 ~ 关系指数 + 互惠边数", "互惠边数"),
  list("结构指数→有效规模（总效应）", "有效规模 ~ 结构指数", "结构指数"),
  list("中介中心性→有效规模", "有效规模 ~ 结构指数 + 中介中心性", "中介中心性"),
  list("认知指数→有效规模", "有效规模 ~ 认知指数", "认知指数"),
  list("三维度交互→中介中心性", "中介中心性 ~ 结构指数 * 关系指数 * 认知指数", "结构指数:关系指数:认知指数")
)

rows <- lapply(spec, function(s) {
  r <- beta_row(as.formula(s[[2]]), dz, s[[3]])
  level <- if (abs(r$b) < 0.10) "小" else if (abs(r$b) <= 0.30) "中" else "大"
  data.frame(效应 = s[[1]], 标准化beta = sprintf("%.3f", r$b),
             标准误 = sprintf("%.3f", r$se), p值 = ifelse(r$p < 0.001, "<0.001",
               sprintf("%.3f", r$p)),
             判定 = level, 样本量 = r$n, check.names = FALSE, stringsAsFactors = FALSE)
})
## 四期距离与皇帝效应（来自 四期OLS.csv，原始刻度）
ols <- read.csv(file.path(SR, "四期OLS.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
extra <- rbind(
  data.frame(效应 = "距离→Degree（P1，每 100km）", 标准化beta = "—",
             标准误 = "—", p值 = sprintf("%.3f", ols$距离p[1]), 判定 = "—",
             样本量 = ols$N[1]),
  data.frame(效应 = "皇帝身份→Degree（P2）", 标准化beta = "—",
             标准误 = "—", p值 = sprintf("%.3f", ols$皇帝p[2]), 判定 = "—",
             样本量 = ols$N[2])
)
t1 <- rbind(do.call(rbind, rows), extra)
wr(t1, "tbl-8_12.csv")

## ---- 2. 表8-13 统计功效（事后，α=0.05 双侧）----
power_t <- function(n, b, se) {
  df <- n - 2
  ncp <- abs(b) / se
  crit <- qt(0.975, df)
  pt(-crit, df, ncp) + (1 - pt(crit, df, ncp))
}
pw <- lapply(spec, function(s) {
  r <- beta_row(as.formula(s[[2]]), dz, s[[3]])
  data.frame(检验 = s[[1]], 标准化beta = sprintf("%.3f", r$b), 样本量 = r$n,
             se = r$se,
             事后功效 = sprintf("%.2f", power_t(r$n, r$b, r$se)),
             判定 = ifelse(power_t(r$n, r$b, r$se) >= 0.80, "充足",
                     ifelse(power_t(r$n, r$b, r$se) >= 0.60, "偏低", "不足")),
             check.names = FALSE, stringsAsFactors = FALSE)
})
t2 <- do.call(rbind, pw)
t2$可检出最小效应 <- sprintf("%.3f", (qnorm(0.975) + qnorm(0.80)) * t2$se)
t2 <- t2[, c("检验", "标准化beta", "样本量", "可检出最小效应", "事后功效", "判定")]
wr(t2, "tbl-8_13.csv")

## ---- 3. 表8-14 多重比较校正（家族=15 项）----
fam <- data.frame(
  检验 = c("距离→Degree（P1）", "距离→Degree（P2）", "距离→Degree（P3）",
           "距离→Degree（P4）", "皇帝身份→Degree（P2）", "皇帝身份→Degree（P3）",
           "官员身份→Degree（P2）", "官员身份→Degree（P3）",
           "关系指数→政治嵌入（总效应）", "结构指数→有效规模（总效应）",
           "关系指数→互惠边数（a）", "互惠边数→政治嵌入（b）",
           "结构指数→中介中心性（a）", "中介中心性→有效规模（b）",
           "三维度交互→中介中心性"),
  p = c(ols$距离p[1], ols$距离p[2], ols$距离p[3], ols$距离p[4],
        ols$皇帝p[2], ols$皇帝p[3], ols$官员p[2], ols$官员p[3],
        beta_row(政治嵌入 ~ 关系指数, dz, "关系指数")$p,
        beta_row(有效规模 ~ 结构指数, dz, "结构指数")$p,
        beta_row(互惠边数 ~ 关系指数, dz, "关系指数")$p,
        beta_row(政治嵌入 ~ 关系指数 + 互惠边数, dz, "互惠边数")$p,
        beta_row(中介中心性 ~ 结构指数, dz, "结构指数")$p,
        beta_row(有效规模 ~ 结构指数 + 中介中心性, dz, "中介中心性")$p,
        beta_row(中介中心性 ~ 结构指数 * 关系指数 * 认知指数, dz,
                 "结构指数:关系指数:认知指数")$p),
  stringsAsFactors = FALSE
)
fam <- fam[!is.na(fam$p), ]
m <- nrow(fam)
fam$Bonferroni <- pmin(1, fam$p * m)
fam$FDR <- p.adjust(fam$p, method = "BH")
fp <- function(x) ifelse(x < 0.001, "<0.001", sprintf("%.3f", x))
t3 <- data.frame(
  检验 = fam$检验,
  原始p值 = fp(fam$p),
  Bonferroni校正后 = fp(fam$Bonferroni),
  FDR校正后 = fp(fam$FDR),
  校正后是否稳健 = ifelse(fam$FDR < 0.05, "是", "否"),
  stringsAsFactors = FALSE, check.names = FALSE
)
wr(t3, "tbl-8_14.csv")
say("家族规模 m=", m)

say("\n[tbl-8_12]"); print(t1)
say("\n[tbl-8_13]"); print(t2)
say("\n[tbl-8_14]"); print(t3)
say("\n已写出 3 张 → ", OUT)
})

##########################################################
# I. ERGM 拟合优度与 MCMC 收敛（表8-15 / 8-16）
# 源文件：28DW_CGSC_v1.0_ch05_第二节_ERGM拟合优度与MCMC收敛.R
##########################################################
local({
##########################################################
# 28DW_CGSC_v1.0_ch05_第二节_ERGM拟合优度与MCMC收敛.R
#   目的：表8-15（ERGM 拟合优度）与表8-16（MCMC 收敛诊断），按现行 B 段口径重算
#   口径：85 节点 / 746 记录；模型 edges + mutual + nodecov(pol_embed) + edgecov(距离 km)
#         四期各拟合一次；gof 检验项 model / degree / espartners / distance
#         MCMC：burnin 10000、interval 2000、samplesize 20000（旧脚本 040gis 同量级）
##########################################################

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(ergm); library(network); library(geosphere); library(readxl); library(coda)
})

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output")
LOG <- file.path(BASE, "_output", "运行日志_28DW.txt")
say <- function(...) { t <- paste0(...); cat(t, "\n"); cat(t, "\n", file = LOG, append = TRUE) }

nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE, fileEncoding = "GB18030",
                  check.names = FALSE)
ids <- as.character(nodes$ID); idn <- as.character(nodes$身份)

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
e$period <- as.character(e$period)

lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
D <- matrix(0, length(ids), length(ids))
for (i in seq_along(ids)) for (j in seq_along(ids)) if (i != j)
  D[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
D <- (D + t(D)) / 2

build_net <- function(period = NULL) {
  sub <- if (is.null(period)) e else e[e$period == period, ]
  net <- network::network.initialize(length(ids), directed = TRUE)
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

PERIODS <- c("P1", "P2", "P3", "P4")
SPAN <- c(P1 = "738-768", P2 = "769-799", P3 = "800-810", P4 = "811-839")

gof_rows <- list(); mcmc_rows <- list()

for (k in seq_along(PERIODS)) {
  p <- PERIODS[k]
  sub <- e[e$period == p, ]
  vid <- sort(unique(c(which(ids %in% sub$Source), which(ids %in% sub$Target))))
  sn <- network::get.inducedSubgraph(net_all, v = vid)
  network::set.network.attribute(sn, "dist_sub", D[vid, vid, drop = FALSE])
  say("\n== ", p, "(", SPAN[[p]], ") 节点 ", length(vid), " ==")

  fit <- ergm(sn ~ edges + mutual + nodecov("pol_embed") + edgecov("dist_sub"),
              control = control.ergm(seed = 20261130 + k, MCMC.burnin = 10000,
                                     MCMC.interval = 2000, MCMC.samplesize = 20000))

  ## ---- gof：model statistics；pval.model 按列主序存放 obs/min/mean/max/p ----
  gc_ <- control.gof.ergm(nsim = 100, seed = 20261130 + k)
  g <- tryCatch(gof(fit, GOF = ~ model, control = gc_),
                error = function(err) { say("  gof 失败：", conditionMessage(err)); NULL })
  if (!is.null(g)) {
    v <- as.numeric(g$pval.model)
    nm <- rownames(summary(fit)$coefficients)
    nS <- length(nm)
    if (length(v) == 5 * nS) {
      obs <- v[seq_len(nS)]
      mn <- v[nS + seq_len(nS)]
      me <- v[2 * nS + seq_len(nS)]
      mx <- v[3 * nS + seq_len(nS)]
      pv <- v[4 * nS + seq_len(nS)]
      gof_rows[[p]] <- data.frame(
        时期 = p, 时间跨度 = SPAN[[p]], 统计量 = nm,
        观测值 = sprintf("%.3f", obs), 模拟最小值 = sprintf("%.3f", mn),
        模拟均值 = sprintf("%.3f", me), 模拟最大值 = sprintf("%.3f", mx),
        MC_p值 = sprintf("%.3f", pv),
        判定 = ifelse(pv >= 0.05, "拟合良好", ifelse(pv >= 0.01, "边缘", "拒绝")),
        stringsAsFactors = FALSE, check.names = FALSE)
      say("  gof：", paste(nm, sprintf("%.3f", pv), sep = "=", collapse = "  "))
    } else {
      say("  gof 返回长度异常：", length(v))
    }
  }

  ## ---- MCMC 收敛 ----
  smp <- tryCatch(fit$sample, error = function(err) NULL)
  ess <- ac1 <- NA_real_; nsmp <- NA_real_
  if (!is.null(smp)) {
    nsmp <- nrow(as.matrix(smp))
    ess  <- tryCatch(as.numeric(min(coda::effectiveSize(smp))), error = function(e) NA_real_)
    ac1  <- tryCatch({ ch <- as.matrix(smp)[, 1]
                       max(abs(acf(ch, plot = FALSE)$acf[-1])) }, error = function(e) NA_real_)
  }
  cf <- summary(fit)$coefficients
  for (i in seq_len(nrow(cf))) {
    mcmc_rows[[paste(p, i)]] <- data.frame(
      时期 = p, 参数 = rownames(cf)[i],
      估计值 = round(cf[i, 1], 4), 标准误 = round(cf[i, 2], 4),
      z值 = round(cf[i, 4], 2),
      p值 = ifelse(cf[i, 5] < 0.001, "<0.001", sprintf("%.3f", cf[i, 5])),
      MCMC样本量 = nsmp, 最小有效样本量 = round(ess, 1), 最大自相关 = round(ac1, 3),
      stringsAsFactors = FALSE, check.names = FALSE)
  }
  say("  ", p, " 拟合完成；ESS=", round(ess, 1), " 自相关=", round(ac1, 3))
}

t15 <- do.call(rbind, gof_rows)
if (!is.null(t15)) {
  rownames(t15) <- NULL
  write.csv(t15, file.path(OUT, "tbl-8_15.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
t16 <- do.call(rbind, mcmc_rows)
rownames(t16) <- NULL
write.csv(t16, file.path(OUT, "tbl-8_16.csv"), row.names = FALSE, fileEncoding = "UTF-8")

say("\n[tbl-8_15]"); print(t15)
say("\n[tbl-8_16]"); print(t16)
say("\n已写出 tbl-8_15.csv / tbl-8_16.csv → ", OUT)
})

##########################################################
# J. 反事实（可测口径：星状子网 / 移除澄观 / 削减桥接边）（表6-2 / 6-3 / 6-11）
# 源文件：29DW_CGSC_v1.0_ch05_第二节_反事实_可测口径.R
##########################################################
local({
##########################################################
# 29DW_CGSC_v1.0_ch05_第二节_反事实_可测口径.R
#   表6-2 澄观认知资本的网络溢出效应：澄观一阶邻居 vs 全网其余节点
#   表6-3 反事实：移除澄观后的全网指标变化
#   表6-11 反事实：削减澄观的跨社区桥接边后的结构洞与网络效应
#
#   源：nodes85+edges(p1-p4).xlsx（edges_746 / nodes_total / nodes_坐标）
#   口径：85 节点；无向边＝弧投影去重；模块度＝Louvain（igraph，seed 固定）
##########################################################

suppressPackageStartupMessages({ library(readxl); library(igraph) })
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
SEC  <- file.path(BASE, "_output")
OUT  <- file.path(BASE, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr   <- function(d, f) write.csv(d, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
nodes$id <- as.character(nodes$id); nodes$身份 <- as.character(nodes$身份)
e <- as.data.frame(readxl::read_excel(XLS, sheet = "edges_746"))
e$source <- as.character(e$source); e$target <- as.character(e$target)
e <- e[e$source != e$target, ]
EGO <- "MO00"

idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idx <- idx[idx$时期 == "ALL", ]

mk_graph <- function(edges, drop = character(0)) {
  ee <- edges[!edges$source %in% drop & !edges$target %in% drop, ]
  g <- graph_from_data_frame(ee[, c("source", "target")], directed = FALSE,
                             vertices = data.frame(name = nodes$id))
  simplify(g)
}

gmetrics <- function(g) {
  n <- vcount(g)
  comp <- components(g)
  set.seed(20261113)
  cl <- cluster_louvain(g)
  data.frame(
    节点 = n,
    无向边 = ecount(g),
    密度 = round(ecount(g) / (n * (n - 1) / 2), 4),
    平均度 = round(mean(degree(g)), 3),
    连通分量 = comp$no,
    最大分量占比 = sprintf("%.2f%%", 100 * max(comp$csize) / n),
    社区数 = length(unique(cl$membership)),
    模块度 = round(modularity(cl), 4),
    check.names = FALSE)
}

g_full <- mk_graph(e)
g_drop <- mk_graph(e, EGO)

## ---- 表6-3 ----
m1 <- gmetrics(g_full); m2 <- gmetrics(g_drop)
t3 <- data.frame(指标 = c("节点数", "无向边", "密度", "平均度", "连通分量",
                          "最大连通分量占比", "Louvain 社区数", "模块度"),
                 全网 = c(m1$节点, m1$无向边, m1$密度, m1$平均度, m1$连通分量,
                          m1$最大分量占比, m1$社区数, m1$模块度),
                 移除澄观 = c(m2$节点, m2$无向边, m2$密度, m2$平均度, m2$连通分量,
                            m2$最大分量占比, m2$社区数, m2$模块度),
                 check.names = FALSE)
t3$变化 <- c("−1", sprintf("−%d（−%.2f%%）", m1$无向边 - m2$无向边,
                          100 * (m1$无向边 - m2$无向边) / m1$无向边),
             sprintf("%.4f→%.4f", m1$密度, m2$密度),
             sprintf("%.3f→%.3f", m1$平均度, m2$平均度),
             sprintf("%d→%d", m1$连通分量, m2$连通分量),
             sprintf("%s→%s", m1$最大分量占比, m2$最大分量占比),
             sprintf("%d→%d", m1$社区数, m2$社区数),
             sprintf("%.4f→%.4f", m1$模块度, m2$模块度))
wr(t3, "tbl-6_3.csv")

## ---- 表6-2 ----
nb <- unique(c(e$target[e$source == EGO], e$source[e$target == EGO]))
say("澄观一阶邻居 = ", length(nb), " 个（全网仅余 1 人非邻居）")
sub <- induced_subgraph(g_full, vids = c(EGO, nb))
e_sub <- ecount(sub); d_ego <- degree(g_full, v = which(V(g_full)$name == EGO))
n_nb <- length(nb)
e_nb <- e_sub - d_ego                       # 邻居之间（不含澄观）的边数
dens_nb <- e_nb / (n_nb * (n_nb - 1) / 2)
dens_all <- ecount(g_full) / (vcount(g_full) * (vcount(g_full) - 1) / 2)
set.seed(20261113)
cs <- components(sub)
t2 <- data.frame(
  指标 = c("星状子网无向边", "其中澄观直连边", "邻居之间边数",
           "邻居间密度", "全网密度"),
  取值 = c(e_sub, d_ego, e_nb, sprintf("%.4f", dens_nb), sprintf("%.4f", dens_all)),
  说明 = c(paste0("澄观+", n_nb, " 邻居"),
           paste0("度 = ", d_ego),
           "邻居彼此相连的边",
           sprintf("以 %.4f 计，为全网密度的 %.2f 倍", dens_nb, dens_nb / dens_all),
           "85 节点无向密度"),
  check.names = FALSE)
wr(t2, "tbl-6_2.csv")

## ---- 表6-11 ----
set.seed(20261113)
cl <- cluster_louvain(g_full); mem <- cl$membership
pr <- data.frame(source = e$source, target = e$target, stringsAsFactors = FALSE)
pr$c1 <- mem[match(pr$source, nodes$id)]; pr$c2 <- mem[match(pr$target, nodes$id)]
br <- pr[!is.na(pr$c1) & !is.na(pr$c2) & pr$c1 != pr$c2 &
         (pr$source == EGO | pr$target == EGO), c("source", "target")]
br <- br[!duplicated(paste(pmin(br$source, br$target), pmax(br$source, br$target))), ]
nbN <- length(unique(c(pr$target[pr$source == EGO], pr$source[pr$target == EGO])))
say("澄观跨社区桥接边 = ", nrow(br), " 条，占其邻居 ", nbN, " 的 ",
    sprintf("%.1f%%", 100 * nrow(br) / nbN))

key <- function(d) paste(d$source, d$target)
del_half <- br[seq(1, nrow(br), by = 2), ]
scen <- list(
  list("原网络", e),
  list("删一半桥接边", e[!key(e) %in% key(del_half), ]),
  list("删全部桥接边", e[!key(e) %in% key(br), ]))

sha <- function(g, v) {
  vi <- which(V(g)$name == v)
  data.frame(约束 = round(constraint(g, nodes = vi), 4), 度 = degree(g, v = vi),
             ESize = round(ego_size(g, order = 1, nodes = vi) - 1, 2), check.names = FALSE)
}
rows <- lapply(scen, function(s) {
  g <- mk_graph(s[[2]]); a <- sha(g, EGO); m <- gmetrics(g)
  data.frame(情形 = s[[1]], 澄观约束 = a$约束, 澄观度 = a$度, 澄观SHA = a$ESize,
             社区数 = m$社区数, 模块度 = m$模块度,
             平均路径 = round(mean(distances(g)), 3), 无向边 = m$无向边,
             check.names = FALSE)
})
t11 <- do.call(rbind, rows)
wr(t11, "tbl-6_11.csv")

say("\n[tbl-6_3]"); print(t3)
say("\n[tbl-6_2]"); print(t2)
say("\n[tbl-6_11]"); print(t11)
say("\n已写出 tbl-6_2 / 6_3 / 6_11 → ", OUT)
})

##########################################################
# K. 网络描述与稳健性（可测口径：控制集 / 时期划分 / 张力 / 群体同质性）（表8-20 / 8-23 / 8-27 / 8-28）
# 源文件：30DW_CGSC_v1.0_ch05_第二节_网络描述与稳健性_可测口径.R
##########################################################
local({
##########################################################
# 30DW_CGSC_v1.0_ch05_第二节_网络描述与稳健性_可测口径.R
#   表8_20 遗漏变量敏感性（控制集替换）
#   表8_23 时期划分敏感性（四期/三期/二期的描述性对比）
#   表8_27 张力机制的时期稳健性
#   表8_28 结构洞价值与群体间同质性
##########################################################
suppressPackageStartupMessages({ library(readxl); library(igraph) })
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
SEC  <- file.path(BASE, "_output")
OUT  <- file.path(BASE, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr   <- function(d, f) write.csv(d, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total"))
nodes$id <- as.character(nodes$id); nodes$身份 <- as.character(nodes$身份)
co <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_坐标"))
co$id <- as.character(co$id)
e  <- as.data.frame(readxl::read_excel(XLS, sheet = "edges_746"))
e$source <- as.character(e$source); e$target <- as.character(e$target)
e$period <- as.character(e$period)
EGO <- "MO00"

idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
nm  <- read.csv(file.path(SEC, "节点级指标_四期.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idALL <- idx[idx$时期 == "ALL", ]

## 距离
cg <- co[co$id == EGO, ]
hav <- function(lat1, lon1, lat2, lon2) {
  r <- 6371; p <- pi / 180
  dlat <- (lat2 - lat1) * p; dlon <- (lon2 - lon1) * p
  a <- sin(dlat/2)^2 + cos(lat1*p) * cos(lat2*p) * sin(dlon/2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}
dist_df <- data.frame(节点 = co$id,
  dist = hav(cg$出生地纬度, cg$出生地经度, co$出生地纬度, co$出生地经度), stringsAsFactors = FALSE)
nb_of <- function(v) {
  x <- unique(c(e$target[e$source == v], e$source[e$target == v]))
  setdiff(x, v)
}
nb_all <- lapply(nodes$id, nb_of); names(nb_all) <- nodes$id
idv <- setNames(nodes$身份, nodes$id)

## ---- 表8_20 控制集敏感性（与 26DW 完全同一构造：逐期互惠边数 + 逐期政治嵌入）----
PERIODS <- c("P1", "P2", "P3", "P4")
mutual_pol <- function(p) {
  ee <- as.data.frame(readxl::read_excel(XLS, sheet = paste0(p, "_edges")))
  ee$source <- as.character(ee$source); ee$target <- as.character(ee$target)
  dd <- ee[ee$source != ee$target, ]
  key <- paste(pmin(dd$source, dd$target), pmax(dd$source, dd$target), sep = "|")
  cnt <- table(key); mut <- names(cnt)[cnt >= 2]
  ids <- nodes$id
  mn <- setNames(integer(length(ids)), ids)
  if (length(mut)) {
    a1 <- sub("\\|.*", "", mut); b1 <- sub(".*\\|", "", mut)
    for (i in seq_along(a1)) { mn[a1[i]] <- mn[a1[i]] + 1L; mn[b1[i]] <- mn[b1[i]] + 1L }
  }
  nb <- setNames(vector("list", length(ids)), ids)
  for (i in ids) nb[[i]] <- character(0)
  for (k in seq_len(nrow(dd))) {
    nb[[dd$source[k]]] <- union(nb[[dd$source[k]]], dd$target[k])
    nb[[dd$target[k]]] <- union(nb[[dd$target[k]]], dd$source[k])
  }
  pol <- vapply(ids, function(i) {
    nbs <- nb[[i]]; if (!length(nbs)) return(0)
    sum(idv[nbs] == "皇帝", na.rm = TRUE) * 2 + sum(idv[nbs] == "官员", na.rm = TRUE)
  }, numeric(1))
  data.frame(时期 = p, 节点 = ids, 互惠边数 = as.integer(mn[ids]),
             政治嵌入 = as.numeric(pol[ids]), check.names = FALSE)
}
mp <- do.call(rbind, lapply(PERIODS, mutual_pol))
d20 <- merge(idx[, c("时期", "节点", "关系指数")], mp, by = c("时期", "节点"))
d20 <- merge(d20, dist_df, by = "节点")
d20$僧人 <- as.integer(idv[d20$节点] == "僧人")
d20$官员 <- as.integer(idv[d20$节点] == "官员")
say("8_20 观测数 = ", nrow(d20), "；分时期 ", paste(names(table(d20$时期)), as.integer(table(d20$时期)), sep = "=", collapse = " / "))

spec <- list("无控制" = character(0), "控制距离" = "dist",
             "控制身份" = c("僧人", "官员"), "身份+距离" = c("僧人", "官员", "dist"))
res <- lapply(names(spec), function(s) {
  f <- if (length(spec[[s]])) paste("+", paste(spec[[s]], collapse = " + ")) else ""
  m1 <- lm(as.formula(paste("互惠边数 ~ 关系指数", f)), d20)
  m2 <- lm(as.formula(paste("政治嵌入 ~ 关系指数 + 互惠边数", f)), d20)
  data.frame(控制集 = s, a = round(coef(m1)["关系指数"], 4),
             a的p = round(summary(m1)$coef["关系指数", 4], 3),
             b = round(coef(m2)["互惠边数"], 4),
             b的p = round(summary(m2)$coef["互惠边数", 4], 3),
             直接效应 = round(coef(m2)["关系指数"], 4),
             间接效应 = round(coef(m1)["关系指数"] * coef(m2)["互惠边数"], 4),
             check.names = FALSE)
})
t20 <- do.call(rbind, res)
base <- t20$间接效应[1]
t20$相对基准 = sprintf("%+.1f%%", 100 * (t20$间接效应 - base) / base)
t20$判定 = ifelse(abs(t20$间接效应 - base) / base <= 0.10, "稳健", "敏感")
wr(t20, "tbl-8_20.csv"); say("[8_20]"); print(t20)

## ---- 表8_23 时期划分敏感性 ----
per <- sort(unique(e$period)); say("期别: ", paste(per, collapse = ", "))
mk <- function(sub) {
  g <- simplify(graph_from_data_frame(sub[, c("source", "target")], directed = FALSE,
                                      vertices = data.frame(name = nodes$id)))
  c(边 = ecount(g), 密度 = round(ecount(g) / (vcount(g) * (vcount(g) - 1) / 2), 4),
    平均度 = round(mean(degree(g)), 3))
}
scheme <- list(
  "原方案（四期）" = lapply(per, function(k) e[e$period == k, ]),
  "三期（P1+P2 合并）" = list(e[e$period %in% per[1:2], ], e[e$period == per[3], ], e[e$period == per[4], ]),
  "二期（P1–P3 合并）" = list(e[e$period %in% per[1:3], ], e[e$period == per[4], ]))
rows <- lapply(names(scheme), function(s) {
  m <- do.call(rbind, lapply(scheme[[s]], mk))
  data.frame(方案 = s, 期数 = length(scheme[[s]]),
             各期边数 = paste(m[, "边"], collapse = " / "),
             各期密度 = paste(sprintf("%.4f", m[, "密度"]), collapse = " / "),
             各期平均度 = paste(sprintf("%.3f", m[, "平均度"]), collapse = " / "),
             check.names = FALSE)
})
t23 <- do.call(rbind, rows)
t23$说明 <- c("基准：738–768 / 769–799 / 800–810 / 811–839",
              "只合并时段划分，节点与边不变；ERGM 未按此重跑",
              "同上")
wr(t23, "tbl-8_23.csv"); say("[8_23]"); print(t23)

## ---- 表8_27 张力机制时期稳健性 ----
t27 <- do.call(rbind, lapply(per, function(k) {
  ek <- e[e$period == k, ]
  same <- mean(idv[ek$source] == idv[ek$target], na.rm = TRUE)
  nd <- nm[nm$时期 == k, ]
  val <- mean(1 - nd$约束, na.rm = TRUE)
  hom_nb <- sapply(nd$节点, function(v) {
    n <- nb_of(v); if (!length(n)) NA_real_ else mean(idv[n] == idv[v], na.rm = TRUE)
  })
  ct <- suppressWarnings(cor.test(hom_nb, 1 - nd$约束, method = "spearman"))
  data.frame(时期 = k, 同身份边占比 = sprintf("%.3f", same),
             平均结构洞价值 = sprintf("%.3f", val),
             张力指数 = sprintf("%.3f", same * val),
             节点级rho = sprintf("%.3f", unname(ct$estimate)),
             p值 = ifelse(ct$p.value < 0.001, "<0.001", sprintf("%.3f", ct$p.value)),
             节点数 = nrow(nd), check.names = FALSE)
}))
wr(t27, "tbl-8_27.csv"); say("[8_27]"); print(t27)

## ---- 表8_28 群体间同质性与结构洞价值 ----
grp <- c("皇帝", "官员", "僧人")
pairs <- combn(grp, 2, simplify = FALSE)
keyU <- paste(pmin(e$source, e$target), pmax(e$source, e$target))
eu <- e[!duplicated(keyU), ]
edge_pair <- function(a, b) {
  sum((idv[eu$source] == a & idv[eu$target] == b) |
      (idv[eu$source] == b & idv[eu$target] == a), na.rm = TRUE)
}
cons_all <- nm[nm$时期 == nm$时期[1], ]
t28 <- do.call(rbind, lapply(pairs, function(pr) {
  a <- pr[1]; b <- pr[2]
  na <- sum(idv == a); nb <- sum(idv == b)
  pos <- na * nb; act <- edge_pair(a, b)
  inner <- if (a == b) na * (na - 1) / 2 else pos
  e_ab <- eu[(idv[eu$source] == a & idv[eu$target] == b) |
             (idv[eu$source] == b & idv[eu$target] == a), ]
  ego_share <- if (nrow(e_ab)) mean(e_ab$source == EGO | e_ab$target == EGO) else NA
  data.frame(群体对 = paste(a, b, sep = "–"), 可能边数 = inner, 实际边数 = act,
             同质性强度 = sprintf("%.3f", act / inner),
             澄观承担占比 = sprintf("%.1f%%", 100 * ego_share),
             结构洞价值 = sprintf("%.3f", 1 - mean(c(cons_all$约束[idv[cons_all$节点] == a],
                                                     cons_all$约束[idv[cons_all$节点] == b]), na.rm = TRUE)),
             check.names = FALSE)
}))
wr(t28, "tbl-8_28.csv"); say("[8_28]"); print(t28)
say("\n已写出 tbl-8_20 / 8_23 / 8_27 / 8_28")
})

##########################################################
# L. 坐标缺失方案与结构不变性（表8-25 / 8-26）
# 源文件：31DW_CGSC_v1.0_ch05_第二节_坐标缺失方案_结构不变性.R
##########################################################
local({
##########################################################
# 31DW_CGSC_v1.0_ch05_第二节_坐标缺失方案_结构不变性.R
#   表8_25 四种坐标处理方案的网络规模
#   表8_26 四种方案下澄观核心指标
#   口径：坐标处理只作用于距离变量，不改变拓扑；
#         唯一真正改变拓扑的是方案B（剔除无坐标节点）。
##########################################################
suppressPackageStartupMessages({ library(readxl); library(igraph) })
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(BASE, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr   <- function(d, f) write.csv(d, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total")); nodes$id <- as.character(nodes$id)
co  <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_坐标")); co$id <- as.character(co$id)
e   <- as.data.frame(readxl::read_excel(XLS, sheet = "edges_746"))
e$source <- as.character(e$source); e$target <- as.character(e$target)
EGO <- "MO00"

nocoord <- co$id[is.na(co$出生地经度) | is.na(co$出生地纬度)]
say("无坐标节点 = ", paste(nocoord, collapse = ","), "（", length(nocoord), " 个）")

mk <- function(drop) {
  ee <- e[!e$source %in% drop & !e$target %in% drop, ]
  g <- simplify(graph_from_data_frame(ee[, c("source", "target")], directed = FALSE,
          vertices = data.frame(name = setdiff(nodes$id, drop))))
  g
}
ego_row <- function(g, tag) {
  vi <- which(V(g)$name == EGO)
  data.frame(方案 = tag, Degree = degree(g, v = vi),
             Betweenness = sprintf("%.3f", betweenness(g, v = vi, normalized = TRUE)),
             约束 = sprintf("%.4f", constraint(g, nodes = vi)),
             有效规模 = sprintf("%.2f", ego_size(g, order = 1, nodes = vi) - 1),
             特征向量 = sprintf("%.3f", centr_eigen(g, directed = FALSE)$vector[vi]),
             check.names = FALSE)
}
size_row <- function(g, tag) {
  n <- vcount(g)
  data.frame(方案 = tag, 总节点数 = 85, 有效坐标节点 = n,
             有效边数 = ecount(g), 网络密度 = sprintf("%.4f", ecount(g) / (n * (n - 1) / 2)),
             check.names = FALSE)
}

gA <- mk(character(0)); gB <- mk(nocoord)
t25 <- rbind(size_row(gA, "A：推断坐标（取所属道治所）"),
             size_row(gB, "B：空间剔除（删无坐标节点）"),
             size_row(gA, "C：多重插补（插补仅作用于距离）"),
             size_row(gA, "D：均值插补（插补仅作用于距离）"))
t25$澄观Degree <- c(degree(gA, v = which(V(gA)$name == EGO)), degree(gB, v = which(V(gB)$name == EGO)),
                    degree(gA, v = which(V(gA)$name == EGO)), degree(gA, v = which(V(gA)$name == EGO)))
t25$说明 <- c("4 个缺坐标节点按所属道治所赋值", "剔除 4 节点后拓扑改变",
              "拓扑不变，仅距离取值变化", "同上")
wr(t25, "tbl-8_25.csv"); say("[8_25]"); print(t25)

t26 <- rbind(ego_row(gA, "A：推断坐标"), ego_row(gB, "B：空间剔除"),
             ego_row(gA, "C：多重插补"), ego_row(gA, "D：均值插补"))
wr(t26, "tbl-8_26.csv"); say("[8_26]"); print(t26)
say("\n已写出 tbl-8_25 / tbl-8_26")
})

##########################################################
# M. 认知维度回归与空间模型（表6-1 / 8-3）
# 源文件：32DW_CGSC_v1.0_ch05_第二节_认知回归与空间模型_可测口径.R
##########################################################
local({
##########################################################
# 32DW_CGSC_v1.0_ch05_第二节_认知维度回归与空间模型_可测口径.R
#   表6_1 认知维度资本的产出效应（DV 改为可测：该节点主动建立的对外关系数，即出度）
#   表8_3 四种坐标方案的 OLS / SAR 对比（SEM 因 λ 越界判为不可识别，不列数值）
#
#   两个都要 → 做节点级 OLS（表6_1）；ERGM 那一侧已由 8_5–8_10 覆盖，此处不重复。
##########################################################
suppressPackageStartupMessages({
  library(readxl); library(igraph); library(spdep); library(spatialreg)
})
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
SEC  <- file.path(BASE, "_output")
OUT  <- file.path(BASE, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr   <- function(d, f) write.csv(d, file.path(OUT, f), row.names = FALSE, fileEncoding = "UTF-8")

nodes <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_total")); nodes$id <- as.character(nodes$id)
nodes$身份 <- as.character(nodes$身份)
co  <- as.data.frame(readxl::read_excel(XLS, sheet = "nodes_坐标")); co$id <- as.character(co$id)
e   <- as.data.frame(readxl::read_excel(XLS, sheet = "edges_746"))
e$source <- as.character(e$source); e$target <- as.character(e$target)
EGO <- "MO00"

idx <- read.csv(file.path(SEC, "三维度指数_节点级.csv"), stringsAsFactors = FALSE,
                check.names = FALSE, fileEncoding = "UTF-8")
idA <- idx[idx$时期 == "ALL", ]
g <- simplify(graph_from_data_frame(e[, c("source", "target")], directed = FALSE,
                                    vertices = data.frame(name = nodes$id)))

d <- data.frame(节点 = idA$节点, 认知 = idA$认知指数, stringsAsFactors = FALSE)
d$出度 <- as.integer(table(factor(e$source, levels = nodes$id))[d$节点])
d$度 <- degree(g)[d$节点]
d$官员 <- as.integer(nodes$身份[match(d$节点, nodes$id)] == "官员")
d$僧人 <- as.integer(nodes$身份[match(d$节点, nodes$id)] == "僧人")
hav <- function(a1, o1, a2, o2) { r <- 6371; p <- pi/180
  dl <- (a2-a1)*p; dn <- (o2-o1)*p
  2*r*asin(pmin(1, sqrt(sin(dl/2)^2 + cos(a1*p)*cos(a2*p)*sin(dn/2)^2))) }
cg <- co[co$id == EGO, ]
d$距离 <- hav(cg$出生地纬度, cg$出生地经度,
              co$出生地纬度[match(d$节点, co$id)], co$出生地经度[match(d$节点, co$id)])
d$距离 <- ifelse(is.na(d$距离), median(d$距离, na.rm = TRUE), d$距离)
d$log距离 <- log(pmax(d$距离, 0.1))
d <- d[complete.cases(d$认知, d$出度), ]
say("表6_1 观测 n = ", nrow(d), "；出度均值 ", round(mean(d$出度), 2))

## ---- 表6_1 三模型逐层加入 ----
ms <- list(
  "模型1（仅认知）" = 出度 ~ 认知,
  "模型2（+网络位置）" = 出度 ~ 认知 + 度,
  "模型3（+身份与距离）" = 出度 ~ 认知 + 度 + 官员 + 僧人 + log距离)
fm <- lapply(ms, function(f) lm(f, d))
star <- function(p) ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "")))
cell <- function(m, v) {
  s <- summary(m)$coef
  if (!v %in% rownames(s)) return("—")
  sprintf("%.3f%s (%.3f)", s[v, 1], star(s[v, 4]), s[v, 2])
}
vlist <- c("认知" = "认知", "度（网络位置）" = "度", "身份（官员）" = "官员",
           "身份（僧人）" = "僧人", "距离（对数）" = "log距离")
t1 <- data.frame(变量 = c(names(vlist), "R²", "调整R²", "AIC", "N"), check.names = FALSE)
for (i in seq_along(fm)) {
  m <- fm[[i]]
  t1[[names(ms)[i]]] <- c(sapply(vlist, function(v) cell(m, v)),
                          sprintf("%.3f", summary(m)$r.squared),
                          sprintf("%.3f", summary(m)$adj.r.squared),
                          sprintf("%.1f", AIC(m)), nrow(d))
}
wr(t1, "tbl-6_1.csv"); say("[6_1]"); print(t1)

## ---- 表8_3 四方案 OLS / SAR（方案差异只体现在 4 个缺坐标节点的坐标取值）----
nocoord <- co$id[is.na(co$出生地经度) | is.na(co$出生地纬度)]
say("缺坐标节点 = ", paste(nocoord, collapse = ","))
co$纬度 <- co$出生地纬度; co$经度 <- co$出生地经度
dao_lat <- co$所属道_纬度; dao_lon <- co$所属道_经度
dmean_lat <- mean(co$出生地纬度, na.rm = TRUE); dmean_lon <- mean(co$出生地经度, na.rm = TRUE)
cg <- co[co$id == EGO, ]

apply_scheme <- function(tag, drop, THR = 250) {
  code <- substr(tag, 1, 1)
  cc <- co
  if (code == "A") {                    # 推断：取所属道治所
    cc$纬度[is.na(cc$纬度)] <- dao_lat[is.na(cc$纬度)]
    cc$经度[is.na(cc$经度)] <- dao_lon[is.na(cc$经度)]
  } else if (code == "C") {             # 多重插补：取本道已有坐标均值
    for (i in which(is.na(cc$纬度))) {
      same <- cc$所属道 == cc$所属道[i] & !is.na(cc$纬度)
      cc$纬度[i] <- mean(cc$纬度[same]); cc$经度[i] <- mean(cc$经度[same])
    }
  } else if (code == "D") {             # 均值插补：全网均值
    cc$纬度[is.na(cc$纬度)] <- dmean_lat; cc$经度[is.na(cc$经度)] <- dmean_lon
  }                                    # B：保持 NA，随后剔除
  cc$距离 <- hav(cg$出生地纬度, cg$出生地经度, cc$纬度, cc$经度)
  x <- d
  x$距离 <- cc$距离[match(x$节点, cc$id)]
  x$log距离 <- log(pmax(x$距离, 0.1))
  x <- x[!x$节点 %in% drop & !is.na(x$距离), ]
  cxy <- cc[match(x$节点, cc$id), c("经度", "纬度")]
  nb <- dnearneigh(as.matrix(cxy), 0, THR, longlat = TRUE)
  iso <- sum(card(nb) == 0)
  ncomp <- spdep::n.comp.nb(nb)$nc
  say("  阈值 ", THR, "km：孤立节点 ", iso, "；子图 ", ncomp)
  lw <- nb2listw(nb, style = "W", zero.policy = TRUE)
  f <- 出度 ~ 认知 + 度 + 官员 + 僧人 + log距离
  mo <- lm(f, x)
  sa <- tryCatch(lagsarlm(f, data = x, listw = lw, zero.policy = TRUE), error = function(err) NULL)
  p_rho <- "—"
  if (!is.null(sa)) {
    lr <- tryCatch(summary(sa)$LR1$p.value, error = function(e) NA)
    if (is.finite(lr)) p_rho <- sprintf("%.3f", lr)
  }
  data.frame(方案 = tag, 阈值km = THR, 孤立节点 = iso, 子图 = ncomp, 样本量 = nrow(x),
             OLS_R2 = sprintf("%.3f", summary(mo)$r.squared),
             OLS_AIC = sprintf("%.1f", AIC(mo)),
             距离系数 = sprintf("%.3f (%.3f)", coef(mo)["log距离"], summary(mo)$coef["log距离", 2]),
             SAR_rho = if (is.null(sa)) "—" else sprintf("%.3f", coef(sa)[["rho"]]),
             SAR_CI = if (is.null(sa) || is.null(sa$rho.se)) "—" else
               sprintf("[%.3f, %.3f]", coef(sa)[["rho"]] - 1.96 * sa$rho.se,
                       coef(sa)[["rho"]] + 1.96 * sa$rho.se),
             SAR_p = p_rho,
             check.names = FALSE)
}
t3 <- do.call(rbind, lapply(c(150, 250, 400), function(th)
  rbind(apply_scheme("B：空间剔除（删 4 节点）", nocoord, th),
        apply_scheme("D：均值插补（全网均值）", character(0), th))))
t3$SEM <- "不可识别（λ 越界，已弃）"
wr(t3, "tbl-8_3.csv"); say("[8_3]"); print(t3)

say("\n已写出 tbl-6_1 / tbl-8_3")
})

##########################################################
# N. 时期异质·群体差异·边界条件·剔除敏感性（表6-5 / 6-9 / 6-10 / 8-4）
# 源文件：33DW_CGSC_v1.0_ch05_第二节_时期异质群体差异边界条件剔除敏感性.R
##########################################################
local({
# 33DW：第二节 4 张待规格表（6_5 / 6_9 / 6_10 / 8_4）
# 口径：n=85 全期网络 + 四期子网；DV 全部用可测量

suppressPackageStartupMessages({library(readxl)})
ROOT <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(ROOT, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(ROOT, "_output")
D2   <- file.path(ROOT, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr <- function(df, name) {
  f <- file.path(OUT, name)
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}

nodes <- as.data.frame(read_excel(XLS, sheet = "nodes_total"))
names(nodes)[1] <- "id"
nodes$id <- trimws(as.character(nodes$id))
coord <- as.data.frame(read_excel(XLS, sheet = "nodes_坐标"))
coord$id <- trimws(as.character(coord$id))
coord$lon <- suppressWarnings(as.numeric(coord[["出生地经度"]]))
coord$lat <- suppressWarnings(as.numeric(coord[["出生地纬度"]]))
e746 <- as.data.frame(read_excel(XLS, sheet = "edges_746"))
e746$source <- trimws(as.character(e746$source)); e746$target <- trimws(as.character(e746$target))
per <- as.character(e746$period)

idx <- read.csv(file.path(D2, "三维度指数_节点级.csv"), fileEncoding = "UTF-8-BOM")
met <- read.csv(file.path(D2, "节点级指标_四期.csv"),     fileEncoding = "UTF-8-BOM")
say("指数行 ", nrow(idx), "；指标行 ", nrow(met))

id2lab <- setNames(nodes$Label, nodes$id)
id2idt <- setNames(nodes$身份, nodes$id)
idt <- ifelse(grepl("皇", id2idt), "皇帝", ifelse(grepl("官|仕", id2idt), "官员",
       ifelse(grepl("僧|释", id2idt), "僧人", "其他")))
names(idt) <- nodes$id

# —— 政治嵌入：皇帝邻×2 + 官员邻×1（无向去重，按期）——
pol <- function(period) {
  e <- e746[per == period, c("source", "target")]
  nb <- split(c(e$target, e$source), c(e$source, e$target))
  data.frame(id = names(nb),
             pol  = sapply(names(nb), function(v) sum(idt[nb[[v]]] == "皇帝", na.rm = TRUE) * 2 +
                                              sum(idt[nb[[v]]] == "官员", na.rm = TRUE)),
              emp  = sapply(names(nb), function(v) sum(idt[nb[[v]]] == "皇帝", na.rm = TRUE)),
              off  = sapply(names(nb), function(v) sum(idt[nb[[v]]] == "官员", na.rm = TRUE)),
             stringsAsFactors = FALSE)
}

PER <- c("P1", "P2", "P3", "P4")
D <- do.call(rbind, lapply(PER, function(pp) {
  px <- pol(pp)
  m <- idx[idx$时期 == pp, ]
  names(m)[names(m) == "节点"] <- "id"
  mm <- met[met$时期 == pp, ]
  names(mm)[names(mm) == "节点"] <- "id"
  z <- merge(merge(m, mm, by = "id", all.x = TRUE), px, by = "id", all.x = TRUE)
  z$时期 <- pp
  z
}))
D$pol[is.na(D$pol)] <- 0
D$出度[is.na(D$出度)] <- 0
say("合并行 ", nrow(D), "；政治嵌入均值 ", round(mean(D$pol), 2))

# —— 表6-5：分时期 关系指数 → 政治嵌入 ——
rows65 <- do.call(rbind, lapply(PER, function(pp) {
  d <- D[D$时期 == pp, ]
  f <- lm(pol ~ 关系指数, data = d)
  s <- summary(f)$coefficients
  data.frame(时期 = pp, 样本量 = nrow(d),
             关系系数 = round(s["关系指数", "Estimate"], 3),
             SE = round(s["关系指数", "Std. Error"], 3),
             p值 = round(s["关系指数", "Pr(>|t|)"], 3),
             R2 = round(summary(f)$r.squared, 3))
}))
d <- D; d$P3 <- as.integer(d$时期 == "P3")
fx <- lm(pol ~ 关系指数 * P3, data = d)
sx <- summary(fx)$coefficients
rows65 <- rbind(rows65, data.frame(时期 = "跨期交互（P3×关系）", 样本量 = nrow(d),
  关系系数 = round(sx["关系指数:P3", "Estimate"], 3),
  SE = round(sx["关系指数:P3", "Std. Error"], 3),
  p值 = round(sx["关系指数:P3", "Pr(>|t|)"], 3), R2 = round(summary(fx)$r.squared, 3)))
wr(rows65, "tbl-6_5.csv")
print(rows65)

# —— 表6-9：群体对三维度差异（标准化后平均绝对差）——
D$sid <- idt[D$id]
z <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
D$STRz <- z(D$结构指数); D$RELz <- z(D$关系指数); D$COGz <- z(D$认知指数)
pairs <- list(c("皇帝", "官员"), c("皇帝", "僧人"), c("官员", "僧人"))
rows69 <- do.call(rbind, lapply(pairs, function(pr) {
  a <- D[D$sid == pr[1], ]; b <- D[D$sid == pr[2], ]
  dif <- function(v) abs(outer(a[[v]], b[[v]], "-"))
  data.frame(群体对 = paste(pr, collapse = "—"),
             结构差异 = round(mean(dif("STRz")), 3),
             关系差异 = round(mean(dif("RELz")), 3),
             认知差异 = round(mean(dif("COGz")), 3),
             综合差异 = round(mean(c(mean(dif("STRz")), mean(dif("RELz")), mean(dif("COGz")))), 3))
}))
wr(rows69, "tbl-6_9.csv")
print(rows69)

# —— 表6-10：结构洞优势的边界条件（DV=有效规模）——
D$有效规模[is.na(D$有效规模)] <- 0
m1 <- lm(有效规模 ~ 结构指数 + 认知指数 + 关系指数, data = D)
m2 <- lm(有效规模 ~ 结构指数 * 认知指数 + 结构指数 * 关系指数, data = D)
b <- function(m, pat) { s <- summary(m)$coefficients; r <- s[grep(pat, rownames(s)), , drop = FALSE]
  data.frame(变量 = rownames(r), 系数 = round(r[, 1], 3), SE = round(r[, 2], 3),
             t值 = round(r[, 3], 2), p值 = round(r[, 4], 3)) }
rows610 <- rbind(b(m1, "指数$"), b(m2, ":"),
                 data.frame(变量 = "R²（主效应模型）", 系数 = round(summary(m1)$r.squared, 3),
                            SE = NA, t值 = NA, p值 = NA),
                 data.frame(变量 = "R²（交互模型）", 系数 = round(summary(m2)$r.squared, 3),
                            SE = NA, t值 = NA, p值 = NA))
wr(rows610, "tbl-6_10.csv")
print(rows610)

miss <- c("MO12", "MO18", "MO25", "MO26")
# —— 表8_4：剔除 4 个无坐标节点对网络结构的影响 ——
# 说明：这 4 人在空间回归中因无坐标本已被剔除，故“逐一剔除”只对网络侧有意义
nb_all <- local({
  nb <- split(c(e746$target, e746$source), c(e746$source, e746$target))
  nb
})
ego <- "MO00"
stat <- function(drop) {
  keep <- setdiff(names(nb_all), drop)
  edges <- unique(t(apply(do.call(rbind, lapply(keep, function(v)
      data.frame(a = v, b = nb_all[[v]]))), 1, function(r) sort(c(r[1], r[2])))))
  edges <- edges[edges[, 1] %in% keep & edges[, 2] %in% keep, , drop = FALSE]
  ecount <- nrow(edges); n <- length(keep)
  deg <- table(c(edges[, 1], edges[, 2]))
  data.frame(剔除对象 = if (length(drop) == 0) "不剔除（基准 85）" else paste0("剔除 ", paste(drop, collapse = "+")),
             节点数 = n, 无向边 = ecount,
             密度 = round(ecount / (n * (n - 1) / 2), 4),
             平均度 = round(mean(as.numeric(deg)), 3),
             澄观度 = as.integer(deg[ego]))
}
rows84 <- rbind(stat(character(0)), do.call(rbind, lapply(miss, stat)), stat(miss))
wr(rows84, "tbl-8_4.csv")
print(rows84)
say("已写出 tbl-6_5 / 6_9 / 6_10 / 8_4")
})

##########################################################
# O. 网络存续与指标构造敏感性（表6-16 / 8-8 / 8-9 / 8-10）
# 源文件：34DW_CGSC_v1.0_ch05_第二节_存续与指标构造敏感性.R
##########################################################
local({
# 34DW：6_16 网络存续 + 8_8/8_9/8_10 指标构造敏感性
suppressPackageStartupMessages(library(readxl))
ROOT <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(ROOT, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(ROOT, "_output")
D2   <- file.path(ROOT, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr <- function(df, name) {
  f <- file.path(OUT, name)
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}

nodes <- as.data.frame(read_excel(XLS, sheet = "nodes_total")); names(nodes)[1] <- "id"
nodes$id <- trimws(as.character(nodes$id))
e746 <- as.data.frame(read_excel(XLS, sheet = "edges_746"))
e746$source <- trimws(as.character(e746$source)); e746$target <- trimws(as.character(e746$target))
idt <- ifelse(grepl("皇", nodes$身份), "皇帝", ifelse(grepl("官", nodes$身份), "官员",
       ifelse(grepl("僧", nodes$身份), "僧人", "其他")))
names(idt) <- nodes$id
idx <- read.csv(file.path(D2, "三维度指数_节点级.csv"), fileEncoding = "UTF-8-BOM")
met <- read.csv(file.path(D2, "节点级指标_四期.csv"),     fileEncoding = "UTF-8-BOM")

nb_by_period <- lapply(c("P1","P2","P3","P4"), function(p) {
  e <- e746[e746$period == p, c("source","target")]
  split(c(e$target, e$source), c(e$source, e$target))
})
names(nb_by_period) <- c("P1","P2","P3","P4")
ego <- "MO00"

# —— 表6-16：澄观直连邻居的后续期存续 ——
nb_full <- local({ e <- e746[, c("source","target")]
  split(c(e$target, e$source), c(e$source, e$target)) })
nbr <- unique(nb_full[[ego]])
nbr <- nbr[!is.na(nbr)]
say("P1 澄观邻居 ", length(nbr))
cnt <- function(x) sum(sapply(nb_by_period[c("P2","P3","P4")],
                             function(nb) length(nb[[x]]) > 0))
rows616 <- do.call(rbind, lapply(c("皇帝","官员","僧人"), function(g) {
  v <- nbr[idt[nbr] == g]
  pres <- vapply(v, cnt, numeric(1))
  data.frame(邻居类别 = g, 人数 = length(v),
             平均存续期数 = round(mean(pres), 2),
             后继期存续率 = round(mean(pres / 3), 3))
}))
pres_all <- vapply(nbr, cnt, numeric(1))
rows616 <- rbind(rows616, data.frame(邻居类别 = "全部邻居", 人数 = length(nbr),
  平均存续期数 = round(mean(pres_all), 2), 后继期存续率 = round(mean(pres_all / 3), 3)))
wr(rows616, "tbl-6_16.csv"); print(rows616)

# —— 构建节点—期面板 ——
D <- do.call(rbind, lapply(c("P1","P2","P3","P4"), function(p) {
  m <- idx[idx$时期 == p, ]; names(m)[names(m)=="节点"] <- "id"
  mm <- met[met$时期 == p, ]; names(mm)[names(mm)=="节点"] <- "id"
  z <- merge(merge(m, mm, by = "id", all.x = TRUE), data.frame(id = names(nb_by_period[[p]]),
       邻居数2 = sapply(nb_by_period[[p]], length)), by = "id", all.x = TRUE)
  z$时期 <- p; z
}))
D$出度[is.na(D$出度)] <- 0; D$中介中心性[is.na(D$中介中心性)] <- 0
D$有效规模[is.na(D$有效规模)] <- 0; D$约束[is.na(D$约束)] <- 1
# 政治嵌入
D$pol <- 0
for (i in seq_len(nrow(D))) {
  nb <- nb_by_period[[D$时期[i]]][[D$id[i]]]
  D$pol[i] <- sum(idt[nb] == "皇帝", na.rm = TRUE) * 2 + sum(idt[nb] == "官员", na.rm = TRUE)
}
say("面板行 ", nrow(D), "；pol 均值 ", round(mean(D$pol), 2))

z <- function(x) (x - mean(x)) / sd(x)
# —— 表8-8：认知指数构造敏感性（DV=出度）——
mk <- function(v) { d <- D; d$iv <- v; lm(出度 ~ iv + 结构指数 + 关系指数, data = d) }
vars88 <- list("原指数（连续）" = D$认知指数,
               "认知边数（计数）" = D$COG边,
               "指数秩（序位）" = rank(D$认知指数),
               "二分化（高于均值=1）" = as.integer(D$认知指数 > mean(D$认知指数)))
rows88 <- do.call(rbind, lapply(names(vars88), function(k) {
  f <- mk(vars88[[k]]); s <- summary(f)$coefficients
  data.frame(指标构造 = k, 系数 = round(s["iv", 1], 4), SE = round(s["iv", 2], 4),
             p值 = round(s["iv", 4], 3), R2 = round(summary(f)$r.squared, 3))
}))
wr(rows88, "tbl-8_8.csv"); print(rows88)

# —— 表8-9：关系指数构造敏感性（X→M=邻居数→Y=政治嵌入）——
recip <- function(p) {
  e <- e746[e746$period == p, c("source","target")]
  k <- paste(e$source, e$target); r <- paste(e$target, e$source)
  dd <- data.frame(id = c(e$source[k %in% r], e$target[k %in% r]))
  as.data.frame(table(dd$id), stringsAsFactors = FALSE) -> t
  names(t) <- c("id", "mut")
  t
}
MUT <- do.call(rbind, lapply(c("P1","P2","P3","P4"), function(p) {
  t <- recip(p); t$时期 <- p; t
}))
D <- merge(D, MUT, by = c("id", "时期"), all.x = TRUE); D$mut[is.na(D$mut)] <- 0
med <- function(X) {
  a <- lm(mut ~ X, data = D); b <- lm(pol ~ mut + X, data = D)
  sa <- summary(a)$coefficients; sb <- summary(b)$coefficients
  ind <- sa[2, 1] * sb[2, 1]
  c(a = sa[2, 1], pa = sa[2, 4], b = sb[2, 1], pb = sb[2, 4], cp = sb[3, 1],
    ind = ind, share = abs(ind) / (abs(sb[3, 1]) + abs(ind)))
}
ve <- list("原指数（连续）" = D$关系指数, "关系边数（计数）" = D$REL边,
           "指数秩（序位）" = rank(D$关系指数),
           "关系边数+互惠（双指标）" = D$REL边 + D$mut)
rows89 <- do.call(rbind, lapply(names(ve), function(k) {
  r <- med(ve[[k]])
  data.frame(指标构造 = k, a = round(r["a"], 3), p_a = round(r["pa"], 3),
             b = round(r["b"], 3), p_b = round(r["pb"], 3),
             直接c = round(r["cp"], 3), 间接 = round(r["ind"], 3),
             间接占比 = paste0(round(r["share"] * 100, 1), "%"))
}))
wr(rows89, "tbl-8_9.csv"); print(rows89)

# —— 表8-10：结构指标构造敏感性（DV=有效规模）——
vs <- list("原指数（连续）" = D$结构指数, "结构边数（计数）" = D$STR边,
           "指数秩（序位）" = rank(D$结构指数),
           "二分化（高于均值=1）" = as.integer(D$结构指数 > mean(D$结构指数)))
rows810 <- do.call(rbind, lapply(names(vs), function(k) {
  d <- D; d$iv <- z(vs[[k]])
  f <- lm(有效规模 ~ iv + 认知指数 + 关系指数, data = d)
  st <- summary(f)$coefficients
  data.frame(指标构造 = k, 系数 = round(st["iv", 1], 4), SE = round(st["iv", 2], 4),
             p值 = round(st["iv", 4], 3), R2 = round(summary(f)$r.squared, 3))
}))
wr(rows810, "tbl-8_10.csv"); print(rows810)
say("已写出 tbl-6_16 / 8_8 / 8_9 / 8_10")
})

##########################################################
# P. 身份编码反事实（表6-6）
# 源文件：35DW_CGSC_v1.0_ch05_第二节_身份编码反事实.R
##########################################################
local({
# 35DW：表6-6 身份编码反事实（澄观“七帝门师”计为僧人 vs 计为皇帝类）
suppressPackageStartupMessages(library(readxl))
ROOT <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(ROOT, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(ROOT, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr <- function(df, name) {
  f <- file.path(OUT, name)
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}

nodes <- as.data.frame(read_excel(XLS, sheet = "nodes_total")); names(nodes)[1] <- "id"
nodes$id <- trimws(as.character(nodes$id))
cc <- as.data.frame(read_excel(XLS, sheet = "nodes_坐标"))
cc$id <- trimws(as.character(cc$id))
cc$lon <- suppressWarnings(as.numeric(cc[["出生地经度"]])); cc$lat <- suppressWarnings(as.numeric(cc[["出生地纬度"]]))
cc$dao <- cc[["所属道"]]
e <- as.data.frame(read_excel(XLS, sheet = "edges_746"))
e$source <- trimws(as.character(e$source)); e$target <- trimws(as.character(e$target))

u <- unique(t(apply(e[, c("source","target")], 1, function(r) sort(c(r[1], r[2])))))
u <- as.data.frame(u, stringsAsFactors = FALSE); names(u) <- c("a","b")
say("无向边 ", nrow(u))
ego <- "MO00"

base_idt <- ifelse(grepl("皇", nodes$身份), "皇帝", ifelse(grepl("官", nodes$身份), "官员",
             ifelse(grepl("僧", nodes$身份), "僧人", "其他")))
names(base_idt) <- nodes$id

run <- function(coding) {
  idt <- base_idt
  if (coding == "B：澄观计为皇帝类") idt[ego] <- "皇帝"
  u$same_id  <- as.integer(idt[u$a] == idt[u$b])
  u$same_dao <- as.integer(!is.na(cc$dao[match(u$a, cc$id)]) &
                           !is.na(cc$dao[match(u$b, cc$id)]) &
                           cc$dao[match(u$a, cc$id)] == cc$dao[match(u$b, cc$id)])
  u$ego_edge <- as.integer(u$a == ego | u$b == ego)
  f <- glm(same_id ~ same_dao + ego_edge, family = binomial, data = u)
  s <- summary(f)$coefficients
  data.frame(编码方案 = coding,
             同身份边 = sum(u$same_id), 占比 = sprintf("%.3f", mean(u$same_id)),
             同身份系数 = sprintf("%.3f", s["same_dao", 1] * 0 + s["(Intercept)", 1] * 0 + s["ego_edge", 1] * 0 + 0),
             AIC = sprintf("%.1f", AIC(f)))
}

# 直接给关键量：同身份边数、同身份系数（logit）
res <- do.call(rbind, lapply(c("A：澄观计为僧人（现行）", "B：澄观计为皇帝类（反事实）"), function(cd) {
  idt <- base_idt; if (grepl("B：", cd)) idt[ego] <- "皇帝"
  u$same_id <- as.integer(idt[u$a] == idt[u$b])
  u$same_dao <- as.integer(!is.na(cc$dao[match(u$a, cc$id)]) & !is.na(cc$dao[match(u$b, cc$id)]) &
                            cc$dao[match(u$a, cc$id)] == cc$dao[match(u$b, cc$id)])
  f <- glm(same_id ~ same_dao, family = binomial, data = u)
  s <- summary(f)$coefficients
  data.frame(编码方案 = cd, 同身份边 = sum(u$same_id),
             同身份占比 = sprintf("%.3f", mean(u$same_id)),
             同身份倾向_odds = sprintf("%.3f", exp(s["same_dao", 1])),
             p值 = sprintf("%.3f", s["same_dao", 4]),
             AIC = sprintf("%.1f", AIC(f)))
}))
wr(res, "tbl-6_6.csv"); print(res)

# 澄观自身指标（两编码下不变，作对照）
met <- read.csv(file.path(ROOT, "_output/节点级指标_四期.csv"), fileEncoding = "UTF-8-BOM")
idx <- read.csv(file.path(ROOT, "_output/三维度指数_节点级.csv"), fileEncoding = "UTF-8-BOM")
m <- met[met$时期 == "P3" & met$节点 == ego, ]
i <- idx[idx$时期 == "ALL" & idx$节点 == ego, ]
say("澄观 P3：度 ", m$邻居数, " 中介 ", round(m$中介中心性, 3), " 约束 ", round(m$约束, 4),
    " 有效规模 ", round(m$有效规模, 2), "；ALL 三维度 ", i$结构指数, "/", i$关系指数, "/", i$认知指数)
say("已写出 tbl-6_6")
})

##########################################################
# Q. 同质性跨维度 ERGM（表8-X）
# 源文件：36DW_CGSC_v1.0_ch05_第二节_同质性跨维度ERGM.R
##########################################################
local({
# 36DW：表8_X 同质性效应跨维度稳健性（ERGM，MPLE 估计）
suppressPackageStartupMessages({library(readxl); library(network); library(ergm)})
ROOT <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(ROOT, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(ROOT, "_output")
say  <- function(...) cat(..., "\n", sep = "")
wr <- function(df, name) {
  f <- file.path(OUT, name)
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}

nodes <- as.data.frame(read_excel(XLS, sheet = "nodes_total")); names(nodes)[1] <- "id"
nodes$id <- trimws(as.character(nodes$id))
cc <- as.data.frame(read_excel(XLS, sheet = "nodes_坐标")); cc$id <- trimws(as.character(cc$id))
cc$lon <- suppressWarnings(as.numeric(cc[["出生地经度"]])); cc$lat <- suppressWarnings(as.numeric(cc[["出生地纬度"]]))
e <- as.data.frame(read_excel(XLS, sheet = "edges_746"))
e$source <- trimws(as.character(e$source)); e$target <- trimws(as.character(e$target))

ids <- nodes$id
net <- network(matrix(0, length(ids), length(ids), dimnames = list(ids, ids)), directed = FALSE)
for (i in seq_len(nrow(e))) net[e$source[i], e$target[i]] <- 1
say("节点 ", network.size(net), " 边 ", network.edgecount(net))

idt <- ifelse(grepl("皇", nodes$身份), "皇帝", ifelse(grepl("官", nodes$身份), "官员",
             ifelse(grepl("僧", nodes$身份), "僧人", "其他")))
dao <- cc[["所属道"]][match(ids, cc$id)]; dao[is.na(dao)] <- "未详"
city <- ifelse(is.na(cc$lon[match(ids, cc$id)]), "未详",
        ifelse(abs(cc$lon[match(ids, cc$id)] - 108.95) < 0.5, "长安", "外地"))
net %v% "idt" <- idt; net %v% "dao" <- dao; net %v% "city" <- city

fit <- function(txt) {
  m <- tryCatch(ergm(as.formula(paste("net ~ edges +", txt)), estimate = "MPLE"),
                error = function(x) { cat("ERR:", conditionMessage(x), "\n"); NULL })
  if (is.null(m)) return(data.frame(项 = "拟合失败", 系数 = NA, SE = NA, 系数_z = NA, p值 = NA, AIC = NA))
  s <- summary(m)$coefficients
  data.frame(项 = rownames(s)[2], 系数 = sprintf("%.3f", s[2, 1]), SE = sprintf("%.3f", s[2, 2]),
             系数_z = sprintf("%.2f", s[2, 3]), p值 = sprintf("%.3f", s[2, 4]),
             AIC = sprintf("%.1f", AIC(m)))
}
res <- do.call(rbind, list(
  cbind(维度 = "身份同质", fit('nodematch("idt")')),
  cbind(维度 = "所属道同质", fit('nodematch("dao")')),
  cbind(维度 = "同城（长安/外地）", fit('nodematch("city")'))))
wr(res, "tbl-8_X.csv"); print(res)
say("已写出 tbl-8_X")
})

##########################################################
# R. 宗派归并与同质检验（表3-2，补8-X宗派行）
# 源文件：38DW_CGSC_v1.0_ch05_第二节_宗派归并与同质检验.R
##########################################################
local({
# 38DW：宗派归并 + 宗派同质检验（补 8_X 一行，重做 3_2）
suppressPackageStartupMessages({library(readxl); library(network); library(ergm)})
ROOT <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLS  <- file.path(ROOT, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(ROOT, "_output")
wr <- function(df, name) {
  f <- file.path(OUT, name)
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}
nodes <- as.data.frame(read_excel(XLS, sheet = "nodes_total")); names(nodes)[1] <- "id"
nodes$id <- trimws(as.character(nodes$id))
e <- as.data.frame(read_excel(XLS, sheet = "edges_746"))
e$source <- trimws(as.character(e$source)); e$target <- trimws(as.character(e$target))

raw <- nodes$sect
sch <- rep("未详", length(raw))
sch[raw %in% c("华严宗")] <- "华严宗"
sch[raw %in% c("禅宗", "禪宗", "荷泽宗", "牛头宗")] <- "禅宗"
sch[raw %in% c("律宗")] <- "律宗"
sch[raw %in% c("广学诸宗")] <- "广学诸宗"
sch[raw %in% c("净土宗", "净众宗", "密宗", "起信论", "三论宗", "天台宗", "其它")] <- "其他宗派"
names(sch) <- nodes$id

lv <- c("华严宗", "禅宗", "律宗", "广学诸宗", "其他宗派", "未详")
n_lv <- as.integer(table(factor(sch, levels = lv)))
tab32 <- data.frame(
  归并类别 = lv,
  原始写法 = c("华严宗", "禅宗 / 禪宗 / 荷泽宗 / 牛头宗", "律宗", "广学诸宗",
               "净土宗 / 净众宗 / 密宗 / 起信论 / 三论宗 / 天台宗 / 其它", "原始为空"),
  人数 = n_lv,
  stringsAsFactors = FALSE)
wr(tab32, "tbl-3_2.csv"); print(tab32)

ids <- nodes$id
net <- network(matrix(0, length(ids), length(ids), dimnames = list(ids, ids)), directed = FALSE)
for (i in seq_len(nrow(e))) net[e$source[i], e$target[i]] <- 1
net %v% "sch" <- sch
m <- ergm(net ~ edges + nodematch("sch"), estimate = "MPLE")
s <- summary(m)$coefficients
say <- function(...) cat(..., "\n", sep = "")

u <- unique(t(apply(e[, c("source","target")], 1, function(r) sort(c(r[1], r[2])))))
same <- sch[u[, 1]] == sch[u[, 2]] & sch[u[, 1]] != "未详"
say("同宗派边 ", sum(same), " / ", nrow(u), " = ", sprintf("%.3f", mean(same)))

x <- read.csv(file.path(OUT, "tbl-8_X.csv"), fileEncoding = "UTF-8-BOM", check.names = FALSE)
add <- data.frame(维度 = "宗派同质（归并六类）", 项 = "nodematch.sch",
                  系数 = sprintf("%.3f", s[2, 1]), SE = sprintf("%.3f", s[2, 2]),
                  系数_z = sprintf("%.2f", s[2, 3]), p值 = sprintf("%.3f", s[2, 4]),
                  AIC = sprintf("%.1f", AIC(m)), stringsAsFactors = FALSE)
x <- rbind(x, add)
wr(x, "tbl-8_X.csv"); print(add)
say("已写出 tbl-3_2 / tbl-8_X（4 行）")
})

##########################################################
# E. 本节自检：CSV 齐否 + 与论文 read.csv 对齐否
##########################################################
local({
  want <- c("tbl-6_12", "tbl-6_13", "tbl-6_14", "tbl-8_5", "tbl-8_6",
            "tbl-8_7", "tbl-8_11", "tbl-8_17", "tbl-8_18", "tbl-8_19", "tbl-8_21",
            "tbl-8_22", "tbl-8_24", "tbl-6_4", "tbl-6_8",
            "tbl-8_12", "tbl-8_13", "tbl-8_14", "tbl-8_15", "tbl-8_16", "tbl-6_2", "tbl-6_3", "tbl-6_11",
                        "tbl-8_20", "tbl-8_23", "tbl-8_27", "tbl-8_28",
                        "tbl-8_25", "tbl-8_26", "tbl-6_1", "tbl-8_3", "tbl-6_5", "tbl-6_9", "tbl-6_10", "tbl-8_4", "tbl-6_16", "tbl-8_8", "tbl-8_9", "tbl-8_10", "tbl-6_6", "tbl-8_X", "tbl-3_2")
  cat("\n=== 第二节自检 ===\n")
  ok <- 0
  for (t in want) {
    f <- file.path(OUT, paste0(t, ".csv"))
    if (file.exists(f)) {
      n <- length(readLines(f, encoding = "UTF-8")) - 1
      cat(sprintf("  %-11s 存在  数据行 %d\n", t, n))
      ok <- ok + 1
    } else {
      cat(sprintf("  %-11s 缺失\n", t))
    }
  }
  qmd <- readLines(QMD, encoding = "UTF-8", warn = FALSE)
  cited <- unique(sub(".*_output/([^\"]+).csv.*", "\\1",
                      grep("_output/", qmd, value = TRUE)))
  miss <- setdiff(want, cited)
  cat(sprintf("\n  CSV 就绪 %d/%d；论文 read.csv 覆盖 %d/%d\n",
              ok, length(want), length(intersect(want, cited)), length(want)))
  if (length(miss)) cat("  论文尚未引用：", paste(miss, collapse = ", "), "\n")
  cat("=== 自检结束 ===\n")

  have <- file.exists(file.path(OUT, paste0(want, ".csv")))
  st <- ifelse(!have, "缺失",
               ifelse(want %in% cited, "存在·论文已引用", "存在·论文未引用"))
  write.csv(data.frame(表号 = want, 状态 = st),
            file.path(OUT, "23DW_第二节_表清单.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
})
