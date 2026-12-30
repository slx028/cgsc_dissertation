# F1 核心：结构洞替代指标、道级复核、双口径、多阶结构洞、鲁棒性、中心性与四期空间回归
# 第一节（结构洞与空间回归）合并版；各段以 local() 包裹，互不污染命名空间。
# 环境：Rscript；依赖 readxl / igraph / spdep / spatialreg / network；输出至 _output
suppressPackageStartupMessages({
  library(readxl); library(igraph); library(spdep); library(spatialreg); library(sandwich)
})
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
wr <- function(df, f) {
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  raw <- readBin(f, "raw", n = file.size(f))
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), raw), f)
}
stopifnot(file.exists(file.path(BASE, "nodes85+edges(p1-p4).xlsx")))

# ===== 来源：09DW_CGSC_v1.0_ch05_结构洞替代指标与效应量_85节点.R =====
local({
# ============================================================
# DW_CGSC_v1.0_ch05_结构洞替代指标与效应量_85节点.R
#
# 用途：补两处旧内联常数之脚本出口——
#   (甲) 表A1 tbl-dao-rob-alt：结构洞主指标 Betweenness/Degree 与对照指标
#        Closeness/Degree 之 Top15 排序及两法一致性；
#   (乙) 表A5 tbl-dao-rob-effectsize：同道内 / 跨道之三维度均值与 Cohen's d，
#        附 bootstrap 95% 置信区间。
#
# 口径：
#   网络以全期 746 条记录构建（85 节点、618 有序弧；Undirected 补反向弧）；
#   Betweenness 取 igraph 有向归一化值；Closeness 取 igraph 全图归一化值；
#   Degree 取入度+出度（有向 total）；结构洞分值 = 中心性 / Degree；
#   三维度边值：STR/REL/COG 由“关系类型”三分（详见下文注释），边值取两端节点分值之均。
#
# 输出：_output/output_gis85/
#   hole_alt_compare.csv、effectsize_ci.csv
#   D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/tbl-dao-rob-alt.csv、tbl-dao-rob-effectsize.csv
# ============================================================

options(stringsAsFactors = FALSE)
for (p in c("igraph", "readxl")) if (!require(p, character.only = TRUE, quietly = TRUE))
  install.packages(p, repos = "https://cloud.r-project.org")

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
G85 <- file.path(BASE, "_output/output_gis85")
TBL <- file.path(BASE, "_output")
for (d in c(G85, TBL)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

LOG <- file.path(G85, "运行日志_结构洞与效应量.txt")
log_lines <- character(0)
say <- function(...) { txt <- paste0(...); log_lines <<- c(log_lines, txt); cat(txt, "\n") }
say("========================================")
say("ch05 结构洞替代指标 与 边界效应量（85 节点 / 746 记录）")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("========================================")

# ---- 0. 数据与图 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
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

el <- matrix("", nrow = 0, ncol = 2)
for (i in seq_len(nrow(e))) {
  if (e$Source[i] == e$Target[i]) next
  el <- rbind(el, c(e$Source[i], e$Target[i]))
  if (e$relationship_dir[i] == "Undirected") el <- rbind(el, c(e$Target[i], e$Source[i]))
}
el <- unique(el)
g <- igraph::graph_from_edgelist(el, directed = TRUE)
say("图：节点 ", igraph::vcount(g), "；有序弧 ", igraph::ecount(g))

# ---- 1. 结构洞：Betweenness/Degree 与 Closeness/Degree ----
gu <- igraph::as_undirected(g, mode = "collapse")
deg <- igraph::degree(gu)   # 唯一邻居数，与正文 Degree 口径一致
bet <- igraph::betweenness(g, directed = TRUE, normalized = TRUE)
clo <- igraph::closeness(g, mode = "all", normalized = TRUE)
say("Degree 零值节点数：", sum(deg == 0), "；Closeness 非有限数：", sum(!is.finite(clo)))

hs_bet <- ifelse(deg > 0, bet / deg, NA_real_)
hs_clo <- ifelse(deg > 0 & is.finite(clo), clo / deg, NA_real_)

nm <- igraph::V(g)$name
df <- data.frame(id = nm, Label = as.character(nodes$Label[match(nm, ids)]),
                 身份 = as.character(nodes$身份[match(nm, ids)]),
                 Degree = as.numeric(deg), Betweenness = as.numeric(bet),
                 Closeness = as.numeric(clo),
                 hole_score_BetDe = as.numeric(hs_bet),
                 hole_score_CloDe = as.numeric(hs_clo),
                 check.names = FALSE, stringsAsFactors = FALSE)

# Closeness/Degree 以“值大者占优势”（近中心度高=结构洞少），与约束系数“值小者占优”方向相反，
# 故先取负统一符号（h_neg = -CloDe），再与主指标同向比较；原值保留在 h_raw 列备查。
df$h_raw <- df$hole_score_CloDe
df$h_neg <- -df$hole_score_CloDe

ord_b <- order(-df$hole_score_BetDe, df$id)
ord_c <- order(-df$h_neg, df$id)          # 负号后：值大=结构洞多，与主指标同向
df$排名_BetDe <- NA_integer_; df$排名_BetDe[ord_b] <- seq_len(nrow(df))
df$排名_CloDe_neg <- NA_integer_; df$排名_CloDe_neg[ord_c] <- seq_len(nrow(df))

top15_b <- df$id[ord_b][1:15]
top15_c <- df$id[ord_c][1:15]
common <- intersect(top15_b, top15_c)
say("\n主指标 Top15：", paste(top15_b, collapse = "、"))
say("对照 Top15（已取负同向）：", paste(top15_c, collapse = "、"))
say("两法共同识别：", length(common), "/15（", round(length(common) / 15 * 100, 1), "%）")
say("两法分值 Spearman（h 取负后）：", round(cor(df$hole_score_BetDe,
                                    df$h_neg, method = "spearman",
                                    use = "complete.obs"), 4))
say("澄观在对照指标中的位次（取负后）：", df$排名_CloDe_neg[df$id == "A001755"])

top10_df <- df[ord_b[1:10], c("id", "Label", "身份", "Degree",
                              "hole_score_BetDe", "排名_CloDe_neg")]
write.csv(df, file.path(G85, "hole_alt_compare.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(df[, c("id", "Label", "身份", "Degree", "Betweenness", "Closeness",
                 "hole_score_BetDe", "h_raw", "h_neg", "排名_BetDe", "排名_CloDe_neg")],
          file.path(G85, "hole_alt_compare_neg.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(top10_df, file.path(TBL, "tbl-dao-rob-alt.csv"), row.names = FALSE, fileEncoding = "UTF-8")
say("\nTop10 主指标：\n")
print(df[ord_b[1:10], c("id", "Label", "身份", "hole_score_BetDe", "排名_CloDe_neg")])

# ---- 2. 边界效应量（同道 / 跨道，Cohen's d + bootstrap CI）----
# 三维度边值取 all_edges_multi_dim_v2.csv 之 STR / REL / COG（0/1 多维标记），
# 按 (source,target,period) 与 edges_746 对齐，与 01 脚本同一对齐法。
DIM_CSV <- "D:/cgsc_dissertation/_code chapter/ch05/_input/all_edges_multi_dim_v2.csv"
dims <- read.csv(DIM_CSV, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
say("\n维度表行数：", nrow(dims), "；列：", paste(names(dims), collapse = "、"))

e$key <- paste(e$source, e$target, e$period, sep = "|")
dims$key <- paste(dims$source, dims$target, dims$period, sep = "|")
e$seq_in_key <- ave(seq_len(nrow(e)), e$key, FUN = seq_along)
dims$seq_in_key <- ave(seq_len(nrow(dims)), dims$key, FUN = seq_along)
dims_key <- paste(dims$key, dims$seq_in_key, sep = "#")
e$dkey <- paste(e$key, e$seq_in_key, sep = "#")
idx <- match(e$dkey, dims_key)
e$STR <- as.numeric(dims$STR[idx])
e$REL <- as.numeric(dims$REL[idx])
e$COG <- as.numeric(dims$COG[idx])
say("维度对齐成功行数：", sum(!is.na(e$STR)), " / ", nrow(e))

dao <- as.character(nodes$Circuit)
names(dao) <- ids
edge_df <- data.frame(
  Source = e$Source, Target = e$Target,
  same_dao = as.integer(!is.na(dao[e$Source]) & !is.na(dao[e$Target]) &
                        dao[e$Source] == dao[e$Target]),
  STR = e$STR, REL = e$REL, COG = e$COG, stringsAsFactors = FALSE)
edge_df <- edge_df[!is.na(edge_df$STR), ]
edge_df <- edge_df[complete.cases(edge_df[, c("STR", "REL", "COG")]), ]
say("参与效应量之边：", nrow(edge_df), "；同道 ", sum(edge_df$same_dao == 1),
    "；跨道 ", sum(edge_df$same_dao == 0))

cohens_d <- function(x, y) {
  nx <- length(x); ny <- length(y)
  sp <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2))
  (mean(x) - mean(y)) / sp
}
set.seed(20261201)
es <- do.call(rbind, lapply(c("STR", "REL", "COG"), function(v) {
  x <- edge_df[[v]][edge_df$same_dao == 1]
  y <- edge_df[[v]][edge_df$same_dao == 0]
  d <- cohens_d(x, y)
  bs <- replicate(2000, {
    cohens_d(sample(x, length(x), TRUE), sample(y, length(y), TRUE))
  })
  ci <- quantile(bs, c(0.025, 0.975))
  data.frame(维度 = v, 同道内均值 = round(mean(x), 4), 跨道均值 = round(mean(y), 4),
             Cohen_d = round(d, 4), CI下限 = round(ci[1], 4), CI上限 = round(ci[2], 4),
             跨零 = ifelse(ci[1] < 0 & ci[2] > 0, "是", "否"),
             解释 = ifelse(abs(d) < 0.2, "微小", ifelse(abs(d) < 0.5, "小",
                      ifelse(abs(d) < 0.8, "中等", "大"))),
             stringsAsFactors = FALSE)
}))
say("\n边界效应量（同道 n=", sum(edge_df$same_dao == 1),
    "，跨道 n=", sum(edge_df$same_dao == 0), "）：\n"); print(es)
write.csv(es, file.path(G85, "effectsize_ci.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(es, file.path(TBL, "tbl-dao-rob-effectsize.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 3. 图A5：效应量森林图（旧图 figA5 依旧值作，另存 v2）----
FIG5 <- file.path(G85, "figA5_effect_size_forest_v2.png")
png(FIG5, width = 1600, height = 1100, res = 220, family = "sans")
op <- par(mar = c(5, 11, 4, 9))
y <- rev(seq_len(nrow(es)))
plot(es$Cohen_d, y, xlim = range(c(es$CI下限, es$CI上限, 0)) * 1.35,
     ylim = c(0.4, nrow(es) + 0.6), pch = 19, cex = 1.6, col = "#4a6fa5",
     yaxt = "n", xlab = "Cohen's d", ylab = "",
     main = "边界效应量（同道 vs 跨道）")
segments(es$CI下限, y, es$CI上限, y, col = "#4a6fa5", lwd = 2)
abline(v = 0, lty = 2, col = "grey40")
axis(2, at = y, labels = paste0(es$维度, "  d=", sprintf("%.3f", es$Cohen_d)),
     las = 1, cex.axis = 1.1)
text(es$CI上限, y, sprintf("[%.3f, %.3f]", es$CI下限, es$CI上限),
     pos = 4, cex = 0.95, xpd = NA)
par(op); dev.off()
say("\n图已写：", FIG5)

say("\n输出：", G85, "；", TBL)
writeLines(log_lines, LOG, useBytes = TRUE)

})

# ===== 来源：10DW_CGSC_v1.0_ch05_道级结构复核_85节点.R =====
local({
# ============================================================
# DW_CGSC_v1.0_ch05_道级结构复核_85节点.R
#
# 用途：把 ch05 第九节“帝网之纬”一至六目之数值，改为“原始数据 → 本脚本 → CSV”单向流，
#   并在两种“道归属”口径下各出一套结果，供定夺：
#     A. csv     —— 原始节点属性表 chengguan_nodes_cleaned_85.csv 之 Circuit 字段（85 节点）
#     B. legacy  —— 第九节旧稿所本之 DW_CGSC_v1.0_道级深度分析.R 内硬编码映射
#   两者道分布不同（A：关内 46、江南道 10、江南东道 3……；B：关内 29、江南东道 18……），
#   故“同道内/跨道”诸比例随之迥异，须择一为定，另一为对照。
#
# 口径：网络同 01DW 脚本 —— 同一 source-target 只留一弧，relationship_dir=Undirected 者补反向弧，
#   删自环，共 618 弧；无向投影 352 条。Degree 取唯一邻居数；Betweenness 有向归一化；
#   三维度取 _input/all_edges_multi_dim_v2.csv 之 STR/REL/COG，按 (source,target,period) 对齐。
#   道内密度 = 内部无向边 / [n(n−1)/2]；跨道密度 = 跨道无向边 / (n1·n2)。
#
# 输出：_output/output_道级复核/（两套口径各一组 CSV）；D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/（tbl-dao-*.csv，暂按 A 口径）
# ============================================================

options(stringsAsFactors = FALSE)
set.seed(20261113)
for (p in c("readxl", "igraph")) if (!require(p, character.only = TRUE, quietly = TRUE))
  install.packages(p, repos = "https://cloud.r-project.org")

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
DIM_CSV <- "D:/cgsc_dissertation/_code chapter/ch05/_input/all_edges_multi_dim_v2.csv"
OUT <- file.path(BASE, "_output/output_道级复核")
TBL <- file.path(BASE, "_output")
for (d in c(OUT, TBL)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

LOG <- file.path(OUT, "运行日志.txt")
log_lines <- character(0)
say <- function(...) { txt <- paste0(...); log_lines <<- c(log_lines, txt); cat(txt, "\n") }
say("========================================")
say("ch05 第九节 道级结构复核（85 节点 / 746 记录）")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("========================================")

# ---- 0. 数据 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
IDS <- as.character(nodes$ID)
idn <- setNames(as.character(nodes$身份), IDS)
dao_csv <- setNames(as.character(nodes$Circuit), IDS)

# legacy 映射（同 DW_CGSC_v1.0_道级深度分析.R 之“用户确认版”）
leg_em <- c("EM01","EM02","EM03","EM04","EM05","EM06","EM07","EM08","EM09")
leg_off <- sprintf("MA%02d", 1:30)
leg_mon <- setdiff(IDS, c(leg_em, leg_off))
# 旧稿各道节点数：关内 29、江南东道 18、河南 12、河北 7、剑南 7、河东 3、山南 3、江南西 1、淮南 1（合计 81，另 4 未标）
dao_leg <- dao_csv                      # 以 Circuit 为底，再按旧稿口径改派（见下）

e <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
e$period <- toupper(as.character(e$period))
say("边表行数：", nrow(e))

# 边表 id 为 MO 代号；nodes_total 提供 MO 与 csv ID 之桥
nt <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% IDS) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% IDS) nt$csv_id[i] <- nt$id[i]
}
br <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e$Source <- br$csv_id[match(e$source, br$MO)]
e$Target <- br$csv_id[match(e$target, br$MO)]
say("id 映射：", sum(!is.na(e$Source)), "/", nrow(e))

# 三维度对齐
dims <- read.csv(DIM_CSV, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
e$key <- paste(e$source, e$target, e$period, sep = "|")
dims$key <- paste(dims$source, dims$target, toupper(dims$period), sep = "|")
e$n <- ave(seq_len(nrow(e)), e$key, FUN = seq_along)
dims$n <- ave(seq_len(nrow(dims)), dims$key, FUN = seq_along)
e$dk <- paste(e$key, e$n); dims$dk <- paste(dims$key, dims$n)
ix <- match(e$dk, dims$dk)
e$STR <- as.numeric(dims$STR[ix]); e$REL <- as.numeric(dims$REL[ix])
e$COG <- as.numeric(dims$COG[ix]); e$PD <- dims$Primary_Dim[ix]
say("维度对齐：", sum(!is.na(e$STR)), " / ", nrow(e))

# ---- 网络构建（同 01DW）----
build <- function(period = NULL) {
  sub <- if (is.null(period)) e[, c("Source", "Target", "relationship_dir")] else
    e[e$period == period, c("Source", "Target", "relationship_dir")]
  sub <- sub[sub$Source != sub$Target, ]
  sub <- sub[!duplicated(sub[, c("Source", "Target")]), ]
  ud <- sub[sub$relationship_dir == "Undirected", ]
  add <- data.frame(Source = ud$Target, Target = ud$Source, stringsAsFactors = FALSE)
  all <- rbind(sub[, c("Source", "Target")], add)
  all <- all[!duplicated(all), ]
  all <- all[all$Source %in% IDS & all$Target %in% IDS, ]
  igraph::graph_from_data_frame(all, directed = TRUE, vertices = data.frame(name = IDS))
}
g <- build()
say("全期：弧 ", igraph::ecount(g), "；无向投影 ", igraph::ecount(igraph::as_undirected(g, mode = "collapse")))
gu <- igraph::as_undirected(g, mode = "collapse")
deg <- igraph::degree(gu)
bet <- igraph::betweenness(g, directed = TRUE, normalized = TRUE)
say("整体密度（85 节点、618 弧，有向分母 n(n−1)）：", round(igraph::edge_density(g), 4),
    "；无向分母：", round(igraph::edge_density(gu), 4))

und_edges <- function(period = NULL) {
  sub <- if (is.null(period)) e else e[e$period == period, ]
  sub <- sub[sub$Source != sub$Target & !is.na(sub$Source) & !is.na(sub$Target), ]
  key <- paste(sub$Source, sub$Target)
  sub <- sub[!duplicated(key), ]
  a <- ifelse(sub$Source < sub$Target, sub$Source, sub$Target)
  b <- ifelse(sub$Source < sub$Target, sub$Target, sub$Source)
  data.frame(a = a, b = b, stringsAsFactors = FALSE)
}

# ---- 1. 社区（Louvain，种子 20261113）----
lc <- igraph::cluster_louvain(gu, weights = NA)
memb <- igraph::membership(lc); Q <- igraph::modularity(lc)
say("\nLouvain：社区数 ", length(unique(memb)), "；模块度 ", round(Q, 4))
comm <- do.call(rbind, lapply(sort(unique(memb)), function(k) {
  v <- names(memb)[memb == k]
  rk <- v[order(-bet[v])][1:3]
  data.frame(社区 = k, 节点数 = length(v),
             平均Degree = round(mean(deg[v]), 2),
             平均Betweenness = signif(mean(bet[v]), 3),
             主要身份 = names(sort(table(idn[v]), decreasing = TRUE))[1],
             主要道 = names(sort(table(dao_csv[v]), decreasing = TRUE))[1],
             核心节点 = paste(rk, collapse = ", "), stringsAsFactors = FALSE)
}))
comm <- comm[order(-comm$节点数), ]
print(comm)
write.csv(comm, file.path(OUT, "A_社区结构.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(comm, file.path(TBL, "tbl-dao-community.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 2–8. 依口径循环 ----
run_all <- function(tag, dao_of) {
  say("\n================ 口径 ", tag, " ================")
  say("道分布："); print(table(dao_of, useNA = "ifany"))
  ue <- und_edges()
  ue$da <- dao_of[ue$a]; ue$db <- dao_of[ue$b]
  ue$same <- as.integer(!is.na(ue$da) & !is.na(ue$db) & ue$da == ue$db)

  # 记录级边界（按 source 道与 target 道）
  ds <- dao_of[e$Source]; dt <- dao_of[e$Target]
  same_rec <- ifelse(is.na(ds) | is.na(dt), NA, as.integer(ds == dt))
  say("\n记录级：同道内 ", sum(same_rec == 1, na.rm = TRUE),
      "，跨道 ", sum(same_rec == 0, na.rm = TRUE), "，道缺失 ", sum(is.na(same_rec)))

  ov <- do.call(rbind, lapply(c(0, 1), function(s) {
    sub <- e[which(same_rec == s), ]
    data.frame(类型 = ifelse(s == 1, "同道内", "跨道"), 边数 = nrow(sub),
               平均STR = round(mean(sub$STR), 3), 平均REL = round(mean(sub$REL), 3),
               平均COG = round(mean(sub$COG), 3),
               比例 = round(nrow(sub) / sum(!is.na(same_rec)), 3), stringsAsFactors = FALSE)
  }))
  print(ov)
  write.csv(ov, file.path(OUT, paste0(tag, "_边界_总体.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(ov, file.path(TBL, "tbl-dao-boundary-overall.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  bi <- do.call(rbind, lapply(c("僧人", "官员", "皇帝"), function(gid) {
    idx <- which(idn[e$Source] == gid)
    s <- same_rec[idx]
    data.frame(source身份 = gid, 跨道边数 = sum(s == 0, na.rm = TRUE),
               跨道比例 = round(mean(s == 0, na.rm = TRUE), 3),
               同道内边数 = sum(s == 1, na.rm = TRUE),
               同道内比例 = round(mean(s == 1, na.rm = TRUE), 3), stringsAsFactors = FALSE)
  }))
  print(bi)
  write.csv(bi, file.path(OUT, paste0(tag, "_边界_身份.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(bi, file.path(TBL, "tbl-dao-boundary-identity.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  pe <- do.call(rbind, lapply(c("P1", "P2", "P3", "P4"), function(p) {
    s <- same_rec[e$period == p]
    do.call(rbind, lapply(c(0, 1), function(k)
      data.frame(时期 = p, 同道与否 = ifelse(k == 1, "同道内", "跨道"),
                 边数 = sum(s == k, na.rm = TRUE),
                 比例 = round(mean(s == k, na.rm = TRUE), 3), stringsAsFactors = FALSE)))
  }))
  print(pe)
  write.csv(pe, file.path(OUT, paste0(tag, "_边界_四期.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(pe, file.path(TBL, "tbl-dao-period-evolution.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  # 各期道对
  pair_one <- function(p) {
    u <- und_edges(p); u$da <- dao_of[u$a]; u$db <- dao_of[u$b]
    u <- u[!is.na(u$da) & !is.na(u$db), ]
    k <- paste(pmin(u$da, u$db), pmax(u$da, u$db), sep = "-")
    tb <- sort(table(k), decreasing = TRUE)
    data.frame(时期 = p, 道对 = names(tb), 边数 = as.integer(tb), stringsAsFactors = FALSE)
  }
  ap <- do.call(rbind, lapply(c("P1", "P2", "P3", "P4"), pair_one))
  write.csv(ap, file.path(OUT, paste0(tag, "_道对_四期.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") {
    write.csv(head(ap[ap$时期 == "P1", ], 9), file.path(TBL, "tbl-dao-period-pair.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
    say("\nP1 道对（前9）："); print(head(ap[ap$时期 == "P1", ], 9))
  }
  say("各期首位道对：", paste(sapply(c("P1","P2","P3","P4"), function(p) {
    d <- ap[ap$时期 == p, ]; paste0(p, ":", d$道对[1], "(", d$边数[1], ")") }), collapse = "；"))

  # 各期道级活跃节点
  dls <- sort(unique(dao_of[!is.na(dao_of)]))
  act <- do.call(rbind, lapply(dls, function(d) {
    row <- data.frame(道 = d, stringsAsFactors = FALSE)
    for (p in c("P1","P2","P3","P4")) {
      pe1 <- e[e$period == p, ]
      vs <- unique(c(pe1$Source, pe1$Target)); vs <- vs[!is.na(vs)]
      row[[p]] <- sum(dao_of[vs] == d, na.rm = TRUE)
    }
    row
  }))
  print(act)
  write.csv(act, file.path(OUT, paste0(tag, "_道级活跃节点.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(act, file.path(TBL, "tbl-dao-period-nodes.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  # 各道三维度均值 / 主要维度
  dd <- do.call(rbind, lapply(dls, function(d) {
    sub <- e[which(ds == d), ]
    data.frame(道 = d, 边数 = nrow(sub), 平均STR = round(mean(sub$STR), 3),
               平均REL = round(mean(sub$REL), 3), 平均COG = round(mean(sub$COG), 3),
               stringsAsFactors = FALSE)
  }))
  dd <- dd[order(-dd$边数), ]
  print(dd)
  write.csv(dd, file.path(OUT, paste0(tag, "_道三维度.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(dd, file.path(TBL, "tbl-dao-dimensions.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  pd <- do.call(rbind, lapply(dls, function(d) {
    sub <- e[which(ds == d), ]
    tb <- table(sub$PD)
    data.frame(道 = d, 主要维度 = names(tb)[which.max(tb)], 边数 = as.integer(max(tb)),
               占比 = round(max(tb) / nrow(sub), 3), stringsAsFactors = FALSE)
  }))
  print(pd)
  write.csv(pd, file.path(OUT, paste0(tag, "_道主要维度.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(pd, file.path(TBL, "tbl-dao-primary-dim.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  # 道内密度 / 跨道密度
  dn <- do.call(rbind, lapply(dls, function(d) {
    n <- sum(dao_of == d, na.rm = TRUE); m <- sum(ue$same == 1 & ue$da == d)
    data.frame(道 = d, 节点数 = n, 边数 = m, 最大可能边数 = n * (n - 1) / 2,
               密度 = round(m / (n * (n - 1) / 2), 4), stringsAsFactors = FALSE)
  }))
  dn <- dn[order(-dn$密度), ]
  print(dn)
  write.csv(dn, file.path(OUT, paste0(tag, "_道内密度.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(head(dn, 5), file.path(TBL, "tbl-dao-density.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  xu <- ue[ue$same == 0 & !is.na(ue$da) & !is.na(ue$db), ]
  xk <- paste(pmin(xu$da, xu$db), pmax(xu$da, xu$db), sep = "-")
  xd <- do.call(rbind, lapply(sort(unique(xk)), function(k) {
    d1 <- strsplit(k, "-")[[1]][1]; d2 <- strsplit(k, "-")[[1]][2]
    n1 <- sum(dao_of == d1, na.rm = TRUE); n2 <- sum(dao_of == d2, na.rm = TRUE)
    m <- sum(xk == k)
    data.frame(道对 = k, 跨道边数 = m, 最大可能边数 = n1 * n2,
               跨道密度 = round(m / (n1 * n2), 4), stringsAsFactors = FALSE)
  }))
  xd <- xd[order(-xd$跨道密度, -xd$跨道边数), ]
  print(head(xd, 10))
  write.csv(xd, file.path(OUT, paste0(tag, "_跨道密度.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(head(xd, 6), file.path(TBL, "tbl-dao-cross-density.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  # 道级中心性
  cn <- do.call(rbind, lapply(dls, function(d) {
    v <- IDS[which(dao_of == d)]
    data.frame(道 = d, 节点数 = length(v), 平均Degree = round(mean(deg[v]), 1),
               平均Betweenness = round(mean(bet[v]), 4), 最高Degree = max(deg[v]),
               最高Betweenness = round(max(bet[v]), 3), stringsAsFactors = FALSE)
  }))
  cn <- cn[order(-cn$平均Degree), ]
  print(head(cn, 6))
  write.csv(cn, file.path(OUT, paste0(tag, "_道级中心性.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(cn, file.path(TBL, "tbl-dao-centrality.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")

  # 澄观与各道
  cg <- "A001755"
  cs <- e[which(e$Source == cg | e$Target == cg), ]
  od <- ifelse(cs$Source == cg, dao_of[cs$Target], dao_of[cs$Source])
  cgd <- do.call(rbind, lapply(sort(unique(na.omit(od))), function(d) {
    sub <- cs[which(od == d), ]
    data.frame(道 = d, 边数 = nrow(sub), STR = round(mean(sub$STR), 3),
               REL = round(mean(sub$REL), 3), COG = round(mean(sub$COG), 3),
               stringsAsFactors = FALSE)
  }))
  cgd <- cgd[order(-cgd$边数), ]
  print(cgd)
  write.csv(cgd, file.path(OUT, paste0(tag, "_澄观与各道.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  if (tag == "B") write.csv(cgd, file.path(TBL, "tbl-dao-chengguan.csv"),
                            row.names = FALSE, fileEncoding = "UTF-8")
}

run_all("A", dao_csv)

# legacy 口径（活动地/驻锡地映射，抄自 DW_CGSC_v1.0_道级深度分析.R v5.8.3 "用户确认版"）
leg_em_ids <- c("EM01","EM02","EM03","EM04","EM05","EM06","EM07","EM08","EM09")
leg_em_dao <- rep("关内道", 9)
leg_off_ids <- sprintf("MA%02d", 1:30)
leg_off_dao <- c("河北道","河南道","河南道","河北道","河南道","山南道","山南道","河北道","河南道",
                 "关内道","关内道","关内道","关内道","关内道","剑南道","河东道","河南道","关内道",
                 "河南道","河北道","河南道","江南东道","江南东道","关内道","江南东道","河北道","关内道",
                 "河南道","关内道","关内道")
leg_mon_ids <- sprintf("MO%02d", 0:45)
leg_mon_dao <- c("江南东道","江南东道","江南东道","淮南道","江南东道","江南东道","河北道","江南东道","江南东道",
                 "江南东道","江南东道","江南东道",NA,"剑南道","剑南道","河南道","关内道","关内道",
                 NA,"关内道","关内道","江南东道","江南东道","江南西道","江南东道",NA,NA,
                 "江南东道","剑南道","江南东道","河北道","山南道","河东道","河东道","关内道","关内道",
                 "关内道","关内道","剑南道","河南道","剑南道","剑南道","河南道","河南道","关内道","关内道")
leg_all <- data.frame(MO = c(leg_em_ids, leg_off_ids, leg_mon_ids),
                      dao = c(leg_em_dao, leg_off_dao, leg_mon_dao), stringsAsFactors = FALSE)
leg_all$cid <- br$csv_id[match(leg_all$MO, br$MO)]
dao_leg <- dao_csv
dao_leg[leg_all$cid[!is.na(leg_all$cid)]] <- leg_all$dao[!is.na(leg_all$cid)]
say("\nlegacy 映射覆盖：", sum(leg_all$cid %in% IDS), "/", length(IDS))
run_all("B", dao_leg)

# 社区表（同一 Louvain 分区，仅“主要道”随口径变）
comm_by <- function(dao_of, tag) {
  out <- comm[, c("社区", "节点数", "平均Degree", "平均Betweenness", "主要身份", "核心节点")]
  out$主要道 <- sapply(comm$社区, function(k) {
    v <- names(memb)[memb == k]
    names(sort(table(dao_of[v]), decreasing = TRUE))[1]
  })
  out <- out[, c("社区", "节点数", "平均Degree", "平均Betweenness", "主要身份", "主要道", "核心节点")]
  write.csv(out, file.path(OUT, paste0(tag, "_社区结构.csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("\n社区表（", tag, "）："); print(out)
  out
}
comm_by(dao_csv, "A")
comm_b <- comm_by(dao_leg, "B")

# ---- 图：社区划分 / 四期趋势（旧图 fig62、fig50 皆据旧值旧分区，另存 v2）----
FIG1 <- file.path(OUT, "fig62_dao_community_v2.png")
png(FIG1, width = 1500, height = 1200, res = 200, family = "sans")
op <- par(mar = c(1, 1, 3, 1))
pal <- c("#4a6fa5", "#c0504d", "#9bbb59", "#8064a2", "#f79646")
igraph::V(gu)$color <- pal[memb]
igraph::V(gu)$size <- 2.5 + 0.35 * deg
igraph::V(gu)$label <- ifelse(deg >= 40 | names(memb) == "A001755",
                              igraph::V(gu)$name, NA)
igraph::V(gu)$label.cex <- 0.7
igraph::E(gu)$color <- "grey70"
plot(gu, layout = igraph::layout_with_fr(gu), vertex.frame.color = NA,
     main = "Louvain 社区划分（5 类，模块度 0.416）")
legend("bottomright", legend = paste0("社区", sort(unique(memb))),
       col = pal[sort(unique(memb))], pch = 19, bty = "n", cex = 0.9)
par(op); dev.off()
say("图已写：", FIG1)

FIG2 <- file.path(OUT, "fig50_period_boundary_trend_v2.png")
png(FIG2, width = 1400, height = 1000, res = 200, family = "sans")
op <- par(mar = c(5, 5, 4, 5))
pe_b <- NULL
cross <- sapply(c("P1","P2","P3","P4"), function(p) {
  ds <- dao_leg[e$Source[e$period == p]]; dt <- dao_leg[e$Target[e$period == p]]
  s <- ifelse(is.na(ds) | is.na(dt), NA, as.integer(ds == dt))
  mean(s == 0, na.rm = TRUE) })
bp <- barplot(100 * cross, names.arg = c("P1","P2","P3","P4"), col = "#4a6fa5",
              ylim = c(0, 110), ylab = "跨道连接占比（%）", las = 1,
              main = "四期道级边界效应演化")
text(bp, 100 * cross + 5, sprintf("%.1f%%", 100 * cross), cex = 0.95)
par(new = TRUE)
knd <- sapply(c("P1","P2","P3","P4"), function(p) {
  vs <- unique(c(e$Source[e$period == p], e$Target[e$period == p]))
  sum(dao_leg[vs] == "关内道", na.rm = TRUE) })
plot(bp, knd, type = "b", pch = 19, col = "#c0504d", axes = FALSE,
     xlab = "", ylab = "", ylim = c(0, max(knd) * 1.1))
axis(4, col = "#c0504d", col.axis = "#c0504d", las = 1)
mtext("关内道活跃节点数", side = 4, line = 3, col = "#c0504d")
par(op); dev.off()
say("图已写：", FIG2)

# ---- 9. 各道结构洞（节点级 Burt 指标按道汇总，B 映射）----
# 约束系数 igraph::constraint；有效规模 ES = n − 2t/n（n 为邻居数，t 为邻居间实际连边数）
cn_i <- igraph::constraint(gu)
adjl <- igraph::as_adj_list(gu)
es_num <- sapply(seq_along(adjl), function(i) {
  nb <- adjl[[i]]; n <- length(nb)
  if (n < 2) return(n)
  n - 2 * igraph::ecount(igraph::induced_subgraph(gu, nb)) / n
})
es_i <- setNames(es_num, V(gu)$name)[IDS]
say("\n全网：Constraint 均值 ", round(mean(cn_i), 4), "；有效规模均值 ", round(mean(es_i), 3),
    "；澄观 Constraint ", round(cn_i["A001755"], 4))
dls_b <- sort(unique(dao_leg[!is.na(dao_leg)]))
sh <- do.call(rbind, lapply(dls_b, function(d) {
  v <- IDS[which(dao_leg == d)]
  ho <- v[cn_i[v] < mean(cn_i) & es_i[v] > mean(es_i)]
  data.frame(道 = d, 节点数 = length(v),
             平均Constraint = round(mean(cn_i[v]), 4),
             平均有效规模 = round(mean(es_i[v]), 3),
             结构洞优势节点数 = length(ho), stringsAsFactors = FALSE)
}))
sh <- sh[order(sh$平均Constraint), ]
print(sh)
write.csv(sh, file.path(OUT, "B_结构洞.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(sh, file.path(TBL, "tbl-dao-structural-holes.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 10. 各道三维度柱图（旧 fig52 据旧值，另存 v2）----
dd_b <- read.csv(file.path(OUT, "B_道三维度.csv"), stringsAsFactors = FALSE)
dd_b <- dd_b[order(-dd_b$边数), ][1:7, ]
FIG3 <- file.path(OUT, "fig52_dao_dimensions_bar_v2.png")
png(FIG3, width = 1800, height = 1100, res = 210, family = "sans")
op <- par(mar = c(7, 5, 4, 1))
m <- t(as.matrix(dd_b[, c("平均STR", "平均REL", "平均COG")]))
colnames(m) <- dd_b$道
bp <- barplot(m, beside = TRUE, col = c("#4a6fa5", "#9bbb59", "#f79646"),
              ylim = c(0, 1), las = 1, ylab = "三维度均值",
              main = "各道三维度均值（结构｜关系｜认知）")
legend("topright", legend = c("STR 结构", "REL 关系", "COG 认知"),
       fill = c("#4a6fa5", "#9bbb59", "#f79646"), bty = "n", cex = 0.9)
par(op); dev.off()
say("图已写：", FIG3)

# ---- 11. 道级弦图（旧 fig56 据记录数，另存 v2）----
ue_b <- und_edges(); ue_b$da <- dao_leg[ue_b$a]; ue_b$db <- dao_leg[ue_b$b]
ue_b <- ue_b[!is.na(ue_b$da) & !is.na(ue_b$db), ]
cd_b <- as.data.frame(table(from = ue_b$da, to = ue_b$db), stringsAsFactors = FALSE)
cd_b <- cd_b[cd_b$Freq > 0, ]
FIG4 <- file.path(OUT, "fig56_dao_chord_overall_v2.png")
png(FIG4, width = 1700, height = 1700, res = 210, family = "sans")
par(cex = 0.78)
circos.clear <- circlize::circos.clear
gap_vec <- rep(2.5, length(dls_b))
circlize::circos.par(gap.after = gap_vec)
gc_vec <- setNames(rep(c("#4a6fa5","#c0504d","#9bbb59","#8064a2","#f79646","#4bacc6",
                         "#7f7f7f","#e36c09","#a5a5a5"), length.out = length(dls_b)), dls_b)
circlize::chordDiagram(cd_b[, c("from", "to", "Freq")],
                       grid.col = gc_vec,
                       annotationTrack = "grid",
                       annotationTrackHeight = 0.06)
legend("right", legend = dls_b, fill = gc_vec[dls_b], border = NA, bty = "n", cex = 0.9,
       title = "道")
circlize::circos.clear()
say("图已写：", FIG4)

# ---- 12. 澄观与各道连接图（旧 fig61 据旧值，另存 v2）----
cg_b <- read.csv(file.path(OUT, "B_澄观与各道.csv"), stringsAsFactors = FALSE)
FIG5 <- file.path(OUT, "fig61_chengguan_dao_connections_v2.png")
png(FIG5, width = 1600, height = 1100, res = 210, family = "sans")
op <- par(mar = c(5, 10, 4, 2))
bp2 <- barplot(rev(cg_b$边数), names.arg = rev(cg_b$道), horiz = TRUE, las = 1,
               col = "#4a6fa5", xlab = "与澄观相连之记录数", xlim = c(0, max(cg_b$边数) * 1.18),
               main = "澄观与各道的连接分布")
text(rev(cg_b$边数), bp2, rev(cg_b$边数), pos = 4, cex = 0.9)
par(op); dev.off()
say("图已写：", FIG5)

# ---- 13. 道级聚合图之社区检测（9 节点，边权为道间无向边数）----
gd <- igraph::graph_from_data_frame(ue_b[, c("da", "db")], directed = FALSE,
                                    vertices = data.frame(name = dls_b))
E(gd)$weight <- 1
gd <- igraph::simplify(gd, edge.attr.comb = list(weight = "sum"))
set.seed(20261113)
lc_d <- igraph::cluster_louvain(gd, weights = E(gd)$weight)
say("\n道级聚合图：", igraph::vcount(gd), " 节点、", igraph::ecount(gd), " 边；社区数 ",
    length(unique(igraph::membership(lc_d))), "；模块度 ",
    round(igraph::modularity(lc_d), 4))
say("道级社区归属：", paste(names(igraph::membership(lc_d)), igraph::membership(lc_d),
                            sep = "=", collapse = "；"))

say("\n输出：", OUT, "；", TBL)
writeLines(log_lines, LOG, useBytes = TRUE)

# ---- 14. 道归属双口径对照（A 活动地 / B 本贯—驻锡）----
g2 <- function(f) read.csv(file.path(OUT, f), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
getv <- function(df, key, val, col) {
  sub <- df[df[[1]] == key, ]
  if (nrow(sub) == 0) return(NA)
  sub[[val]][[col]]
}
cmp <- lapply(c("A", "B"), function(tg) {
  ov <- g2(paste0(tg, "_边界_总体.csv"))
  pe <- g2(paste0(tg, "_边界_四期.csv"))
  dn <- g2(paste0(tg, "_道内密度.csv"))
  cg <- g2(paste0(tg, "_澄观与各道.csv"))
  ac <- g2(paste0(tg, "_道级活跃节点.csv"))
  miss <- 746 - sum(ov$边数)
  missn <- if (tg == "A") sum(is.na(dao_csv) | dao_csv == "") else sum(is.na(dao_leg))
  data.frame(
    同道内连接数 = ov$边数[ov$类型 == "同道内"],
    同道内比例 = round(ov$比例[ov$类型 == "同道内"], 4),
    跨道连接数 = ov$边数[ov$类型 == "跨道"],
    跨道比例 = round(ov$比例[ov$类型 == "跨道"], 4),
    道属缺失记录数 = miss,
    道属缺失节点数 = missn,
    关内道节点数 = dn$节点数[dn$道 == "关内道"],
    江南东道节点数 = dn$节点数[dn$道 == "江南东道"],
    关内道内密度 = round(dn$密度[dn$道 == "关内道"], 4),
    江南东道内密度 = round(dn$密度[dn$道 == "江南东道"], 4),
    P1同道内比例 = round(pe$比例[pe$时期 == "P1" & pe$同道与否 == "同道内"], 4),
    P4同道内比例 = round(pe$比例[pe$时期 == "P4" & pe$同道与否 == "同道内"], 4),
    澄观与关内道连接数 = cg$边数[cg$道 == "关内道"],
    澄观与江南东道连接数 = cg$边数[cg$道 == "江南东道"],
    stringsAsFactors = FALSE)
})
cm <- rbind(cmp[[1]], cmp[[2]])
rownames(cm) <- c("A_活动地", "B_本贯驻锡")
cm <- as.data.frame(t(cm), stringsAsFactors = FALSE)
cm <- data.frame(指标 = rownames(cm), cm, check.names = FALSE)
print(cm)
say("\n双口径对照：")
say(paste(capture.output(print(cm, row.names = FALSE)), collapse = "\n"))
write.csv(cm, file.path(OUT, "两口径对照.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cm, file.path(TBL, "tbl-dao-mapping-compare.csv"), row.names = FALSE, fileEncoding = "UTF-8")
})

# ===== 来源：11DW_CGSC_v1.0_ch05_结构洞双口径_85节点.R =====
local({
# =====================================================================
# 11DW_CGSC_v1.0_ch05_结构洞双口径_85节点.R
#   目的：按 85 节点，分别以 (甲) 746 条记录之无向投影、(乙) 352 条唯一关系
#         重算澄观及多阶层之结构洞指标，输出两口径对照，供正文表10、表11使用。
#   口径：Constraint = Burt (1992)，igraph::constraint；
#         Effective Size = n − 2t/n（n 为 ego 邻居数，t 为邻居间连边数）；
#         SHA = (1 − Constraint) × Effective Size。
#   注意：旧文 −320 / −306.22 系 1335 节点多阶网络之值，口径不同，本脚本不并算。
# =====================================================================
suppressPackageStartupMessages({ library(igraph); library(readxl) })

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
SQ   <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(BASE, "_output/output_结构洞双口径")
TBL  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE); dir.create(TBL, showWarnings = FALSE)
LOGF <- file.path(OUT, "运行日志.txt")
sink(LOGF, split = TRUE)
say <- function(...) cat(..., "\n", sep = "")

nodes <- as.data.frame(read_excel(SQ, sheet = "nodes_total"))
IDS <- nodes$id            # id 85 个唯一；id_CB_HSNA 仅 79 个唯一（6 处重号），不可作顶点键
br  <- setNames(IDS, nodes$id)
e746 <- as.data.frame(read_excel(SQ, sheet = "edges_746"))
e352 <- as.data.frame(read_excel(SQ, sheet = "edges_352"))
say("节点表：", nrow(nodes), " 行；edges_746：", nrow(e746), " 行；edges_352：", nrow(e352), " 行")

# --- 建无向图：同一无序点对只留一条边 ---
mk <- function(e, tag) {
  s <- br[e$source]; t <- br[e$target]
  keep <- !is.na(s) & !is.na(t) & s != t
  d <- data.frame(a = pmin(s[keep], t[keep]), b = pmax(s[keep], t[keep]), stringsAsFactors = FALSE)
  d <- d[!duplicated(d), ]
  g <- graph_from_data_frame(d, directed = FALSE, vertices = data.frame(name = IDS))
  g <- igraph::simplify(g)
  say(tag, "：去重无向边 ", ecount(g), " 条；有边节点 ", sum(degree(g) > 0), " 个；密度 ",
      round(ecount(g) / (vcount(g) * (vcount(g) - 1) / 2), 4))
  g
}
g746 <- mk(e746, "746 记录口径")
g352 <- mk(e352, "352 唯一关系口径")

# --- 结构洞指标 ---
sh_one <- function(g, v) {
  adj <- as_adj_list(g)
  cn  <- igraph::constraint(g)
  # ES = n − 2t/n：t 取 ego 邻居所诱导子图之边数（不含 ego 自身之连边）
  # 注意 as_adj_list 返回的是数字顶点号，不可按名索引
  es_num <- sapply(seq_along(adj), function(i) {
    nb <- adj[[i]]; n <- length(nb)
    if (n < 2) return(n)
    n - 2 * igraph::ecount(igraph::induced_subgraph(g, nb)) / n
  })
  es <- setNames(es_num, V(g)$name)
  list(constraint = cn[v], es = es[v], sha = (1 - cn[v]) * es[v],
       deg = degree(g)[v], n_ego = if (length(v) == 1) length(adj[[match(v, V(g)$name)]]) else NA)
}
cg <- nodes$id[grepl("澄观", nodes$Label)][1]
r746 <- sh_one(g746, cg); r352 <- sh_one(g352, cg)
say("\n澄观（", cg, "）")
say("  746：Degree ", r746$deg, "、Constraint ", round(r746$constraint, 4),
    "、Effective Size ", round(r746$es, 3), "、SHA ", round(r746$sha, 3))
say("  352：Degree ", r352$deg, "、Constraint ", round(r352$constraint, 4),
    "、Effective Size ", round(r352$es, 3), "、SHA ", round(r352$sha, 3))

# --- 全网基线 ---
base746 <- c(cn = mean(igraph::constraint(g746)), es = mean(sh_one(g746, IDS)$es))
base352 <- c(cn = mean(igraph::constraint(g352)), es = mean(sh_one(g352, IDS)$es))
say("\n全网均值  746：Constraint ", round(base746["cn"], 4), "、ES ", round(base746["es"], 3))
say("全网均值  352：Constraint ", round(base352["cn"], 4), "、ES ", round(base352["es"], 3))

# --- 多阶层（自澄观最短路距离 0—3 阶，余者并入 3+）---
hop <- function(g, v) {
  d <- as.integer(distances(g, v = v)[1, ])
  h <- ifelse(is.na(d), 4, d); h[h > 3] <- 4
  names(h) <- V(g)$name; h
}
sh_tab <- function(g, tag) {
  v <- IDS; one <- sh_one(g, v); h <- hop(g, cg)
  out <- do.call(rbind, lapply(0:4, function(k) {
    ii <- v[h[v] == k]
    nm <- if (k == 4) "3+阶" else paste0(k, "阶")
    data.frame(口径 = tag, 层级 = nm, 节点数 = length(ii),
               平均Constraint = round(mean(one$constraint[ii]), 4),
               平均有效规模 = round(mean(one$es[ii]), 3),
               平均SHA = round(mean(one$sha[ii]), 3), stringsAsFactors = FALSE)
  }))
  out
}
lv <- rbind(sh_tab(g746, "746记录"), sh_tab(g352, "352关系"))
print(lv)

cmp <- data.frame(
  指标 = c("Degree（唯一邻居数）", "Constraint", "Effective Size", "结构洞优势 SHA",
           "全网 Constraint 均值", "全网 有效规模均值", "结构洞优势节点数（Constraint<均值且ES>均值）"),
  `746 记录` = c(r746$deg, round(r746$constraint, 4), round(r746$es, 3), round(r746$sha, 3),
                 round(base746["cn"], 4), round(base746["es"], 3),
                 sum(igraph::constraint(g746) < base746["cn"] & sh_one(g746, IDS)$es > base746["es"])),
  `352 关系` = c(r352$deg, round(r352$constraint, 4), round(r352$es, 3), round(r352$sha, 3),
                 round(base352["cn"], 4), round(base352["es"], 3),
                 sum(igraph::constraint(g352) < base352["cn"] & sh_one(g352, IDS)$es > base352["es"])),
  check.names = FALSE, stringsAsFactors = FALSE)
print(cmp)

write.csv(cmp, file.path(OUT, "澄观结构洞_双口径.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(lv,  file.path(OUT, "阶层结构洞_双口径.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cmp, file.path(TBL, "tbl-sh-chengguan.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(lv,  file.path(TBL, "tbl-sh-levels.csv"),  row.names = FALSE, fileEncoding = "UTF-8")
say("\n输出：", OUT, "；", TBL)
sink()

})

# ===== 来源：12DW_CGSC_v1.0_ch05_多阶网络结构洞_1335节点.R =====
local({
# =====================================================================
# 12DW_CGSC_v1.0_ch05_多阶网络结构洞_1335节点.R
#   目的：按 1335 节点、2383 条边之多阶网络（0—3 阶 ego 分层），
#         重算澄观与各阶层之 Burt 结构洞指标，供正文表10、表11 使用。
#   数据：多阶(1335n+2385e)边表.xlsx —— nodes1335（label/id/ego_layer）/ edges2385
#   口径：无向图；Constraint = Burt (1992)（igraph::constraint）；
#         Effective Size = n − 2t/n（n 为 ego 邻居数，t 为邻居间连边数）；
#         SHA = (1 − Constraint) × Effective Size。
# =====================================================================
suppressPackageStartupMessages({ library(igraph); library(readxl) })

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XL   <- file.path(BASE, "多阶(1335n+2385e)边表.xlsx")
OUT  <- file.path(BASE, "_output/output_多阶结构洞")
TBL  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE); dir.create(TBL, showWarnings = FALSE)
sink(file.path(OUT, "运行日志.txt"), split = TRUE)
say <- function(...) cat(..., "\n", sep = "")

nd <- as.data.frame(read_excel(XL, sheet = "nodes1335"))
ed <- as.data.frame(read_excel(XL, sheet = "edges2385"))
# 列名固定：nodes1335 = id（编码）/ label（姓名）；edges2385 = id_source / id_target / source / target
nd$code <- trimws(as.character(nd$id)); nd$nam <- trimws(as.character(nd$label))
ed$s <- trimws(as.character(ed$id_source)); ed$t <- trimws(as.character(ed$id_target))
say("列名：编码列 id／姓名列 label；边表 id_source／id_target／source／target")
say("节点 ", nrow(nd), "；边 ", nrow(ed), "；重号代码 ", sum(duplicated(nd$code)),
    "；自环 ", sum(ed$s == ed$t))
say("阶层分布：", paste(names(table(nd$ego_layer)), table(nd$ego_layer), sep = "=", collapse = "；"))

dd <- data.frame(a = pmin(ed$s, ed$t), b = pmax(ed$s, ed$t), stringsAsFactors = FALSE)
dd <- dd[dd$a != dd$b, ]; dd <- dd[!duplicated(dd), ]
g <- graph_from_data_frame(dd, directed = FALSE, vertices = data.frame(name = unique(nd$code)))
g <- igraph::simplify(g)
say("去重无向边 ", ecount(g), "；有边节点 ", sum(degree(g) > 0), "；密度 ",
    round(ecount(g) / (vcount(g) * (vcount(g) - 1) / 2), 5))

adj <- as_adj_list(g)
# ES = n − 2t/n：t 取 ego 邻居所诱导子图之边数（不含 ego 自身之连边）
# 注意 as_adj_list 返回数字顶点号，不可按名索引
es_num <- sapply(seq_along(adj), function(i) {
  nb <- adj[[i]]; n <- length(nb)
  if (n < 2) return(n)
  n - 2 * igraph::ecount(igraph::induced_subgraph(g, nb)) / n
})
es <- setNames(es_num, V(g)$name)
cn <- igraph::constraint(g)
deg <- degree(g)

# 以原表 ego_layer 为层（并校验其与最短路是否一致）
lay <- setNames(as.character(nd$ego_layer), nd$code)[unique(nd$code)]
cg <- nd$code[grepl("澄观", nd$nam)][1]
d1 <- as.integer(distances(g, v = cg)[1, ]); names(d1) <- V(g)$name
hop_lab <- ifelse(d1 == 0, "0-阶(澄观)", ifelse(d1 == 1, "1-阶(直接)",
            ifelse(d1 == 2, "2-阶(扩展)", ifelse(d1 == 3, "3-阶(远端)", "3+阶"))))
say("\n分层校验：原表 ego_layer 与最短路一致者 ", sum(lay[V(g)$name] == hop_lab[V(g)$name]),
    " / ", vcount(g), "（不一致 ", sum(lay[V(g)$name] != hop_lab[V(g)$name]), "）")

say("\n澄观（", cg, "）：Degree ", deg[cg], "；Constraint ", round(cn[cg], 4),
    "；Effective Size ", round(es[cg], 2), "；SHA ", round((1 - cn[cg]) * es[cg], 2),
    "；ego 邻居 ", length(adj[[cg]]), "；邻居间连边 ",
    igraph::ecount(igraph::induced_subgraph(g, adj[[match(cg, V(g)$name)]])))

lv <- do.call(rbind, lapply(c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)", "3+阶"), function(k) {
  v <- names(lay)[lay == k]
  v <- v[v %in% V(g)$name]
  if (!length(v)) return(NULL)
  data.frame(层级 = k, 节点数 = length(v),
             平均Constraint = round(mean(cn[v]), 4),
             平均有效规模 = round(mean(es[v]), 2),
             平均SHA = round(mean((1 - cn[v]) * es[v]), 2),
             stringsAsFactors = FALSE)
}))
print(lv)
say("\n全网均值：Constraint ", round(mean(cn), 4), "；ES ", round(mean(es), 2))

one <- data.frame(
  指标 = c("约束系数（Constraint）", "有效规模（Effective Size）", "结构洞优势（SHA）",
           "Degree（唯一邻居数）", "ego 邻居数"),
  `1335 节点` = c(round(cn[cg], 4), round(es[cg], 2), round((1 - cn[cg]) * es[cg], 2),
                  deg[cg], length(adj[[cg]])),
  check.names = FALSE, stringsAsFactors = FALSE)
print(one)

write.csv(one, file.path(OUT, "澄观结构洞_1335节点.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(lv,  file.path(OUT, "阶层结构洞_1335节点.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(one, file.path(TBL, "tbl-sh-chengguan-1335.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(lv,  file.path(TBL, "tbl-sh-levels-1335.csv"),  row.names = FALSE, fileEncoding = "UTF-8")
say("\n输出：", OUT, "；", TBL)
sink()

# ---- 与 85 节点口径合并为一张对照表 ----
f85 <- file.path(TBL, "tbl-sh-chengguan.csv")
if (file.exists(f85)) {
  a <- read.csv(f85, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
  keep <- c("Degree（唯一邻居数）", "Constraint", "Effective Size", "结构洞优势 SHA")
  b <- one[one$指标 %in% keep, ]
  all <- data.frame(指标 = c("Degree（唯一邻居数）", "Constraint（Burt）", "Effective Size", "结构洞优势 SHA"),
                    `85 节点（746／352 同）` = c(a[[2]][a$指标 == "Degree（唯一邻居数）"],
                                                a[[2]][a$指标 == "Constraint"],
                                                a[[2]][a$指标 == "Effective Size"],
                                                a[[2]][a$指标 == "结构洞优势 SHA"]),
                    `1335 节点多阶` = c(deg[cg], round(cn[cg], 4), round(es[cg], 2), round((1 - cn[cg]) * es[cg], 2)),
                    check.names = FALSE, stringsAsFactors = FALSE)
  print(all)
  write.csv(all, file.path(TBL, "tbl-sh-chengguan-all.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
# ---- 2-阶扩展层之中介中心性 Top10 ----
gd <- graph_from_data_frame(data.frame(s = ed$s, t = ed$t), directed = TRUE,
                            vertices = data.frame(name = unique(nd$code)))
gd <- igraph::simplify(gd)
bt <- betweenness(gd, directed = TRUE)
din <- degree(gd, mode = "in"); dout <- degree(gd, mode = "out")
v2 <- names(lay)[lay == "2-阶(扩展)"]
v2 <- v2[v2 %in% V(gd)$name]
ord <- v2[order(-bt[v2])][1:10]
src <- setNames(nd$data_source, nd$code)
top10 <- data.frame(
  排名 = 1:10,
  节点 = nd$nam[match(ord, nd$code)],
  入度 = as.integer(din[ord]),
  出度 = as.integer(dout[ord]),
  总度 = as.integer(din[ord] + dout[ord]),
  中介中心性 = round(bt[ord], 2),
  所属 = as.character(src[ord]),
  stringsAsFactors = FALSE)
print(top10)
say("\n2-阶节点数 ", length(v2), "；中心性最高者 ", top10$节点[1], "（", top10$中介中心性[1], "）")
write.csv(top10, file.path(OUT, "2阶桥梁节点Top10.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(top10, file.path(TBL, "tbl-sh-level2-top10.csv"), row.names = FALSE, fileEncoding = "UTF-8")
})

# ===== 来源：13DW_CGSC_v1.0_ch05_第一节结构洞与鲁棒性_多口径.R =====
local({
# =====================================================================
# 13DW_CGSC_v1.0_ch05_第一节结构洞与鲁棒性_多口径.R
#   目的：以 R 为唯一数值来源，重算第一节“结构洞约束系数 Top10”与
#         “删除澄观后的网络变化”，三个网络口径并置：
#           (A) 85 节点 / 746 记录（有向，无向投影）
#           (B) 85 节点 / 352 无重复边
#           (C) 1335 节点 / 2383 记录（多阶网络，无向投影 2033 边）
#   输入：nodes85+edges(p1-p4).xlsx、多阶(1335n+2385e)边表.xlsx
#   输出：_output/output_第一节结构洞/ 与 D:/cgsc_dissertation/_code chapter/ch05/5.1/_output/tbl-ch04-*.csv
# =====================================================================

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XL85 <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
XL13 <- file.path(BASE, "多阶(1335n+2385e)边表.xlsx")
OUT  <- file.path(BASE, "_output/output_第一节结构洞")
TBL  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE); dir.create(TBL, showWarnings = FALSE)

sink(file.path(OUT, "运行日志.txt"), split = TRUE)
say <- function(...) cat(..., "\n", sep = "")
suppressPackageStartupMessages(library(igraph))

say("=== 13DW 结构洞与鲁棒性（多口径）===")

# ---------- 工具函数 ----------
build_undirected <- function(s, t) {
  dd <- data.frame(a = pmin(s, t), b = pmax(s, t), stringsAsFactors = FALSE)
  dd <- dd[dd$a != dd$b, ]; dd <- dd[!duplicated(dd), ]
  igraph::simplify(igraph::graph_from_data_frame(dd, directed = FALSE))
}

sh_one <- function(g, vid, lab) {
  cn <- igraph::constraint(g)
  adj <- as_adj_list(g)
  es_num <- sapply(seq_along(adj), function(i) {
    nb <- adj[[i]]; n <- length(nb)
    if (n < 2) return(n)
    n - 2 * igraph::ecount(igraph::induced_subgraph(g, nb)) / n
  })
  es <- setNames(es_num, V(g)$name)
  deg <- igraph::degree(g)
  i <- match(vid, V(g)$name)
  ties <- igraph::ecount(igraph::induced_subgraph(g, adj[[i]]))
  data.frame(口径 = lab, 节点数 = vcount(g), 边数 = ecount(g),
             澄观Degree = as.integer(deg[i]),
             澄观Constraint = round(cn[i], 4),
             澄观有效规模 = round(es[i], 2),
             澄观SHA = round((1 - cn[i]) * es[i], 2),
             澄观邻居间连边 = ties,
             邻居可能边数 = deg[i] * (deg[i] - 1) / 2,
             全网Constraint均值 = round(mean(cn), 4),
             全网有效规模均值 = round(mean(es), 2),
             stringsAsFactors = FALSE)
}

top10_of <- function(g, nm) {
  cn <- igraph::constraint(g); deg <- igraph::degree(g)
  o <- order(cn)[1:10]
  data.frame(排名 = 1:10, 节点 = nm[o], Degree = as.integer(deg[o]),
             约束系数 = round(cn[o], 4), stringsAsFactors = FALSE)
}

robust_of <- function(g, vid, lab) {
  n0 <- vcount(g); e0 <- ecount(g)
  comp0 <- igraph::components(g)
  iso0 <- sum(comp0$csize[comp0$membership] == 1)
  g1 <- igraph::delete_vertices(g, vid)
  n1 <- vcount(g1); e1 <- ecount(g1)
  comp1 <- igraph::components(g1)
  iso1 <- sum(comp1$csize[comp1$membership] == 1)
  data.frame(口径 = lab,
             原_节点数 = n0, 原_边数 = e0,
             删_节点数 = n1, 删_边数 = e1,
             删_减少节点 = n0 - n1, 删_减少边 = e0 - e1,
             删_边减少率 = sprintf("%.2f%%", 100 * (e0 - e1) / e0),
             原_最大分量 = max(comp0$csize),
             删_最大分量 = max(comp1$csize),
             最大分量变化率 = sprintf("%.2f%%", 100 * (max(comp1$csize) - max(comp0$csize)) / max(comp0$csize)),
             原_孤立节点 = iso0, 删_孤立节点 = iso1,
             孤立节点增加 = iso1 - iso0,
             stringsAsFactors = FALSE)
}

# ---------- (A)(B) 85 节点 ----------
nd85 <- as.data.frame(readxl::read_excel(XL85, sheet = "nodes_total"))
e746 <- as.data.frame(readxl::read_excel(XL85, sheet = "edges_746"))
e352 <- as.data.frame(readxl::read_excel(XL85, sheet = "edges_352"))
cg85 <- nd85$id[nd85$Label == "澄观"][1]
nm85 <- setNames(nd85$Label, nd85$id)

# 顶点键一律用 id（85 唯一），显示时才译为姓名
gA <- build_undirected(trimws(e746$source), trimws(e746$target))
gB <- build_undirected(trimws(e352[, 1]), trimws(e352[, 2]))
cgA <- cg85; cgB <- cg85
lab85 <- function(ids) unname(nm85[ids])

say("\n(A) 746 记录：节点 ", vcount(gA), "；无向边 ", ecount(gA))
say("(B) 352 关系：节点 ", vcount(gB), "；无向边 ", ecount(gB))

cmp <- rbind(sh_one(gA, cgA, "85节点/746记录"),
             sh_one(gB, cgB, "85节点/352关系"))
print(cmp)

topA <- top10_of(gA, lab85(V(gA)$name))
topA$身份 <- nd85$身份[match(topA$节点, nd85$Label)]
topB <- top10_of(gB, lab85(V(gB)$name))
topB$身份 <- nd85$身份[match(topB$节点, nd85$Label)]
say("\n(A) 约束系数最低十人（746 记录）："); print(topA)
say("\n(B) 约束系数最低十人（352 关系）："); print(topB)

# 按身份汇总约束系数
idA <- nd85$身份[match(V(gA)$name, nd85$id)]
cnA <- igraph::constraint(gA)
byA <- aggregate(cnA, by = list(身份 = idA), FUN = function(x)
  c(n = length(x), mean = round(mean(x), 4), median = round(median(x), 4)))
say("\n(A) 按身份的约束系数："); print(byA)

robA <- robust_of(gA, cgA, "85节点/746记录")
robB <- robust_of(gB, cgB, "85节点/352关系")

# ---------- (C) 1335 节点多阶 ----------
nd13 <- as.data.frame(readxl::read_excel(XL13, sheet = "nodes1335"))
e13  <- as.data.frame(readxl::read_excel(XL13, sheet = "edges2385"))
nd13$code <- trimws(as.character(nd13$id)); nd13$nam <- trimws(as.character(nd13$label))
cg13 <- nd13$code[grepl("澄观", nd13$nam)][1]
nm13 <- setNames(nd13$nam, nd13$code)

gC <- build_undirected(trimws(as.character(e13$id_source)), trimws(as.character(e13$id_target)))
cgC <- cg13
lab13 <- function(ids) unname(nm13[ids])
say("\n(C) 1335 节点：节点 ", vcount(gC), "；无向边 ", ecount(gC))

cmp <- rbind(cmp, sh_one(gC, cgC, "1335节点/多阶"))
print(cmp)
topC <- top10_of(gC, lab13(V(gC)$name))
say("\n(C) 约束系数最低十人（1335 节点）："); print(topC)
robC <- robust_of(gC, cgC, "1335节点/多阶")

# 澄观在 1335 口径约束系数序列中的位次
cnC <- igraph::constraint(gC)
say("\n1335 口径：澄观 Constraint ", round(cnC[[cgC]], 4),
    "，全网排名 ", rank(cnC)[[cgC]], " / ", vcount(gC),
    "（最低者为 ", lab13(V(gC)$name[which.min(cnC)]), " ", round(min(cnC), 4), "）")

say("\n=== 删除澄观后的网络变化 ===")
rob <- rbind(robA, robB, robC)
print(rob)

# ---------- 导出 ----------
write.csv(cmp,  file.path(TBL, "tbl-ch04-sh-compare.csv"),   row.names = FALSE, fileEncoding = "UTF-8")
write.csv(topA, file.path(TBL, "tbl-ch04-structural-holes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(rob,  file.path(TBL, "tbl-ch04-robustness.csv"),  row.names = FALSE, fileEncoding = "UTF-8")
write.csv(topC, file.path(OUT, "约束系数Top10_1335节点.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(byA,  file.path(OUT, "按身份约束系数_85节点.csv"), row.names = FALSE, fileEncoding = "UTF-8")

say("\n输出：", OUT, "；", TBL)
sink()


# =====================================================================
# 图：按度删除之鲁棒性曲线 + 按身份约束系数
# =====================================================================
curve_df <- function(g, lab) {
  n <- vcount(g); k_max <- min(20, n - 1)
  frac <- numeric(k_max + 1)
  for (k in 0:k_max) {
    gg <- if (k == 0) g else igraph::delete_vertices(g, V(g)$name[order(degree(g), decreasing = TRUE)][1:k])
    frac[k + 1] <- max(igraph::components(gg)$csize) / n
  }
  data.frame(k = 0:k_max, frac = frac, 口径 = lab)
}
cv <- rbind(curve_df(gA, "85 节点"), curve_df(gC, "1335 节点"))

png(file.path(OUT, "fig_ch04_robustness_curve_v2.png"), width = 1600, height = 1100, res = 200)
par(mar = c(4.5, 4.5, 2, 1))
plot(NA, xlim = c(0, 20), ylim = c(0.25, 1.02), xlab = "按度降序删除的节点数", ylab = "最大连通分量占比", las = 1)
grid(col = "grey88")
lines(cv$k[cv$口径 == "85 节点"], cv$frac[cv$口径 == "85 节点"], type = "b", pch = 16, lwd = 2.2, col = "#B3423B")
lines(cv$k[cv$口径 == "1335 节点"], cv$frac[cv$口径 == "1335 节点"], type = "b", pch = 17, lwd = 2.2, col = "#2F5C8A")
legend("bottomleft", legend = c("85 节点", "1335 节点"), col = c("#B3423B", "#2F5C8A"),
       pch = c(16, 17), lwd = 2.2, bty = "n", cex = 0.95)
mtext("删除度最高节点后最大连通分量占比的变化（R 重绘 v2）", side = 3, line = 0.4, cex = 0.9)
dev.off()

png(file.path(OUT, "fig_ch04_constraint_v2.png"), width = 1500, height = 1050, res = 200)
par(mar = c(4.5, 4.5, 2.2, 1))
bp <- barplot(byA$x[, "mean"], names.arg = paste0(byA$身份, "\n(n=", byA$x[, "n"], ")"),
              col = c("#7FA6C9", "#C9A227", "#8FAE7C"), border = NA,
              ylim = c(0, 0.62), ylab = "平均约束系数 Constraint", xlab = "", las = 1, cex.names = 0.95)
abline(h = cnA[[cgA]], lty = 2, lwd = 2, col = "#B3423B")
legend("topleft", legend = sprintf("澄观 Constraint 0.0461（虚线）"), lty = 2, lwd = 2, col = "#B3423B", bty = "n", cex = 0.95)
mtext("三类身份之平均约束系数与澄观实测（85 节点，R 重绘 v2）", side = 3, line = 0.4, cex = 0.9)
dev.off()

say("\n图已输出：fig_ch04_robustness_curve_v2.png、fig_ch04_constraint_v2.png")

})

# ===== 来源：DW_CGSC_v1.0_ch05_第一节中心性与结构洞_85节点.R =====
local({
# ============================================================
# DW_CGSC_v1.0_ch05_第一节中心性与结构洞_85节点
# ch05 第一节所用之网络指标：
#   1) 澄观四期中心性与结构洞：唯一邻居数、入/出度、中介中心性（标准化）、
#      接近中心性（标准化）、约束系数、有效规模
#   2) 全网描述：有向弧数、有边节点、密度、平均度、互惠对数、
#      中介中心性集中度
#
# 口径：85 节点、746 条关系记录；同一期同一有序点对去重；无向关系补反向弧；
#       删除自环。与第四节（16 模型）、第五节（六类子网）同一数据源。
#
# 【本脚本已不再计算 OLS】原第三节 OLS 之因变量取“入度+出度”之弧计数
#   （无向关系补反向弧后重计一次），与正文明定之“期内唯一邻居数”不同，
#   由此得 R² 0.094/0.133/0.478/0.436、皇帝 P3 48.711、P4 32.653，
#   与正文（0.106/0.156/0.457/0.445、25.707、16.710）两歧。
#   四期 OLS、HC3、诊断、Moran、SAR/SEM、Bootstrap 等，一律以
#   DW_CGSC_v1.0_ch05_第一节空间回归_85节点.R 为准，本脚本不复制其结论。
#
# 输出：_output/output_第一节指标/
#   澄观四期指标.csv、四期网络描述.csv
# ============================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(igraph); library(readxl) })

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
OUT <- file.path(BASE, "_output/output_第一节指标")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

nt <- read_excel(XLSX, sheet = "nodes_total")
e  <- read_excel(XLSX, sheet = "edges_746")
ids <- nt$id
CG <- "MO00"

# 运行记录：屏幕照打，同时落盘一份 UTF-8 无 BOM 的 txt，便于核对
LOG_TXT <- file.path(OUT, "DW_CGSC_v1.0_ch05_第一节中心性与结构洞_85节点_运行结果.txt")
rec <- c("DW_CGSC_v1.0_ch05_第一节中心性与结构洞_85节点  运行记录",
         paste0("运行时间: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
         paste0("数据: ", basename(XLSX), "  节点 ", length(ids), "  关系记录 ", nrow(e)),
         "口径: 无向关系补反向弧、同一期同一有序点对去重、删自环；Degree 取期内唯一邻居数",
         "")
say <- function(x) { cat(x, "\n"); rec <<- c(rec, x) }
say("节点数: 85  关系记录: 746")

build <- function(p) {
  sub <- e[e$period == p, c("source", "target", "relationship_dir")]
  sub <- sub[sub$source != sub$target, ]
  sub <- sub[!duplicated(sub[, c("source", "target")]), ]
  und <- sub[sub$relationship_dir == "Undirected", ]
  add <- data.frame(source = und$target, target = und$source, stringsAsFactors = FALSE)
  all <- rbind(sub[, c("source", "target")], add[, c("source", "target")])
  all <- all[!duplicated(all), ]
  all <- all[all$source %in% ids & all$target %in% ids, ]
  graph_from_data_frame(all, directed = TRUE, vertices = data.frame(name = ids))
}

periods <- c("P1", "P2", "P3", "P4")
spans <- c("738-768", "769-799", "800-810", "811-839")
desc <- list(); cg <- list()

for (k in seq_along(periods)) {
  p <- periods[k]; g <- build(p)
  A <- as_adjacency_matrix(g, sparse = FALSE)
  arcs <- sum(A)
  nbr <- sum(A[CG, ] > 0 | A[, CG] > 0)
  indeg <- sum(A[, CG]); outdeg <- sum(A[CG, ])
  bt <- betweenness(g, v = CG, directed = TRUE, normalized = TRUE)
  cl <- closeness(g, v = CG, mode = "all", normalized = TRUE)
  cn <- constraint(g, nodes = CG)
  es <- (nbr - 2 * cn * (nbr - 1)) / nbr
  cg[[k]] <- data.frame(时期 = p, 时间跨度 = spans[k],
    唯一邻居数 = nbr, 入度 = indeg, 出度 = outdeg,
    中介中心性 = round(bt, 4), 接近中心性 = round(cl, 4),
    约束系数 = round(cn, 4), 有效规模 = round(es, 3))

  act <- sum(rowSums(A) > 0 | colSums(A) > 0)
  desc[[k]] <- data.frame(时期 = p, 有向弧数 = arcs, 有边节点 = act,
    密度 = round(arcs / (length(ids) * (length(ids) - 1)), 4),
    平均度 = round(arcs / length(ids), 3),
    互惠对数 = sum(A & t(A)) / 2,
    中介中心性集中度 = round(centr_betw(g, directed = TRUE, normalized = TRUE)$centralization, 4))

  say(sprintf("%s: 弧=%d 有边节点=%d 邻居=%d 入度=%d 出度=%d 中介=%.4f 接近=%.4f 约束=%.4f 有效规模=%.3f",
              p, arcs, act, nbr, indeg, outdeg, bt, cl, cn, es))
}

write.csv(do.call(rbind, cg),   file.path(OUT, "澄观四期指标.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(do.call(rbind, desc), file.path(OUT, "四期网络描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")

rec <- c(rec, "", "== 澄观四期中心性与结构洞 ==",
         capture.output(print(do.call(rbind, cg), row.names = FALSE)),
         "", "== 四期网络描述 ==",
         capture.output(print(do.call(rbind, desc), row.names = FALSE)),
         "",
         paste0("输出目录: ", OUT),
         "（四期 OLS 见 DW_CGSC_v1.0_ch05_第一节空间回归_85节点.R，此处不另算）")
writeLines(enc2utf8(rec), LOG_TXT, useBytes = TRUE)

cat("\n输出:", OUT, "\n")
cat("（四期 OLS 见 DW_CGSC_v1.0_ch05_第一节空间回归_85节点.R，此处不另算）\n")
cat("运行记录:", LOG_TXT, "\n")

})

# ===== 来源：DW_CGSC_v1.0_ch05_第一节空间回归_85节点.R =====
local({
# ============================================================
# DW_CGSC_v1.0_ch05_第一节空间回归_85节点.R
# 澄观社会资本网络：四期 OLS / 空间依赖 / 断点 / 稳健性
# 口径：85 节点 / 746 条关系记录，四期子网络由 P1_edges–P4_edges 界定
#   Degree = 期子网络内唯一邻居数（无向化后的直接连边对象数）
#   自变量  = 距澄观出生地 km（haversine）、是否皇帝、是否官员
#   样本    = 期内出现且有出生地坐标之节点（MO12/MO18/MO25/MO26 无坐标）
# 说明：本脚本取代旧 5.1 管线（旧脚本依赖总节点表 Longitude/Latitude，
#       该表无此二列，故旧 CSV 不可复跑）。
# 依赖：readxl, geosphere, spdep, spatialreg, lmtest, car, sandwich, boot, ggplot2
# ============================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(readxl); library(geosphere); library(spdep); library(spatialreg)
  library(lmtest); library(car); library(sandwich); library(boot); library(ggplot2)
})

BASE_DIR <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX     <- file.path(BASE_DIR, "nodes85+edges(p1-p4).xlsx")
OUT_DIR  <- file.path(BASE_DIR, "_output/output_第一节空间回归")
IMG_DIR  <- "D:/cgsc/dissertation-PDF/images"
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

PERIODS <- c("P1", "P2", "P3", "P4")
PLAB    <- c(P1 = "P1_积累期_738_768", P2 = "P2_转型期_769_799",
             P3 = "P3_巅峰期_800_810", P4 = "P4_固化期_811_839")

# ---- 1. 读数据 ----
nodes <- as.data.frame(read_excel(XLSX, sheet = "nodes_total"))
coords <- as.data.frame(read_excel(XLSX, sheet = "nodes_坐标"))
nodes <- merge(nodes[, c("id", "Label", "身份")], coords[, c("id", "出生地", "出生地经度", "出生地纬度")],
               by = "id", all.x = TRUE)
names(nodes)[names(nodes) == "出生地经度"] <- "lon"
names(nodes)[names(nodes) == "出生地纬度"] <- "lat"

edges_all <- as.data.frame(read_excel(XLSX, sheet = "edges_746"))
p_edges <- list()
for (p in PERIODS) p_edges[[p]] <- as.data.frame(read_excel(XLSX, sheet = paste0(p, "_edges")))
p_nodes <- list()
for (p in PERIODS) p_nodes[[p]] <- as.data.frame(read_excel(XLSX, sheet = paste0(p, "_nodes")))$id

ego <- "MO00"
ego_lon <- nodes$lon[nodes$id == ego]
ego_lat <- nodes$lat[nodes$id == ego]
cat("澄观出生地坐标:", ego_lon, ego_lat, "\n")
cat("无出生地坐标节点:", paste(nodes$id[is.na(nodes$lon) | is.na(nodes$lat)], collapse = ", "), "\n")

# ---- 2. 逐期建网、算 Degree 与协变量 ----
build_period <- function(p) {
  e <- p_edges[[p]]
  ids <- unique(c(as.character(e$source), as.character(e$target)))
  # 期内节点集合：以 P*_nodes 为准，若边表出现额外节点则并入
  ids <- unique(c(ids, p_nodes[[p]]))
  # 无向邻接（唯一邻居）
  adj <- vector("list", length(ids)); names(adj) <- ids
  for (i in ids) adj[[i]] <- character(0)
  for (k in seq_len(nrow(e))) {
    s <- as.character(e$source[k]); t <- as.character(e$target[k])
    if (s == t) next
    adj[[s]] <- union(adj[[s]], t)
    adj[[t]] <- union(adj[[t]], s)
  }
  d <- data.frame(id = ids, Degree = vapply(adj, length, integer(1)), row.names = NULL)
  d <- merge(d, nodes, by = "id", all.x = TRUE, sort = FALSE)
  d$emperor  <- as.integer(d$身份 == "皇帝")
  d$official <- as.integer(d$身份 == "官员")
  d$is_ego   <- as.integer(d$id == ego)
  d$dist_km  <- ifelse(is.na(d$lon), NA_real_,
                       distHaversine(cbind(d$lon, d$lat), cbind(ego_lon, ego_lat)) / 1000)
  d$period <- p
  d$n_edges <- nrow(e)
  d
}
dat <- do.call(rbind, lapply(PERIODS, build_period))
dat <- dat[order(match(dat$period, PERIODS), -dat$Degree), ]

# 网络描述
netdesc <- do.call(rbind, lapply(PERIODS, function(p) {
  e <- p_edges[[p]]
  dyads_all <- 85 * 84
  data.frame(时期 = p, 节点数 = length(p_nodes[[p]]), 关系记录 = nrow(e),
             唯一邻居均值 = round(mean(dat$Degree[dat$period == p]), 2),
             Degree最大 = max(dat$Degree[dat$period == p]),
             坐标缺失 = sum(is.na(dat$dist_km[dat$period == p])),
             密度_全85节点 = round(nrow(e) / dyads_all * 100, 2))
}))
write.csv(netdesc, file.path(OUT_DIR, "四期网络描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 长安 / 五台山 空间圈层（150 km 半径）
CHANGAN <- c(108.95, 34.27); WUTAI <- c(113.59, 39.02)
ring <- function(p, ctr, r = 150) {
  d <- dat[dat$period == p & !is.na(dat$lon), ]
  sum(distHaversine(cbind(d$lon, d$lat), matrix(ctr, nrow = 1)) / 1000 <= r)
}
spatial_ring <- data.frame(
  时期 = PERIODS,
  长安150km内 = sapply(PERIODS, ring, ctr = CHANGAN),
  五台山150km内 = sapply(PERIODS, ring, ctr = WUTAI),
  有效样本 = sapply(PERIODS, function(p) sum(!is.na(dat$dist_km[dat$period == p])))
)
write.csv(spatial_ring, file.path(OUT_DIR, "四期空间圈层.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 3. 四期 OLS ----
fml <- function(d) {
  if (all(d$official == 0)) Degree ~ dist_km + emperor else Degree ~ dist_km + emperor + official
}
ols <- list(); smp <- list()
for (p in PERIODS) {
  d <- dat[dat$period == p & !is.na(dat$dist_km), ]
  smp[[p]] <- d
  ols[[p]] <- lm(fml(d), data = d)
}

ols_tab <- do.call(rbind, lapply(PERIODS, function(p) {
  m <- summary(ols[[p]]); cf <- m$coefficients
  g <- function(nm, col) if (nm %in% rownames(cf)) cf[nm, col] else NA_real_
  data.frame(时期 = p, N = nobs(ols[[p]]),
             截距 = round(g("(Intercept)", 1), 3), 截距p = round(g("(Intercept)", 4), 4),
             距离系数 = round(g("dist_km", 1), 4), 距离p = round(g("dist_km", 4), 4),
             皇帝系数 = round(g("emperor", 1), 3), 皇帝p = round(g("emperor", 4), 4),
             官员系数 = round(g("official", 1), 3), 官员p = round(g("official", 4), 4),
             R2 = round(m$r.squared, 3), AdjR2 = round(m$adj.r.squared, 3),
             AIC = round(AIC(ols[[p]]), 1), 残差自由度 = m$df[2])
}))
write.csv(ols_tab, file.path(OUT_DIR, "四期OLS.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== 四期 OLS ===\n"); print(ols_tab)

# 稳健标准误
ols_hc <- do.call(rbind, lapply(PERIODS, function(p) {
  ct <- coeftest(ols[[p]], vcov = vcovHC(ols[[p]], type = "HC3"))
  data.frame(时期 = p, 项 = rownames(ct), 估计 = round(ct[, 1], 4),
             稳健SE = round(ct[, 2], 4), p = round(ct[, 4], 4))
}))
write.csv(ols_hc, file.path(OUT_DIR, "四期OLS_异方差稳健.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 通道坐标补缺口径（所属道_经度/纬度）作稳健性
coords2 <- as.data.frame(read_excel(XLSX, sheet = "nodes_坐标"))
names(coords2)[names(coords2) == "所属道_经度"] <- "lon_d"
names(coords2)[names(coords2) == "所属道_纬度"] <- "lat_d"
ego_d <- coords2$lon_d[coords2$id == ego]; ego_lat_d <- coords2$lat_d[coords2$id == ego]
dat2 <- dat
dat2$dist_km <- ifelse(is.na(dat2$dist_km), NA_real_, dat2$dist_km)
m2 <- merge(dat2[, c("id", "period", "Degree", "emperor", "official", "dist_km")],
            coords2[, c("id", "lon_d", "lat_d")], by = "id", all.x = TRUE)
m2$dist_dao <- distHaversine(cbind(m2$lon_d, m2$lat_d), cbind(ego_d, ego_lat_d)) / 1000
ols_dao <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- m2[m2$period == p, ]
  f <- Degree ~ dist_dao + emperor + official
  if (all(d$official == 0)) f <- Degree ~ dist_dao + emperor
  s <- summary(lm(f, data = d)); cf <- s$coefficients
  g <- function(nm, col) if (nm %in% rownames(cf)) cf[nm, col] else NA_real_
  data.frame(时期 = p, N = nobs(lm(f, data = d)),
             距离系数 = round(g("dist_dao", 1), 4), 距离p = round(g("dist_dao", 4), 4),
             皇帝系数 = round(g("emperor", 1), 3), 皇帝p = round(g("emperor", 4), 4),
             官员系数 = round(g("official", 1), 3), 官员p = round(g("official", 4), 4),
             R2 = round(s$r.squared, 3))
}))
write.csv(ols_dao, file.path(OUT_DIR, "四期OLS_道坐标补缺.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== 道坐标补缺口径 ===\n"); print(ols_dao)

# 剔除 ego 的稳健性
ols_noego <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- dat[dat$period == p & !is.na(dat$dist_km) & dat$is_ego == 0, ]
  f <- Degree ~ dist_km + emperor + official
  if (all(d$official == 0)) f <- Degree ~ dist_km + emperor
  s <- summary(lm(f, data = d)); cf <- s$coefficients
  g <- function(nm, col) if (nm %in% rownames(cf)) cf[nm, col] else NA_real_
  data.frame(时期 = p, N = nrow(d),
             距离系数 = round(g("dist_km", 1), 4), 距离p = round(g("dist_km", 4), 4),
             皇帝系数 = round(g("emperor", 1), 3), 皇帝p = round(g("emperor", 4), 4),
             官员系数 = round(g("official", 1), 3), 官员p = round(g("official", 4), 4),
             R2 = round(s$r.squared, 3))
}))
write.csv(ols_noego, file.path(OUT_DIR, "四期OLS_剔除澄观.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 4. 诊断：VIF / DW / White / 异方差 ----
diag_tab <- do.call(rbind, lapply(PERIODS, function(p) {
  m <- ols[[p]]; d <- smp[[p]]
  v <- tryCatch(car::vif(m), error = function(e) NULL)
  vmax <- if (is.null(v)) NA_real_ else if (is.matrix(v)) max(v[, 1]) else max(v)
  bp <- bptest(m)$p.value
  # White：辅助回归含平方项与交叉项
  y <- residuals(m)^2
  aux_f <- if (all(d$official == 0)) {
    y ~ dist_km + emperor + I(dist_km^2) + I(emperor^2) + I(dist_km * emperor)
  } else {
    y ~ dist_km + emperor + official + I(dist_km^2) + I(emperor^2) +
      I(official^2) + I(dist_km * emperor) + I(dist_km * official)
  }
  aux <- lm(aux_f, data = d)
  white_stat <- summary(aux)$r.squared * nrow(d)
  white_p <- pchisq(white_stat, summary(aux)$df[1], lower.tail = FALSE)
  dw <- dwtest(m)$p.value
  dw_stat <- dwtest(m)$statistic
  sw <- shapiro.test(residuals(m))
  data.frame(时期 = p, Shapiro_W = round(as.numeric(sw$statistic), 3), Shapiro_p = signif(sw$p.value, 3), VIF最大 = round(vmax, 3), BP_p = round(bp, 4),
             White统计量 = round(white_stat, 3), White_p = round(white_p, 4),
             DW统计量 = round(dw_stat, 3), DW_p = round(dw, 4))
}))
write.csv(diag_tab, file.path(OUT_DIR, "四期诊断.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== 诊断 ===\n"); print(diag_tab)

# ---- 5. 空间权重：反距离（IDW, 0–1500 km）+ Moran's I + SAR/SEM ----
# 说明：节点多有同址（如长安、五台山），k 近邻在并列坐标处不稳定，
#       故主权重取反距离，距离以 1 km 为下限以防同址配对产生 Inf。
idw_for <- function(d, band = 1500) {
  nb <- dnearneigh(cbind(d$lon, d$lat), 0, band, longlat = TRUE)
  dists <- nbdists(nb, cbind(d$lon, d$lat), longlat = TRUE)
  w <- lapply(dists, function(x) 1 / pmax(x, 1))
  nb2listw(nb, glist = w, style = "W", zero.policy = TRUE)
}

moran_res <- list(); sar_res <- list(); sem_res <- list()
spat_tab <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- smp[[p]]
  lw <- idw_for(d)
  mt <- lm.morantest(ols[[p]], lw, zero.policy = TRUE)
  moran_res[[p]] <- c(I = mt$estimate[1], p = mt$p.value)
  lm_t <- tryCatch(lm.LMtests(ols[[p]], lw, test = "all", zero.policy = TRUE), error = function(e) NULL)
  # SAR / SEM：仅当参数落在 (−1, 1) 内才算收敛，否则记 NA
  sar <- tryCatch(lagsarlm(fml(d), data = d, listw = lw, zero.policy = TRUE), error = function(e) NULL)
  sem <- tryCatch(errorsarlm(fml(d), data = d, listw = lw, zero.policy = TRUE), error = function(e) NULL)
  ok_sar <- !is.null(sar) && abs(sar$rho) < 1
  ok_sem <- !is.null(sem) && abs(sem$lambda) < 1
  lr_sar <- if (ok_sar) 2 * (as.numeric(logLik(sar)) - as.numeric(logLik(ols[[p]]))) else NA_real_
  lr_sem <- if (ok_sem) 2 * (as.numeric(logLik(sem)) - as.numeric(logLik(ols[[p]]))) else NA_real_
  aic_sar <- if (ok_sar) AIC(sar) else NA_real_
  aic_sem <- if (ok_sem) AIC(sem) else NA_real_
  s_sar <- if (ok_sar) summary(sar) else NULL
  s_sem <- if (ok_sem) summary(sem) else NULL
  rho_se <- if (!is.null(s_sar)) s_sar$rho.se else NA_real_
  lam_se <- if (!is.null(s_sem)) s_sem$lambda.se else NA_real_
  best <- c("OLS", "SAR", "SEM")[which.min(c(AIC(ols[[p]]), aic_sar, aic_sem))]
  data.frame(时期 = p, Moran_I = round(mt$estimate[1], 3), Moran_p = round(mt$p.value, 4),
             SAR_rho = if (ok_sar) round(sar$rho, 3) else NA_real_,
             SAR_rhoSE = round(rho_se, 3),
             SAR_z = if (ok_sar) round(sar$rho / rho_se, 2) else NA_real_,
             SAR_rhoP = if (ok_sar) round(2 * pnorm(-abs(sar$rho / rho_se)), 3) else NA_real_,
             SAR_LR = ifelse(is.na(lr_sar), NA, round(lr_sar, 3)),
             SAR_p = ifelse(is.na(lr_sar), NA, round(pchisq(lr_sar, 1, lower.tail = FALSE), 4)),
             SAR_AIC = round(aic_sar, 1),
             SEM_lambda = if (ok_sem) round(sem$lambda, 3) else NA_real_,
             SEM_lamSE = round(lam_se, 3),
             SEM_z = if (ok_sem) round(sem$lambda / lam_se, 2) else NA_real_,
             SEM_lamP = if (ok_sem) round(2 * pnorm(-abs(sem$lambda / lam_se)), 3) else NA_real_,
             SEM_LR = ifelse(is.na(lr_sem), NA, round(lr_sem, 3)),
             SEM_p = ifelse(is.na(lr_sem), NA, round(pchisq(lr_sem, 1, lower.tail = FALSE), 4)),
             SEM_AIC = round(aic_sem, 1),
             OLS_AIC = round(AIC(ols[[p]]), 1), 最优 = best)
}))
write.csv(spat_tab, file.path(OUT_DIR, "四期空间依赖.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== 空间依赖 ===\n"); print(spat_tab)

# 敏感性：反距离权重带宽 = 300 / 800 / 1500 km
sens_k <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- smp[[p]]
  out <- data.frame(时期 = p)
  for (b in c(300, 800, 1500)) {
    lw <- idw_for(d, b)
    mt <- tryCatch(lm.morantest(ols[[p]], lw, zero.policy = TRUE), error = function(e) NULL)
    out[[paste0("I_b", b)]] <- if (is.null(mt)) NA_real_ else round(mt$estimate[1], 3)
    out[[paste0("p_b", b)]] <- if (is.null(mt)) NA_real_ else round(mt$p.value, 4)
  }
  out
}))
write.csv(sens_k, file.path(OUT_DIR, "Moran敏感性_带宽.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(sens_k)

# 附：Betweenness / Closeness 的空间自相关（同期子图）
suppressPackageStartupMessages(library(igraph))
moran_other <- do.call(rbind, lapply(PERIODS, function(p) {
  e <- p_edges[[p]]
  pr <- unique(t(apply(cbind(as.character(e$source), as.character(e$target)), 1, sort)))
  g <- graph_from_edgelist(pr, directed = FALSE)
  g <- simplify(g)
  bt <- betweenness(g, directed = FALSE, normalized = FALSE)
  cl <- closeness(g, normalized = FALSE)
  d <- smp[[p]]
  lw <- idw_for(d)
  btv <- ifelse(d$id %in% names(bt), bt[d$id], NA)
  clv <- ifelse(d$id %in% names(cl), cl[d$id], NA)
  mb <- moran.test(btv, lw, zero.policy = TRUE)
  mc <- moran.test(clv, lw, zero.policy = TRUE)
  data.frame(时期 = p, Bt_I = round(mb$estimate[1], 3), Bt_p = round(mb$p.value, 4),
             Cl_I = round(mc$estimate[1], 3), Cl_p = round(mc$p.value, 4))
}))
write.csv(moran_other, file.path(OUT_DIR, "Moran_中介与接近.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(moran_other)

# 敏感性：SAR/SEM 于三带宽下的估计
band_sens <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- smp[[p]]; out <- data.frame(时期 = p)
  for (b in c(300, 800, 1500)) {
    lw <- idw_for(d, b)
    sar <- tryCatch(lagsarlm(fml(d), data = d, listw = lw, zero.policy = TRUE), error = function(e) NULL)
    sem <- tryCatch(errorsarlm(fml(d), data = d, listw = lw, zero.policy = TRUE), error = function(e) NULL)
    out[[paste0("rho_", b)]] <- if (is.null(sar)) NA_real_ else round(sar$rho, 3)
    out[[paste0("rhoSE_", b)]] <- if (is.null(sar)) NA_real_ else round(summary(sar)$rho.se, 3)
    out[[paste0("rho_z_", b)]] <- if (is.null(sar)) NA_real_ else round(sar$rho / summary(sar)$rho.se, 2)
    out[[paste0("rho_p_", b)]] <- if (is.null(sar)) NA_real_ else round(2 * pnorm(-abs(sar$rho / summary(sar)$rho.se)), 3)
    out[[paste0("lam_", b)]] <- if (is.null(sem)) NA_real_ else round(sem$lambda, 3)
    out[[paste0("lamSE_", b)]] <- if (is.null(sem)) NA_real_ else round(summary(sem)$lambda.se, 3)
    out[[paste0("lam_z_", b)]] <- if (is.null(sem)) NA_real_ else round(sem$lambda / summary(sem)$lambda.se, 2)
    out[[paste0("lam_p_", b)]] <- if (is.null(sem)) NA_real_ else round(2 * pnorm(-abs(sem$lambda / summary(sem)$lambda.se)), 3)
    out[[paste0("lam_inrange_", b)]] <- if (is.null(sem)) NA else abs(sem$lambda) < 1
  }
  out
}))
write.csv(band_sens, file.path(OUT_DIR, "空间权重敏感性_带宽.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(band_sens)

# 反距离权重（IDW）已为主口径，见上表；此处不再另设第二口径。

# 距长安作地理锚点的稳健性（长安 108.95E, 34.27N）
dat$dist_ca <- ifelse(is.na(dat$lon), NA_real_,
                      distHaversine(cbind(dat$lon, dat$lat), matrix(CHANGAN, nrow = 1)) / 1000)
ols_ca <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- dat[dat$period == p & !is.na(dat$dist_ca), ]
  f <- if (all(d$official == 0)) Degree ~ dist_ca + emperor else Degree ~ dist_ca + emperor + official
  s <- summary(lm(f, data = d)); cf <- s$coefficients
  g <- function(nm, col) if (nm %in% rownames(cf)) cf[nm, col] else NA_real_
  data.frame(时期 = p, N = nrow(d),
             距长安系数 = round(g("dist_ca", 1), 4), 距长安p = round(g("dist_ca", 4), 4),
             皇帝系数 = round(g("emperor", 1), 3), 皇帝p = round(g("emperor", 4), 4),
             官员系数 = round(g("official", 1), 3), 官员p = round(g("official", 4), 4),
             R2 = round(s$r.squared, 3))
}))
write.csv(ols_ca, file.path(OUT_DIR, "四期OLS_距长安.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== 距长安锚点 ===\n"); print(ols_ca)
cat("\n澄观四期 Degree:", paste(sapply(PERIODS, function(p)
  dat$Degree[dat$period == p & dat$is_ego == 1]), collapse = " / "), "\n")

# ---- 6. Bootstrap（BCa）与 Permutation ----
set.seed(20261113)
boot_tab <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- smp[[p]]
  f <- fml(d)
  bs <- boot(d, function(dd, i) {
    mm <- lm(f, data = dd[i, ])
    cf <- coef(mm)
    c(int = cf[["(Intercept)"]],
      dist = if ("dist_km" %in% names(cf)) cf[["dist_km"]] else NA,
      emp = if ("emperor" %in% names(cf)) cf[["emperor"]] else NA,
      off = if ("official" %in% names(cf)) cf[["official"]] else NA)
  }, R = 2000)
  ci <- function(idx) {
    if (is.na(bs$t0[idx])) return(c(NA, NA))
    b <- tryCatch(boot.ci(bs, type = "bca", index = idx, conf = 0.95), error = function(e) NULL)
    if (is.null(b)) return(c(NA, NA))
    b$bca[4:5]
  }
  ci_int <- ci(1); cd <- ci(2); ce <- ci(3); co <- ci(4)
  data.frame(时期 = p, 截距CI下限 = round(ci_int[1], 3), 截距CI上限 = round(ci_int[2], 3),
             距离CI下限 = round(cd[1], 4), 距离CI上限 = round(cd[2], 4),
             皇帝CI下限 = round(ce[1], 3), 皇帝CI上限 = round(ce[2], 3),
             官员CI下限 = round(co[1], 3), 官员CI上限 = round(co[2], 3),
             距离包含零 = cd[1] <= 0 && cd[2] >= 0)
}))
write.csv(boot_tab, file.path(OUT_DIR, "四期Bootstrap.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== Bootstrap BCa 95% CI ===\n"); print(boot_tab)

perm_tab <- do.call(rbind, lapply(PERIODS, function(p) {
  d <- smp[[p]]
  m <- ols[[p]]; b_obs <- coef(m)[["dist_km"]]
  fm <- formula(m)
  R <- 999; cnt <- 0
  for (i in seq_len(R)) {
    dd <- d; dd$dist_km <- sample(d$dist_km)
    bb <- tryCatch(coef(lm(fm, data = dd))[["dist_km"]], error = function(e) NA_real_)
    if (!is.na(bb) && abs(bb) >= abs(b_obs)) cnt <- cnt + 1
  }
  data.frame(时期 = p, 观测系数 = round(b_obs, 4), Permutation_p = round((cnt + 1) / (R + 1), 3))
}))
write.csv(perm_tab, file.path(OUT_DIR, "四期Permutation.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(perm_tab)

# 跨期差异 Bootstrap（P2 vs P3，独立重抽样）
set.seed(20261114)
cross_boot <- function(pA, pB) {
  dA <- smp[[pA]]; dB <- smp[[pB]]
  fA <- if (all(dA$official == 0)) Degree ~ dist_km + emperor else Degree ~ dist_km + emperor + official
  fB <- if (all(dB$official == 0)) Degree ~ dist_km + emperor else Degree ~ dist_km + emperor + official
  R <- 2000
  dif <- matrix(NA_real_, R, 4)
  for (i in seq_len(R)) {
    a <- dA[sample(nrow(dA), replace = TRUE), ]; b <- dB[sample(nrow(dB), replace = TRUE), ]
    ca <- coef(lm(fA, data = a)); cb <- coef(lm(fB, data = b))
    g <- function(cf, nm) if (nm %in% names(cf)) cf[[nm]] else NA_real_
    dif[i, ] <- c(g(cb, "(Intercept)") - g(ca, "(Intercept)"),
                  g(cb, "dist_km") - g(ca, "dist_km"),
                  g(cb, "emperor") - g(ca, "emperor"),
                  g(cb, "official") - g(ca, "official"))
  }
  est <- c(coef(ols[[pB]])[["(Intercept)"]] - coef(ols[[pA]])[["(Intercept)"]],
           coef(ols[[pB]])[["dist_km"]] - coef(ols[[pA]])[["dist_km"]],
           if ("emperor" %in% names(coef(ols[[pB]]))) coef(ols[[pB]])[["emperor"]] - coef(ols[[pA]])[["emperor"]] else NA,
           if ("official" %in% names(coef(ols[[pB]])) && "official" %in% names(coef(ols[[pA]])))
             coef(ols[[pB]])[["official"]] - coef(ols[[pA]])[["official"]] else NA)
  ci <- apply(dif, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
  data.frame(变量 = c("截距", "距澄观_km", "是否皇帝", "是否官员"),
             差异估计 = round(est, 4), SE = round(apply(dif, 2, sd, na.rm = TRUE), 4),
             CI下限 = round(ci[1, ], 4), CI上限 = round(ci[2, ], 4),
             显著 = ifelse(ci[1, ] > 0 | ci[2, ] < 0, "显著", "不显著"))
}
cb23 <- cross_boot("P2", "P3")
write.csv(cb23, file.path(OUT_DIR, "跨期差异_P2P3.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== P2→P3 跨期差异 ===\n"); print(cb23)
cb12 <- cross_boot("P1", "P2"); cb34 <- cross_boot("P3", "P4")
write.csv(rbind(cbind(比较 = "P1-P2", cb12), cbind(比较 = "P2-P3", cb23),
                cbind(比较 = "P3-P4", cb34)),
          file.path(OUT_DIR, "跨期差异_全部.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 7. Chow 断点 ----
chow_tab <- do.call(rbind, lapply(list(c("P1", "P2"), c("P2", "P3"), c("P3", "P4")), function(pr) {
  dA <- smp[[pr[1]]]; dB <- smp[[pr[2]]]
  vars <- c("Degree", "dist_km", "emperor", "official")
  dd <- rbind(dA[, vars], dB[, vars])
  dd$grp <- c(rep(0, nrow(dA)), rep(1, nrow(dB)))
  f <- Degree ~ dist_km + emperor + official
  if (all(dd$official == 0)) f <- Degree ~ dist_km + emperor
  pooled <- lm(f, data = dd)
  sep <- lm(f, data = dA); sep2 <- lm(f, data = dB)
  rss_p <- sum(residuals(pooled)^2); rss_u <- sum(residuals(sep)^2) + sum(residuals(sep2)^2)
  k <- length(coef(pooled)); n <- nrow(dd)
  Fv <- ((rss_p - rss_u) / k) / (rss_u / (n - 2 * k))
  data.frame(断点 = paste(pr, collapse = "-"), F = round(Fv, 3), df1 = k,
             df2 = n - 2 * k, p = round(pf(Fv, k, n - 2 * k, lower.tail = FALSE), 4))
}))
write.csv(chow_tab, file.path(OUT_DIR, "Chow断点.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n=== Chow ===\n"); print(chow_tab)

# ---- 8. 图 ----
font_family <- "SimHei"
try(grDevices::windowsFonts(SimHei = grDevices::windowsFont("SimHei")), silent = TRUE)

plotdf <- merge(ols_tab, boot_tab[, c("时期", "距离CI下限", "距离CI上限")], by = "时期", sort = FALSE)

p_dist <- ggplot(plotdf, aes(x = 时期, y = 距离系数)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey50") +
  geom_errorbar(aes(ymin = 距离CI下限, ymax = 距离CI上限), width = 0.18, colour = "grey40") +
  geom_point(size = 3, colour = "#2f4f6f") +
  geom_text(aes(label = sprintf("%.4f\np=%.3f", 距离系数, 距离p)),
            nudge_x = 0.22, hjust = 0, vjust = 0.2, size = 2.7) +
  labs(x = NULL, y = "距离系数（每 km）",
       title = "四期地理距离效应（85 节点 / 746 条记录）",
       caption = "误差棒为 Bootstrap BCa 95% 置信区间") +
  theme_bw(base_family = font_family) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 10),
        plot.caption = element_text(size = 8))
ggsave(file.path(IMG_DIR, "fig_distance_effect_85.png"), p_dist, width = 6, height = 4, dpi = 300)

p_r2 <- ggplot(ols_tab, aes(x = 时期, y = R2)) +
  geom_col(fill = "#4a6d8c", width = 0.55) +
  geom_text(aes(label = sprintf("%.1f%%", R2 * 100)), vjust = -0.3, size = 3.2) +
  scale_y_continuous(labels = function(x) sprintf("%.0f%%", x * 100), limits = c(0, max(ols_tab$R2) * 1.15)) +
  labs(x = NULL, y = "R²", title = "四期模型解释力") +
  theme_bw(base_family = font_family) +
  theme(panel.grid.minor = element_blank())
ggsave(file.path(IMG_DIR, "fig_r2_evolution_85.png"), p_r2, width = 5, height = 3.6, dpi = 300)

emp <- ols_tab[!is.na(ols_tab$皇帝系数), ]
p_emp <- ggplot(emp, aes(x = 时期, y = 皇帝系数)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey50") +
  geom_point(size = 3, colour = "#8c4a3f") +
  geom_line(group = 1, colour = "#8c4a3f", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.1f\np=%.3f", 皇帝系数, 皇帝p)), vjust = -0.5, size = 3) +
  labs(x = NULL, y = "皇帝身份系数（度）", title = "四期皇帝身份效应") +
  theme_bw(base_family = font_family) +
  theme(panel.grid.minor = element_blank())
ggsave(file.path(IMG_DIR, "fig_emperor_effect_85.png"), p_emp, width = 5, height = 3.6, dpi = 300)

p_moran <- ggplot(spat_tab, aes(x = 时期, y = Moran_I, fill = Moran_p < 0.05)) +
  geom_col(width = 0.55) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.3f\np=%.3f", Moran_I, Moran_p)), vjust = -0.3, size = 3) +
  scale_fill_manual(values = c("TRUE" = "#4a6d8c", "FALSE" = "#b9c6d1"), guide = "none") +
  labs(x = NULL, y = "Moran's I", title = "残差空间自相关（反距离权重，0–1500 km）") +
  theme_bw(base_family = font_family) +
  theme(panel.grid.minor = element_blank())
ggsave(file.path(IMG_DIR, "fig_moran_85_new.png"), p_moran, width = 5, height = 3.6, dpi = 300)

cat("\n输出目录:", OUT_DIR, "\n完成。\n")

})
