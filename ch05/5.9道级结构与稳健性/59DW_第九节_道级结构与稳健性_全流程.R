# ============================================================
# 5.9  第九节「帝网之纬：澄观社会资本网络的道级结构与稳健性实证」
#      全流程复现脚本（单入口）
#
# 运行：Rscript --encoding=UTF-8 59DW_第九节_道级结构与稳健性_全流程.R
#      或在 RStudio 打开本文件后 Source。
#
# 顺序依赖：第一段（结构洞替代指标与效应量）→ 第二段（道级结构复核，
#           产出全部 tbl-dao-* 表与五张 _v2 图）→ 第三段（子样本与时期敏感性）。
#           三段必须按序整体运行，第三段读第一、二段所用同一份边表。
#
# 数据源（只读，不写）：
#   ch05/5.1/nodes85+edges(p1-p4).xlsx        （nodes_total / edges_746）
#   ch05/5.1/chengguan_nodes_cleaned_85.csv   （85 节点属性，GB18030）
#   _input/all_edges_multi_dim_v2.csv           （三维度 STR/REL/COG）
#
# 产出：ch05/5.9道级结构与稳健性/_output/
#   tbl-dao-{rob-alt,rob-effectsize,rob-subnet,rob-period,rob-period-compare,
#            community,mapping-compare,boundary-overall,boundary-identity,
#            period-evolution,period-pair,period-nodes,dimensions,primary-dim,
#            density,cross-density,centrality,chengguan,structural-holes}.csv
#   图表/  fig62_dao_community_v2.png、fig50_period_boundary_trend_v2.png
#          fig52_dao_dimensions_bar_v2.png、fig56_dao_chord_overall_v2.png
#          fig61_chengguan_dao_connections_v2.png、figA5_effect_size_forest_v2.png
#          figA4_period_sensitivity_v2.png
#
# 正文取数：ch05-GIS.qmd 第九节一律 read.csv 读上述 CSV、include_graphics 读上述 PNG，
#           禁止在正文另行硬编码数字。
# ============================================================

BASE51 <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
MOD9   <- "D:/cgsc_dissertation/_code chapter/ch05/5.9道级结构与稳健性"
TBL9   <- file.path(MOD9, "_output")
FIG9   <- file.path(TBL9, "图表")
for (d in c(TBL9, FIG9)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

suppressPackageStartupMessages({ library(readxl); library(igraph) })
set.seed(20261113)
options(stringsAsFactors = FALSE)

wr9 <- function(df, f) {
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(f)
}

# ============================================================
# 第一段  结构洞替代指标（表A1）与边界效应量（表A5）
#   来源：09DW_CGSC_v1.0_ch05_结构洞替代指标与效应量_85节点.R
# ============================================================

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
G85 <- FIG9
TBL <- TBL9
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

# 两法一致性与方向之汇总（表A1b，正文引数用）
sp_neg <- cor(df$hole_score_BetDe, df$h_neg, method = "spearman", use = "complete.obs")
alt_stats <- data.frame(
  指标 = c("主指标Top15与对照Top15重合数", "重合比例", "两法分值Spearman_取负同向",
           "两法分值Spearman_原值", "澄观主指标排名", "澄观对照指标排名"),
  数值 = c(as.character(length(common)),
           sprintf("%.1f%%", length(common) / 15 * 100),
           sprintf("%.4f", sp_neg), sprintf("%.4f", -sp_neg),
           as.character(df$排名_BetDe[df$id == "A001755"]),
           as.character(df$排名_CloDe_neg[df$id == "A001755"])),
  stringsAsFactors = FALSE)
write.csv(alt_stats, file.path(TBL, "tbl-dao-rob-alt-stats.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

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

# ============================================================
# 第二段  道级结构复核：表1 社区、表2a 两口径、表2/表3 边界、表4–表6 四期、
#         表7 三维度、表8 主要维度、表9 道内密度、表10 跨道密度、
#         表11 中心性、表12 澄观连接、表13 结构洞；图 fig62/fig50/fig52/fig56/fig61
# ============================================================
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
OUT <- FIG9
TBL <- TBL9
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
write.csv(data.frame(节点数 = igraph::vcount(g), 有向弧 = igraph::ecount(g),
                     无向边 = igraph::ecount(gu), 记录数 = nrow(e),
                     有向密度 = round(igraph::edge_density(g), 4),
                     无向密度 = round(igraph::edge_density(gu), 4),
                     stringsAsFactors = FALSE),
          file.path(TBL, "tbl-dao-global.csv"), row.names = FALSE, fileEncoding = "UTF-8")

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
# ============================================================
# Louvain 统一口径（全章共用，勿在别处另写 cluster_louvain）
# 1) 只吃「边对」输入（起点列、终点列），内部统一做 pmin/pmax 对称化 + 去自环 + 去重 + 字典序排序，
#    因此任何脚本、任何建图顺序，只要边集合相同，得到的图与划分必然相同；
# 2) 无向简单图，不加权；
# 3) 1:5000 次固定种子重启，取模块度 Q 最大者（消除 Louvain 的随机性依赖）。
# ============================================================
louvain_std <- function(from, to, nstart = 5000) {
  f <- trimws(as.character(from)); tt <- trimws(as.character(to))
  keep <- !is.na(f) & !is.na(tt) & f != tt
  a <- pmin(f, tt)[keep]; b <- pmax(f, tt)[keep]
  el <- unique(data.frame(a = a, b = b, stringsAsFactors = FALSE))
  el <- el[order(el$a, el$b), , drop = FALSE]
  gu <- igraph::graph_from_edgelist(as.matrix(el), directed = FALSE)
  best <- NULL; bestQ <- -Inf
  for (s0 in seq_len(nstart)) {
    set.seed(s0); lv <- igraph::cluster_louvain(gu, weights = NA)
    q <- igraph::modularity(lv)
    if (q > bestQ + 1e-9) { bestQ <- q; best <- lv }
  }
  best
}
# 加权版：道级聚合图（边权 = 道间无向边数），平行边权求和
louvain_std_w <- function(from, to, weight, nstart = 5000) {
  f <- as.character(from); tt <- as.character(to)
  keep <- !is.na(f) & !is.na(tt) & f != tt
  a <- pmin(f, tt)[keep]; b <- pmax(f, tt)[keep]; w <- weight[keep]
  key <- paste(a, b, sep = "\r")
  ws <- tapply(w, key, sum)
  parts <- do.call(rbind, strsplit(names(ws), "\r", fixed = TRUE))
  df <- data.frame(a = parts[, 1], b = parts[, 2], w = as.numeric(ws), stringsAsFactors = FALSE)
  df <- df[order(df$a, df$b), , drop = FALSE]
  gu <- igraph::graph_from_edgelist(as.matrix(df[, 1:2]), directed = FALSE)
  igraph::E(gu)$weight <- df$w
  best <- NULL; bestQ <- -Inf
  for (s0 in seq_len(nstart)) {
    set.seed(s0); lv <- igraph::cluster_louvain(gu, weights = igraph::E(gu)$weight)
    q <- igraph::modularity(lv)
    if (q > bestQ + 1e-9) { bestQ <- q; best <- lv }
  }
  best
}
el_gu <- igraph::as_edgelist(gu, names = TRUE)
lc <- louvain_std(el_gu[, 1], el_gu[, 2])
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
# tbl-dao-community 取 B 口径（与本节主表同口径）：待 comm_b 算出后写出，见本节末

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
    # 各期前 3 道对（正文述 P1/P2 首位道对用）
    write.csv(do.call(rbind, lapply(c("P1", "P2", "P3", "P4"), function(p)
      head(ap[ap$时期 == p, ], 3)), ),
      file.path(TBL, "tbl-dao-period-pair-top.csv"), row.names = FALSE, fileEncoding = "UTF-8")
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
# 正文所读社区表取 B 口径（与本节主口径一致；A 口径另存 图表/A_社区结构.csv）
write.csv(comm_b, file.path(TBL, "tbl-dao-community.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(data.frame(社区数 = length(unique(memb)), 模块度 = round(Q, 3),
                     节点数 = length(memb), stringsAsFactors = FALSE),
          file.path(TBL, "tbl-dao-community-mod.csv"), row.names = FALSE, fileEncoding = "UTF-8")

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
# 结构洞阈值（表13 之判据与澄观节点值，正文引数用）
write.csv(data.frame(
  指标 = c("全网平均Constraint", "全网平均有效规模", "节点数",
           "澄观Constraint", "澄观有效规模", "澄观Constraint升序位次"),
  数值 = c(sprintf("%.4f", mean(cn_i)), sprintf("%.3f", mean(es_i)),
           as.character(length(cn_i)), sprintf("%.4f", cn_i["A001755"]),
           sprintf("%.3f", es_i["A001755"]),
           as.character(sum(cn_i <= cn_i["A001755"]))), stringsAsFactors = FALSE),
  file.path(TBL, "tbl-dao-hole-threshold.csv"), row.names = FALSE, fileEncoding = "UTF-8")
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
el_gd <- igraph::as_edgelist(gd, names = TRUE)
lc_d <- louvain_std_w(el_gd[, 1], el_gd[, 2], igraph::E(gd)$weight)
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

# ============================================================
# 第三段  稳健性：子样本（表A2）与时期敏感性（表A3、表A4、图A4）
#   说明：此二表与图此前无脚本出口，本段据 nodes85+edges(p1-p4).xlsx 实测重建。
#   口径：子样本 = 身份诱导子网；密度分母 n(n−1)/2（去重无向边）；
#         直径与聚类系数取无向投影（collapse），聚类为全局传递性；
#         时期密度 = 去重无向边 / 该期活跃节点所成点对；合并期之弧数取各期弧集之并。
# ============================================================
local({
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
TBL <- TBL9
FIG <- FIG9

nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
IDS <- as.character(nodes$ID)
idn <- setNames(as.character(nodes$身份), IDS)

e <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
e$period <- toupper(as.character(e$period))
nt <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% IDS) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% IDS) nt$csv_id[i] <- nt$id[i]
}
br <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e$Source <- br$csv_id[match(e$source, br$MO)]
e$Target <- br$csv_id[match(e$target, br$MO)]

# ---- 表A2 子样本 ----
mk_graph <- function(sub, idv) {
  sub <- sub[sub$Source != sub$Target & !is.na(sub$Source) & !is.na(sub$Target), ]
  sub <- sub[!duplicated(sub[, c("Source", "Target")]), ]
  ud <- sub[sub$relationship_dir == "Undirected", ]
  add <- data.frame(Source = ud$Target, Target = ud$Source, stringsAsFactors = FALSE)
  all <- rbind(sub[, c("Source", "Target")], add)
  all <- all[!duplicated(all), ]
  # 顶点取该身份之全部节点（含孤点），密度分母 n(n−1)/2 与之相配
  igraph::graph_from_data_frame(all, directed = TRUE, vertices = data.frame(name = idv))
}
subnet_row <- function(k) {
  idv <- IDS[idn[IDS] == k]
  g <- mk_graph(e[e$Source %in% idv & e$Target %in% idv, ], idv)
  gu <- igraph::as_undirected(g, mode = "collapse")
  data.frame(身份类型 = k, 节点数 = igraph::vcount(gu), 无向边数 = igraph::ecount(gu),
             有向弧 = igraph::ecount(g),
             密度 = round(igraph::edge_density(gu), 4),
             直径 = igraph::diameter(gu, directed = FALSE),
             聚类系数 = round(igraph::transitivity(gu, type = "global"), 4),
             stringsAsFactors = FALSE)
}
sb <- do.call(rbind, lapply(c("皇帝", "官员", "僧人"), subnet_row))
wr9(sb, file.path(TBL, "tbl-dao-rob-subnet.csv"))
cat("\n[表A2] 子样本网络特征：\n"); print(sb, row.names = FALSE)

# ---- 表A3 / 表A4 时期敏感性 ----
arcs_one <- function(per) {
  sub <- e[e$period == per, ]
  sub <- sub[sub$Source != sub$Target & !is.na(sub$Source) & !is.na(sub$Target), ]
  sub <- sub[!duplicated(sub[, c("Source", "Target")]), ]
  ud <- sub[sub$relationship_dir == "Undirected", ]
  all <- rbind(sub[, c("Source", "Target")],
               data.frame(Source = ud$Target, Target = ud$Source, stringsAsFactors = FALSE))
  all <- all[!duplicated(all), ]
  unique(paste(all$Source, all$Target))
}
ud_one <- function(per) {
  sub <- e[e$period == per, ]
  sub <- sub[sub$Source != sub$Target & !is.na(sub$Source) & !is.na(sub$Target), ]
  key <- paste(sub$Source, sub$Target)
  sub <- sub[!duplicated(key), ]
  ud <- sub[sub$relationship_dir == "Undirected", ]
  all <- rbind(sub[, c("Source", "Target")],
               data.frame(Source = ud$Target, Target = ud$Source, stringsAsFactors = FALSE))
  all <- all[!duplicated(all), ]
  a <- ifelse(all$Source < all$Target, all$Source, all$Target)
  b <- ifelse(all$Source < all$Target, all$Target, all$Source)
  unique(data.frame(a = a, b = b, stringsAsFactors = FALSE))
}
per_row <- function(label, pers) {
  sub <- e[e$period %in% pers, ]
  u <- do.call(rbind, lapply(pers, ud_one))
  u <- unique(u)
  act <- unique(c(u$a, u$b))
  n <- length(act)
  arcs <- unique(unlist(lapply(pers, arcs_one)))
  data.frame(时期 = label, 记录数 = nrow(sub), 有向弧 = length(arcs),
             无向边数 = nrow(u), 节点数 = n,
             密度 = round(nrow(u) / (n * (n - 1) / 2), 4), stringsAsFactors = FALSE)
}
pt_all <- do.call(rbind, list(
  per_row("P1", "P1"), per_row("P2", "P2"), per_row("P3", "P3"),
  per_row("P4", "P4"), per_row("P3-4", c("P3", "P4"))))
# 表A3 只列三期划分（P1、P2、P3+P4 合并）；四期之分道数值见表A4 与下图
pt <- pt_all[pt_all$时期 %in% c("P1", "P2", "P3-4"), ]
wr9(pt, file.path(TBL, "tbl-dao-rob-period.csv"))
cat("\n[表A3] 三期划分：\n"); print(pt, row.names = FALSE)

dens <- function(p) pt_all$密度[pt_all$时期 == p]
cmp <- data.frame(划分 = c("四期", "三期"),
                  P1密度 = dens("P1"), P2密度 = dens("P2"),
                  P3密度 = c(dens("P3"), NA), P4密度 = c(dens("P4"), NA),
                  P3_4密度 = c(NA, dens("P3-4")), stringsAsFactors = FALSE)
wr9(cmp, file.path(TBL, "tbl-dao-rob-period-compare.csv"))
cat("\n[表A4] 三四期划分对照：\n"); print(cmp, row.names = FALSE)

# ---- 图A4 ----
FIG_A4 <- file.path(FIG, "figA4_period_sensitivity_v2.png")
png(FIG_A4, width = 1400, height = 1000, res = 200, family = "sans")
op <- par(mar = c(5, 5, 4, 2))
x4 <- 1:4
plot(NA, xlim = c(0.7, 4.3), ylim = c(0, 0.20), xlab = "", ylab = "密度（去重无向边 / 可能点对）",
     las = 1, main = "四期与三期划分密度对照", xaxt = "n")
axis(1, at = x4, labels = c("P1", "P2", "P3", "P4"))
d4 <- c(cmp$P1密度[1], cmp$P2密度[1], cmp$P3密度[1], cmp$P4密度[1])
d3 <- c(cmp$P1密度[2], cmp$P2密度[2], cmp$P3_4密度[2])
lines(x4, d4, type = "b", pch = 19, col = "#4a6fa5", lwd = 2)
lines(c(1, 2, 3.5), d3, type = "b", pch = 17, col = "#c0504d", lwd = 2, lty = 2)
text(x4, d4 + 0.008, sprintf("%.4f", d4), cex = 0.9, col = "#4a6fa5")
text(c(1, 2, 3.5), d3 - 0.012, sprintf("%.4f", d3), cex = 0.9, col = "#c0504d")
legend("topright", legend = c("四期划分（P1–P4）", "三期划分（P3+P4 合并）"),
       col = c("#4a6fa5", "#c0504d"), pch = c(19, 17), lty = c(1, 2), bty = "n")
par(op); dev.off()
cat("\n图已写：", FIG_A4, "\n")
})

# ============================================================
cat("\n=== 5.9 全流程结束：", format(Sys.time(), "%H:%M:%S"), " ===\n")
