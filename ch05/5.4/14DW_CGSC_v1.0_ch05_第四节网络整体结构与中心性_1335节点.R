# =====================================================================
# 14DW_CGSC_v1.0_ch05_第四节网络整体结构与中心性_1335节点.R
#   目的：1,338 节点旧版数据既不存在，第四节“网络整体结构”“ego 层级”
#         “中心性排名”全部改由 1335 节点/2383 记录实测得出。
#   输入：多阶(1335n+2385e)边表.xlsx
#   输出：_output/output_第四节实测/ 与 D:/cgsc_dissertation/_code chapter/ch05/5.2/_output/tbl-ch04-*.csv
# =====================================================================

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.4"
XL   <- file.path(BASE, "多阶(1335n+2385e)边表.xlsx")
OUT  <- file.path(BASE, "_output/output_第四节实测")
TBL  <- file.path(BASE, "_output")
dir.create(OUT, showWarnings = FALSE); dir.create(TBL, showWarnings = FALSE)

sink(file.path(OUT, "运行日志.txt"), split = TRUE)
say <- function(...) cat(..., "\n", sep = "")
suppressPackageStartupMessages(library(igraph))

say("=== 14DW 第四节网络整体结构（1335 节点）===")

nd <- as.data.frame(readxl::read_excel(XL, sheet = "nodes1335"))
ed <- as.data.frame(readxl::read_excel(XL, sheet = "edges2385"))
nd$code <- trimws(as.character(nd$id)); nd$nam <- trimws(as.character(nd$label))
say("列名：节点 id（编码）/ label（姓名）；边 id_source / id_target / source / target")

s <- trimws(as.character(ed$id_source)); t <- trimws(as.character(ed$id_target))
gd <- igraph::simplify(igraph::graph_from_data_frame(data.frame(s = s, t = t), directed = TRUE))
dd <- data.frame(a = pmin(s, t), b = pmax(s, t), stringsAsFactors = FALSE)
dd <- dd[dd$a != dd$b, ]; dd <- dd[!duplicated(dd), ]
gu <- igraph::simplify(igraph::graph_from_data_frame(dd, directed = FALSE))
say("有向：节点 ", vcount(gd), "；弧 ", ecount(gd),
    "｜无向：边 ", ecount(gu), "；连通分量 ", igraph::components(gu)$no)

cg <- nd$code[grepl("澄观", nd$nam)][1]

# ---------- 整体指标 ----------
d_all <- igraph::distances(gu)              # 最短路（无向、无权）
diam  <- max(d_all[is.finite(d_all)])
apl   <- mean(d_all[upper.tri(d_all)])
clu   <- igraph::transitivity(gu, type = "global")
rec   <- igraph::reciprocity(gd)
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
lv    <- louvain_std(s, t)
mod   <- igraph::modularity(lv)
set.seed(20261113)
k     <- length(lv)

gl <- data.frame(
  指标 = c("节点数", "有向弧数", "无向边数", "密度（无向）", "直径",
           "平均路径长度", "全局聚类系数", "互惠率", "社区数量", "模块度"),
  数值 = c(vcount(gu), ecount(gd), ecount(gu),
           sprintf("%.5f", igraph::edge_density(gu)), diam,
           sprintf("%.4f", apl), sprintf("%.4f", clu),
           sprintf("%.4f", rec), k, sprintf("%.4f", mod)),
  stringsAsFactors = FALSE)
print(gl)

# ---------- ego 层级 ----------
lay <- setNames(as.character(nd$ego_layer), nd$code)
din <- igraph::degree(gd, mode = "in"); dout <- igraph::degree(gd, mode = "out")
tot <- din + dout
lvt <- do.call(rbind, lapply(c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)"), function(x) {
  v <- names(lay)[lay == x]; v <- v[v %in% V(gd)$name]
  data.frame(层级 = x, 节点数 = length(v),
             占比 = sprintf("%.2f%%", 100 * length(v) / vcount(gd)),
             平均总度 = sprintf("%.2f", mean(tot[v])),
             平均入度 = sprintf("%.2f", mean(din[v])),
             平均出度 = sprintf("%.2f", mean(dout[v])),
             stringsAsFactors = FALSE)
}))
print(lvt)

# ---------- 中心性排名 ----------
deg_u <- igraph::degree(gu)
bet   <- igraph::betweenness(gd, directed = TRUE)
clo   <- igraph::closeness(gu, normalized = TRUE)
eig   <- igraph::eigen_centrality(gu)$vector
rk <- function(x, v) rank(-x, ties.method = "min")[[v]]
# 有向图（gd）与无向图（gu）顶点顺序不同，一律按名称取值
names(deg_u) <- V(gu)$name; names(clo) <- V(gu)$name; names(eig) <- V(gu)$name
names(bet)   <- V(gd)$name
cd <- data.frame(
  指标 = c("度中心性（无向 Degree）", "中介中心性（有向 Betweenness）",
           "接近中心性（Closeness，归一）", "特征向量中心性（Eigenvector）"),
  澄观数值 = c(sprintf("%.0f", deg_u[[cg]]), sprintf("%.2f", bet[[cg]]),
               sprintf("%.4f", clo[[cg]]), sprintf("%.4f", eig[[cg]])),
  全网排名 = c(rk(deg_u, cg), rk(bet, cg), rk(clo, cg), rk(eig, cg)),
  参与排名节点数 = vcount(gu),
  stringsAsFactors = FALSE)
print(cd)

say("\n澄观：Degree ", deg_u[[cg]], "；Betweenness ", round(bet[[cg]], 2),
    "；Closeness ", round(clo[[cg]], 4), "；Eigenvector ", round(eig[[cg]], 4))
say("中介中心性最高者：", nd$nam[match(names(bet)[which.max(bet)], nd$code)],
    "（", round(max(bet), 2), "，归一 ",
    round(max(bet) / ((vcount(gd) - 1) * (vcount(gd) - 2)), 4), "）；澄观居第 ",
    rank(-bet, ties.method = "min")[[cg]], " 位")

# 社区规模
sz <- igraph::sizes(lv); mb <- igraph::membership(lv)
say("\n社区规模：", paste(sz, collapse = "／"), "；澄观所在社区 ",
    mb[[cg]], "（", sz[mb[[cg]]], " 人）")

# ---------- 导出 ----------
write.csv(gl,  file.path(TBL, "tbl-ch04-network-global.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(lvt, file.path(TBL, "tbl-ch04-ego-layer.csv"),      row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cd,  file.path(TBL, "tbl-ch04-centrality-rank.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(data.frame(社区 = seq_len(k), 规模 = igraph::sizes(lv)),
          file.path(OUT, "社区规模_1335节点.csv"), row.names = FALSE, fileEncoding = "UTF-8")



# ---------- 七项中心性：描述统计与澄观排名 ----------
bet_n <- bet / ((vcount(gd) - 1) * (vcount(gd) - 2))   # 有向图归一：1/((n-1)(n-2))
pr    <- igraph::page_rank(gd)$vector
# 有向图与无向图之顶点顺序不同，一律先按名对齐，再按名取澄观之值
names(dout) <- V(gd)$name; names(din) <- V(gd)$name; names(tot) <- V(gd)$name
names(bet) <- V(gd)$name; names(bet_n) <- V(gd)$name; names(pr) <- V(gd)$name
names(deg_u) <- V(gu)$name; names(clo) <- V(gu)$name; names(eig) <- V(gu)$name
met <- data.frame(
  指标 = c("出度", "入度", "总度", "中介中心性", "接近中心性", "特征向量中心性", "PageRank"),
  最小值 = c(sprintf("%.0f", min(dout)), sprintf("%.0f", min(din)), sprintf("%.0f", min(tot)),
            sprintf("%.4f", min(bet_n)), sprintf("%.3f", min(clo)),
            sprintf("%.3f", min(eig)), sprintf("%.4f", min(pr))),
  最大值 = c(sprintf("%.0f", max(dout)), sprintf("%.0f", max(din)), sprintf("%.0f", max(tot)),
            sprintf("%.4f", max(bet_n)), sprintf("%.3f", max(clo)),
            sprintf("%.3f", max(eig)), sprintf("%.4f", max(pr))),
  均值 = c(sprintf("%.2f", mean(dout)), sprintf("%.2f", mean(din)), sprintf("%.2f", mean(tot)),
          sprintf("%.4f", mean(bet_n)), sprintf("%.3f", mean(clo)),
          sprintf("%.4f", mean(eig)), sprintf("%.4f", mean(pr))),
  中位数 = c(sprintf("%.0f", median(dout)), sprintf("%.0f", median(din)), sprintf("%.0f", median(tot)),
           sprintf("%.4f", median(bet_n)), sprintf("%.3f", median(clo)),
           sprintf("%.3f", median(eig)), sprintf("%.4f", median(pr))),
  标准差 = c(sprintf("%.2f", sd(dout)), sprintf("%.2f", sd(din)), sprintf("%.2f", sd(tot)),
           sprintf("%.4f", sd(bet_n)), sprintf("%.3f", sd(clo)),
           sprintf("%.4f", sd(eig)), sprintf("%.4f", sd(pr))),
  stringsAsFactors = FALSE)
print(met)

# 澄观七项：数值与排名（含并列处理）
val <- c(dout[[cg]], din[[cg]], tot[[cg]], bet_n[[cg]], clo[[cg]], eig[[cg]], pr[[cg]])
allv <- list(dout, din, tot, bet_n, clo, eig, pr)
rk7 <- sapply(seq_along(allv), function(k) rank(-allv[[k]], ties.method = "min")[[cg]])
mx  <- sapply(allv, max)
top <- sapply(seq_along(allv), function(k)
  nd$nam[match(names(allv[[k]])[which.max(allv[[k]])], nd$code)])
c7 <- data.frame(
  中心性指标 = c("出度", "入度", "总度", "中介中心性", "接近中心性", "特征向量中心性", "PageRank"),
  澄观数值 = c(sprintf("%.0f", val[1]), sprintf("%.0f", val[2]), sprintf("%.0f", val[3]),
             sprintf("%.4f", val[4]), sprintf("%.3f", val[5]),
             sprintf("%.3f", val[6]), sprintf("%.4f", val[7])),
  排名 = as.integer(rk7),
  全网最高值 = c(sprintf("%.0f", mx[1]), sprintf("%.0f", mx[2]), sprintf("%.0f", mx[3]),
             sprintf("%.4f", mx[4]), sprintf("%.3f", mx[5]),
             sprintf("%.3f", mx[6]), sprintf("%.4f", mx[7])),
  最高者 = top,
  stringsAsFactors = FALSE)
print(c7)

write.csv(met, file.path(TBL, "tbl-ch04-centrality-desc.csv"),    row.names = FALSE, fileEncoding = "UTF-8")
write.csv(c7,  file.path(TBL, "tbl-ch04-chengguan-centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")


# ---------- 各层级中心性均值 ----------
lc <- do.call(rbind, lapply(c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)"), function(x) {
  v <- names(lay)[lay == x]; v <- v[v %in% names(bet_n)]
  data.frame(层级 = x, 节点数 = length(v),
             平均出度 = sprintf("%.2f", mean(dout[v])),
             平均入度 = sprintf("%.2f", mean(din[v])),
             平均总度 = sprintf("%.2f", mean(tot[v])),
             平均中介中心性 = sprintf("%.4f", mean(bet_n[v])),
             平均接近中心性 = sprintf("%.3f", mean(clo[v])),
             平均特征向量中心性 = sprintf("%.4f", mean(eig[v])),
             stringsAsFactors = FALSE)
}))
print(lc)
write.csv(lc, file.path(TBL, "tbl-ch04-layer-centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 身份构成（1335 表无身份字段，身份只能由 85 节点属性表统计） ----------
nd85 <- as.data.frame(readxl::read_excel(file.path(BASE, "nodes85+edges(p1-p4).xlsx"),
                                         sheet = "nodes_total"))
e746 <- as.data.frame(readxl::read_excel(file.path(BASE, "nodes85+edges(p1-p4).xlsx"),
                                         sheet = "edges_746"))
id85  <- setNames(nd85$身份, trimws(nd85$Label))
lab85 <- setNames(nd85$Label, trimws(nd85$id))
# 按「编码」的身份映射（双键：id_CB_HSNA 优先，MO/MA 次之）。
# 姓名映射仅适用于 85 簿内部（皇帝名作“德宗适”，取末字比配）；一旦用于 1,335 表，
# 同名或同末字者即被误判（实测皇帝虚高至 17 人），故凡 1,335 口径一律用编码。
id85cb <- setNames(nd85$身份, trimws(nd85$id_CB_HSNA))
id85id <- setNames(nd85$身份, trimws(nd85$id))
cg85  <- trimws(nd85$id[nd85$Label == "澄观"][1])
names1335 <- unique(nd$nam)
id_of <- function(nm) {                      # 1335 姓名 -> 85 身份
  if (!is.na(match(nm, names(id85)))) return(id85[[nm]])
  suf <- sub("^.*宗", "", names(id85))       # 85 皇帝名作“德宗适”，取“适”
  hit <- names(id85)[endsWith(nm, suf)]
  if (length(hit)) return(id85[[hit[1]]])
  NA_character_
}
g85 <- igraph::simplify(igraph::graph_from_data_frame(
  data.frame(a = pmin(trimws(e746$source), trimws(e746$target)),
             b = pmax(trimws(e746$source), trimws(e746$target))), directed = FALSE))
nb85 <- igraph::neighbors(g85, cg85)$name
nb85 <- nb85[nb85 != cg85]
say("85 图澄观无向度 ", igraph::degree(g85)[[cg85]], "；邻居 ", length(nb85), " 人")

ord <- c("僧人", "官员", "皇帝")
cnt <- function(ids) as.integer(sapply(ord, function(x) sum(id85[ids] == x, na.rm = TRUE)))
n_all <- cnt(names(id85)); n_l1 <- cnt(unname(lab85[nb85]))
idt <- data.frame(身份 = ord, 全体85节点 = n_all, `1-阶84人` = n_l1,
                  stringsAsFactors = FALSE, check.names = FALSE)
idt$占比_全体 <- sprintf("%.2f%%", 100 * n_all / sum(n_all))
idt$占比_1阶   <- sprintf("%.2f%%", 100 * n_l1 / sum(n_l1))
print(idt)
write.csv(idt, file.path(TBL, "tbl-ch04-identity-dist.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 社区结构：核心人物、澄观社区、跨社区桥接 ----------
mb <- igraph::membership(lv); sz <- igraph::sizes(lv)
topc <- order(-sz)[1:10]
core <- do.call(rbind, lapply(topc, function(k) {
  v <- names(mb)[mb == k]
  w <- v[which.max(tot[v])]
  data.frame(社区 = k, 规模 = sz[k], 核心人物 = nd$nam[match(w, nd$code)],
             核心总度 = as.integer(tot[w]), stringsAsFactors = FALSE)
}))
core$身份 <- sapply(core$核心人物, id_of); core$身份[is.na(core$身份)] <- "—"
print(core)

# 跨社区桥接：邻居所覆盖的不同社区数
nb_all <- lapply(V(gu)$name, function(v) igraph::neighbors(gu, v)$name)
brid <- sapply(seq_along(nb_all), function(i) length(unique(mb[nb_all[[i]]])))
names(brid) <- V(gu)$name
o <- order(-brid, -tot)[1:10]
br <- data.frame(排名 = 1:10, 节点 = nd$nam[match(names(brid)[o], nd$code)],
                 连接社区数 = as.integer(brid[o]),
                 总度 = as.integer(tot[names(brid)[o]]), stringsAsFactors = FALSE)
br$身份 <- sapply(br$节点, id_of); br$身份[is.na(br$身份)] <- "—"
print(br)
say("澄观连接社区数：", brid[[cg]], " / ", length(sz), "；所在社区 ", mb[[cg]],
    "（", sz[mb[[cg]]], " 人）")

# 澄观社区身份构成（仅 85 表可核对者）
v <- names(mb)[mb == mb[[cg]]]
lab <- unname(nd$nam[match(v, nd$code)])
ids <- sapply(lab, id_of, USE.NAMES = FALSE)
ok  <- !is.na(ids)
ord2 <- c("僧人", "官员", "皇帝")
n_c <- as.integer(sapply(ord2, function(x) sum(ids[ok] == x)))
cc <- data.frame(身份 = ord2, 人数 = n_c,
                 占比 = sprintf("%.2f%%", 100 * n_c / sum(n_c)),
                 可核对人数 = sum(ok), stringsAsFactors = FALSE)
print(cc)

write.csv(core, file.path(TBL, "tbl-community-core.csv"),       row.names = FALSE, fileEncoding = "UTF-8")
write.csv(br,   file.path(TBL, "tbl-ch04-bridge-top10.csv"),    row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cc,   file.path(TBL, "tbl-cheng-community.csv"),      row.names = FALSE, fileEncoding = "UTF-8")

# 社区规模图
png(file.path(OUT, "fig_ch04_community_size_v2.png"), width = 1500, height = 950, res = 200)
par(mar = c(4.5, 4.2, 2.2, 1))
bp <- barplot(as.integer(sz), names.arg = seq_along(sz), col = "#7FA6C9", border = NA,
              xlab = "社区编号", ylab = "节点数", las = 1, cex.names = 0.6)
mtext(paste0("Louvain 社区规模（1,335 节点，", k, " 社区，模块度 ", sprintf("%.4f", mod), "）"),
      side = 3, line = 0.4, cex = 0.9)
dev.off()

# 澄观所在社区的层级构成
lay3 <- lay[names(mb)[mb == mb[[cg]]]]
tt <- as.data.frame(table(ego_layer = lay3), stringsAsFactors = FALSE)
print(tt)
write.csv(tt, file.path(OUT, "澄观社区层级构成.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 层级分布图
png(file.path(OUT, "fig_ch04_layer_v2.png"), width = 1500, height = 950, res = 200)
par(mar = c(4.5, 4.5, 2.2, 1))
bp2 <- barplot(lvt$节点数, names.arg = lvt$层级, col = c("#B3423B", "#7FA6C9", "#C9A227", "#8FAE7C"),
               border = NA, ylab = "节点数", las = 1)
text(bp2, lvt$节点数, labels = paste0(lvt$节点数, "\n(", lvt$占比, ")"), pos = 3, cex = 0.75)
mtext("ego-layer 层级分布（1,335 节点）", side = 3, line = 0.4, cex = 0.9)
dev.off()

# ---------- 澄观按对应方身份的连接分布（1,335 节点） ----------
inc <- igraph::incident_edges(gd, cg, mode = "all")[[1]]
ends <- igraph::ends(gd, inc)
other <- ifelse(ends[, 1] == cg, ends[, 2], ends[, 1])
iab <- ifelse(!is.na(id85cb[other]), id85cb[other], id85id[other])
iab[is.na(iab)] <- "未核对"
tb <- as.data.frame(table(身份 = iab), stringsAsFactors = FALSE)
names(tb)[2] <- "连接数"
tb$占比 <- sprintf("%.2f%%", 100 * tb$连接数 / sum(tb$连接数))
tb$对接节点数 <- as.integer(sapply(tb$身份, function(x) length(unique(other[iab == x]))))
print(tb)
write.csv(tb, file.path(TBL, "tbl-ch04-cheng-connections.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 各身份中心性（1,335 节点有向图；与全章唯一口径一致） ----------
# 说明：本节其余指标均取自 1,335 节点／2,385 条有向边；身份表原按 85 簿 746 记录另跑，
#       同一澄观出现 64／77／141（85 簿）与 65／77／142（1,335 图）两组数，今统一到 1,335 图。
#       身份仍只能由 85 节点属性表提供（1,335 表无身份字段），故分母为该图中有身份者。
n_g <- igraph::vcount(gd)
din_g <- igraph::degree(gd, mode = "in"); dout_g <- igraph::degree(gd, mode = "out")
tot_g <- din_g + dout_g
bet_g <- igraph::betweenness(gd, directed = TRUE, normalized = FALSE) / ((n_g - 1) * (n_g - 2))
# 身份按「编码」而非姓名映射：1,335 表中姓名重名甚多（如“李适”式后缀），
# 姓名匹配会把非皇帝误判为皇帝（实测虚高至 17 人）；改以 85 簿 id_CB_HSNA / id 双键对映，
# 84 人恰可全部对上（官 30／僧 46／皇 9），无一冲突。
a_g <- ifelse(!is.na(id85cb[V(gd)$name]), id85cb[V(gd)$name], id85id[V(gd)$name])
a_g[is.na(a_g)] <- "未核对"
a_g[V(gd)$name == cg] <- "澄观"
ord3 <- c("澄观", "皇帝", "官员", "僧人")
idt2 <- do.call(rbind, lapply(ord3, function(x) {
  v <- V(gd)$name[a_g == x]
  data.frame(身份 = x, 节点数 = length(v),
             平均出度 = sprintf("%.2f", mean(dout_g[v])),
             平均入度 = sprintf("%.2f", mean(din_g[v])),
             平均总度 = sprintf("%.2f", mean(tot_g[v])),
             平均中介中心性 = sprintf("%.4f", mean(bet_g[v])),
             最大总度 = as.integer(max(tot_g[v])), stringsAsFactors = FALSE)
}))
say("身份中心性口径：1,335 节点图；可核对身份节点数 ", sum(a_g != "未核对"))
print(idt2)
write.csv(idt2, file.path(TBL, "tbl-ch04-identity-centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# 身份构成图（85 节点口径）
png(file.path(OUT, "fig_ch04_identity_v2.png"), width = 1500, height = 950, res = 200)
par(mar = c(4.5, 4.5, 2.2, 1))
m <- rbind(idt$全体85节点, idt$`1-阶84人`)
colnames(m) <- idt$身份
bp3 <- barplot(m, beside = TRUE, col = c("#7FA6C9", "#C9A227"), border = NA,
               ylab = "节点数", las = 1, ylim = c(0, max(m) * 1.25))
legend("topright", legend = c("全体 85 节点", "澄观 1-阶 84 人"),
       fill = c("#7FA6C9", "#C9A227"), bty = "n", cex = 0.9)
text(bp3, m, labels = m, pos = 3, cex = 0.75)
mtext("身份构成（85 节点属性表口径）", side = 3, line = 0.4, cex = 0.9)
dev.off()

say("\n输出：", OUT, "；", TBL)
sink()
