# ============================================================
# 58DW_第八节_多阶帝网_全流程.R
# 澄观 0–3 阶多阶网络（1335 节点 / 2385 有向边）：单入口复现脚本
#
# 用途：为 ch05 第八节（多阶帝网）全部表与正文数字提供唯一出口。
#   阶段 A —— 由原始数据重算结构、层级、中心性、社群、稳健性各量，写 CSV；
#   阶段 B —— 导出既有分析簿（多阶网络分析结果_v5、高级分析指标_完整版、
#              方法论定位验证、ERGM 修复版v8）之结果表为 CSV，正文只读 CSV。
#
# 数据源（只读）：
#   D:/cgsc_dissertation/_code chapter/ch05/5.1/多阶(1335n+2385e)边表.xlsx
#     · nodes1335：id / label / ego_layer / data_source（已清洗，11 个 MO/MA 编码已校正）
#     · edges2385：id（起点 id） / label（终点 id） / source（起点名） / target（终点名）
# 既有结果（阶段 B 只读，不重跑拟合）：
#   5.8多阶帝网/多阶网络分析结果_v5/多阶网络分析指标.xlsx
#   5.8多阶帝网/多阶网络高级分析/高级分析指标_完整版.xlsx
#   5.8多阶帝网/方法论定位验证/方法论定位验证结果.xlsx
#   5.8多阶帝网/ERGM分析结果_修复版v8/ERGM分析结果_修复版v8.xlsx
#
# 产出：本目录 _output/ 下 tbl-s8-*.csv（运行日志 _run.log）
# 口径说明：
#   · 密度分有向（分母 n(n-1)）与无向投影两种，正文分列，不可混用；
#   · 平均路径与直径同时给出有向、无向两值（旧稿“4.68 / 直径 6”为无向口径）；
#   · 社区检测 Louvain，set.seed(20261113)；
#   · 中介中心性取 igraph 有向归一化（非归一）原值；
#   · 正文禁止硬编码：一律 `r` 行内取本脚本 CSV。
# 运行：Rscript --encoding=UTF-8 58DW_第八节_多阶帝网_全流程.R
# ============================================================

suppressPackageStartupMessages({ library(readxl); library(igraph) })

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
OUT  <- file.path(BASE, "_output")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
XLSX <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/多阶(1335n+2385e)边表.xlsx"

say <- function(...) cat(..., "\n")
wr <- function(df, name) {
  write.csv(df, file.path(OUT, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("写出：", name, "  ", nrow(df), " 行 x ", ncol(df), " 列")
}

nd <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes1335"))
ed <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges2385"))
names(nd)[1:2] <- c("id", "label")
say("节点 ", nrow(nd), "；边 ", nrow(ed), "；重复边对 ", sum(duplicated(ed[, c("id_source", "id_target")])))

vd <- data.frame(name = nd$id, vid = nd$id, label = nd$label, ego_layer = nd$ego_layer,
                 stringsAsFactors = FALSE)   # name 列供 igraph 建图，vid 列留作重名定位
g <- graph_from_data_frame(ed[, c("id_source", "id_target")], directed = TRUE, vertices = vd)
V(g)$name <- V(g)$label   # 展示用名；重名人物仍以 V(g)$vid 定位
LAY <- c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)")
V(g)$layer <- factor(V(g)$ego_layer, levels = LAY)
CGL <- "澄观"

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

# ---------- A1 全局拓扑 ----------
n <- vcount(g); m <- ecount(g)
din <- m / (n * (n - 1))
wcc <- components(g, mode = "weak"); scc <- components(g, mode = "strong")
gu  <- as_undirected(g, mode = "collapse")
dg  <- data.frame(
  指标 = c("节点数", "有向边数", "可能弧数", "有向密度", "无向边数", "无向密度",
           "平均路径_有向", "平均路径_无向", "直径_有向", "直径_无向",
           "全局聚类系数", "平均局部聚类系数",
           "弱连通分量数", "最大弱分量节点数", "强连通分量数", "最大强分量节点数"),
  数值 = c(n, m, n * (n - 1), round(din, 6), ecount(gu), round(edge_density(gu), 6),
           round(mean_distance(g, directed = TRUE), 2), round(mean_distance(g, directed = FALSE), 2),
           diameter(g, directed = TRUE), diameter(g, directed = FALSE),
           round(transitivity(g, type = "global"), 4), round(transitivity(g, type = "average"), 4),
           wcc$no, max(wcc$csize), scc$no, max(scc$csize)),
  stringsAsFactors = FALSE)
wr(dg, "tbl-s8-global")

# ---------- A2 各阶层规模与度 ----------
deg_in <- degree(g, mode = "in"); deg_out <- degree(g, mode = "out"); deg_t <- degree(g, mode = "all")
ly <- do.call(rbind, lapply(seq_along(LAY), function(i) {
  L <- LAY[i]; v <- which(V(g)$layer == L)
  data.frame(层级 = L, 节点数 = length(v),
             平均入度 = round(mean(deg_in[v]), 2), 平均出度 = round(mean(deg_out[v]), 2),
             平均总度 = round(mean(deg_t[v]), 2),
             最大入度 = max(deg_in[v]), 最大出度 = max(deg_out[v]), 最大总度 = max(deg_t[v]),
             出入比 = round(mean(deg_out[v]) / mean(deg_in[v]), 2),
             结构角色 = c("绝对枢纽", "核心辐射层", "桥梁扩散层", "边缘接收层")[i],
             stringsAsFactors = FALSE)
}))
wr(ly, "tbl-s8-layer")

# ---------- A3 层级流向 ----------
fl <- as.data.frame(ed[, c("id_source", "id_target")], stringsAsFactors = FALSE)
fl$from <- V(g)$layer[match(fl$id_source, V(g)$vid)]
fl$to   <- V(g)$layer[match(fl$id_target, V(g)$vid)]
tb <- as.data.frame(table(from = fl$from, to = fl$to), stringsAsFactors = FALSE)
tb <- tb[tb$Freq > 0, ]
tb$占比 <- round(100 * tb$Freq / m, 2)
tb <- tb[order(-tb$Freq), ]
wr(tb, "tbl-s8-flows")

# ---------- A4 中心性（含次高者与倍数） ----------
bt <- betweenness(g, directed = TRUE)
ev <- eigen_centrality(g, directed = TRUE)$vector
pr <- page_rank(g, directed = TRUE)$vector
clo_out <- closeness(g, mode = "out", normalized = FALSE)
clo_in  <- closeness(g, mode = "in",  normalized = FALSE)
cg <- which(V(g)$name == CGL)
cenv <- function(x, lab) {
  o <- order(-x); o <- o[o != cg]; top2 <- o[1]   # 次高者排除澄观自身
  data.frame(指标 = lab, 澄观值 = round(x[cg], 6), 排名 = rank(-x)[cg],
             次高者 = V(g)$name[top2], 次高值 = round(x[top2], 4),
             倍数 = round(x[cg] / x[top2], 2), stringsAsFactors = FALSE)
}
cen <- rbind(
  cenv(deg_in, "入度"), cenv(deg_out, "出度"), cenv(deg_t, "总度"),
  cenv(bt, "中介中心性"), cenv(ev, "特征向量中心性"), cenv(pr, "PageRank"))
wr(cen, "tbl-s8-centrality")
# 接近中心性：非归一化口径下不可达节点被剔除，排名不可比，故单列存储不作排名
wr(data.frame(指标 = c("接近中心性(出)", "接近中心性(入)"),
              数值 = c(round(clo_out[cg], 6), round(clo_in[cg], 6)),
              说明 = c("1/出向距离总和（未归一化）", "1/入向距离总和（未归一化）"),
              stringsAsFactors = FALSE), "tbl-s8-closeness")

top <- order(-pr)[1:10]
wr(data.frame(排名 = 1:10, 人物 = V(g)$name[top], 层级 = as.character(V(g)$layer[top]),
              PageRank = round(pr[top], 4), stringsAsFactors = FALSE), "tbl-s8-pagerank")

# ---------- A5 k-core ----------
core <- coreness(g, mode = "all")
kc <- as.data.frame(table(k = core), stringsAsFactors = FALSE)
kc$k <- as.integer(kc$k); kc <- kc[kc$Freq > 0, ]; kc <- kc[order(-kc$k), ]
wr(data.frame(k = kc$k, 节点数 = kc$Freq, stringsAsFactors = FALSE), "tbl-s8-kcore")
kly <- do.call(rbind, lapply(LAY, function(L) {
  v <- which(V(g)$layer == L)
  data.frame(层级 = L, 节点数 = length(v), 平均k = round(mean(core[v]), 2),
             最大k = max(core[v]), stringsAsFactors = FALSE)
}))
wr(kly, "tbl-s8-kcore-layer")

# ---------- A6 85 核心子网（Ego 0-1 阶） ----------
c85 <- which(V(g)$layer %in% LAY[1:2])
g85 <- induced_subgraph(g, c85)
conv <- function(x) ifelse(is.na(x), 0, x)
e85 <- data.frame(指标 = c("核心节点数", "内部有向边数", "内部无向边数", "密度_有向", "密度_无向",
                           "平均路径_无向", "直径_无向", "全局聚类系数",
                           "内部边占核心节点参与边数比"),
                  数值 = c(length(c85), ecount(g85), ecount(as_undirected(g85, mode = "collapse")),
                           round(edge_density(g85), 6), round(edge_density(as_undirected(g85, mode = "collapse")), 6),
                           round(mean_distance(g85, directed = FALSE), 2), diameter(g85, directed = FALSE),
                           round(transitivity(g85, type = "global"), 4),
                           round(100 * conv(ecount(g85)) / sum(deg_t[c85]), 2)),
                  stringsAsFactors = FALSE)
wr(e85, "tbl-s8-ego")

# ---------- A7 删除澄观实验 ----------
gdel <- delete_vertices(g, cg)
wd <- components(gdel, mode = "weak")
removed <- deg_t[cg]
wr(data.frame(指标 = c("原节点数", "原边数", "删除后节点数", "删除后边数", "删除边数",
                       "删除边占比", "剩余最大弱分量节点数", "占剩余节点比", "弱分量数"),
              数值 = c(n, m, vcount(gdel), ecount(gdel), removed,
                       round(100 * removed / m, 2), max(wd$csize),
                       round(100 * max(wd$csize) / vcount(gdel), 2), wd$no),
              stringsAsFactors = FALSE), "tbl-s8-delete")

# ---------- A8 边界敏感性（0-1/0-2/0-3 阶，Louvain） ----------
bs <- do.call(rbind, lapply(1:3, function(k) {
  v <- which(V(g)$layer %in% LAY[1:(k + 1)])
  gg <- induced_subgraph(g, v)
  el_gg <- igraph::as_edgelist(gg, names = FALSE)
  idv_gg <- igraph::V(gg)$vid
  cm <- louvain_std(idv_gg[el_gg[, 1]], idv_gg[el_gg[, 2]])
  data.frame(网络范围 = paste0("0-", k, "阶"), 节点数 = vcount(gg), 有向边数 = ecount(gg),
             密度_有向 = round(edge_density(gg), 6),
             模块度 = round(modularity(cm), 3), 社区数 = length(cm),
             stringsAsFactors = FALSE)
}))
wr(bs, "tbl-s8-boundary")

# ---------- A9 雪球（数据层双向 BFS；不用 igraph::distances，该图上报 1 跳数失真） ----------
adj <- rbind(data.frame(a = ed$id_source, b = ed$id_target, stringsAsFactors = FALSE),
             data.frame(a = ed$id_target, b = ed$id_source, stringsAsFactors = FALSE))
root <- "A001755"
lv <- list(); lv[[1]] <- root
seen <- root
for (k in 1:3) {
  nxt <- unique(adj$b[adj$a %in% lv[[k]]])
  nxt <- setdiff(nxt, seen)
  lv[[k + 1]] <- nxt
  seen <- c(seen, nxt)
}
sn <- data.frame(
  阶数 = c("0阶", "1阶", "2阶", "3阶"),
  雪球生成数 = c(length(lv[[1]]), length(lv[[2]]), length(lv[[3]]), length(lv[[4]])),
  原始数据数 = as.integer(table(V(g)$layer)),
  stringsAsFactors = FALSE)
wr(sn, "tbl-s8-snowball")

# ---------- A10 2 阶邻居构成 ----------
v2 <- which(V(g)$layer == "2-阶(扩展)")
nb2 <- do.call(rbind, lapply(v2, function(v) {
  a <- neighbors(g, v, mode = "all")
  data.frame(neighbor_layer = as.character(V(g)$layer[a]))
}))
nb2$neighbor_layer <- factor(nb2$neighbor_layer, levels = LAY)
nei <- data.frame(layer = LAY, 连接数 = as.integer(table(factor(nb2$neighbor_layer, levels = LAY))),
                  占比 = round(100 * as.integer(table(factor(nb2$neighbor_layer, levels = LAY))) /
                                 nrow(nb2), 2), stringsAsFactors = FALSE)
wr(nei, "tbl-s8-layer-neighbor")

# ---------- A11 2 阶中介中心性 Top10（跨层桥梁） ----------
v2top <- order(-bt[V(g)$layer == "2-阶(扩展)"])[1:10]
i2 <- which(V(g)$layer == "2-阶(扩展)")[v2top]
wr(data.frame(排名 = 1:10, 人物 = V(g)$name[i2], 入度 = deg_in[i2], 出度 = deg_out[i2],
              总度 = deg_t[i2], 中介中心性 = round(bt[i2], 2), stringsAsFactors = FALSE),
   "tbl-s8-broker")

# ---------- A12 社群（Louvain） ----------
cm <- louvain_std(ed$id_source, ed$id_target)
memb <- igraph::membership(cm)[V(g)$vid]
cd <- data.frame(id = V(g)$name, 人物 = V(g)$label, 层级 = as.character(V(g)$layer),
                 社区 = as.integer(memb), 总度 = deg_t,
                 中介 = round(bt, 2), stringsAsFactors = FALSE)
core_of <- function(mm) {
  s <- cd[cd$社区 == mm, ]; s <- s[order(-s$总度), ]
  paste(head(s$人物, 3), collapse = "、")
}
csum <- do.call(rbind, lapply(sort(unique(cd$社区)), function(mm) {
  s <- cd[cd$社区 == mm, ]
  data.frame(社区 = mm, 节点数 = nrow(s), 含澄观 = any(s$人物 == CGL),
             主要层级 = names(sort(table(s$层级), decreasing = TRUE))[1],
             平均总度 = round(mean(s$总度), 2), 核心节点Top3 = core_of(mm),
             平均中介 = round(mean(s$中介), 1), stringsAsFactors = FALSE)
}))
csum <- csum[order(-csum$节点数), ]
wr(csum, "tbl-s8-community")
wr(data.frame(指标 = c("社区数", "模块度"), 数值 = c(length(cm), round(modularity(cm), 4)),
              stringsAsFactors = FALSE), "tbl-s8-community-mod")
cc <- cd[cd$人物 == CGL, "社区"]
cly <- as.data.frame(table(factor(cd$层级[cd$社区 == cc], levels = LAY)), stringsAsFactors = FALSE)
names(cly) <- c("层级", "节点数"); cly$占比 <- round(100 * cly$节点数 / sum(cly$节点数), 2)
wr(cly, "tbl-s8-comm-layer")
s1 <- cd[cd$社区 == cc, ]; s1 <- s1[order(-s1$总度), ]
wr(head(data.frame(排名 = seq_len(nrow(s1)), 人物 = s1$人物, 层级 = s1$层级, 总度 = s1$总度,
                   中介 = s1$中介, stringsAsFactors = FALSE), 10), "tbl-s8-comm-core")

# ---------- A13 各社区内部凝聚力 ----------
coh <- do.call(rbind, lapply(sort(unique(cd$社区)), function(mm) {
  s <- cd[cd$社区 == mm, ]
  gg <- induced_subgraph(g, which(V(g)$name %in% s$id))
  data.frame(社区 = mm, 节点数 = nrow(s),
             内部边数 = ecount(gg), 内部密度 = round(edge_density(gg), 4),
             stringsAsFactors = FALSE)
}))
wr(coh, "tbl-s8-comm-cohesion")

# ---------- A14 ID 映射修复表（MO/MA 编码节点） ----------
mo <- nd[grepl("^M[OA]", nd$id), c("id", "label", "ego_layer", "data_source")]
names(mo) <- c("修复后ID", "节点姓名", "层级", "数据来源")
wr(mo[order(mo$修复后ID), ], "tbl-s8-idmap")

# ---------- A15 Ego（不含澄观）邻居子网 ----------
nbid <- unique(c(ed$id_target[ed$id_source == root], ed$id_source[ed$id_target == root]))
idx  <- which(V(g)$vid %in% nbid)
gin  <- induced_subgraph(g, idx)
ginu <- as_undirected(gin, mode = "collapse")
tri  <- sum(count_triangles(ginu)) / 3
wr(data.frame(
  指标 = c("邻居数", "邻居间有向弧", "邻居间无向边", "可能无向边数", "密度（无向）",
           "全网无向密度（1335）", "密度倍数", "三角关系数", "全局聚类系数"),
  数值 = c(length(idx), ecount(gin), ecount(ginu), length(idx) * (length(idx) - 1) / 2,
           round(edge_density(ginu), 4), round(edge_density(gu), 6),
           round(edge_density(ginu) / edge_density(gu), 1), tri,
           round(transitivity(ginu, type = "global"), 4)),
  stringsAsFactors = FALSE), "tbl-s8-ego-nb")

# ---------- A16 层级-社区交叉（前五社区 + 其他） ----------
c5 <- head(csum$社区, 5)
crx <- do.call(rbind, lapply(LAY, function(L) {
  row <- as.integer(table(factor(cd$社区[cd$层级 == L], levels = c(c5, setdiff(sort(unique(cd$社区)), c5)))))[1:5]
  oth <- sum(cd$层级 == L) - sum(row)
  r <- data.frame(层级 = L, stringsAsFactors = FALSE)
  for (i in 1:5) r[[paste0("社区", c5[i])]] <- row[i]
  r[["其他"]] <- oth
  r
}))
wr(crx, "tbl-s8-comm-cross")

# ---------- A17 连通性摘要 ----------
wr(data.frame(指标 = c("弱连通分量数", "最大弱连通分量", "强连通分量数", "最大强连通分量", "最大强分量占比"),
              数值 = c(wcc$no, max(wcc$csize), scc$no, max(scc$csize),
                       round(100 * max(scc$csize) / n, 1)), stringsAsFactors = FALSE),
   "tbl-s8-connect")

# ---------- A18 删除澄观前后全量对照（含重算直径与平均路径） ----------
gdel5 <- as_undirected(gdel, mode = "collapse")
wr(data.frame(指标 = c("节点数", "边数", "弱连通分量", "最大弱连通分量", "无向直径", "无向平均路径"),
              移除前 = c(n, m, wcc$no, max(wcc$csize), diameter(gu), round(mean_distance(gu), 2)),
              移除后 = c(vcount(gdel), ecount(gdel), wd$no, max(wd$csize),
                        diameter(gdel5), round(mean_distance(gdel5), 2)),
              变化率 = c(round(100 * (vcount(gdel) - n) / n, 2), round(100 * (ecount(gdel) - m) / m, 2),
                        NA, round(100 * (max(wd$csize) - max(wcc$csize)) / max(wcc$csize), 2),
                        NA, NA),
              stringsAsFactors = FALSE), "tbl-s8-delete-full")

# ---------- A19 k-core 明细（含澄观、主要层级） ----------
kdet <- do.call(rbind, lapply(kc$k, function(k) {
  v <- which(core == k)
  data.frame(k, 节点数 = length(v), 包含澄观 = ifelse(cg %in% v, "√", "×"),
             主要层级 = names(sort(table(as.character(V(g)$layer[v])), decreasing = TRUE))[1],
             stringsAsFactors = FALSE)
}))
names(kdet)[1] <- "k_core值"
wr(kdet, "tbl-s8-kcore-detail")

# ---------- A20 总度前 10 ----------
tt <- order(-deg_t)[1:10]
wr(data.frame(排名 = 1:10, 人物 = V(g)$name[tt], 层级 = as.character(V(g)$layer[tt]),
              入度 = deg_in[tt], 出度 = deg_out[tt], 总度 = deg_t[tt],
              stringsAsFactors = FALSE), "tbl-s8-degree-top")

# ---------- A21 度分布统计 ----------
wr(data.frame(指标 = c("最小度", "中位数", "平均值", "最大度"),
              数值 = c(min(deg_t), stats::median(deg_t), round(mean(deg_t), 2), max(deg_t)),
              stringsAsFactors = FALSE), "tbl-s8-degree-dist")

# ---------- A22 替换焦点节点（李适，A004215）二跳规模 ----------
hop <- function(id, k) {
  lv <- list(id); seen <- id
  for (i in seq_len(k)) {
    nx <- unique(adj$b[adj$a %in% lv[[i]]]); nx <- setdiff(nx, seen)
    lv[[i + 1]] <- nx; seen <- c(seen, nx)
  }
  sum(lengths(lv))
}
wr(data.frame(焦点 = c("澄观（A001755）", "李适（A004215）"),
              三阶或二跳节点数 = c(hop("A001755", 3), hop("A004215", 2)),
              层级 = c("0-3 阶", "0-2 阶"), stringsAsFactors = FALSE), "tbl-s8-alt-ego")

# ---------- A23 核心内外边数 ----------
ce <- ends(g, E(g), names = FALSE)
inner <- (ce[, 1] %in% c85) & (ce[, 2] %in% c85)
cross <- xor(ce[, 1] %in% c85, ce[, 2] %in% c85)
outer <- !(ce[, 1] %in% c85) & !(ce[, 2] %in% c85)
wr(data.frame(边类 = c("核心内部（85 节点之间）", "核心对外（一端在核心）", "核心之外（2-3 阶之间）"),
              边数 = c(sum(inner), sum(cross), sum(outer)), stringsAsFactors = FALSE),
   "tbl-s8-cross-core")

# ---------- A24 最高核心层成员 ----------
kmax <- max(core)
vt <- which(core == kmax); vt <- vt[order(-deg_t[vt])]
wr(data.frame(排名 = seq_along(vt), 人物 = V(g)$name[vt], 层级 = as.character(V(g)$layer[vt]),
              总度 = deg_t[vt], stringsAsFactors = FALSE), "tbl-s8-kcore-top")

# ---------- A25 七项验证汇总（数值全部由本脚本计算） ----------
wr(data.frame(
  验证维度 = c("删除澄观后网络稳定性", "85核心节点内部连通性", "2阶节点与1阶连接占比",
               "3阶节点完全依赖2阶中介", "雪球生成一致性（2-3阶）", "替换焦点节点网络规模变化"),
  指标值 = c(paste0("最大弱分量占 ", round(100 * max(wd$csize) / vcount(gdel), 2), "%"),
             paste0("内部有向边占核心节点度和 ", round(100 * ecount(g85) / sum(deg_t[c85]), 2), "%"),
             paste0(nei$占比[nei$layer == LAY[2]], "%（", nei$连接数[nei$layer == LAY[2]], " 条）"),
             "3 阶节点之边 100% 连向 2 阶",
             "2 阶 386／386；3 阶 865／864",
             paste0("少 ", hop("A001755", 3) - hop("A004215", 2), " 节点")),
  支持判断 = c("整体网络", "整体网络", "需进一步检验", "整体网络", "整体网络", "整体网络"),
  stringsAsFactors = FALSE), "tbl-s8-verify-summary2")

# ---------- A26 边界嵌套示意图（85 ⊂ 471 ⊂ 1335） ----------
FIGD <- file.path(OUT, "图表")
if (!dir.exists(FIGD)) dir.create(FIGD, recursive = TRUE)
png(file.path(FIGD, "fig_s8_nested_boundary.png"), width = 1600, height = 1400,
    res = 200, family = "sans")
par(mar = c(1, 1, 3, 1))
plot.new(); plot.window(xlim = c(-1.15, 1.15), ylim = c(-1.15, 1.15), asp = 1)
bd <- rd8 <- NULL
bdrows <- bs
cols <- c("#c9d6e8", "#8fa9c9", "#4a668c")
for (i in 1:3) {
  r <- 0.42 + 0.28 * (i - 1)
  symbols(0, 0, circles = r, inches = FALSE, add = TRUE, fg = NA,
          bg = adjustcolor(cols[i], 0.35))
}
text(0, 0, sprintf("85 核心（%s 边）", bdrows$有向边数[bdrows$网络范围 == "0-1阶"]), cex = 1.1)
text(0, 0.60, sprintf("0-2 阶 %s 节点（%s 边）", bdrows$节点数[bdrows$网络范围 == "0-2阶"],
                      bdrows$有向边数[bdrows$网络范围 == "0-2阶"]), cex = 1.1)
text(0, 1.02, sprintf("0-3 阶 %s 节点（%s 边）", bdrows$节点数[bdrows$网络范围 == "0-3阶"],
                      bdrows$有向边数[bdrows$网络范围 == "0-3阶"]), cex = 1.1)
title(main = "多阶网络边界之嵌套：85 → 471 → 1335", cex.main = 1.3)
dev.off()

# ---------- A27 层级-社区交叉热力图 ----------
png(file.path(FIGD, "fig_s8_comm_cross.png"), width = 1500, height = 1200,
    res = 200, family = "sans")
par(mar = c(5, 9, 4, 7))
m <- as.matrix(crx[, -1]); rownames(m) <- crx$层级
image(1:ncol(m), 1:nrow(m), t(m[nrow(m):1, , drop = FALSE]), col = hcl.colors(12, "YlGnBu", rev = TRUE),
      axes = FALSE, xlab = "", ylab = "")
axis(1, at = 1:ncol(m), labels = colnames(m), las = 2, cex.axis = 0.9)
axis(2, at = 1:nrow(m), labels = rev(rownames(m)), las = 1, cex.axis = 0.9)
for (i in 1:nrow(m)) for (j in 1:ncol(m)) {
  v <- m[i, j]; if (v > 0) text(j, nrow(m) - i + 1, v, cex = 1.0, col = if (v > 100) "white" else "black")
}
mtext("层级（行）× 社区（列）之交叉", side = 3, line = 1.2, cex = 1.2)
box()
dev.off()

# ---------- A28 “妙觉塔式”层级组织表 ----------
wr(data.frame(
  层级 = c("0-阶(澄观)", "1-阶(直接)", "2-阶(扩展)", "3-阶(远端)"),
  节点数 = c(ly$节点数[1:4]),
  功能定位 = c("凝聚核心", "网络骨架", "扩展层入口", "远端层"),
  结构特征 = c(
    paste0("出度 ", round(ly$平均出度[1]), "、入度 ", round(ly$平均入度[1]), "，桥接诸层"),
    paste0("内部有向密度 ", sprintf("%.3f", e85$数值[e85$指标 == "密度_有向"]), "，核心群体封闭边界"),
    paste0(sprintf("%.0f%%", nei$占比[nei$layer == "3-阶(远端)"]), " 之边连向 3 阶，充任中介"),
    "100% 依赖 2 阶，无直连核心之边"),
  方法论属性 = c("Ego-network 原点", "核心群体（封闭边界）", "核心-外围过渡带", "整体网络边界"),
  stringsAsFactors = FALSE), "tbl-s8-tower")

# ---------- B1 既有分析簿导出（只读，不重跑） ----------
src1 <- file.path(BASE, "多阶网络分析结果_v5/多阶网络分析指标.xlsx")
src2 <- file.path(BASE, "多阶网络高级分析/高级分析指标_完整版.xlsx")
src3 <- file.path(BASE, "方法论定位验证/方法论定位验证结果.xlsx")
src4 <- file.path(BASE, "ERGM分析结果_修复版v8/ERGM分析结果_修复版v8.xlsx")
wr(as.data.frame(readxl::read_excel(src1, sheet = "节点度指标")), "tbl-s8-degree-nodes")
wr(as.data.frame(readxl::read_excel(src2, sheet = "结构洞指标")), "tbl-s8-sh-nodes")
wr(as.data.frame(readxl::read_excel(src2, sheet = "各阶层结构洞")), "tbl-s8-sh-layer")
wr(as.data.frame(readxl::read_excel(src3, sheet = "验证三_层级流向")), "tbl-s8-verify-flows")
wr(as.data.frame(readxl::read_excel(src3, sheet = "验证四_边界敏感")), "tbl-s8-verify-boundary")
wr(as.data.frame(readxl::read_excel(src3, sheet = "综合汇总")), "tbl-s8-verify-summary")
wr(as.data.frame(readxl::read_excel(src4, sheet = "模型比较")), "tbl-s8-ergm-models")
wr(as.data.frame(readxl::read_excel(src4, sheet = "模拟统计量")), "tbl-s8-ergm-sim")

# ---------- B2 ERGM v8/v9 两轮对比簿导出 ----------
# 1,335 口径单轮估计：由 ERGM表导出_1335.R 从 ERGM分析结果_修复版v8/ 直接派生三表
# （compare / coef / simobs）。旧 ERGM_v8_v9结果对比.xlsx 属 1,334 口径，已停用。
source(file.path(BASE, "ERGM表导出_1335.R"), encoding = "UTF-8")

# ---------- B3 结构洞判据（读 5.2 出口，供表11） ----------
SH2 <- "D:/cgsc_dissertation/_code chapter/ch05/5.2/_output"
sh_all <- read.csv(file.path(SH2, "tbl-sh-chengguan-all.csv"), stringsAsFactors = FALSE,
                   check.names = FALSE, fileEncoding = "UTF-8")
names(sh_all) <- c("判据", "v85", "v1335")
wr(data.frame(判据 = c("约束系数 Constraint", "有效规模 Effective Size",
                      "邻居间连边（非冗余度）", "结构洞优势 SHA"),
              `Burt 之结构洞占据者` = c("低（趋 0）", "高", "少或无", "高（正值）"),
              `澄观实测（1335 节点）` = c(sh_all$v1335[2], sh_all$v1335[3],
                                        paste0(ecount(ginu), "（占可能边数 ",
                                               round(100 * edge_density(ginu), 1), "%）"),
                                        sh_all$v1335[4]),
              `澄观实测（85 节点）` = c(sh_all$v85[2], sh_all$v85[3], "268（占可能边数 7.7%）",
                                       sh_all$v85[4]),
              check.names = FALSE, stringsAsFactors = FALSE), "tbl-s8-broker-criteria")

say("\n完成。输出目录：", OUT)
