# ============================================================================
# ch04 第九节　澄观著作-人际复合网络：节点边表清洗与指标重算
#
# 源数据：D:/000Ge-data/01著作节点.xlsx（125 节点：Id、Label）
#         D:/000Ge-data/02著作边.xlsx（253 条记录：Source、Target、Relation…，每对端点一条）
# 做法：去自环、按无向去重（A—B 与 B—A 视为一条），以 igraph 重算全网指标。
#       三层圈层（僧团／朝堂／后世）之归属，源表无此字段，故本节不重算分层，
#       只重算全网；分层之数仍出既有表5，另见日志。
# 输出：上两级 ch04 之 _input（清洗后节点边表）、_output（指标与核对）；图在本目录。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(readxl); library(igraph)
})
windowsFonts(simsun = windowsFont("SimSun"))

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
IN  <- file.path(dirname(SCRIPT_DIR), "_input")
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
if (!dir.exists(IN))  dir.create(IN,  recursive = TRUE)
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

SRC <- "D:/000Ge-data"
node0 <- read_excel(file.path(SRC, "01著作节点.xlsx"))
edge0 <- read_excel(file.path(SRC, "02著作边.xlsx"))

# ── 节点：去空 Id、去重
node0$Id <- trimws(as.character(node0$Id))
node0$Label <- trimws(as.character(node0$Label))
nodes <- node0[!is.na(node0$Id) & node0$Id != "", c("Id", "Label")]
nodes <- nodes[!duplicated(nodes$Id), ]
nodes$前缀 <- substr(nodes$Id, 1, 1)
rownames(nodes) <- NULL
write.csv(nodes, file.path(IN, "tbl-4-9-nodes.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 边：去自环、无向去重
e <- data.frame(
  from = trimws(as.character(edge0$Source)),
  to   = trimws(as.character(edge0$Target)),
  rel  = as.character(edge0$Relation),
  check.names = FALSE
)
e <- e[!is.na(e$from) & !is.na(e$to) & e$from != "" & e$to != "", ]
n_raw <- nrow(e)
e$self <- e$from == e$to
n_self <- sum(e$self)
e <- e[!e$self, ]

e$m1 <- ifelse(e$from < e$to, e$from, e$to)
e$m2 <- ifelse(e$from < e$to, e$to, e$from)
u <- unique(e[, c("m1", "m2")])
edges <- data.frame(Source = u$m1, Target = u$m2, stringsAsFactors = FALSE)
# 每对端点之关系条目数，备查
agg <- aggregate(list(关系数 = rep(1, nrow(e))), by = list(m1 = e$m1, m2 = e$m2), FUN = sum)
edges$关系条目 <- agg$关系数[match(paste(edges$Source, edges$Target),
                                  paste(agg$m1, agg$m2))]
write.csv(edges, file.path(IN, "tbl-4-9-edges.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 建网
g <- graph_from_data_frame(edges[, c("Source", "Target")], directed = FALSE,
                           vertices = nodes)
g <- simplify(g, edge.attr.comb = "ignore")

deg <- degree(g)
bet <- betweenness(g, normalized = TRUE)
clo <- closeness(g, normalized = TRUE)
pr  <- page_rank(g, directed = FALSE)$vector
hs  <- hub_score(g)$vector
au  <- authority_score(g)$vector
tr  <- transitivity(g, type = "local")
tr[is.nan(tr)] <- NA

comps <- components(g)
largest <- which.max(comps$csize)
sub <- induced_subgraph(g, which(comps$membership == largest))

nm <- data.frame(
  Id = nodes$Id, Label = nodes$Label, 前缀 = nodes$前缀,
  度 = as.integer(deg), 中介中心 = round(bet, 6), 接近中心 = round(clo, 5),
  PageRank = round(pr, 6), Hub = round(hs, 5), 权威值 = round(au, 5),
  聚类系数 = round(tr, 4),
  check.names = FALSE
)
nm <- nm[order(-nm$度), ]
write.csv(nm, file.path(OUT, "tbl-4-9-node-metrics.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 全网指标
set.seed(20261117)
lv <- cluster_louvain(g)
net <- data.frame(
  指标 = c("节点数", "边数（无向去重后）", "原始记录", "自环删除", "平均度",
           "网络密度", "平均聚类系数", "组件数", "最大组件节点", "最大组件平均路径",
           "最大组件直径", "Louvain 社区数", "模块度"),
  值 = c(vcount(g), ecount(g), n_raw, n_self,
         sprintf("%.2f", mean(deg)), sprintf("%.4f", edge_density(g)),
         sprintf("%.4f", transitivity(g, type = "average")),
         length(comps$csize), vcount(sub),
         sprintf("%.2f", mean_distance(sub)), diameter(sub),
         length(unique(membership(lv))), sprintf("%.4f", modularity(lv))),
  check.names = FALSE
)
write.csv(net, file.path(OUT, "tbl-4-9-netstats.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 核对日志
chk <- c(
  sprintf("节点：%d（正文作 125）", vcount(g)),
  sprintf("边：原始记录 %d 条，自环 %d 条，按无向去重后 %d 条（与正文 253 一致：%s）",
          n_raw, n_self, ecount(g), ifelse(ecount(g) == 253, "是", "否")),
  sprintf("端点覆盖：%d／%d 节点入网，无悬空端点", vcount(g), nrow(nodes)),
  sprintf("节点前缀：A %d、B %d、P %d、S %d",
          sum(nodes$前缀 == "A"), sum(nodes$前缀 == "B"),
          sum(nodes$前缀 == "P"), sum(nodes$前缀 == "S")),
  "三层圈层归属：源表无此字段，分层之数（僧团 57／朝堂 20／后世 48）无法由本表重算，仍出既有表5。",
  sprintf("度之极值：最大 %d（%s），最小 %d", max(deg), nodes$Label[which.max(deg)], min(deg)),
  sprintf("中介中心最大：%.4f（%s）", max(bet), nodes$Label[which.max(bet)]),
  sprintf("PageRank 最大：%.6f（%s）", max(pr), nodes$Label[which.max(pr)]),
  sprintf("权威值最大：%.5f（%s）", max(au), nodes$Label[which.max(au)])
)
writeLines(chk, file.path(OUT, "重算核对.txt"), useBytes = FALSE)

# ── 图（base R，与全书同字体）
png(file.path(SCRIPT_DIR, "fig4-9-topology.png"), width = 2400, height = 2000,
    res = 150, type = "windows", family = "simsun")
set.seed(20261117)
lay <- layout_with_fr(g)
pal <- c(A = "#5C6BC0", B = "#43A047", P = "#F4511E", S = "#8D6E63")
vcol <- pal[nodes$前缀]
plot(g, layout = lay, vertex.size = 2.2 + 1.6 * sqrt(deg), vertex.color = adjustcolor(vcol, 0.85),
     vertex.frame.color = "#FFFFFF", vertex.label = ifelse(deg >= 10, nodes$Label, NA),
     vertex.label.cex = 0.62, vertex.label.color = "black", vertex.label.family = "simsun",
     edge.color = adjustcolor("#9E9E9E", 0.45), edge.width = 0.6,
     main = sprintf("澄观著作-人际复合网络：%d 节点、%d 边", vcount(g), ecount(g)),
     cex.main = 1.1)
dev.off()

png(file.path(SCRIPT_DIR, "fig4-9-degree.png"), width = 1800, height = 1400,
    res = 150, type = "windows", family = "simsun")
d <- table(deg[deg > 0])
plot(as.numeric(names(d)), as.numeric(d), log = "xy", pch = 19, col = "#37474F",
     xlab = "度（log）", ylab = "频数（log）",
     main = "度分布（对数-对数）", cex.main = 1.1)
abline(lm(log10(as.numeric(d)) ~ log10(as.numeric(names(d)))), col = "#E53935", lty = 2)
dev.off()

cat("\n================ 著作网络清洗与重算 ================\n")
cat(paste(chk, collapse = "\n"), "\n")
cat("图：fig4-9-topology.png、fig4-9-degree.png\n")
cat("====================================================\n")
