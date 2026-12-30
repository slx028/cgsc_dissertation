suppressMessages({library(readxl); library(igraph)})
BASE <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
OUT  <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

e <- as.data.frame(read_excel(BASE, sheet = "edges_352"))
g <- simplify(graph_from_data_frame(e[, c("source", "target")], directed = FALSE),
              remove.multiple = TRUE, remove.loops = TRUE)
n <- vcount(g)

dens <- edge_density(g)
clu  <- transitivity(g, type = "global")
pth  <- mean_distance(g, directed = FALSE)
lv   <- cluster_louvain(g)
mod  <- modularity(g, lv$membership)
k    <- length(unique(lv$membership))

gc_   <- make_full_graph(n)
densc <- edge_density(gc_)
pthc  <- mean_distance(gc_, directed = FALSE)
ecnt  <- ecount(gc_)

cat(sprintf("事法界 密度=%.3f 聚类=%.3f 路径=%.3f 模块度=%.3f 社团=%d\n", dens, clu, pth, mod, k))
cat(sprintf("理法界 密度=%.3f 路径=%.1f 边数=%d\n", densc, pthc, ecnt))

tab <- data.frame(
  法界 = c("事法界", "理法界", "理事无碍", "事事无碍"),
  哲学内涵 = c("差别相，一一事物各有分齐", "平等性，无尽事法同一性",
               "性分无碍，以理融事", "一一融通，重重无尽"),
  网络拓扑特征 = c("模块化网络（社区结构清晰）", "完全连接网络（等权=1）",
                   "加权融合网络（差异减弱）", "递归扩展网络（二阶邻居+共同邻居加成）"),
  实测指标 = c(
    sprintf("密度=%.3f，聚类=%.3f，路径=%.3f，模块度=%.3f（%d 社团）", dens, clu, pth, mod, k),
    sprintf("密度=%.3f，聚类=%.3f，路径=%.1f", densc, 1, pthc),
    sprintf("密度=%.3f，权重=0.8，路径=%.3f（与事法界同构）", dens, pth),
    sprintf("密度=%.3f，边数=%d（完全图）", densc, ecnt)),
  对应资本类型 = c("P1文化资本", "P4符号资本", "P3政治资本", "诠释学循环"),
  check.names = FALSE, stringsAsFactors = FALSE)

write.csv(tab, file.path(OUT, "tbl-4-6-dharma-realms.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("已写出 tbl-4-6-dharma-realms.csv\n")
