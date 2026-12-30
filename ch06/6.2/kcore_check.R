# k-core 复核：746 有向边去重为无向，计算 coreness
# 用途：核校 ch06 第三节（三）核心-边缘结构的两种互异表述
suppressMessages(library(igraph))

e <- read.csv("D:/cgsc_dissertation/_code chapter/ch06/_input/all_edges_multi_dim_v2.csv",
              encoding = "UTF-8", stringsAsFactors = FALSE)
cat("边表行数:", nrow(e), "\n")

g  <- graph_from_data_frame(e[, c("source", "target")], directed = TRUE)
gu <- as.undirected(g, mode = "collapse")
cat("有向边:", ecount(g), " 无向去重边:", ecount(gu), " 节点:", vcount(gu), "\n")

core <- coreness(gu)
cat("\n== 无向 coreness 分布 ==\n")
print(table(core))
cat("最大 core:", max(core), " 该层节点数:", sum(core == max(core)), "\n")

nm <- c("MO00", "EM04", "EM06", "EM09")
cat("\n== 关键节点 coreness ==\n")
for (v in nm) if (v %in% names(core)) cat(v, ":", core[[v]], "\n")

hi <- names(core)[core == max(core)]
cat("\n== 最大核成员 ==\n")
lab <- read.csv("D:/cgsc_dissertation/_code chapter/ch06/_input/nodes_total.csv",
                encoding = "UTF-8", stringsAsFactors = FALSE)
cat(paste(lab$Label[match(hi, lab$id)], collapse = "、"), "\n")

cat("\n== 有向 (mode=all) coreness ==\n")
cd <- coreness(g, mode = "all")
print(table(cd))
cat("最大 core:", max(cd), " 该层节点数:", sum(cd == max(cd)), "\n")
for (v in nm) if (v %in% names(cd)) cat(v, ":", cd[[v]], "\n")

cat("\n== 分层累计（无向）==\n")
for (k in sort(unique(core))) {
  cat(sprintf("k=%2d  该层 %2d 人  累计(k及以上) %2d 人\n",
              k, sum(core == k), sum(core >= k)))
}