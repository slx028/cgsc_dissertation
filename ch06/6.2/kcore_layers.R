suppressMessages(library(igraph))
e <- read.csv("D:/cgsc_dissertation/_code chapter/ch06/_input/all_edges_multi_dim_v2.csv", encoding = "UTF-8")
lab <- read.csv("D:/cgsc_dissertation/_code chapter/ch06/_input/nodes_total.csv", encoding = "UTF-8")
g <- graph_from_data_frame(e[, c("source", "target")], directed = TRUE)
core <- coreness(as_undirected(g, mode = "collapse"))
for (k in sort(unique(core))) {
  ids <- names(core)[core == k]
  cat("k=", k, " n=", length(ids), ": ",
      paste(lab$Label[match(ids, lab$id)], collapse = "、"), "\n", sep = "")
}