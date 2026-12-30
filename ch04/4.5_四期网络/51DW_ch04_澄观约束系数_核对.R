# 校验 ch04 正文所列澄观约束系数（统一边表口径）
suppressMessages({library(readxl); library(igraph)})
e <- suppressMessages(read_excel("D:/cgsc_dissertation/_data/DW_CGSC_统一边表_746.xlsx"))
e$source <- trimws(as.character(e$source)); e$target <- trimws(as.character(e$target))
e <- e[e$source != "" & e$target != "" & e$source != e$target, ]
for (p in c("P1", "P2", "P3", "P4")) {
  d <- e[e$period == p, ]
  lo <- pmin(d$source, d$target); hi <- pmax(d$source, d$target)
  u <- !duplicated(paste(lo, hi))
  g <- graph_from_data_frame(data.frame(a = lo[u], b = hi[u]), directed = FALSE)
  ct <- constraint(g)
  cat(p, "N", vcount(g), "E", ecount(g), "constraint(MO00)=", round(as.numeric(ct["MO00"]), 4), "\n")
}