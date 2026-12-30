# ch04 表4.5 与图10：按统一边表（746 条）重算四期网络与澄观中心性
suppressMessages({library(readxl); library(igraph)})
EDG <- "D:/cgsc_dissertation/_data/DW_CGSC_统一边表_746.xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
FIG <- "D:/cgsc_dissertation/_code chapter/ch04/4.4_澄观效应/fig10_network_evolution.png"

e <- suppressMessages(read_excel(EDG))
e$source <- trimws(as.character(e$source))
e$target <- trimws(as.character(e$target))
e <- e[e$source != "" & e$target != "" & e$source != e$target, ]

res <- list(); gs <- list()
for (p in c("P1", "P2", "P3", "P4")) {
  d <- e[e$period == p, ]
  lo <- pmin(d$source, d$target); hi <- pmax(d$source, d$target)
  u <- !duplicated(paste(lo, hi))
  g <- graph_from_data_frame(data.frame(a = lo[u], b = hi[u]), directed = FALSE)
  gs[[p]] <- g
  n <- vcount(g); dg <- degree(g); b <- betweenness(g, normalized = TRUE)
  res[[p]] <- data.frame(
    period = p, nodes = n, edges = ecount(g),
    cc_degree = as.numeric(dg["MO00"]),
    cc_degree_norm = as.numeric(dg["MO00"]) / (n - 1),
    cc_betweenness = as.numeric(b["MO00"]),
    max_betweenness = max(b)
  )
}
out <- do.call(rbind, res)
write.csv(out, file.path(OUT, "tbl-4-5-centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(format(out, digits = 4), row.names = FALSE)

windowsFonts(simsun = windowsFont("SimSun"))
png(FIG, width = 2000, height = 1800, res = 200)
par(family = "simsun", mfrow = c(2, 2), mar = c(1.6, 1.6, 3.4, 1.2))
set.seed(123)
for (p in c("P1", "P2", "P3", "P4")) {
  g <- gs[[p]]
  b <- betweenness(g, normalized = TRUE)
  lay <- layout_with_fr(g)
  vs <- 2.2 + 6 * (b / max(b))^0.6
  plot(g, layout = lay, vertex.size = vs, vertex.label = NA,
       vertex.color = ifelse(names(b) == "MO00", "#c0392b", "#2e6da4"),
       edge.color = "grey72", edge.width = 1,
       main = sprintf("%s　N=%d  E=%d　Bet=%.3f  Deg=%d", p,
                      res[[p]]$nodes, res[[p]]$edges,
                      res[[p]]$cc_betweenness, res[[p]]$cc_degree),
       cex.main = 1.15)
}
dev.off()
cat("done\n")