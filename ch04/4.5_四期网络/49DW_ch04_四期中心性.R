# ch04 四期网络澄观中心性（去重口径）：介数与度中心性
suppressMessages({library(readxl); library(igraph)})
SRC <- "D:/【4期85节点】/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
read_edges <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh)); names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  keep <- s != "" & t != "" & s != t
  data.frame(s = s[keep], t = t[keep], stringsAsFactors = FALSE)
}
uniq <- function(df) { lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  u <- !duplicated(paste(lo, hi)); data.frame(a = lo[u], b = hi[u], stringsAsFactors = FALSE) }
res <- list()
for (sh in c("P1_edges", "P2_edges", "P3_edges", "P4_edges")) {
  df <- uniq(read_edges(sh))
  g <- graph_from_data_frame(data.frame(from = df$a, to = df$b), directed = FALSE)
  n <- vcount(g); d <- degree(g); b <- betweenness(g, normalized = TRUE)
  cc <- "MO00"
  res[[sh]] <- data.frame(period = sub("_edges", "", sh), nodes = n, edges = ecount(g),
                          cc_degree = as.numeric(d[cc]), cc_degree_norm = as.numeric(d[cc])/(n-1),
                          cc_betweenness = as.numeric(b[cc]), max_betweenness = max(b))
}
out <- do.call(rbind, res)
write.csv(out, file.path(OUT, "tbl-4-5-centrality.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(format(out, digits = 4), row.names = FALSE)
