# ch04 四期度分布幂律拟合（统一边表 746 条口径）
# 输出：ch04/_output/tbl-4-5-powerlaw.csv
suppressMessages({library(readxl); library(igraph); library(poweRlaw)})

EDG <- "D:/cgsc_dissertation/_data/DW_CGSC_统一边表_746.xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
set.seed(123)

e <- suppressMessages(read_excel(EDG))
e$source <- trimws(as.character(e$source))
e$target <- trimws(as.character(e$target))
e <- e[e$source != "" & e$target != "" & e$source != e$target, ]

res <- list()
for (p in c("P1", "P2", "P3", "P4")) {
  d <- e[e$period == p, ]
  lo <- pmin(d$source, d$target); hi <- pmax(d$source, d$target)
  u <- !duplicated(paste(lo, hi))
  g <- graph_from_data_frame(data.frame(from = lo[u], to = hi[u]), directed = FALSE)
  dg <- degree(g); dg <- dg[dg > 0]
  n <- vcount(g)
  if (length(dg) < 10) {
    res[[p]] <- data.frame(period = p, nodes = n, alpha = NA, xmin = NA,
                           KS = NA, p_boot = NA, n_used = length(dg))
    next
  }
  m <- displ$new(as.numeric(dg))
  est <- estimate_xmin(m)
  m$setXmin(est$xmin)
  alpha <- estimate_pars(m)$pars
  bs <- bootstrap_p(m, no_of_sims = 300, threads = 1, seed = 123)
  res[[p]] <- data.frame(period = p, nodes = n, alpha = alpha, xmin = est$xmin,
                         KS = est$gof, p_boot = bs$p, n_used = length(dg))
}
pw <- do.call(rbind, res)
write.csv(pw, file.path(OUT, "tbl-4-5-powerlaw.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(format(pw, digits = 4), row.names = FALSE)