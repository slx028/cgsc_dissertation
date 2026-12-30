# ch04 四期网络度分布幂律拟合（去重口径）
# 输入：D:/【4期85节点】/nodes85+edges(p1-p4).xlsx
# 输出：ch04/_output/tbl-4-5-powerlaw.csv
suppressMessages({library(readxl); library(igraph); library(poweRlaw)})

SRC <- "D:/【4期85节点】/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
set.seed(123)

read_edges <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh))
  names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  keep <- s != "" & t != "" & s != t
  data.frame(s = s[keep], t = t[keep], stringsAsFactors = FALSE)
}
build <- function(df) {
  lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  u <- !duplicated(paste(lo, hi))
  graph_from_data_frame(data.frame(from = lo[u], to = hi[u]), directed = FALSE)
}

res <- list()
for (sh in c("P1_edges", "P2_edges", "P3_edges", "P4_edges")) {
  g <- build(read_edges(sh))
  dg <- degree(g)
  dg <- dg[dg > 0]
  n <- vcount(g)
  if (length(dg) < 10) {
    res[[sh]] <- data.frame(period = sub("_edges", "", sh), nodes = n,
                            alpha = NA, xmin = NA, KS = NA, p_boot = NA, n_used = length(dg))
    next
  }
  m <- displ$new(as.numeric(dg))
  est <- estimate_xmin(m)
  m$setXmin(est$xmin)
  alpha <- estimate_pars(m)$pars
  bs <- bootstrap_p(m, no_of_sims = 300, threads = 1, seed = 123)
  res[[sh]] <- data.frame(period = sub("_edges", "", sh), nodes = n,
                          alpha = alpha, xmin = est$xmin, KS = est$gof,
                          p_boot = bs$p, n_used = length(dg))
}
pw <- do.call(rbind, res)
write.csv(pw, file.path(OUT, "tbl-4-5-powerlaw.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(format(pw, digits = 4), row.names = FALSE)
