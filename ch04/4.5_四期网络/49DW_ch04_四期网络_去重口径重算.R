# ch04 四期网络（85 节点）去重口径重算
# 输入：D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx
#   旧路径 D:/【4期85节点】/ 的分表只 729 行、与 edges_746 不符，已弃用
# 输出：ch04/_output/tbl-4-5-fourperiods.csv、tbl-4-5-smallworld.csv、重算核对.txt
suppressMessages({library(readxl); library(igraph)})

SRC <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
set.seed(123)

read_edges <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh))
  names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  keep <- s != "" & t != "" & s != t
  data.frame(s = s[keep], t = t[keep], stringsAsFactors = FALSE)
}

edge_keys <- function(df) {
  lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  unique(paste(lo, hi, sep = "|"))
}

build <- function(df) {
  lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  u <- !duplicated(paste(lo, hi))
  graph_from_data_frame(data.frame(from = lo[u], to = hi[u]), directed = FALSE)
}

path_len <- function(g) {
  if (!is_connected(g)) {
    comps <- components(g)
    g <- induced_subgraph(g, which(comps$membership == which.max(comps$csize)))
  }
  d <- distances(g); d[d == 0] <- NA
  mean(d, na.rm = TRUE)
}

eff_size <- function(g, v) {
  A <- as_adjacency_matrix(g, sparse = FALSE)
  i <- match(v, V(g)$name)
  deg <- sum(A[i, ])
  if (deg < 2) return(as.numeric(deg))
  pij <- A[i, ] / deg
  nb <- which(A[i, ] > 0)
  sum(sapply(nb, function(j) {
    m <- A[, j]; m[i] <- 0; m[j] <- 0
    1 - sum(pij * m)
  }))
}

sheets <- c("P1_edges", "P2_edges", "P3_edges", "P4_edges")
res <- list(); seen <- character(0); prev <- 0

for (sh in sheets) {
  df <- read_edges(sh); g <- build(df)
  keys <- edge_keys(df)
  n <- vcount(g); e <- ecount(g)
  C <- transitivity(g, type = "global")
  L <- path_len(g)
  Cr <- numeric(100); Lr <- numeric(100)
  for (k in 1:100) {
    rg <- sample_gnm(n, e, directed = FALSE, loops = FALSE)
    Cr[k] <- transitivity(rg, type = "global")
    Lr[k] <- path_len(rg)
  }
  v <- "MO00"
  es <- eff_size(g, v)
  cm <- constraint(g)
  nb <- neighbors(g, v)
  cj <- as.numeric(cm[nb])
  hier <- if (length(cj) > 1) var(cj) / mean(cj)^2 else NA
  new_keys <- setdiff(keys, seen)
  trace_keys <- intersect(keys, seen)
  res[[sh]] <- data.frame(
    period = sub("_edges", "", sh),
    nodes = n, edges_uniq = e, edges_records = nrow(df),
    density = e / (n * (n - 1) / 2),
    C = C, L = L, diameter = diameter(g), deg_var = var(degree(g)),
    cc_constraint = as.numeric(constraint(g)[v]),
    cc_degree = as.numeric(degree(g)[v]),
    cc_effsize = es, cc_efficiency = es / degree(g)[v],
    cc_hierarchy = hier,
    C_rand = mean(Cr, na.rm = TRUE), L_rand = mean(Lr, na.rm = TRUE),
    sigma = (C / mean(Cr, na.rm = TRUE)) / (L / mean(Lr, na.rm = TRUE)),
    new_share = length(new_keys) / length(keys),
    trace_share = length(trace_keys) / length(keys),
    stringsAsFactors = FALSE
  )
  seen <- union(seen, keys); prev <- length(keys)
}

four <- do.call(rbind, res)
small <- four[, c("period", "C", "C_rand", "L", "L_rand", "sigma")]

write.csv(four, file.path(OUT, "tbl-4-5-fourperiods.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(small, file.path(OUT, "tbl-4-5-smallworld.csv"), row.names = FALSE, fileEncoding = "UTF-8")

txt <- file.path(OUT, "recompute-4-5.txt")
sink(txt)
cat("ch04 四期网络 去重口径重算（样本：85 节点，edges 各期去自环、去重取无向）\n")
cat("随机基准：erdos-renyi 固定 n、e，100 次，set.seed(123)\n\n")
print(format(four, digits = 4), row.names = FALSE)
sink()
cat(readLines(txt), sep = "\n")
