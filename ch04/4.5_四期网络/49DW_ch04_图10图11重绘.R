# ch04 重绘图10（四期网络演化）与图11（度分布 log-log，去重口径）
suppressMessages({library(readxl); library(igraph)})
SRC <- "D:/【4期85节点】/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
IMG <- "D:/cgsc_dissertation/images"
IMG2 <- "D:/cgsc/dissertation-PDF/images"
cen <- read.csv(file.path(OUT, "tbl-4-5-centrality.csv"), fileEncoding = "UTF-8", check.names = FALSE)
pl <- read.csv(file.path(OUT, "tbl-4-5-powerlaw.csv"), fileEncoding = "UTF-8", check.names = FALSE)
windowsFonts(simsun = windowsFont("SimSun"))

read_edges <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh)); names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  keep <- s != "" & t != "" & s != t
  data.frame(s = s[keep], t = t[keep], stringsAsFactors = FALSE)
}
uniq <- function(df) { lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  u <- !duplicated(paste(lo, hi)); data.frame(a = lo[u], b = hi[u], stringsAsFactors = FALSE) }

shs <- c("P1_edges", "P2_edges", "P3_edges", "P4_edges")
gs <- lapply(shs, function(sh) { df <- uniq(read_edges(sh))
  graph_from_data_frame(data.frame(from = df$a, to = df$b), directed = FALSE) })

# ---- 图10 ----
png(file.path(IMG2, "fig10_network_evolution.png"), width = 2000, height = 1800, res = 200)
par(family = "simsun", mfrow = c(2, 2), mar = c(1.6, 1.6, 3.4, 1.2))
set.seed(123)
for (i in 1:4) {
  g <- gs[[i]]
  b <- betweenness(g, normalized = TRUE)
  lay <- layout_with_fr(g)
  vs <- 2.2 + 6 * (b / max(b))^0.6
  plot(g, layout = lay, vertex.size = vs, vertex.label = NA,
       vertex.color = ifelse(names(b) == "MO00", "#c0392b", "#2e6da4"),
       edge.color = "grey72", edge.width = 1,
       main = sprintf("%s　N=%d  E=%d　Bet=%.3f  Deg=%d",
                      sub("_edges", "", shs[i]), cen$nodes[i], cen$edges[i],
                      cen$cc_betweenness[i], cen$cc_degree[i]), cex.main = 1.15)
}
dev.off()

# ---- 图11 ----
png(file.path(IMG, "图11_度分布与无标度检验.png"), width = 2000, height = 1700, res = 200)
par(family = "simsun", mfrow = c(2, 2), mar = c(4.2, 4.4, 2.8, 1.4))
for (i in 1:4) {
  dg <- degree(gs[[i]]); dg <- dg[dg > 0]
  p <- 1:max(dg); cc <- sapply(p, function(k) sum(dg >= k) / length(dg))
  plot(p, cc, log = "xy", xlab = "度 k（对数）", ylab = "P(K≥k)（对数）",
       main = sprintf("%s　α=%.2f  xmin=%d  KS=%.3f",
                      sub("_edges", "", shs[i]), pl$alpha[i], pl$xmin[i], pl$KS[i]),
       cex.main = 1.1, pch = 20, col = "#2e6da4")
  xm <- pl$xmin[i]
  abline(v = xm, lty = 2, col = "grey50")
  mtext(sprintf("p=%.3f", pl$p_boot[i]), side = 3, line = -2, adj = 0.98, cex = 0.9)
}
dev.off()
cat("figs done\n")
