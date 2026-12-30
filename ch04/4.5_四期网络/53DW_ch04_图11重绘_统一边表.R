# ch04 图11：四期度分布 log-log（统一边表口径）
suppressMessages({library(readxl); library(igraph)})

EDG <- "D:/cgsc_dissertation/_data/DW_CGSC_统一边表_746.xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
FIG <- "D:/cgsc_dissertation/_code chapter/ch04/4.6_帝网模型/图11_度分布与无标度检验.png"

e <- suppressMessages(read_excel(EDG))
e$source <- trimws(as.character(e$source))
e$target <- trimws(as.character(e$target))
e <- e[e$source != "" & e$target != "" & e$source != e$target, ]
pl <- read.csv(file.path(OUT, "tbl-4-5-powerlaw.csv"), fileEncoding = "UTF-8", check.names = FALSE)
windowsFonts(simsun = windowsFont("SimSun"))

png(FIG, width = 2000, height = 1700, res = 200)
par(family = "simsun", mfrow = c(2, 2), mar = c(4.2, 4.4, 2.8, 1.4))
for (i in 1:4) {
  p <- c("P1", "P2", "P3", "P4")[i]
  d <- e[e$period == p, ]
  lo <- pmin(d$source, d$target); hi <- pmax(d$source, d$target)
  u <- !duplicated(paste(lo, hi))
  g <- graph_from_data_frame(data.frame(from = lo[u], to = hi[u]), directed = FALSE)
  dg <- degree(g); dg <- dg[dg > 0]
  k <- 1:max(dg); cc <- sapply(k, function(x) sum(dg >= x) / length(dg))
  plot(k, cc, log = "xy", xlab = "度 k（对数）", ylab = "P(K≥k)（对数）",
       main = sprintf("%s　α=%.2f  xmin=%d  KS=%.3f", p, pl$alpha[i], pl$xmin[i], pl$KS[i]),
       cex.main = 1.1, pch = 20, col = "#2e6da4")
  abline(v = pl$xmin[i], lty = 2, col = "grey50")
  mtext(sprintf("p=%.3f", pl$p_boot[i]), side = 3, line = -2, adj = 0.98, cex = 0.9)
}
dev.off()
cat("fig11 done\n")