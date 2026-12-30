# ch04 四期网络：冲击效应置换检验 + 图8/10/13/14 重绘（去重口径）
# 输入：D:/【4期85节点】/nodes85+edges(p1-p4).xlsx
# 输出：ch04/_output/tbl-4-5-permutation.csv、images/ 下四张图
suppressMessages({library(readxl); library(igraph)})

SRC <- "D:/【4期85节点】/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
IMG <- "D:/cgsc_dissertation/images"
IND <- read.csv(file.path(OUT, "tbl-4-5-fourperiods.csv"), fileEncoding = "UTF-8", check.names = FALSE)
windowsFonts(simsun = windowsFont("SimSun"))
set.seed(123)

read_edges <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh))
  names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  keep <- s != "" & t != "" & s != t
  data.frame(s = s[keep], t = t[keep], stringsAsFactors = FALSE)
}
uniq <- function(df) {
  lo <- pmin(df$s, df$t); hi <- pmax(df$s, df$t)
  u <- !duplicated(paste(lo, hi))
  data.frame(a = lo[u], b = hi[u], stringsAsFactors = FALSE)
}
stat <- function(df) {
  g <- graph_from_data_frame(data.frame(from = df$a, to = df$b), directed = FALSE)
  n <- vcount(g); m <- ecount(g)
  c(n = n, m = m, d = 2 * m / (n * (n - 1)))
}

p2 <- uniq(read_edges("P2_edges"))
p3 <- uniq(read_edges("P3_edges"))
s2 <- stat(p2); s3 <- stat(p3)
obs <- (s3 - s2) / abs(s2)

pool <- rbind(p2, p3)
pool <- uniq(data.frame(s = pool$a, t = pool$b))
N <- nrow(pool); n2 <- s2[["m"]]; n3 <- s3[["m"]]

perm <- t(replicate(100, {
  idx <- sample.int(N, n2)
  a <- stat(pool[idx, , drop = FALSE]); b <- stat(pool[-idx, , drop = FALSE])
  (b - a) / abs(a)
}))
pval <- function(x, v, sided) {
  if (sided == "two") mean(abs(x) >= abs(v)) else mean(x >= v)
}
pw <- data.frame(
  indicator = c("nodes", "edges", "density"),
  p2 = as.numeric(s2), p3 = as.numeric(s3),
  observed = as.numeric(obs),
  p_two = c(pval(perm[, "n"], obs[["n"]], "two"),
            pval(perm[, "m"], obs[["m"]], "two"),
            pval(perm[, "d"], obs[["d"]], "two")),
  p_one = c(pval(perm[, "n"], obs[["n"]], "one"),
            pval(perm[, "m"], obs[["m"]], "one"),
            pval(perm[, "d"], obs[["d"]], "one"))
  )
write.csv(pw, file.path(OUT, "tbl-4-5-permutation.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(format(pw, digits = 4), row.names = FALSE)

# ---- 图8：四法界演化路径（密度与约束标准化） ----
png(file.path(IMG, "图8_四法界演化路径.png"), width = 1800, height = 1150, res = 220)
par(family = "simsun", mar = c(6.8, 4.6, 3.2, 2))
sc <- function(x) (x - min(x)) / (max(x) - min(x))
x <- 1:4
plot(x, sc(IND$density), type = "b", pch = 19, lwd = 3, col = "#1f4e79",
     ylim = c(0, 1.05), xaxt = "n", xlab = "", ylab = "标准化取值",
     main = "四法界演化路径：密度与澄观约束（P1—P4）", cex.main = 1.25)
lines(x, sc(IND$cc_constraint), type = "b", pch = 17, lwd = 3, col = "#a6342b")
axis(1, at = x, labels = c("P1", "P2", "P3", "P4"), cex.axis = 1.05)
mtext(c("积累期", "转型期", "输出期", "固化期"), side = 1, at = x, line = 2.0, cex = 0.9)
legend("bottomleft", legend = c("网络密度", "澄观约束"), lty = 1, lwd = 3,
       pch = c(19, 17), col = c("#1f4e79", "#a6342b"), bty = "n", cex = 1.05)
mtext("密度：0.166→0.089→0.133→0.163　　约束：0.107→0.078→0.102→0.113",
      side = 1, line = 4.4, cex = 0.82)
dev.off()

# ---- 图10：结构洞四指标 ----
png(file.path(IMG, "图10_结构洞收益演化.png"), width = 1900, height = 1250, res = 220)
par(family = "simsun", mfrow = c(2, 2), mar = c(4.2, 4.6, 2.6, 1.6))
labs <- c("P1", "P2", "P3", "P4")
mk <- function(y, ttl, col, ylab, fmt = "%.3f") {
  rng <- range(y); d <- diff(rng)
  plot(1:4, y, type = "b", pch = 19, lwd = 3, col = col, xaxt = "n",
       xlab = "", ylab = ylab, main = ttl, cex.main = 1.15,
       ylim = c(rng[1] - d * 0.18, rng[2] + d * 0.20))
  axis(1, at = 1:4, labels = paste0(labs, "\n", sprintf(fmt, y)), cex.axis = 0.95)
}
mk(IND$cc_effsize, "有效网络规模", "#1f4e79", "有效规模", "%.2f")
mk(IND$cc_efficiency, "效率", "#2e6b4f", "效率", "%.3f")
mk(IND$cc_hierarchy, "层级（邻居约束 CV²）", "#6b4c9a", "层级", "%.4f")
mk(IND$cc_constraint, "约束", "#a6342b", "约束", "%.3f")
dev.off()

# ---- 图13：六项冲击效应 ----
shock <- data.frame(
  k = c("密度", "约束", "节点数", "边数", "澄观度", "中心性方差"),
  v = c(obs[["d"]], (IND$cc_constraint[3] - IND$cc_constraint[2]) / IND$cc_constraint[2],
        obs[["n"]], obs[["m"]], (IND$cc_degree[3] - IND$cc_degree[2]) / IND$cc_degree[2],
        (IND$deg_var[3] - IND$deg_var[2]) / IND$deg_var[2])
)
png(file.path(IMG, "图13_关键事件冲击效应.png"), width = 1800, height = 1150, res = 220)
par(family = "simsun", mar = c(4.4, 7.6, 3.2, 3))
shock <- shock[order(shock$v), ]
bp <- barplot(shock$v * 100, horiz = TRUE, names.arg = shock$k, las = 1,
              col = ifelse(shock$v > 0, "#a6342b", "#1f4e79"), border = NA,
              xlim = c(-60, 60), xlab = "变化率（%）",
              main = "799年赐号事件的六项冲击效应（P2→P3）", cex.main = 1.25, cex.names = 1.05)
text(shock$v * 100, bp, sprintf("%+.1f%%", shock$v * 100),
     pos = ifelse(shock$v > 0, 4, 2), cex = 0.95, xpd = TRUE)
abline(v = 0, lty = 2, col = "grey45")
dev.off()

# ---- 图14：置换检验分布（节点数、密度；边数在随机划分下零分布退化，不检验） ----
png(file.path(IMG, "图14_置换检验分布图.png"), width = 1900, height = 780, res = 200)
par(family = "simsun", mfrow = c(1, 2), mar = c(4.2, 4.4, 2.8, 1.6))
for (v in c("n", "d")) {
  xv <- c(perm[, v] * 100, obs[[v]] * 100)
  hist(perm[, v] * 100, breaks = 20, col = "grey85", border = "grey55", xlim = range(xv),
       main = switch(v, n = "节点数变化率", d = "密度变化率"),
       xlab = "变化率（%）", ylab = "频数", cex.main = 1.15)
  abline(v = obs[[v]] * 100, col = "#a6342b", lwd = 3)
  legend("topright", legend = "实测值", col = "#a6342b", lwd = 3, bty = "n", cex = 0.9)
}
dev.off()
cat("done\n")
