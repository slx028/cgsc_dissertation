# ============================================================================
# ch04 第五节　799 年赐号的冲击效应：置换检验
# 输入：_input/nodes85+edges(p1-p4).xlsx 的 P2_edges、P3_edges
# 输出：_output/tbl-sec5-permutation.csv（指标、实测变化率、p 双侧、零分布分位）
# 口径：两期边去自环、按 pmin/pmax 去重后取并集；随机把并集按两期边数切开，
#       重算各期的“当期有边节点数”与密度，做 100 次得到零分布。
#       边数本身不检验——随机划分下每组边数由设计固定，零分布退化。
# ============================================================================

suppressMessages({ library(readxl); library(igraph) })
set.seed(123)

SRC <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"

keys_of <- function(sh) {
  d <- suppressMessages(read_excel(SRC, sheet = sh))
  names(d) <- tolower(names(d))
  s <- trimws(as.character(d$source)); t <- trimws(as.character(d$target))
  k <- s != "" & t != "" & s != t
  lo <- pmin(s[k], t[k]); hi <- pmax(s[k], t[k])
  unique(paste(lo, hi, sep = "|"))
}

k2 <- keys_of("P2_edges"); k3 <- keys_of("P3_edges")
pool <- unique(c(k2, k3))
m2 <- length(k2); m3 <- length(k3)
cat(sprintf("P2 去重边 %d，P3 去重边 %d，合并去重 %d\n", m2, m3, length(pool)))

ncount <- function(keys) length(unique(unlist(strsplit(keys, "|", fixed = TRUE))))
dens <- function(keys) {
  n <- ncount(keys); m <- length(keys)
  if (n < 2) return(NA); 2 * m / (n * (n - 1))
}

n2 <- ncount(k2); n3 <- ncount(k3); d2 <- dens(k2); d3 <- dens(k3)
obs_node <- (n3 - n2) / n2
obs_dens <- (d3 - d2) / d2
cat(sprintf("实测：P2 n=%d 密度%.4f；P3 n=%d 密度%.4f；节点变化%+.1f%%，密度变化%+.1f%%\n",
            n2, d2, n3, d3, obs_node * 100, obs_dens * 100))

B <- 100
null_node <- numeric(B); null_dens <- numeric(B)
for (b in 1:B) {
  idx <- sample(length(pool), m2)
  s2 <- pool[idx]; s3 <- pool[-idx]
  null_node[b] <- (ncount(s3) - ncount(s2)) / ncount(s2)
  null_dens[b] <- (dens(s3) - dens(s2)) / dens(s2)
}

p_node <- mean(abs(null_node) >= abs(obs_node))
p_dens <- mean(abs(null_dens) >= abs(obs_dens))

# 零分布落盘，供图14 重绘
write.csv(data.frame(节点变化率 = null_node, 密度变化率 = null_dens),
          file.path(OUT, "tbl-sec5-permutation-null.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

res <- data.frame(
  指标 = c("节点数", "密度"),
  实测变化率 = sprintf("%+.1f%%", c(obs_node, obs_dens) * 100),
  p双侧 = c(p_node, p_dens),
  零分布中位 = sprintf("%+.1f%%", c(median(null_node), median(null_dens)) * 100),
  check.names = FALSE
)
write.csv(res, file.path(OUT, "tbl-sec5-permutation.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
print(res)
cat("\n零分布 95% 区间：节点 [",
    sprintf("%+.1f%%, %+.1f%%", quantile(null_node, .025) * 100, quantile(null_node, .975) * 100),
    "]  密度 [",
    sprintf("%+.1f%%, %+.1f%%", quantile(null_dens, .025) * 100, quantile(null_dens, .975) * 100), "]\n")
cat("已写：", file.path(OUT, "tbl-sec5-permutation.csv"), "\n")
