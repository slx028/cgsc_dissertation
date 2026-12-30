# ============================================================
# 中介中心性（betweenness）：无向、不加权（按跳数）
# 与度/加权度同一口径的网络：read_cb_hsna() 的 simple graph
# 输出：output/top_betweenness_cbhsna.csv（前 50 位，含澄观行）
# ============================================================
SKIP_FULL_ANALYSIS <- TRUE
setwd("D:/cgsc_dissertation/_code chapter/ch01")
source("CB_HSNA_分析代码_路径修正.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(igraph))

g <- read_cb_hsna(filepath)
lab <- trimws(as.character(V(g)$label))
deg <- degree(g)
cb <- "A001755"

t0 <- Sys.time()
bt <- betweenness(g, directed = FALSE, normalized = FALSE, weights = NA)
cat(sprintf("betweenness 计算耗时 %.1f 秒；非零者 %d 人\n",
            as.numeric(difftime(Sys.time(), t0, units = "secs")), sum(bt > 0)))

rk <- function(x) sapply(x, function(v) sum(x > v) + 1)

# 分量归属：确认澄观是否在主成分，并单独在主成分内排名作对照
comp <- components(g)
main_id <- which.max(comp$csize)
in_main <- comp$membership == main_id
pos <- match(cb, V(g)$name)
cat(sprintf("主成分规模 %d（%.2f%%）；澄观在主成分内：%s\n",
            comp$csize[main_id], 100 * comp$csize[main_id] / vcount(g), comp$membership[pos] == main_id))

r_all <- rk(bt)
# 主成分内名次（只对主成分成员有意义，故仅作参照）
bt_main <- bt[in_main]
r_main <- rep(NA_integer_, vcount(g))
r_main[in_main] <- rk(bt_main)

cat("\n== 澄观 ==\n")
cat(sprintf("中介中心性（原始计数）= %.0f；全网第 %d 位；主成分内第 %d 位\n",
            bt[cb], r_all[pos], r_main[pos]))
sw <- strength(g, weights = E(g)$weight)
cat(sprintf("（对照：度 %d→第 %d 位；加权度 %.0f→第 %d 位）\n",
            deg[pos], rk(deg)[pos], sw[pos], rk(sw)[pos]))

o <- order(bt, decreasing = TRUE)
top <- o[1:30]
cat("\n== 中介中心性前 30 位（括号内为度名次）==\n")
print(data.frame(
  名次 = r_all[top],
  id = V(g)$name[top],
  姓名 = lab[top],
  中介 = round(bt[top], 0),
  度 = deg[top],
  度名次 = rk(deg)[top],
  朝代 = V(g)$dynasty[top]
), row.names = FALSE)

cat("\n== 前十中有几位属明清禅门 ==\n")
print(table(V(g)$dynasty[top[1:10]]))

f <- "output/top_betweenness_cbhsna.csv"
cut <- sort(bt, decreasing = TRUE)[50]
keep <- bt >= cut
st <- data.frame(
  rank_betweenness = r_all[keep],
  rank_degree = rk(deg)[keep],
  node_id = V(g)$name[keep], label = lab[keep],
  betweenness = round(bt[keep], 0), degree = deg[keep],
  strength = strength(g, weights = E(g)$weight)[keep],
  dynasty = as.character(V(g)$dynasty[keep])
)
st <- st[order(-st$betweenness), ]
con <- file(f, open = "w", encoding = "UTF-8")
write.csv(st, con, row.names = FALSE)
close(con)
cat("\n已生成：", f, "（", nrow(st), "行）\n")
