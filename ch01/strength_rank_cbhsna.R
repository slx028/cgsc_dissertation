# ============================================================
# 加权度（strength）对照：weight = 引证次数（同一关系被多处文献记载的次数）
# 与 simple graph 度（去重关系数）形成两套口径
# 输出：output/top_strength_cbhsna.csv（前 50 位，含澄观行）
# ============================================================
SKIP_FULL_ANALYSIS <- TRUE
setwd("D:/cgsc_dissertation/_code chapter/ch01")
source("CB_HSNA_分析代码_路径修正.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(igraph))

g <- read_cb_hsna(filepath)
deg <- degree(g)
str_w <- strength(g, weights = E(g)$weight, mode = "all")

cat("\n== 总量核对 ==\n")
cat(sprintf("边数 %d；引证次数合计 %d；strength 合计 %.0f（应等于 2×33967 = 67934）\n",
            ecount(g), sum(E(g)$weight), sum(str_w)))
cat(sprintf("平均加权度 %.2f；最大加权度 %.0f\n", mean(str_w), max(str_w)))

rk <- function(x) sapply(x, function(v) sum(x > v) + 1)
r_str <- rk(str_w)
r_deg <- rk(deg)

cb <- "A001755"
lab <- trimws(as.character(V(g)$label))
cat("\n== 澄观 ==\n")
cat(sprintf("度 %d（第 %d 位）｜加权度 %.0f（第 %d 位）\n",
            deg[cb], r_deg[cb], str_w[cb], r_str[cb]))
nbrs <- incident(g, cb)
cat("其 50 条关系的引证次数：\n")
print(sort(E(g)$weight[nbrs], decreasing = TRUE))

o <- order(str_w, decreasing = TRUE)
top <- o[1:30]
cat("\n== 加权度前 30 位 ==\n")
print(data.frame(
  加权名次 = r_str[top],
  度名次 = r_deg[top],
  id = V(g)$name[top],
  姓名 = lab[top],
  度 = deg[top],
  加权度 = as.integer(str_w[top]),
  朝代 = V(g)$dynasty[top]
), row.names = FALSE)

cat("\n== 名次变动最大的 15 人（|加权名次 - 度名次| 降序，限前 200 名内）==\n")
idx <- which(r_str <= 200 | r_deg <= 200)
d <- data.frame(id = V(g)$name[idx], 姓名 = lab[idx], 度 = deg[idx],
                度名次 = r_deg[idx], 加权度 = as.integer(str_w[idx]),
                加权名次 = r_str[idx])
d$变动 <- d$加权名次 - d$度名次
print(head(d[order(-abs(d$变动)), c("id","姓名","度","度名次","加权度","加权名次","变动")], 15),
      row.names = FALSE)

f <- "output/top_strength_cbhsna.csv"
st <- data.frame(
  rank_strength = r_str[o], rank_degree = r_deg[o],
  node_id = V(g)$name[o], label = lab[o],
  degree = deg[o], strength = as.integer(str_w[o]),
  weight_raw = as.character(V(g)$dynasty[o])
)
cut <- sort(str_w, decreasing = TRUE)[50]
st <- st[st$strength >= cut, ]
con <- file(f, open = "w", encoding = "UTF-8")
write.csv(st, con, row.names = FALSE)
close(con)
cat("\n已生成：", f, "（", nrow(st), "行）\n")
