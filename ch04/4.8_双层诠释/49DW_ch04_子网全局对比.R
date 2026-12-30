# ============================================================================
# ch04 第八节　子网—全局指标对比（替代“分形维数”作定量依据）
# 输入：ch05/5/nodes85+edges(p1-p4).xlsx（sheet edges_746、nodes_total）
#       _input/ch01_关系类型_66to6_映射.csv
# 输出：ch04/_output/tbl-4-8-subnet-compare.csv
# 口径：85 节点、无向简单图（同一对节点只留一条边、去自环），
#       子网保留全部 85 个节点（不参与该类关系的节点度为 0）。
# 指标：去重边、密度、度均值、聚类系数均值（度≥2 的节点）、
#       相对全局的聚类均值差、两样本 KS 距离及其近似 p 值。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(readxl); library(igraph) })

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

XLSX <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
MAP  <- "D:/cgsc_dissertation/_code chapter/ch04/_input/ch01_关系类型_66to6_映射.csv"

e <- suppressMessages(read_excel(XLSX, sheet = "edges_746"))
names(e)[names(e) == "source"] <- "src"
names(e)[names(e) == "target"] <- "tgt"
nd <- suppressMessages(read_excel(XLSX, sheet = "nodes_坐标"))
V  <- unique(nd$id)

mp <- read.csv(MAP, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
type2cat <- setNames(mp[["归入类别"]], mp[["原始关系类型"]])
e$类别 <- type2cat[e$relationship_type]
stopifnot(!any(is.na(e$类别)))

simplify_pairs <- function(df) {
  a <- pmin(df$src, df$tgt); b <- pmax(df$src, df$tgt)
  d <- data.frame(a = a, b = b)
  d <- d[!duplicated(paste(a, b)) & a != b, ]
  d
}

build <- function(pairs) {
  g <- graph_from_data_frame(pairs, directed = FALSE,
                             vertices = data.frame(name = V))
  g
}

deg <- function(g) { d <- degree(g); d[V] }
clus <- function(g) {
  v <- which(degree(g) >= 2)
  if (length(v) < 3) return(NA_real_)
  mean(transitivity(g, type = "local", vids = v), na.rm = TRUE)
}

all_pairs <- simplify_pairs(e)
g_all <- build(all_pairs)

d_all <- deg(g_all)
c_all <- clus(g_all)
cat(sprintf("全局：节点 %d，去重边 %d，度均值 %.3f，聚类均值 %.4f\n",
            length(V), ecount(g_all), mean(d_all), c_all))

SIX <- c("政治系统", "请法往来", "译场协作", "文本著作", "师承法脉", "同门寺务")

rows <- list()
for (k in SIX) {
  p <- simplify_pairs(e[e$类别 == k, ])
  g <- build(p)
  d <- deg(g)
  c <- clus(g)
  ks <- suppressWarnings(ks.test(d, d_all))
  dg <- sort(degree(g), decreasing = TRUE)
  rows[[k]] <- data.frame(
    网络 = k,
    去重边 = ecount(g),
    密度 = round(2 * ecount(g) / (length(V) * (length(V) - 1)), 4),
    度均值 = round(mean(d), 3),
    聚类均值 = round(c, 3),
    相对全局聚类差 = round(c - c_all, 3),
    KS_D = round(as.numeric(ks$statistic), 3),
    澄观度 = as.integer(d["MO00"]),
    澄观排名 = as.integer(which(names(dg) == "MO00")),
    check.names = FALSE
  )
}
tab <- do.call(rbind, rows)
dg_all <- sort(degree(g_all), decreasing = TRUE)
tab <- rbind(data.frame(网络 = "全局网络", 去重边 = ecount(g_all),
                        密度 = round(2 * ecount(g_all) / (length(V) * (length(V) - 1)), 4),
                        度均值 = round(mean(d_all), 3),
                        聚类均值 = round(c_all, 3),
                        相对全局聚类差 = 0,
                        KS_D = 0,
                        澄观度 = as.integer(d_all["MO00"]),
                        澄观排名 = as.integer(which(names(dg_all) == "MO00")),
                        check.names = FALSE), tab)

write.csv(tab, file.path(OUT, "tbl-4-8-subnet-compare.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
print(tab)
cat("已写：", file.path(OUT, "tbl-4-8-subnet-compare.csv"), "\n")
