# ============================================================================
# ch04 第四节　四期网络中澄观的三项指标（补 fourperiods.csv 所缺的三列）
# 输入：_input/nodes85+edges(p1-p4).xlsx（P1–P4 的 *_nodes / *_edges）
# 输出：_output/tbl-4-5-cg-period.csv（期别、节点数、去重边、密度、
#       澄观介数、澄观度、澄观约束系数）
# 口径：按期建无向简单图（同对只留一条边、去自环），节点取该期 nodes 表。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(readxl); library(igraph) })

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")

XLSX <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
PERIODS <- c("P1", "P2", "P3", "P4")
NAMES <- c(P1 = "P1 积累期", P2 = "P2 转型期", P3 = "P3 输出期", P4 = "P4 固化期")
SPAN  <- c(P1 = "738—768", P2 = "769—799", P3 = "800—810", P4 = "811—839")

rows <- list()
for (p in PERIODS) {
  nd <- suppressMessages(read_excel(XLSX, sheet = paste0(p, "_nodes")))
  ed <- suppressMessages(read_excel(XLSX, sheet = paste0(p, "_edges")))
  names(ed)[names(ed) == "source"] <- "src"
  names(ed)[names(ed) == "target"] <- "tgt"
  # 顶点取“当期有边节点”，与 fourperiods.csv 口径一致
  V <- union(ed$src, ed$tgt)
  a <- pmin(ed$src, ed$tgt); b <- pmax(ed$src, ed$tgt)
  pr <- data.frame(a = a, b = b)
  pr <- pr[!duplicated(paste(a, b)) & a != b, ]
  g <- graph_from_data_frame(pr, directed = FALSE, vertices = data.frame(name = V))
  n <- vcount(g); m <- ecount(g)
  rows[[p]] <- data.frame(
    时期 = NAMES[[p]],
    时间跨度 = SPAN[[p]],
    节点数 = n,
    边数 = m,
    网络密度 = round(2 * m / (n * (n - 1)), 3),
    澄观介数中心性 = round(betweenness(g, normalized = TRUE)["MO00"], 3),
    澄观度中心性 = as.integer(degree(g)["MO00"]),
    澄观约束系数 = round(constraint(g)["MO00"], 3),
    check.names = FALSE
  )
  cat(sprintf("%s：n=%d m=%d 密集%.3f 介数%.3f 度%d 约束%.3f\n",
              p, n, m, 2 * m / (n * (n - 1)),
              betweenness(g, normalized = TRUE)["MO00"],
              degree(g)["MO00"], constraint(g)["MO00"]))
}
tab <- do.call(rbind, rows)
write.csv(tab, file.path(OUT, "tbl-4-5-cg-period.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("已写：", file.path(OUT, "tbl-4-5-cg-period.csv"), "\n")
