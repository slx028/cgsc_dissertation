# ============================================================
# DW_CGSC_v1.0_ch04_分形维数_六类
# 盒覆盖法（compact box burning）测算 85 节点网络及其六类关系子网的分形维数
#
# 口径：无向简单图——同一对人物只保留一条边，方向忽略；
#       与 ch05 第五节一致。六类归并按 ch01_关系类型_66to6_映射.csv。
# 方法：对半径 r（盒径），以“覆盖未覆盖节点最多者优先”的贪心法求盒数 N_B(r)；
#       取 N_B 介于 2 与 n/2 的 r 段作 log-log 线性拟合，d_B = -斜率。
#
# 输出：_code chapter/ch04/_output/分形维数/
#   六类与全局_盒覆盖.csv / 六类与全局_分形维数.csv / 运行日志由调用方重定向
# ============================================================
options(stringsAsFactors = FALSE)
pkgs <- c("readxl", "igraph")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.1"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
MAP  <- "D:/cgsc_dissertation/_code chapter/ch04/_input/ch01_关系类型_66to6_映射.csv"
OUT  <- "D:/cgsc_dissertation/_code chapter/ch04/_output/分形维数"
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

SIX <- c("政治系统", "请法往来", "译场协作", "文本著作", "师承法脉", "同门寺务")

e <- readxl::read_excel(XLSX, sheet = "edges_746")
names(e)[names(e) == "source"] <- "src"
names(e)[names(e) == "target"] <- "tgt"
mp <- read.csv(MAP, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
type2cat <- setNames(mp[["归入类别"]], mp[["原始关系类型"]])
e$类别 <- type2cat[e$relationship_type]
stopifnot(!any(is.na(e$类别)), nrow(e) == 746)

nodes <- readxl::read_excel(XLSX, sheet = "nodes_坐标")
V <- unique(nodes$id)
cat("节点数:", length(V), " 边数:", nrow(e), "\n")

# 无向简单图：同一条目按无向对去重
simplify_pairs <- function(df) {
  a <- pmin(df$src, df$tgt); b <- pmax(df$src, df$tgt)
  key <- paste(a, b, sep = "|")
  df2 <- data.frame(a = a, b = b, key = key)
  df2 <- df2[!duplicated(df2$key) & df2$a != df2$b, ]
  df2
}

build_graph <- function(df) {
  pr <- simplify_pairs(df)
  g <- igraph::graph_from_data_frame(data.frame(from = pr$a, to = pr$b),
                                     directed = FALSE, vertices = data.frame(name = V))
  g
}

box_covering <- function(g) {
  if (igraph::ecount(g) == 0) return(NULL)
  D <- igraph::distances(g, mode = "all")
  D[is.infinite(D)] <- Inf
  n <- igraph::vcount(g)
  dmax <- suppressWarnings(max(D[is.finite(D)]))
  if (!is.finite(dmax)) dmax <- 1
  res <- data.frame()
  for (r in seq_len(ceiling(dmax))) {
    covered <- rep(FALSE, n); nb <- 0L
    while (!all(covered)) {
      unc <- which(!covered)
      gain <- vapply(unc, function(u) sum(!covered & D[u, ] < r), numeric(1))
      u <- unc[which.max(gain)]
      covered <- covered | (D[u, ] < r)
      nb <- nb + 1L
    }
    res <- rbind(res, data.frame(r = r, Nb = nb, n = n, edges = igraph::ecount(g)))
  }
  res
}

fit_dim <- function(bc) {
  if (is.null(bc) || nrow(bc) < 3) return(c(dB = NA, r2 = NA, rmin = NA, rmax = NA))
  n <- bc$n[1]
  sel <- bc[bc$Nb >= 2 & bc$Nb <= n / 2, ]
  if (nrow(sel) < 3) sel <- bc[bc$Nb >= 2, ]
  if (nrow(sel) < 3) return(c(dB = NA, r2 = NA, rmin = NA, rmax = NA))
  m <- lm(log(Nb) ~ log(r), data = sel)
  c(dB = round(-unname(coef(m)[2]), 3), r2 = round(summary(m)$r.squared, 3),
    rmin = min(sel$r), rmax = max(sel$r))
}

g_all <- build_graph(e)
bc_all <- box_covering(g_all)
cat("\n=== 全局网络 ===\n"); print(bc_all)
fd_all <- fit_dim(bc_all)
cat("全局 d_B:", fd_all, "\n")

rows <- list(); bcs <- list()
for (cl in SIX) {
  g <- build_graph(e[e$类别 == cl, ])
  bc <- box_covering(g)
  cat("\n=== ", cl, " ===\n", sep = ""); print(bc)
  fd <- fit_dim(bc)
  rows[[length(rows) + 1]] <- data.frame(
    网络 = cl, 边数_记录 = sum(e$类别 == cl), 节点数 = if (is.null(bc)) NA else igraph::vcount(g),
    去重边 = if (is.null(bc)) NA else igraph::ecount(g),
    分形维数 = fd["dB"], R2 = fd["r2"], 拟合起点r = fd["rmin"], 拟合终点r = fd["rmax"])
  if (!is.null(bc)) bcs[[cl]] <- transform(bc, 网络 = cl)
}
rows <- rbind(data.frame(网络 = "全局网络", 边数_记录 = nrow(e), 节点数 = igraph::vcount(g_all),
                         去重边 = igraph::ecount(g_all), 分形维数 = fd_all["dB"], R2 = fd_all["r2"],
                         拟合起点r = fd_all["rmin"], 拟合终点r = fd_all["rmax"]),
              do.call(rbind, rows))

cat("\n=== 汇总 ===\n"); print(rows)
write.csv(rows, file.path(OUT, "六类与全局_分形维数.csv"), row.names = FALSE, fileEncoding = "UTF-8")
bc_all$网络 <- "全局网络"
write.csv(rbind(bc_all, do.call(rbind, bcs)), file.path(OUT, "六类与全局_盒覆盖.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("\n输出目录:", OUT, "\n")
