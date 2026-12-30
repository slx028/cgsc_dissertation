# F2 中等层（约 7 分钟）：ERGM 拟合优度与 MCMC 诊断
# 由 21 个分段脚本归并而成；各段以 local() 包裹，互不污染命名空间。
# 依赖：同目录 nodes85+edges(p1-p4).xlsx、ch01_关系类型_66to6_映射.csv；输出至 _output
suppressPackageStartupMessages({library(readxl)})

# ========== 来源：28DW_CGSC_v1.0_ch05_第二节_ERGM拟合优度与MCMC收敛.R ==========
local({
##########################################################
# 28DW_CGSC_v1.0_ch05_第二节_ERGM拟合优度与MCMC收敛.R
#   目的：表8-15（ERGM 拟合优度）与表8-16（MCMC 收敛诊断），按现行 B 段口径重算
#   口径：85 节点 / 746 记录；模型 edges + mutual + nodecov(pol_embed) + edgecov(距离 km)
#         四期各拟合一次；gof 检验项 model / degree / espartners / distance
#         MCMC：burnin 10000、interval 2000、samplesize 20000（旧脚本 040gis 同量级）
##########################################################

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(ergm); library(network); library(geosphere); library(readxl); library(coda)
})

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.2"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output")
LOG <- file.path(BASE, "_output", "运行日志_28DW.txt")
say <- function(...) { t <- paste0(...); cat(t, "\n"); cat(t, "\n", file = LOG, append = TRUE) }

nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE, fileEncoding = "GB18030",
                  check.names = FALSE)
ids <- as.character(nodes$ID); idn <- as.character(nodes$身份)

nt <- as.data.frame(readxl::read_excel(XLSX, sheet = "nodes_total"))
nt$csv_id <- NA_character_
for (i in seq_len(nrow(nt))) {
  if (nt$id_CB_HSNA[i] %in% ids) nt$csv_id[i] <- nt$id_CB_HSNA[i]
  else if (nt$id[i] %in% ids) nt$csv_id[i] <- nt$id[i]
}
bridge <- data.frame(MO = nt$id, csv_id = nt$csv_id, stringsAsFactors = FALSE)
e <- as.data.frame(readxl::read_excel(XLSX, sheet = "edges_746"))
e$Source <- bridge$csv_id[match(e$source, bridge$MO)]
e$Target <- bridge$csv_id[match(e$target, bridge$MO)]
e$period <- as.character(e$period)

lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
D <- matrix(0, length(ids), length(ids))
for (i in seq_along(ids)) for (j in seq_along(ids)) if (i != j)
  D[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
D <- (D + t(D)) / 2

build_net <- function(period = NULL) {
  sub <- if (is.null(period)) e else e[e$period == period, ]
  net <- network::network.initialize(length(ids), directed = TRUE)
  network::network.vertex.names(net) <- ids
  network::set.vertex.attribute(net, "identity", idn)
  for (i in seq_len(nrow(sub))) {
    if (sub$Source[i] == sub$Target[i]) next
    fi <- which(ids == sub$Source[i]); ti <- which(ids == sub$Target[i])
    net[fi, ti] <- 1
    if (sub$relationship_dir[i] == "Undirected") net[ti, fi] <- 1
  }
  net
}

net_all <- build_net(NULL)
adj <- as.matrix(net_all)
und <- ((adj + t(adj)) > 0) * 1; diag(und) <- 0
pol_embed <- as.numeric(und %*% (2 * as.numeric(idn == "皇帝") + 1 * as.numeric(idn == "官员")))
network::set.vertex.attribute(net_all, "pol_embed", pol_embed)

PERIODS <- c("P1", "P2", "P3", "P4")
SPAN <- c(P1 = "738-768", P2 = "769-799", P3 = "800-810", P4 = "811-839")

gof_rows <- list(); mcmc_rows <- list()

for (k in seq_along(PERIODS)) {
  p <- PERIODS[k]
  sub <- e[e$period == p, ]
  vid <- sort(unique(c(which(ids %in% sub$Source), which(ids %in% sub$Target))))
  sn <- network::get.inducedSubgraph(net_all, v = vid)
  network::set.network.attribute(sn, "dist_sub", D[vid, vid, drop = FALSE])
  say("\n== ", p, "(", SPAN[[p]], ") 节点 ", length(vid), " ==")

  fit <- ergm(sn ~ edges + mutual + nodecov("pol_embed") + edgecov("dist_sub"),
              control = control.ergm(seed = 20261130 + k, MCMC.burnin = 10000,
                                     MCMC.interval = 2000, MCMC.samplesize = 20000))

  ## ---- gof：model statistics；pval.model 按列主序存放 obs/min/mean/max/p ----
  gc_ <- control.gof.ergm(nsim = 100, seed = 20261130 + k)
  g <- tryCatch(gof(fit, GOF = ~ model, control = gc_),
                error = function(err) { say("  gof 失败：", conditionMessage(err)); NULL })
  if (!is.null(g)) {
    v <- as.numeric(g$pval.model)
    nm <- rownames(summary(fit)$coefficients)
    nS <- length(nm)
    if (length(v) == 5 * nS) {
      obs <- v[seq_len(nS)]
      mn <- v[nS + seq_len(nS)]
      me <- v[2 * nS + seq_len(nS)]
      mx <- v[3 * nS + seq_len(nS)]
      pv <- v[4 * nS + seq_len(nS)]
      gof_rows[[p]] <- data.frame(
        时期 = p, 时间跨度 = SPAN[[p]], 统计量 = nm,
        观测值 = sprintf("%.3f", obs), 模拟最小值 = sprintf("%.3f", mn),
        模拟均值 = sprintf("%.3f", me), 模拟最大值 = sprintf("%.3f", mx),
        MC_p值 = sprintf("%.3f", pv),
        判定 = ifelse(pv >= 0.05, "拟合良好", ifelse(pv >= 0.01, "边缘", "拒绝")),
        stringsAsFactors = FALSE, check.names = FALSE)
      say("  gof：", paste(nm, sprintf("%.3f", pv), sep = "=", collapse = "  "))
    } else {
      say("  gof 返回长度异常：", length(v))
    }
  }

  ## ---- MCMC 收敛 ----
  smp <- tryCatch(fit$sample, error = function(err) NULL)
  ess <- ac1 <- NA_real_; nsmp <- NA_real_
  if (!is.null(smp)) {
    nsmp <- nrow(as.matrix(smp))
    ess  <- tryCatch(as.numeric(min(coda::effectiveSize(smp))), error = function(e) NA_real_)
    ac1  <- tryCatch({ ch <- as.matrix(smp)[, 1]
                       max(abs(acf(ch, plot = FALSE)$acf[-1])) }, error = function(e) NA_real_)
  }
  cf <- summary(fit)$coefficients
  for (i in seq_len(nrow(cf))) {
    mcmc_rows[[paste(p, i)]] <- data.frame(
      时期 = p, 参数 = rownames(cf)[i],
      估计值 = round(cf[i, 1], 4), 标准误 = round(cf[i, 2], 4),
      z值 = round(cf[i, 4], 2),
      p值 = ifelse(cf[i, 5] < 0.001, "<0.001", sprintf("%.3f", cf[i, 5])),
      MCMC样本量 = nsmp, 最小有效样本量 = round(ess, 1), 最大自相关 = round(ac1, 3),
      stringsAsFactors = FALSE, check.names = FALSE)
  }
  say("  ", p, " 拟合完成；ESS=", round(ess, 1), " 自相关=", round(ac1, 3))
}

t15 <- do.call(rbind, gof_rows)
if (!is.null(t15)) {
  rownames(t15) <- NULL
  write.csv(t15, file.path(OUT, "tbl-8_15.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
t16 <- do.call(rbind, mcmc_rows)
rownames(t16) <- NULL
write.csv(t16, file.path(OUT, "tbl-8_16.csv"), row.names = FALSE, fileEncoding = "UTF-8")

say("\n[tbl-8_15]"); print(t15)
say("\n[tbl-8_16]"); print(t16)
say("\n已写出 tbl-8_15.csv / tbl-8_16.csv → ", OUT)

})
