# ============================================================
# DW_CGSC_v1.0_ch05_第三节三重机制ERGM_85节点.R
# 用途：把正文所称“互惠性（mutual）、身份同质性（nodematch）、
#       政治嵌入（nodecov）”三重机制，按 85 节点 / 746 条记录重估，
#       供正文回填，取代旧稿 mutual=2.38、nodematch=1.92、nodecov=0.42。
#
# 口径：
#   节点 85（僧 46 / 官 30 / 皇 9）；关系记录 746（四期合并，累积静态网络）
#   同一有序点对只留一条弧；relationship_dir = Undirected 者补反向弧
#   身份同质性用三层身份（僧人/官员/皇帝），非“僧人 vs 非僧人”
#   政治嵌入（pol_embed）= 该节点在全期无向图中的政治性邻人得分：
#       与皇帝相邻计 2，与官员相邻计 1（皇帝权重取 2，因帝为庇护授予者）
#
# 模型：
#   M1 = edges + mutual
#   M2 = M1 + nodematch("identity")
#   M3 = M2 + nodecov("pol_embed")          ← 正文“三重机制”即此模型
#   M4 = M3 + gwesp(0.25, fixed) + edgecov(geo_pol) + edgecov(cg_geo)
#        （仅供与三模型 A/B/C 对照，非正文引用）
#
# 输出：_output/output_三重机制ERGM/
#   三重机制系数.csv、三重机制AIC.csv、网络与节点描述.csv、运行日志.txt
# ============================================================

options(stringsAsFactors = FALSE)
pkgs <- c("ergm", "network", "sna", "geosphere", "readxl")
for (p in pkgs) if (!require(p, character.only = TRUE, quietly = TRUE)) {
  install.packages(p, repos = "https://cloud.r-project.org"); library(p, character.only = TRUE)
}

BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.3"
XLSX <- file.path(BASE, "nodes85+edges(p1-p4).xlsx")
NODES_CSV <- file.path(BASE, "chengguan_nodes_cleaned_85.csv")
OUT <- file.path(BASE, "_output/output_三重机制ERGM")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

LOG <- file.path(OUT, "运行日志.txt")
TXT <- file.path(BASE, "04DW_CGSC_v1.0_ch05_第三节三重机制ERGM_85节点.txt")
con_sink <- file(TXT, open = "wt", encoding = "UTF-8")
sink(con_sink, split = TRUE)
log_lines <- character(0)
say <- function(...) {
  txt <- paste0(...); log_lines <<- c(log_lines, txt); cat(txt, "\n")
}
say("========================================")
say("ch05 第三节 三重机制 ERGM（85 节点 / 746 记录）")
say("运行时间：", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("========================================")

# ---- 1. 节点与边 ----
nodes <- read.csv(NODES_CSV, stringsAsFactors = FALSE,
                  fileEncoding = "GB18030", check.names = FALSE)
stopifnot(nrow(nodes) == 85)
ids <- as.character(nodes$ID)
say("身份分布：", paste(names(table(nodes$身份)), as.integer(table(nodes$身份)),
                        sep = "=", collapse = "  "))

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
stopifnot(!any(is.na(e$Source)), !any(is.na(e$Target)))
say("边表行数：", nrow(e))

# ---- 2. 累积静态网络 ----
net <- network.initialize(85, directed = TRUE)
network.vertex.names(net) <- ids
set.vertex.attribute(net, "identity", as.character(nodes$身份))
for (i in seq_len(nrow(e))) {
  a <- e$Source[i]; b <- e$Target[i]
  if (a == b) next
  fi <- which(ids == a); ti <- which(ids == b)
  net[fi, ti] <- 1
  if (e$relationship_dir[i] == "Undirected") net[ti, fi] <- 1
}
adj <- as.matrix(net)
say("有向弧数：", sum(adj), "；密度：", round(sum(adj) / (85 * 84), 4))
say("互惠对数（sna::mutuality）：", round(unname(sna::mutuality(net)), 1))
say("传递性（sna::gtrans, digraph）：", round(unname(sna::gtrans(net)), 3))

# ---- 3. 政治嵌入（nodecov）----
# 全期无向图：皇帝邻人 ×2，官员邻人 ×1
und <- ((adj + t(adj)) > 0) * 1
diag(und) <- 0
idn <- as.character(nodes$身份)
w_emp <- as.numeric(idn == "皇帝")
w_off <- as.numeric(idn == "官员")
pol_embed <- as.numeric(und %*% (2 * w_emp + 1 * w_off))
set.vertex.attribute(net, "pol_embed", pol_embed)
# 所属道（用于 nodematch 之空间同质性；NA 统一记为“未详”）
circ_att <- as.character(nodes$Circuit)
circ_att[is.na(circ_att) | circ_att == ""] <- "未详"
set.vertex.attribute(net, "circuit_att", circ_att)
say("政治嵌入：min=", min(pol_embed), " max=", max(pol_embed),
    " 均值=", round(mean(pol_embed), 2), "；澄观=",
    pol_embed[which(ids == "A001755")])

# ---- 4. 地理协变量（与三模型 A/B/C 同尺度：ln(d+1)）----
lon <- as.numeric(nodes$Longitude); lat <- as.numeric(nodes$Latitude)
d <- matrix(0, 85, 85)
for (i in 1:85) for (j in 1:85) if (i != j)
  d[i, j] <- geosphere::distHaversine(c(lon[i], lat[i]), c(lon[j], lat[j])) / 1000
d <- (d + t(d)) / 2
logd <- log(d + 1)
pol <- as.numeric(nodes$Political_Status)
polm <- outer(pol, pol, function(x, y) (x + y) / 2)
set.network.attribute(net, "geo_pol", logd * (1 - polm))
cg <- matrix(0, 85, 85)
cgidx <- which(ids == "A001755")
cg[cgidx, ] <- 1; cg[, cgidx] <- 1; cg[cgidx, cgidx] <- 0
set.network.attribute(net, "cg_geo", logd * cg)

# ---- 5. 四模型 ----
forms <- list(
  M1 = net ~ edges + mutual,
  M2 = net ~ edges + mutual + nodematch("identity"),
  M3 = net ~ edges + mutual + nodematch("identity") + nodecov("pol_embed"),
  M4 = net ~ edges + mutual + nodematch("identity") + nodecov("pol_embed") +
              gwesp(0.25, fixed = TRUE) + edgecov("geo_pol") + edgecov("cg_geo"),
  M5 = net ~ edges + mutual + nodematch("identity") + nodematch("circuit_att") +
              nodecov("pol_embed")
)

fit_rows <- list(); coef_rows <- list()
for (k in seq_along(forms)) {
  nm <- names(forms)[k]
  say("\n拟合 ", nm, " ...")
  fit <- tryCatch(
    ergm(forms[[k]], control = control.ergm(seed = 20261113 + k,
                                            MCMC.burnin = 10000,
                                            MCMC.interval = 100,
                                            MCMC.samplesize = 2000)),
    error = function(err) { say("  ERR ", nm, "：", conditionMessage(err)); NULL })
  if (is.null(fit)) next
  s <- summary(fit)
  fit_rows[[length(fit_rows) + 1]] <- data.frame(
    模型 = nm, AIC = round(s$aic, 1), BIC = round(s$bic, 1),
    logLik = round(as.numeric(logLik(fit)), 1),
    参数数 = length(coef(fit)), 收敛 = "成功", stringsAsFactors = FALSE)
  cf <- s$coefficients
  coef_rows[[length(coef_rows) + 1]] <- data.frame(
    模型 = nm, 项 = rownames(cf),
    估计值 = round(cf[, 1], 3), 标准误 = round(cf[, 2], 3),
    z值 = round(cf[, 4], 2), P值 = signif(cf[, 5], 4),
    MCMC百分比 = round(cf[, 3], 2), stringsAsFactors = FALSE)
  say(sprintf("  %s 完成：AIC=%.1f  BIC=%.1f", nm, s$aic, s$bic))
}

fit_tab <- do.call(rbind, fit_rows)
coef_tab <- do.call(rbind, coef_rows)
write.csv(fit_tab, file.path(OUT, "三重机制AIC.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(coef_tab, file.path(OUT, "三重机制系数.csv"), row.names = FALSE, fileEncoding = "UTF-8")

desc <- data.frame(
  节点数 = 85, 关系记录 = nrow(e), 有向弧 = sum(adj),
  密度 = round(sum(adj) / (85 * 84), 4),
  互惠对 = round(unname(sna::mutuality(net)), 1),
  传递性 = round(unname(sna::gtrans(net)), 3),
  政治嵌入_最小 = min(pol_embed), 政治嵌入_最大 = max(pol_embed),
  政治嵌入_均值 = round(mean(pol_embed), 2),
  政治嵌入_澄观 = pol_embed[which(ids == "A001755")],
  stringsAsFactors = FALSE)
write.csv(desc, file.path(OUT, "网络与节点描述.csv"), row.names = FALSE, fileEncoding = "UTF-8")

say("\nAIC：\n"); print(fit_tab)
say("\n系数：\n"); print(coef_tab)
say("\n输出目录：", OUT)
writeLines(log_lines, LOG, useBytes = TRUE)
sink(); close(con_sink)
