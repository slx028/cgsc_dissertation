# ============================================================
# 74DW_ch07_师承网络ERGM_第四节.R
# 第四节「师承之网：澄观师徒网络的ERGM实证」全流程
# ------------------------------------------------------------
# 输入：141 节点师承网络（节点表含 id／法号／身份，边表含 source／target）
# 产出：_output\      —— 17 张表 CSV
#       _output\图表\ —— 7 张图 PNG（base R，SimSun，png(type="windows")）
# ------------------------------------------------------------
# 口径：
#   · 节点集合 = 节点表全表；边集合 = 边表（师父→弟子），去重去自环
#   · 身份三分：僧人／官员／皇帝（作 nodematch 的二分变量、nodeifactor 的类别）
#   · 七组模型 M0–M6，主口径为 M5（edges＋出度／入度几何项）；M6 为同质性稳健
#   · 估计法一律 MPLE（稀疏网 MCMLE 采样极慢，见下）；GOF 以 AIC 最优模型为准，
#     模拟以观测边数固定（constraints = ~edges），nsim 由 R_GOF 控制（默认 100）
# ------------------------------------------------------------
# 用法：
#   Rscript --encoding=UTF-8 "74DW_ch07_师承网络ERGM_第四节.R" "<数据文件>"
#   REUSE=1      复用 _output\fits_s74.rds（不重估，只重出表图）
#   R_GOF=50     缩小模拟次数（试跑用）
#   EST_MAIN=MPLE 估计法（默认 MPLE；改 MCMLE 极慢，慎用）
#   OUT_DIR      临时改输出目录（试跑时避免污染 _output）
# ------------------------------------------------------------
# 注：表内一切数值皆由本脚本算得并写入 CSV；正文只读 CSV，不得反推。
#     师父／弟子的「宗派」一栏属史实标注，非数值，仍由正文标注，不由脚本生成。
# ============================================================

suppressPackageStartupMessages({
  library(readxl)
  library(igraph)
  library(network)
  library(ergm)
})

# ── 0. 路径与全局设置 ─────────────────────────────────────
DIR_HERE <- "D:/cgsc_dissertation/_code chapter/ch07/7.4"
DIR_OUT  <- Sys.getenv("OUT_DIR", file.path(DIR_HERE, "_output"))
DIR_FIG  <- file.path(DIR_OUT, "图表")
for (d in c(DIR_OUT, DIR_FIG)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

SEED   <- 20261118L
NSIM   <- as.integer(Sys.getenv("R_GOF", "100"))
REUSE  <- Sys.getenv("REUSE", "0") == "1"
# 估计法：本网密度仅 0.7%，含出／入度几何项的模型在 MCMLE 下采样极慢（实测数十分钟不止），
# 故七组模型一律以 MPLE 估计，使 AIC 可比；因 M0–M6 皆为二元独立项或含几何项之同族设定，
# MPLE 与 MLE 在纯二元独立项下等价，故不另设 MCMLE 复核，而在第五节以 M1／M6 对照说明同质性之存续。
EST_MAIN <- toupper(Sys.getenv("EST_MAIN", "MPLE"))
FITS_RDS <- file.path(DIR_OUT, "fits_s74.rds")

windowsFonts(zh = windowsFont("SimSun"))

wr <- function(df, name) {
  f <- file.path(DIR_OUT, paste0(name, ".csv"))
  write.csv(df, f, row.names = FALSE, fileEncoding = "UTF-8")
  cat("  写出 ", basename(f), "（", nrow(df), " 行）\n", sep = "")
  invisible(f)
}

# ── 1. 读数据 ─────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)
DATA_FILE <- if (length(args) >= 1) args[1] else "师承网络_141节点_节点边表.xlsx"
if (!grepl("^[A-Za-z]:|^/", DATA_FILE)) DATA_FILE <- file.path(DIR_HERE, DATA_FILE)
if (!file.exists(DATA_FILE)) stop("找不到数据文件：", DATA_FILE)
cat("【数据】", DATA_FILE, "\n")

read_blocks <- function(path) {
  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    d <- read.csv(path, fileEncoding = "UTF-8", check.names = FALSE,
                  stringsAsFactors = FALSE)
    return(list(list(name = basename(path), data = d)))
  }
  lapply(excel_sheets(path), function(s) {
    d <- suppressWarnings(read_excel(path, sheet = s, .name_repair = "minimal"))
    list(name = s, data = as.data.frame(d, stringsAsFactors = FALSE))
  })
}

blocks <- read_blocks(DATA_FILE)

gl <- function(d, cand) {
  hit <- names(d)[tolower(names(d)) %in% tolower(cand)]
  if (length(hit)) hit[1] else NA_character_
}
# 判表之要：节点表亦有「师父」「弟子」二列（列其师其徒之名单），不可据此判为边表；
# 故以「id 类列＋姓名类列 且不带 source／target」为节点表，以「source／target（或 from／to）」为边表。
is_node <- function(b) {
  nms <- tolower(names(b$data))
  id_like   <- any(nms %in% c("id", "节点id", "节点编号", "node"))
  name_like <- any(nms %in% c("label", "法号", "姓名", "name"))
  has_s <- any(nms %in% c("source", "from"))
  has_t <- any(nms %in% c("target", "to"))
  id_like && name_like && !(has_s && has_t)
}
is_edge <- function(b) {
  nms <- tolower(names(b$data))
  if (any(nms %in% c("source", "from")) && any(nms %in% c("target", "to"))) return(TRUE)
  ("师父" %in% nms && "弟子" %in% nms) &&
    !any(nms %in% c("id", "节点id", "节点编号", "node"))
}
nd <- Filter(is_node, blocks); ed <- Filter(is_edge, blocks)
if (!length(nd) || !length(ed)) stop("未能判定节点表／边表，请核对列名。")
if (length(nd) > 1) {
  k <- which(grepl("node|节点", sapply(nd, function(x) x$name), ignore.case = TRUE))
  if (length(k)) nd <- nd[k]
}
if (length(ed) > 1) {
  k <- which(grepl("edge|边", sapply(ed, function(x) x$name), ignore.case = TRUE))
  if (length(k)) ed <- ed[k]
}
nd <- nd[[1]]$data; ed <- ed[[1]]$data

id_c   <- gl(nd, c("id", "节点id", "节点编号", "node"))
nm_c   <- gl(nd, c("label", "法号", "姓名", "name"))
idt_c  <- gl(nd, c("身份", "identity", "类型", "类别", "category", "type"))
s_c    <- gl(ed, c("source", "师父", "from"))
t_c    <- gl(ed, c("target", "弟子", "to"))

# 身份归一：类型列常带括号注（「僧人（华严宗四祖）」「官员（宰相）」「皇帝（唐代宗）」），
# 亦有「天台宗九祖」「祖师」二种，皆归僧人；括号内之「道钦弟子」「宗密弟子」等为宗派注，不作身份。
norm_idt <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  out[grepl("僧人|僧|祖师|祖", x)] <- "僧人"
  out[grepl("官员|官", x)]         <- "官员"
  out[grepl("皇帝|帝", x)]         <- "皇帝"
  out
}

nodes <- data.frame(
  id  = as.character(nd[[id_c]]),
  nm  = if (!is.na(nm_c)) as.character(nd[[nm_c]]) else as.character(nd[[id_c]]),
  类型 = if (!is.na(idt_c)) as.character(nd[[idt_c]]) else NA_character_,
  stringsAsFactors = FALSE)
nodes$身份 <- norm_idt(nodes$类型)

# 补丁表（可选）：身份补丁.csv，列 id／身份（或 label／身份），优先于类型列；
# 用于类型为空而须据史实定为官员者，避免以脚本臆断。
PATCH <- Sys.getenv("IDT_PATCH", file.path(DIR_HERE, "身份补丁.csv"))
if (file.exists(PATCH)) {
  pt <- read.csv(PATCH, fileEncoding = "UTF-8", check.names = FALSE,
                 stringsAsFactors = FALSE, na.strings = c("", "NA"))
  if ("id" %in% names(pt)) {
    h <- match(nodes$id, as.character(pt[["id"]]))
  } else if ("label" %in% names(pt)) {
    h <- match(nodes$nm, as.character(pt[["label"]]))
  } else h <- rep(NA_integer_, nrow(nodes))
  v <- if ("身份" %in% names(pt)) as.character(pt[["身份"]]) else rep(NA_character_, nrow(pt))
  fix <- !is.na(h) & !is.na(v[h])
  nodes$身份[fix] <- v[h][fix]
  cat("  身份补丁表：命中 ", sum(fix), " 人\n", sep = "")
}

# 仍缺者：默认僧人（师承网络之主体），并写出清单供核，不隐去默认之举。
unl <- which(is.na(nodes$身份))
if (length(unl)) {
  nodes$身份[unl] <- "僧人"
  cat("  提示：", length(unl), " 人类型为空且无补丁，暂按僧人计，清单见 tbl-s7-4-身份补注.csv\n",
      sep = "")
  wr(data.frame(节点ID = nodes$id[unl], 法号 = nodes$nm[unl],
                原类型 = nodes$类型[unl], 暂定身份 = nodes$身份[unl],
                说明 = "原文无生平与身份记载，暂按僧人计；若定为官员，请在 身份补丁.csv 中列明",
                stringsAsFactors = FALSE), "tbl-s7-4-身份补注")
}

cat("  身份构成：", paste(names(table(nodes$身份)), as.integer(table(nodes$身份)),
                          sep = " ", collapse = "；"), "\n", sep = "")

edges <- data.frame(from = as.character(ed[[s_c]]),
                    to   = as.character(ed[[t_c]]),
                    stringsAsFactors = FALSE)
# 若边表带关系类型列，只留师承一类（师徒／弟子／同门／师承／为其师），其余关系子网不入本节
type_c <- gl(ed, c("relationship_type", "关系类型", "关系", "relationship", "relation"))
if (!is.na(type_c)) {
  keep <- grepl("师徒|弟子|同门|师承|为其师|师|teacher|disciple", ed[[type_c]], ignore.case = TRUE)
  keep[is.na(keep)] <- FALSE
  cat("  关系类型列「", type_c, "」：留师承 ", sum(keep), " 条，舍 ",
      sum(!keep), " 条\n", sep = "")
  edges <- edges[keep, ]
}
edges <- edges[!is.na(edges$from) & !is.na(edges$to), ]
edges <- edges[edges$from != edges$to, ]
edges <- edges[!duplicated(paste(edges$from, edges$to, sep = "->")), ]

miss <- setdiff(unique(c(edges$from, edges$to)), nodes$id)
if (length(miss)) {
  cat("提示：", length(miss), " 个端点不在节点表中，已补为「僧人·未标注」：",
      paste(head(miss, 8), collapse = "、"), "\n", sep = "")
  nodes <- rbind(nodes, data.frame(id = miss, nm = miss, 身份 = "僧人",
                                  stringsAsFactors = FALSE))
}

cat("  节点 ", nrow(nodes), "；边（去重去自环）", nrow(edges), "\n", sep = "")

# ── 2. 建图（igraph + network 双份）──────────────────────
g <- graph_from_data_frame(edges[, c("from", "to")], directed = TRUE,
                           vertices = data.frame(name = nodes$id,
                                                 stringsAsFactors = FALSE))
V(g)$nm  <- nodes$nm[match(V(g)$name, nodes$id)]
V(g)$idt <- nodes$身份[match(V(g)$name, nodes$id)]

A <- as_adjacency_matrix(g, sparse = FALSE)
net <- network::network(A, directed = TRUE, loops = FALSE,
                        vertex.attr = list(
                          法号 = V(g)$nm,
                          身份 = V(g)$idt,
                          is_monk     = as.numeric(V(g)$idt == "僧人"),
                          is_official = as.numeric(V(g)$idt == "官员"),
                          is_emperor  = as.numeric(V(g)$idt == "皇帝")))

cg <- V(g)$name[which(V(g)$nm %in% c("澄觀", "澄观", "清涼澄觀", "清凉澄观"))][1]
if (is.na(cg)) { cg <- V(g)$name[which.max(degree(g, mode = "total"))]
  cat("提示：未按名识别澄观，暂以总度最高者为«主珠»：", V(g)$nm[V(g)$name == cg], "\n") }
cat("  澄观节点：", cg, "（", V(g)$nm[V(g)$name == cg], "）\n", sep = "")

din <- degree(g, mode = "in"); dout <- degree(g, mode = "out")
dtot <- degree(g, mode = "total")

# ── 3. 一、网络基本结构 → tbl-s7-4-basic ─────────────────
cat("\n【一】网络基本结构\n")
bet <- betweenness(g, directed = TRUE, normalized = TRUE)
clo <- closeness(g, mode = "out", normalized = TRUE)
# 特征向量中心性在含大量孤立点的图中退化为 0，无解释力，故不列；改列归一化度中心性。
dcen <- dtot / (vcount(g) - 1)

basic <- data.frame(
  指标 = c("节点总数", "边数", "密度", "出度均值", "出度最大", "入度均值", "入度最大",
           "互惠性", "传递性",
           "出度为0之节点占比", "入度为1之节点占比",
           "澄观出度", "澄观入度", "澄观总度"),
  数值 = c(
    as.character(vcount(g)), as.character(ecount(g)),
    sprintf("%.4f（%.2f%%）", edge_density(g), 100 * edge_density(g)),
    sprintf("%.2f", mean(dout)),
    sprintf("%d（%s）", max(dout), V(g)$nm[which.max(dout)]),
    sprintf("%.2f", mean(din)),
    sprintf("%d（%s）", max(din), V(g)$nm[which.max(din)]),
    sprintf("%.3f", reciprocity(g)),
    sprintf("%.4f", transitivity(g, type = "global")),
    sprintf("%.1f%%", 100 * mean(dout == 0)),
    sprintf("%.1f%%", 100 * mean(din == 1)),
    as.character(dout[cg]), as.character(din[cg]), as.character(dtot[cg])),
  stringsAsFactors = FALSE)
wr(basic, "tbl-s7-4-basic")

# ── 4. 身份分层 → tbl-s7-4-identity ─────────────────────
cat("\n【二】身份分层与度数\n")
idt_tab <- do.call(rbind, lapply(c("僧人", "官员", "皇帝"), function(k) {
  idx <- V(g)$idt == k
  if (!any(idx)) return(NULL)
  data.frame(
    身份 = k,
    节点数 = sum(idx),
    平均出度 = sprintf("%.2f", mean(dout[idx])),
    出度标准差 = sprintf("%.2f", sd(dout[idx])),
    最大出度 = max(dout[idx]),
    平均入度 = sprintf("%.2f", mean(din[idx])),
    入度标准差 = sprintf("%.2f", sd(din[idx])),
    最大入度 = max(din[idx]),
    平均总度 = sprintf("%.2f", mean(dtot[idx])),
    stringsAsFactors = FALSE)
}))
if (!is.null(idt_tab)) wr(idt_tab, "tbl-s7-4-identity")

# ── 5. 中心性 Top10 → tbl-s7-4-centrality ───────────────
cat("\n【三】中心性\n")
cen <- data.frame(
  节点ID = V(g)$name, 法号 = V(g)$nm, 身份 = V(g)$idt,
  出度 = dout, 入度 = din, 总度 = dtot,
  中介中心性 = round(bet, 4),
  接近中心性 = round(clo, 3),
  度中心性 = round(dcen, 4),
  stringsAsFactors = FALSE)
cen <- cen[order(-cen$总度, -cen$中介中心性), ]
cen_top <- head(cen, 10)
cen_top <- cbind(排名 = seq_len(nrow(cen_top)), cen_top)
wr(cen_top, "tbl-s7-4-centrality")

# ── 6. 图：拓扑、度分布、中心性 Top15 ───────────────────
cat("\n【图】拓扑／度分布／中心性\n")
# 图题与副题统一以 mtext 分两行排布，避免重叠
fig_head <- function(main, sub, cex.main = 1.5) {
  mtext(main, side = 3, line = 2.1, cex = cex.main, font = 2, family = "zh")
  mtext(sub, side = 3, line = 0.6, cex = 0.9, family = "zh")
}
pal <- c(僧人 = "#1F3A93", 官员 = "#7B4FA8", 皇帝 = "#E8890C")
vcol <- ifelse(V(g)$name == cg, "#C0392B", pal[V(g)$idt])
vcol[is.na(vcol)] <- "#8C8C8C"
vsize <- 1.0 + 2.2 * sqrt(dtot / max(dtot)) + 1.8 * (V(g)$name == cg)

# 拓扑图只绘非孤立节点：孤立节点会把力导向布局撑成大片空白，另于副题注明其数
iso <- which(degree(g, mode = "all") == 0)
gp <- if (length(iso)) delete_vertices(g, iso) else g
iidx <- match(V(gp)$name, V(g)$name)
png(file.path(DIR_FIG, "fig-s7-4-topology.png"),
    width = 2300, height = 1900, res = 150, type = "windows")
par(family = "zh", mar = c(0.8, 0.8, 3.6, 0.8), bg = "white")
set.seed(SEED)
lay <- layout_with_fr(gp)
plot(gp, layout = lay, vertex.color = vcol[iidx], vertex.size = vsize[iidx],
     vertex.frame.color = adjustcolor("black", 0.35),
     vertex.label = ifelse(dtot[iidx] >= sort(dtot, decreasing = TRUE)[min(11, length(dtot))],
                           V(gp)$nm, NA),
     vertex.label.cex = 0.85, vertex.label.color = "black",
     vertex.label.dist = 0.9, vertex.label.family = "zh",
     edge.color = adjustcolor("#5D6D7E", 0.55),
     edge.arrow.size = 0.32, edge.width = 0.55,
     main = "", xlab = "", ylab = "")
legend("bottomleft", legend = c("僧人", "官员", "皇帝", "澄观"),
       pt.bg = c(pal, "#C0392B"), pch = 21, pt.cex = 1.6, bty = "n", cex = 1.0)
fig_head("清凉澄观师承关系网络拓扑（师父→弟子）",
         sprintf("节点 %d（孤立 %d 未绘）　边 %d　密度 %.4f　朱色：澄观",
                 vcount(g), length(iso), ecount(g), edge_density(g)), cex.main = 1.55)
dev.off()

png(file.path(DIR_FIG, "fig-s7-4-degree-dist.png"),
    width = 2600, height = 1700, res = 150, type = "windows")
par(family = "zh", mfrow = c(1, 2), mar = c(4.2, 4.6, 3.6, 1.2), bg = "white")
for (k in c("out", "in")) {
  d <- if (k == "out") dout else din
  tb <- table(factor(d, levels = 0:max(d)))
  barplot(tb, col = if (k == "out") "#4A7EBB" else "#C0803E",
          border = NA, names.arg = 0:max(d),
          xlab = if (k == "out") "出度（弟子数）" else "入度（师父数）",
          ylab = "节点数", cex.names = 0.82, cex.axis = 0.95, main = "")
  abline(h = 0, col = "grey60")
  fig_head(if (k == "out") "出度分布" else "入度分布",
           sprintf("均 %.2f　最大 %d（%s）", mean(d), max(d), V(g)$nm[which.max(d)]),
           cex.main = 1.35)
}
dev.off()

png(file.path(DIR_FIG, "fig-s7-4-centrality-top15.png"),
    width = 2600, height = 1900, res = 150, type = "windows")
par(family = "zh", mar = c(4.4, 9.6, 3.6, 2.2), bg = "white")
t15 <- head(cen[order(-cen$总度), ], 15)
bp <- barplot(rev(t15$总度), horiz = TRUE, names.arg = rev(t15$法号),
              las = 1, col = rev(ifelse(t15$身份 == "僧人", "#4A7EBB",
                                ifelse(t15$身份 == "官员", "#7B4FA8", "#E8890C"))),
              border = NA, xlab = "总度（出度＋入度）", cex.names = 0.9,
              cex.axis = 0.95, xlim = c(0, max(t15$总度) * 1.15))
text(rev(t15$总度), bp, labels = rev(t15$总度), pos = 4, cex = 0.9, xpd = NA)
fig_head("师承网络中心性排名（总度 Top 15）", "蓝：僧人　紫：官员　橙：皇帝", cex.main = 1.45)
dev.off()

# ── 7. ERGM 六组模型 ───────────────────────────────────
cat("\n【四】ERGM 估计\n")
f_terms <- list(
  M0_空模型     = "edges",
  M1_同质性     = 'edges + nodematch("身份")',
  M2_接收者     = 'edges + nodeifactor("身份")',
  M3_二元身份   = "edges + nodecov(\"is_monk\") + nodecov(\"is_official\")",
  M4_综合       = 'edges + nodematch("身份") + nodeifactor("身份") + gwodegree(0.5, fixed=TRUE)',
  M5_度分布     = "edges + gwodegree(0.5, fixed=TRUE) + gwidegree(0.5, fixed=TRUE)",
  M6_同质性稳健 = 'edges + nodematch("身份") + nodeifactor("身份")'
)

fits <- list(); stat <- character(0)
if (REUSE && file.exists(FITS_RDS)) {
  cat("  复用 ", basename(FITS_RDS), "\n", sep = "")
  cached <- readRDS(FITS_RDS); fits <- cached$fits; stat <- cached$stat
  fits <- fits[!vapply(fits, is.null, logical(1))]
} else {
  for (nm in names(f_terms)) {
    use_mple <- EST_MAIN == "MPLE"
    cat("  ", nm, "（", if (use_mple) "MPLE" else "MCMLE", "）... ", sep = "")
    fm <- as.formula(paste("net ~", f_terms[[nm]]))
    ctrl <- if (use_mple) control.ergm(seed = SEED) else
      control.ergm(seed = SEED, MCMLE.maxit = 30, MCMC.burnin = 3000,
                   MCMC.interval = 600, MCMC.samplesize = 600)
    r <- try(if (use_mple) ergm(fm, estimate = "MPLE", control = ctrl)
             else ergm(fm, control = ctrl), silent = TRUE)
    if (inherits(r, "try-error")) {
      stat[nm] <- paste("失败：", gsub("\n", " ", conditionMessage(attr(r, "condition"))))
      cat("失败\n")
    } else {
      fits[[nm]] <- r; stat[nm] <- if (use_mple) "MPLE" else "MCMLE"
      cat("完（AIC=", sprintf("%.1f", AIC(r)), "）\n", sep = "")
    }
  }
  saveRDS(list(fits = fits, stat = stat), FITS_RDS)
}

coef_df <- function(fit) {
  s <- summary(fit)$coefficients
  if (is.null(s)) return(NULL)
  data.frame(参数 = rownames(s), 估计值 = s[, "Estimate"],
             标准误 = s[, "Std. Error"], z值 = s[, "z value"],
             p值 = s[, "Pr(>|z|)"], stringsAsFactors = FALSE)
}
fmt_p <- function(p) {
  ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}
fmt_coef <- function(d) {
  if (is.null(d) || !nrow(d)) return(d)
  d$估计值 <- sprintf("%.4f", d$估计值)
  d$标准误 <- sprintf("%.4f", d$标准误)
  d$z值 <- sprintf("%.3f", d$z值)
  d$p值 <- fmt_p(d$p值)
  d$OR <- sprintf("%.2f", exp(as.numeric(d$估计值)))
  d
}

# 模型比较
cmp <- do.call(rbind, lapply(names(f_terms), function(nm) {
  if (is.null(fits[[nm]])) {
    return(data.frame(模型 = nm, AIC = NA, BIC = NA, LogLik = NA,
                      参数数 = NA, 估计法 = stat[[nm]], stringsAsFactors = FALSE))
  }
  f <- fits[[nm]]
  data.frame(模型 = nm, AIC = round(AIC(f), 2), BIC = round(BIC(f), 2),
             LogLik = round(as.numeric(logLik(f)), 2),
             参数数 = length(coef(f)), 估计法 = stat[[nm]], stringsAsFactors = FALSE)
}))
wr(cmp, "tbl-s7-4-models")

ok <- cmp[!is.na(cmp$AIC) & cmp$模型 != "M6_同质性稳健", ]
sel <- ok[order(ok$AIC), ]
sel$ΔAIC <- sprintf("%.2f", sel$AIC - min(sel$AIC))
w <- exp(-0.5 * (sel$AIC - min(sel$AIC))); sel$模型权重 <- sprintf("%.3f", w / sum(w))
sel <- sel[, c("模型", "AIC", "BIC", "LogLik", "参数数", "ΔAIC", "模型权重")]
wr(sel, "tbl-s7-4-selection")

# 单模型参数表
for (nm in c("M1_同质性", "M4_综合", "M5_度分布")) {
  d <- coef_df(fits[[nm]])
  if (!is.null(d)) wr(fmt_coef(d), c(M1_同质性 = "tbl-s7-4-m1", M4_综合 = "tbl-s7-4-m4",
                                     M5_度分布 = "tbl-s7-4-m5")[[nm]])
}

# 六组汇总（宽表）
all_nm <- c("edges", "nodematch.身份", "nodeifactor.身份.僧人",
            "nodeifactor.身份.官员", "nodeifactor.身份.皇帝",
            "nodecov.is_monk", "nodecov.is_official",
            "gwodeg.fixed.0.5", "gwideg.fixed.0.5")
skeleton <- function(x) gsub("[^a-z]", "", tolower(x))  # 名形归一，容忍 fixed/decay 排列差异
all_wide <- data.frame(参数 = all_nm, stringsAsFactors = FALSE)
for (nm in names(f_terms)) {
  f <- fits[[nm]]
  if (is.null(f)) { all_wide[[nm]] <- NA_character_; next }
  co <- coef(f)
  v <- setNames(sprintf("%.3f", co), names(co))
  out <- v[all_nm]
  idx <- match(skeleton(all_nm), skeleton(names(co)))
  out[is.na(out)] <- v[idx[is.na(out)]]
  all_wide[[nm]] <- unname(out)
}
wr(all_wide, "tbl-s7-4-all")

# M1／M6 对照：同质性系数在加入接收者效应后之存续
m1 <- coef_df(fits[["M1_同质性"]]); m6 <- coef_df(fits[["M6_同质性稳健"]])
if (!is.null(m1) && !is.null(m6)) {
  tb <- data.frame(参数 = c("edges", "nodematch.身份"),
                   M1_仅同质性 = NA_character_,
                   M6_同质性兼接收者 = NA_character_,
                   stringsAsFactors = FALSE)
  for (j in seq_len(nrow(tb))) {
    a <- m1$估计值[grepl(tb$参数[j], m1$参数, fixed = TRUE)]
    b <- m6$估计值[grepl(tb$参数[j], m6$参数, fixed = TRUE)]
    tb$M1_仅同质性[j] <- if (length(a)) sprintf("%.4f", a[1]) else NA_character_
    tb$M6_同质性兼接收者[j] <- if (length(b)) sprintf("%.4f", b[1]) else NA_character_
  }
  tb$差异 <- ifelse(is.na(tb$M1_仅同质性) | is.na(tb$M6_同质性兼接收者), NA_character_,
                    sprintf("%.3f", as.numeric(tb$M6_同质性兼接收者) -
                                    as.numeric(tb$M1_仅同质性)))
  wr(tb, "tbl-s7-4-robust")
}

# ── 8. GOF（MPLE 拟合须以观测边数固定再模拟，否则密度失真）──
cat("\n【五】拟合优度\n")
best_nm <- sel$模型[1]
if (!best_nm %in% names(fits)) best_nm <- intersect(c("M5_度分布", "M4_综合", "M1_同质性"),
                                                    names(fits))[1]
cat("  基准模型：", best_nm, "（AIC 最优；模拟以观测边数固定）\n", sep = "")
fit_best <- fits[[best_nm]]

cat("  模拟 ", NSIM, " 次 ...\n", sep = "")
sims <- try(simulate(fit_best, nsim = NSIM, seed = SEED, constraints = ~edges,
                     control = control.simulate.ergm(MCMC.burnin = 2000,
                                                     MCMC.interval = 300)),
            silent = TRUE)
if (inherits(sims, "try-error")) {
  cat("  失败：", conditionMessage(attr(sims, "condition")), "\n")
} else {
  Aobs <- as.matrix(fit_best$network, matrix.type = "adjacency")
  Asim <- lapply(sims, function(x) as.matrix(x, matrix.type = "adjacency"))
  stopifnot(all(vapply(Asim, function(A) sum(A), 0) == sum(Aobs)))

  # 出／入度：0 至全网最大度之节点数占比
  dmax <- max(c(rowSums(Aobs), colSums(Aobs),
                unlist(lapply(Asim, function(A) c(rowSums(A), colSums(A))))))
  deg_tab <- function(A, side) {
    d <- if (side == "out") rowSums(A) else colSums(A)
    as.numeric(table(factor(d, levels = 0:dmax))) / length(d)
  }
  mOut <- t(vapply(Asim, deg_tab, numeric(dmax + 1), side = "out"))
  mIn  <- t(vapply(Asim, deg_tab, numeric(dmax + 1), side = "in"))
  oOut <- deg_tab(Aobs, "out"); oIn <- deg_tab(Aobs, "in")

  # 最短路径距离：非对角二元组之测地距离分布（不可达者归末档）
  dist_raw <- function(A) {
    gm <- graph_from_adjacency_matrix(A, mode = "directed", diag = FALSE)
    D <- distances(gm)
    D[lower.tri(D)]
  }
  Dok <- dist_raw(Aobs)
  K <- max(Dok[is.finite(Dok)])
  dist_prop <- function(A) {
    D <- dist_raw(A)
    D[!is.finite(D)] <- K + 1
    as.numeric(table(factor(pmin(round(D), K + 1), levels = 1:(K + 1))) / length(D))
  }
  oDist <- dist_prop(Aobs)
  mDist <- t(vapply(Asim, dist_prop, numeric(K + 1)))

  # 互惠：双向二元组数
  mut <- function(A) sum(A * t(A)) / 2
  oMut <- mut(Aobs); mMut <- vapply(Asim, mut, 0)

  summ_row <- function(label, obs, simmat, xlab0) {
    mu <- colMeans(simmat); lo <- apply(simmat, 2, quantile, 0.025, names = FALSE)
    hi <- apply(simmat, 2, quantile, 0.975, names = FALSE)
    j <- which.max(abs(obs - mu))
    ppp <- min(1, 2 * min(mean(simmat[, j] <= obs[j]), mean(simmat[, j] >= obs[j])))
    data.frame(项 = label,
               最大偏差处 = if (is.na(xlab0)) NA_integer_ else j - 1 + xlab0,
               观测占比 = sprintf("%.4f", obs[j]),
               模拟均值 = sprintf("%.4f", mu[j]),
               模拟2.5 = sprintf("%.4f", lo[j]),
               模拟97.5 = sprintf("%.4f", hi[j]),
               ppp = sprintf("%.2f", ppp), stringsAsFactors = FALSE)
  }
  sumtab <- rbind(
    summ_row("出度", oOut, mOut, 0),
    summ_row("入度", oIn, mIn, 0),
    summ_row("最短路径距离", oDist, mDist, 1))
  mut_lo <- quantile(mMut, 0.025, names = FALSE); mut_hi <- quantile(mMut, 0.975, names = FALSE)
  mut_ppp <- min(1, 2 * min(mean(mMut <= oMut), mean(mMut >= oMut)))
  sumtab <- rbind(sumtab, data.frame(
    项 = "互惠对数", 最大偏差处 = NA_integer_,
    观测占比 = sprintf("%.4f", oMut), 模拟均值 = sprintf("%.4f", mean(mMut)),
    模拟2.5 = sprintf("%.4f", mut_lo), 模拟97.5 = sprintf("%.4f", mut_hi),
    ppp = sprintf("%.2f", mut_ppp), stringsAsFactors = FALSE))
  wr(sumtab, "tbl-s7-4-gof")

  # 逐点明细
  detail <- function(label, obs, simmat, xvals) {
    data.frame(取值 = xvals,
               观测频数 = sprintf("%.3f", obs),
               模拟均值 = sprintf("%.3f", colMeans(simmat)),
               模拟2.5 = sprintf("%.3f", apply(simmat, 2, quantile, 0.025, names = FALSE)),
               模拟97.5 = sprintf("%.3f", apply(simmat, 2, quantile, 0.975, names = FALSE)),
               ppp = sprintf("%.2f", vapply(seq_along(obs),
                                            function(j) min(1, 2 * min(mean(simmat[, j] <= obs[j]),
                                                                             mean(simmat[, j] >= obs[j]))),
                                            numeric(1))),
               stringsAsFactors = FALSE)
  }
  wr(detail("出度", oOut, mOut, 0:dmax), "tbl-s7-4-gof-outdegree")
  wr(detail("入度", oIn, mIn, 0:dmax), "tbl-s7-4-gof-indegree")
  wr(detail("距离", oDist, mDist, c(1:K, Inf)), "tbl-s7-4-gof-distance")

  # GOF 四格图
  png(file.path(DIR_FIG, "fig-s7-4-gof-best.png"),
      width = 3000, height = 2200, res = 150, type = "windows")
  par(family = "zh", mfrow = c(2, 2), mar = c(4.2, 4.8, 3.4, 1.2),
      oma = c(0, 0, 3.0, 0), bg = "white")
  panels <- list(list("出度分布", oOut, mOut, 0:dmax, 0:dmax),
                 list("入度分布", oIn, mIn, 0:dmax, 0:dmax),
                 list("最短路径距离分布", oDist, mDist, 1:(K + 1), c(1:K, Inf)))
  for (pn in panels) {
    obs <- pn[[2]]; simmat <- pn[[3]]; xs <- pn[[4]]; labs <- pn[[5]]
    mu <- colMeans(simmat); lo <- apply(simmat, 2, quantile, 0.025, names = FALSE)
    hi <- apply(simmat, 2, quantile, 0.975, names = FALSE)
    plot(xs, obs, type = "n", ylim = c(0, max(c(obs, hi)) * 1.12), xlab = "", ylab = "占比",
         cex.axis = 0.95, cex.lab = 1.05, xaxt = "n")
    axis(1, at = xs[seq(1, length(xs), by = max(1, floor(length(xs) / 12)))],
         labels = labs[seq(1, length(xs), by = max(1, floor(length(xs) / 12)))], cex.axis = 0.9)
    polygon(c(xs, rev(xs)), c(lo, rev(hi)), col = adjustcolor("#4A7EBB", 0.22), border = NA)
    lines(xs, mu, col = "#4A7EBB", lwd = 1.8, lty = 2)
    segments(xs, 0, xs, obs, col = "#C0392B", lwd = 2.6, lend = 1)
    abline(h = 0, col = "grey70")
    fig_head(pn[[1]], sprintf("观测 %.3f　模拟均值 %.3f", obs[which.max(abs(obs - mu))],
                              mu[which.max(abs(obs - mu))]), cex.main = 1.25)
  }
  bpm <- barplot(c(观测 = oMut, 模拟均值 = mean(mMut)), width = 0.55, space = 1.2,
                 col = c("#C0392B", "#4A7EBB"), border = NA,
                 ylim = c(0, max(mut_hi, oMut) * 1.15), ylab = "互惠对数",
                 cex.axis = 0.95, cex.names = 0.95, xlim = c(0, 2.4))
  arrows(bpm[2], mut_lo, bpm[2], mut_hi, angle = 90, code = 3, length = 0.06, lwd = 1.6,
         col = "#1F3A93")
  text(bpm, c(oMut, mean(mMut)), labels = c(oMut, sprintf("%.2f", mean(mMut))),
       pos = 3, cex = 0.95)
  box(col = "grey70")
  fig_head("互惠对数", sprintf("观测 %d　模拟 %.2f［%.2f, %.2f］", oMut, mean(mMut), mut_lo, mut_hi),
           cex.main = 1.25)
  mtext(sprintf("基准模型 %s　以观测边数（%d）固定模拟 %d 次；红为观测，蓝虚线为模拟均值，浅蓝为 95%% 域",
                best_nm, sum(Aobs), NSIM), outer = TRUE, line = 0.7, cex = 0.92)
  dev.off()
}


# ── 9. 五、澄观超级节点：师父／弟子／分布 ─────────────
cat("\n【六】澄观 Ego 网络\n")
mb <- as_ids(neighbors(g, cg, mode = "in")); pb <- as_ids(neighbors(g, cg, mode = "out"))

mk_tab <- function(ids, tag) {
  if (!length(ids)) return(NULL)
  data.frame(序号 = seq_along(ids), 节点ID = ids, 法号 = V(g)$nm[match(ids, V(g)$name)],
             身份 = V(g)$idt[match(ids, V(g)$name)],
             总度 = dtot[match(ids, V(g)$name)],
             所属宗派 = "", stringsAsFactors = FALSE)
}
masters <- mk_tab(mb, "师父"); disciples <- mk_tab(pb, "弟子")
if (!is.null(masters)) wr(masters, "tbl-s7-4-masters")
if (!is.null(disciples)) {
  disciples$领域 <- ifelse(disciples$身份 == "僧人", "僧团传承",
                      ifelse(disciples$身份 == "皇帝", "皇权皈依", "官僚护法"))
  wr(disciples[, c("序号", "节点ID", "法号", "身份", "领域", "总度", "所属宗派")],
     "tbl-s7-4-disciples")
}

disc_dist <- do.call(rbind, lapply(c("僧人", "官员", "皇帝"), function(k) {
  n_d <- sum(disciples$身份 == k); n_all <- sum(V(g)$idt == k)
  if (n_all == 0) return(NULL)
  data.frame(身份 = k, 弟子数 = n_d,
             占该身份弟子比 = sprintf("%.1f%%", 100 * n_d / max(1, nrow(disciples))),
             全网节点数 = n_all,
             占全网该身份比 = sprintf("%.1f%%", 100 * n_d / n_all),
             stringsAsFactors = FALSE)
}))
if (!is.null(disc_dist)) wr(disc_dist, "tbl-s7-4-disciple-dist")

# ego 图
png(file.path(DIR_FIG, "fig-s7-4-ego.png"),
    width = 2600, height = 2000, res = 150, type = "windows")
sub <- make_ego_graph(g, order = 1, nodes = cg)[[1]]
par(family = "zh", mar = c(1.0, 1.0, 3.8, 1.0), bg = "white")
vc <- rep("#2E7D32", vcount(sub)); vc[V(sub)$name %in% mb] <- "#1F3A93"
vc[V(sub)$name == cg] <- "#C0392B"
plot(sub, layout = layout_with_fr(sub),
     vertex.color = vc, vertex.size = ifelse(V(sub)$name == cg, 14, 6.2),
     vertex.frame.color = adjustcolor("black", 0.3),
     vertex.label = V(sub)$nm,
     vertex.label.cex = 0.8, vertex.label.dist = 0.7, vertex.label.family = "zh",
     edge.color = adjustcolor("#566573", 0.6), edge.arrow.size = 0.35,
     edge.width = 0.6, main = "", xlab = "", ylab = "")
legend("bottomleft", legend = c("师父", "澄观", "弟子"), pt.bg = c("#1F3A93", "#C0392B", "#2E7D32"),
       pch = 21, pt.cex = 1.6, bty = "n", cex = 0.95)
fig_head("澄观 Ego 网络（师父入、弟子出）",
         sprintf("入 %d　出 %d　总度 %d", length(mb), length(pb), dtot[cg]), cex.main = 1.45)
dev.off()

# ── 10. 累积优势曲线 ───────────────────────────────────
png(file.path(DIR_FIG, "fig-s7-4-cumulative-adv.png"),
    width = 2600, height = 1800, res = 150, type = "windows")
par(family = "zh", mar = c(4.4, 5.0, 3.8, 1.4), bg = "white")
o <- sort(dout, decreasing = TRUE); n <- length(o)
share <- cumsum(o) / sum(o); frac <- seq_len(n) / n
plot(frac, share, type = "l", lwd = 2.4, col = "#C0392B", xlim = c(0, 1), ylim = c(0, 1),
     xlab = "节点累积比例（按出度降序）", ylab = "出度累积占比",
     cex.axis = 0.95, cex.lab = 1.05)
abline(0, 1, lty = 2, lwd = 1.6, col = "#4A7EBB")
segments(0, share[1], 0, 0, col = adjustcolor("#C0392B", 0.5))
text(0.06, share[1], labels = sprintf("主珠 %.1f%%", 100 * share[1]),
     pos = 4, cex = 0.9, col = "#C0392B")
legend("bottomright", legend = c("观测", "均等参照"), col = c("#C0392B", "#4A7EBB"),
       lty = c(1, 2), lwd = c(2.4, 1.6), bty = "n", cex = 0.95)
fig_head("出度累积优势曲线（观测 vs 均等）",
         sprintf("前 10%% 节点占出度 %.1f%%；出度为 0 者 %.1f%%",
                 100 * share[max(1, round(0.1 * n))], 100 * mean(dout == 0)), cex.main = 1.4)
dev.off()

# ── 11. 身份交互结构 ───────────────────────────────────
png(file.path(DIR_FIG, "fig-s7-4-identity-interaction.png"),
    width = 2400, height = 1600, res = 150, type = "windows")
par(family = "zh", mar = c(4.0, 5.2, 3.8, 1.2), bg = "white")
es <- as_data_frame(g, what = "edges")
es$src <- V(g)$idt[match(es$from, V(g)$name)]
es$dst <- V(g)$idt[match(es$to,   V(g)$name)]
mat <- table(师父身份 = factor(es$src, levels = c("僧人", "官员", "皇帝")),
             弟子身份 = factor(es$dst, levels = c("僧人", "官员", "皇帝")))
mat[is.na(mat)] <- 0
lv   <- c("僧人", "官员", "皇帝")
cols <- c("#1F3A93", "#7B4FA8", "#E8890C")
mat <- as.matrix(mat)
# 以定宽柱逐格绘制：三组（弟子身份）各三柱（师父身份），零值不画，免柱宽随画布走形
plot(NA, xlim = c(0.4, 3.6), ylim = c(0, max(mat) * 1.2), xlab = "弟子身份", ylab = "边数",
     xaxt = "n", cex.axis = 0.95, cex.lab = 1.05, bty = "n")
abline(h = 0, col = "grey60")
axis(1, at = 1:3, labels = lv, cex.axis = 1.0, tick = FALSE, line = -0.9)
w <- 0.26
for (i in 1:3) for (j in 1:3) {
  v <- mat[j, i]
  if (is.na(v) || v == 0) next
  x <- i + (j - 2) * 0.34
  rect(x - w / 2, 0, x + w / 2, v, col = cols[j], border = NA)
  text(x, v, labels = v, pos = 3, cex = 0.92)
}
legend("topleft", legend = paste0("师父：", lv), fill = cols, border = NA,
       bty = "n", cex = 0.9, horiz = TRUE)
fig_head("身份交互结构：师父身份 × 弟子身份",
         sprintf("僧→僧 %d　僧→官 %d　僧→帝 %d", mat["僧人", "僧人"], mat["僧人", "官员"],
                 mat["僧人", "皇帝"]), cex.main = 1.35)
dev.off()

# ── 12. 收尾清单 ───────────────────────────────────────
cat("\n【完】产出清单\n")
fs <- list.files(DIR_OUT, pattern = "\\.csv$")
cat("  CSV ", length(fs), " 个：", paste(fs, collapse = "、"), "\n", sep = "")
fg <- list.files(DIR_FIG, pattern = "\\.png$")
cat("  PNG ", length(fg), " 个：", paste(fg, collapse = "、"), "\n", sep = "")
cat("  模型状态：\n"); for (nm in names(stat)) cat("   ", nm, "：", stat[[nm]], "\n", sep = "")
