# ============================================================
# 74_00_数据核验.R
# 用途：核对第四节「师承之网」的原始数据（141 节点／145 边口径），
#       确认节点数、边数、身份构成、澄观出入度，再据此定全流程脚本的口径。
# 产出：_output\tbl-s7-4-数据核验.csv（另附控制台摘要）
# 用法：Rscript --encoding=UTF-8 "74_00_数据核验.R" "<节点边数据文件路径>"
#       亦可直接改下方 DATA_FILE 常量；文件放在本目录下时只写文件名即可。
# 说明：只读原始数据，不改动任何源文件；不写图。
# ============================================================

suppressPackageStartupMessages({
  library(readxl)
  library(igraph)
})

DIR_HERE <- "D:/cgsc_dissertation/_code chapter/ch07/7.4"
DIR_OUT  <- file.path(DIR_HERE, "_output")
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# ── 1. 定位数据文件
args <- commandArgs(trailingOnly = TRUE)
DATA_FILE <- if (length(args) >= 1) args[1] else "师承网络_141节点_节点边表.xlsx"
if (!grepl("^[A-Za-z]:|^/", DATA_FILE)) DATA_FILE <- file.path(DIR_HERE, DATA_FILE)
if (!file.exists(DATA_FILE)) {
  stop("找不到数据文件：", DATA_FILE,
       "\n请把 141 节点节点表与边表放到 ", DIR_HERE,
       " 下，并把路径写在命令行第一个参数里。")
}
cat("数据文件：", DATA_FILE, "\n")

# ── 2. 读入：xlsx 逐 sheet 判定，csv 直读
read_any <- function(path) {
  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    d <- read.csv(path, fileEncoding = "UTF-8", check.names = FALSE,
                  stringsAsFactors = FALSE)
    return(list(list(name = tools::file_path_sans_ext(basename(path)), data = d)))
  }
  sheets <- excel_sheets(path)
  lapply(sheets, function(s) {
    d <- suppressWarnings(read_excel(path, sheet = s, .name_repair = "minimal"))
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    list(name = s, data = d)
  })
}

blocks <- read_any(DATA_FILE)
cat("\n表结构：\n")
for (b in blocks) {
  cat(sprintf("  [%s] %d 行 × %d 列 : %s\n", b$name,
              nrow(b$data), ncol(b$data),
              paste(names(b$data), collapse = " | ")))
}

# ── 3. 识别节点表与边表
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

nd_tab <- Filter(is_node, blocks)
ed_tab <- Filter(is_edge, blocks)
if (length(nd_tab) == 0 || length(ed_tab) == 0) {
  stop("未能自动判定节点表／边表，请核对列名后手工指定。")
}
if (length(nd_tab) > 1) {
  k <- which(grepl("node|节点", sapply(nd_tab, function(x) x$name), ignore.case = TRUE))
  if (length(k)) nd_tab <- nd_tab[k]
}
if (length(ed_tab) > 1) {
  k <- which(grepl("edge|边", sapply(ed_tab, function(x) x$name), ignore.case = TRUE))
  if (length(k)) ed_tab <- ed_tab[k]
}
nd <- nd_tab[[1]]$data
ed <- ed_tab[[1]]$data
cat("\n判定：节点表 = [", nd_tab[[1]]$name, "]；边表 = [",
    ed_tab[[1]]$name, "]\n", sep = "")

# ── 4. 统一列名
gl <- function(d, cand) {
  nms <- names(d)
  hit <- nms[tolower(nms) %in% tolower(cand)]
  if (length(hit)) hit[1] else NA_character_
}
id_c   <- gl(nd, c("id", "节点id", "节点编号", "node"))
id_name <- gl(nd, c("label", "法号", "姓名", "name"))
id_idt <- gl(nd, c("身份", "identity", "类型", "类别", "category", "type"))

s_c <- gl(ed, c("source", "师父", "from"))
t_c <- gl(ed, c("target", "弟子", "to"))

norm_idt <- function(x) {
  x <- as.character(x)
  out <- rep(NA_character_, length(x))
  out[grepl("僧人|僧|祖师|祖", x)] <- "僧人"
  out[grepl("官员|官", x)]         <- "官员"
  out[grepl("皇帝|帝", x)]         <- "皇帝"
  out
}

nd$..id <- as.character(nd[[id_c]])
nd$..nm <- if (!is.na(id_name)) as.character(nd[[id_name]]) else nd$..id
nd$..typ <- if (!is.na(id_idt)) as.character(nd[[id_idt]]) else NA_character_
nd$..idt <- norm_idt(nd$..typ)
ed$..s <- as.character(ed[[s_c]])
ed$..t <- as.character(ed[[t_c]])

# 关系类型过滤（有该列则只留师承，与本脚本 74DW 一致）
type_c <- gl(ed, c("relationship_type", "关系类型", "关系", "relationship", "relation"))
if (!is.na(type_c)) {
  keep <- grepl("师徒|弟子|同门|师承|为其师|师|teacher|disciple", ed[[type_c]], ignore.case = TRUE)
  keep[is.na(keep)] <- FALSE
  cat("\n关系类型列「", type_c, "」：留师承 ", sum(keep), " 条，舍 ", sum(!keep), " 条\n", sep = "")
  ed <- ed[keep, ]
}

cat("\n身份归一（按类型前缀）：\n"); print(table(nd$..idt, useNA = "always"))
cat("类型为空者 ", sum(is.na(nd$..typ)), " 人（明细见下）\n", sep = "")

# 身份补丁表（可选）：身份补丁.csv，列 id／身份（或 label／身份），优先于类型前缀
PATCH <- Sys.getenv("IDT_PATCH", file.path(DIR_HERE, "身份补丁.csv"))
if (file.exists(PATCH)) {
  pt <- read.csv(PATCH, fileEncoding = "UTF-8", check.names = FALSE,
                 stringsAsFactors = FALSE, na.strings = c("", "NA"))
  h <- if ("id" %in% names(pt)) match(nd$..id, as.character(pt[["id"]])) else
       if ("label" %in% names(pt)) match(nd$..nm, as.character(pt[["label"]])) else
       rep(NA_integer_, nrow(nd))
  v <- if ("身份" %in% names(pt)) as.character(pt[["身份"]]) else rep(NA_character_, nrow(pt))
  fix <- !is.na(h) & !is.na(v[h])
  nd$..idt[fix] <- v[h][fix]
  cat("身份补丁：命中 ", sum(fix), " 人\n", sep = "")
}

unl <- which(is.na(nd$..idt))
if (length(unl)) {
  nd$..idt[unl] <- "僧人"
  cat("类型为空且无补丁者 ", length(unl), " 人，暂按僧人计；名单：\n", sep = "")
  cat(paste(nd$..nm[unl], collapse = "、"), "\n")
  out_unl <- file.path(DIR_OUT, "tbl-s7-4-身份补注.csv")
  write.csv(data.frame(节点ID = nd$..id[unl], 法号 = nd$..nm[unl], 原类型 = nd$..typ[unl],
                       暂定身份 = nd$..idt[unl], stringsAsFactors = FALSE),
            out_unl, row.names = FALSE, fileEncoding = "UTF-8")
  cat("已写出：", basename(out_unl), "\n", sep = "")
}
cat("\n最终身份构成：\n"); print(table(nd$..idt))

# ── 5. 建图（师父→弟子，有向）
# 边表中出现而节点表未收录的端点，先报出来
miss <- setdiff(unique(c(ed$..s, ed$..t)), nd$..id)
if (length(miss)) {
  cat("\n警告：边表有 ", length(miss), " 个端点不在节点表中：",
      paste(head(miss, 10), collapse = ", "), "\n", sep = "")
}

# 去重与自环
ed$..pair <- paste(ed$..s, ed$..t, sep = "->")
dup <- sum(duplicated(ed$..pair))
self <- sum(ed$..s == ed$..t)
cat("\n边表原始行数：", nrow(ed), "；重复边：", dup, "；自环：", self, "\n", sep = "")

ed_u <- ed[!duplicated(ed$..pair) & ed$..s != ed$..t, ]

g <- graph_from_data_frame(ed_u[, c("..s", "..t")], directed = TRUE,
                           vertices = data.frame(name = nd$..id,
                                                 stringsAsFactors = FALSE))
V(g)$nm  <- nd$..nm[match(V(g)$name, nd$..id)]
V(g)$idt <- nd$..idt[match(V(g)$name, nd$..id)]

# ── 6. 指标
din  <- degree(g, mode = "in")
dout <- degree(g, mode = "out")
dtot <- degree(g, mode = "total")

cg_idx <- which(V(g)$nm %in% c("澄觀", "澄观", "清涼澄觀", "清凉澄观"))
cg <- if (length(cg_idx)) V(g)$name[cg_idx[1]] else NA_character_

recip <- reciprocity(g)
tran  <- transitivity(g, type = "global")

rows <- list(
  c("节点数", vcount(g)),
  c("节点表行数", nrow(nd)),
  c("边数（去重去自环）", ecount(g)),
  c("边表原始行数", nrow(ed)),
  c("密度", sprintf("%.4f", edge_density(g))),
  c("出度均值", sprintf("%.2f", mean(dout))),
  c("出度最大", sprintf("%d（%s）", max(dout), paste(V(g)$nm[which.max(dout)], collapse = "、"))),
  c("入度均值", sprintf("%.2f", mean(din))),
  c("入度最大", sprintf("%d（%s）", max(din), paste(V(g)$nm[which.max(din)], collapse = "、"))),
  c("互惠性", sprintf("%.4f", recip)),
  c("传递性", sprintf("%.4f", tran)),
  c("出度为 0 的节点占比", sprintf("%.1f%%", 100 * mean(dout == 0))),
  c("入度为 1 的节点占比", sprintf("%.1f%%", 100 * mean(din == 1))),
  c("澄观节点 id", ifelse(is.na(cg), "未识别", cg)),
  c("澄观出度（弟子数）", ifelse(is.na(cg), NA, dout[cg])),
  c("澄观入度（师父数）", ifelse(is.na(cg), NA, din[cg])),
  c("澄观总度", ifelse(is.na(cg), NA, dtot[cg]))
)
rows <- Filter(function(r) length(r) == 2, rows)

chk <- data.frame(
  指标 = vapply(rows, `[`, character(1), 1),
  数值 = vapply(rows, function(r) as.character(r[2]), character(1)),
  stringsAsFactors = FALSE
)

# 身份构成
if (!all(is.na(V(g)$idt))) {
  tb <- as.data.frame(table(身份 = V(g)$idt), stringsAsFactors = FALSE)
  names(tb) <- c("身份", "节点数")
  chk2 <- data.frame(指标 = paste0("身份：", tb$身份),
                     数值 = as.character(tb$节点数),
                     stringsAsFactors = FALSE)
  chk <- rbind(chk, chk2)
}

# 澄观师父／弟子名单
if (!is.na(cg)) {
  masters <- V(g)$nm[neighbors(g, cg, mode = "in")]
  pupils  <- V(g)$nm[neighbors(g, cg, mode = "out")]
  chk <- rbind(chk,
    data.frame(指标 = "澄观师父名单",
               数值 = paste(masters, collapse = "、"), stringsAsFactors = FALSE),
    data.frame(指标 = "澄观弟子名单",
               数值 = paste(pupils, collapse = "、"), stringsAsFactors = FALSE))
}

# 总度 Top10
ord <- order(dtot, decreasing = TRUE)[1:min(10, vcount(g))]
top <- data.frame(排名 = seq_along(ord),
                  节点 = V(g)$nm[ord],
                  出度 = dout[ord],
                  入度 = din[ord],
                  总度 = dtot[ord], stringsAsFactors = FALSE)

# ── 7. 写出
out_csv <- file.path(DIR_OUT, "tbl-s7-4-数据核验.csv")
write.csv(chk, out_csv, row.names = FALSE, fileEncoding = "UTF-8")
out_top <- file.path(DIR_OUT, "tbl-s7-4-总度Top10.csv")
write.csv(top, out_top, row.names = FALSE, fileEncoding = "UTF-8")

cat("\n── 核验结果 ──\n")
print(chk, row.names = FALSE)
cat("\n── 总度 Top10 ──\n")
print(top, row.names = FALSE)
cat("\n已写出：\n  ", out_csv, "\n  ", out_top, "\n", sep = "")
