# ============================================================================
# ch04 第九节　中古宗派知识的跨圈层传播路径（基于澄观著作网络的 SNA 考察）
#
# 数据源：D:/【著作】/可视化输出 之既有 SNA 结果表（表1–表7）。
#         原始节点表（澄观著作网络运行结果.csv）只有节点属性、无 from/to 边列，
#         网络指标无法在本库重算；故此处只作口径整理与核对，不重算、不增删数值。
# 输出：上两级 ch04 之 _output 三张表（正文 read.csv 读之）；图复制至本脚本同目录。
# ============================================================================

options(stringsAsFactors = FALSE)

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
SRC <- "D:/【著作】/可视化输出"
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

rd <- function(nm) {
  p <- file.path(SRC, nm)
  if (!file.exists(p)) stop("缺数据表：", p)
  read.csv(p, fileEncoding = "UTF-8-BOM", check.names = FALSE,
           stringsAsFactors = FALSE)
}

layer  <- rd("表5_三层传播圈层统计表.csv")
bridge <- rd("表6_桥接文本识别表.csv")
dual   <- rd("表7_双轨传播分工表.csv")
fanjie <- rd("表2_四法界分类统计表.csv")
cunyi  <- rd("表3_存佚情况统计表.csv")
shiqi  <- rd("表4_写作时期分布表.csv")
zhu    <- rd("表1_澄观著作一览表.csv")

# ── 表一：三层传播圈层基础统计（正文表1）
t1 <- data.frame(
  传播圈层       = layer[["传播圈层"]],
  节点数量       = as.integer(layer[["节点数量"]]),
  圈层内部关联边 = as.integer(layer[["圈层内部关联边"]]),
  跨圈层外部边   = as.integer(layer[["跨圈层外部边"]]),
  子网平均密度   = sprintf("%.3f", as.numeric(layer[["子网平均密度"]])),
  圈层开放度     = sprintf("%.3f", as.numeric(layer[["圈层开放度"]])),
  check.names = FALSE
)
write.csv(t1, file.path(OUT, "tbl-4-9-layer.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 表二：跨圈层桥接文本（正文表2）
write.csv(bridge, file.path(OUT, "tbl-4-9-bridge.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 表三：双轨传播分工（正文表3）
write.csv(dual, file.path(OUT, "tbl-4-9-dual.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 图：既有 PNG 复制至脚本同目录（图不重画，画幅与图内文字一仍旧稿）
figs <- c("图1_网络拓扑全景.png",      # 全网拓扑（按节点层级着色）
          "图7_Hub度中心性散点.png",    # 权威-Hub 散点，辨内核典籍与跨界文本
          "图6_节点层级分布.png")       # 三层圈层节点统计
for (nm in figs) {
  to <- file.path(SCRIPT_DIR, nm)
  if (!file.exists(to)) file.copy(file.path(SRC, nm), to, overwrite = FALSE)
}

# ── 核对：与正文所载之数逐项对表
cnt <- function(df, col) sum(as.integer(df[[col]]))
chk <- c(
  sprintf("三层节点合计：%d（正文作 125）", cnt(layer, "节点数量")),
  sprintf("三层内部边合计：%d", cnt(layer, "圈层内部关联边")),
  sprintf("三层外部边合计：%d（跨圈层之边，两圈共用，故与总边数不等）", cnt(layer, "跨圈层外部边")),
  sprintf("著作总数：%d（正文作 41）", nrow(zhu)),
  sprintf("存佚：现存 %s／亡佚 %s（正文作 24／17）",
          cunyi[["数量"]][cunyi[["存佚情况"]] == "现存"],
          cunyi[["数量"]][cunyi[["存佚情况"]] == "亡佚"]),
  sprintf("四法界著作合计：%d", cnt(fanjie, "著作数量")),
  sprintf("三期著作合计：%d", cnt(shiqi, "著作数量")),
  sprintf("桥接文本：%d 种", nrow(bridge)),
  sprintf("双轨分工：%d 轨", nrow(dual))
)
writeLines(chk, file.path(OUT, "数据核对.txt"), useBytes = FALSE)

cat("\n================ 跨圈层传播 SNA 表图 ================\n")
cat(paste(chk, collapse = "\n"), "\n")
cat("输出：", OUT, "\n")
cat("图  ：", paste(figs, collapse = "、"), "（已置于脚本同目录）\n")
cat("====================================================\n")
