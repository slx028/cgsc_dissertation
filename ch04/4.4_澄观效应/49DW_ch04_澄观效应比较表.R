# ============================================================================
# ch04 第四节（六）澄观效应的比较视野：与其他关键节点的对照表
# 输入：_output/tbl-4-3-prednodes.csv（预测概率、实际综合中心性名次）
# 输出：_output/tbl-4-4-compare-emperor.csv、tbl-4-4-compare-monk.csv
# 说明：预测概率与名次一律取自 CSV，不手写；定性描述列随行附出。
# ============================================================================

suppressMessages(library(knitr))
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
pn <- read.csv(file.path(OUT, "tbl-4-3-prednodes.csv"), fileEncoding = "UTF-8")

row_of <- function(id) pn[pn$id == id, ]
pct <- function(id) sprintf("%.3f", as.numeric(row_of(id)$pred_high))
rk  <- function(id) sprintf("第%d", as.numeric(row_of(id)$centrality_rank))

# 表 A：与皇帝节点比较
A <- data.frame(
  维度 = c("中心性来源", "预测概率", "实际综合名次", "网络功能", "不可替代性"),
  `澄观（MO00）` = c("禀赋＋制度＋偶然", pct("MO00"), rk("MO00"),
                    "桥接僧俗、整合诸宗", "极高（跨宗派＋跨圈层）"),
  `德宗（EM04）` = c("纯制度位置", pct("EM04"), rk("EM04"),
                    "政令发布、资源分配", "中等（皇权可替）"),
  `宪宗（EM06）` = c("纯制度位置", pct("EM06"), rk("EM06"),
                    "政令发布、资源分配", "中等（皇权可替）"),
  check.names = FALSE, stringsAsFactors = FALSE
)
write.csv(A, file.path(OUT, "tbl-4-4-compare-emperor.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# 表 B：与其他高僧比较
B <- data.frame(
  维度 = c("五重禀赋", "预测概率", "实际综合名次", "核心差异"),
  `澄观（MO00）` = c("五维均居首", pct("MO00"), rk("MO00"), "禀赋协同＋制度资本"),
  `MO14（宗密）` = c("知识＋道德突出", pct("MO14"), rk("MO14"), "缺乏制度资本"),
  `MO34（不空）` = c("人格＋关系突出", pct("MO34"), rk("MO34"), "缺乏知识广度"),
  `MO11（湛然）` = c("道德突出", pct("MO11"), rk("MO11"), "缺乏跨域能力"),
  check.names = FALSE, stringsAsFactors = FALSE
)
write.csv(B, file.path(OUT, "tbl-4-4-compare-monk.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("表A\n"); print(A, row.names = FALSE)
cat("\n表B\n"); print(B, row.names = FALSE)
