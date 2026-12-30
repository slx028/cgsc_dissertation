# ============================================================================
# ch04 第九节　图2：文本节点的度—中介分布（原“权威-Hub 散点”判据失效后重画）
# 输入：ch04/_output/tbl-4-9-node-metrics.csv
# 输出：图2_文本节点度中介散点.png（本目录），供正文第九节引用
# 说明：网络按无向去重建图，hub_score 与 authority_score 恒等，
#       原以“权威值—Hub值”两轴区分内核典籍与跨界文本的判据不成立，
#       故改以度（横向联系）与中介中心（通路)两轴重画，并按文本性质三色标记。
# ============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({ library(readxl) })

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
FIG <- SCRIPT_DIR

nm <- read.csv(file.path(OUT, "tbl-4-9-node-metrics.csv"),
               fileEncoding = "UTF-8-BOM", check.names = FALSE)
tx <- nm[nm[["前缀"]] == "B", ]

# 按文本性质三分：传记僧传类、译经经本类、其余（注疏论著）
zhuan <- c("《法界宗五祖略记》", "《妙觉塔记》", "《宋高僧传》", "《六学僧传》", "《通载》")
jing  <- c("《八十华严》", "《四十华严》", "《守护国界主经》", "《观无量寿经疏》")
tx$类别 <- ifelse(tx$Label %in% zhuan, "传记僧传",
            ifelse(tx$Label %in% jing, "译经经本", "注疏论著"))
tx$类别 <- factor(tx$类别, levels = c("注疏论著", "译经经本", "传记僧传"))
pcols <- c("注疏论著" = "#8c8c8c", "译经经本" = "#c0392b", "传记僧传" = "#2f6f4e")

png(file.path(FIG, "图2_文本节点度中介散点.png"),
    width = 1500, height = 1100, res = 170, type = "windows", family = "simsun")
par(mar = c(4.4, 4.6, 3.2, 1.2))
plot(tx[["度"]], tx[["中介中心"]],
     pch = 19, cex = 1.15, col = adjustcolor(pcols[as.character(tx$类别)], 0.9),
     xlim = c(0, 27), ylim = c(-0.002, 0.056),
     xlab = "度（直接关联数）", ylab = "中介中心值",
     main = sprintf("文本节点（n=%d）：度与中介中心分布", nrow(tx)),
     cex.main = 1.05, cex.lab = 0.95, las = 1)
grid(col = "grey90", lty = 1)

lab <- c("《八十华严》", "《法界宗五祖略记》", "《妙觉塔记》",
         "《法界观玄镜》", "《宋高僧传》", "《心要法门》")
pos <- list(c(25, 0.0509), c(14, 0.0078), c(11, 0.0045),
            c(9, 0.0130), c(9, 0.0202), c(4, 0.0325))
adx <- c(-1.9, -1.9, 0.9, -0.9, 0.9, -1.0)
ady <- c(-0.0040, 0.0024, -0.0032, 0.0034, 0.0026, 0.0036)
for (i in seq_along(lab)) {
  text(pos[[i]][1] + adx[i], pos[[i]][2] + ady[i], lab[i], cex = 0.72, col = "grey15")
}

legend("topleft", legend = levels(tx$类别), pch = 19,
       col = pcols[levels(tx$类别)], bty = "n", cex = 0.85)
dev.off()

cat("已出图：", file.path(FIG, "图2_文本节点度中介散点.png"), "\n")
cat("三类之度均值：\n")
print(round(tapply(tx[["度"]], tx$类别, mean), 2))
cat("三类之中介均值：\n")
print(round(tapply(tx[["中介中心"]], tx$类别, mean), 4))
