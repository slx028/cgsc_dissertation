# ============================================================
# ERGM 结果表导出（1,335 节点／2,385 弧，单轮 warm-start 估计）
# 读：ERGM分析结果_修复版v8/ERGM分析结果_修复版v8.xlsx（模型比较、模拟统计量）
#     ERGM分析结果_修复版v8/ERGM模型结果_修复版v8.txt（系数与 p 值）
# 写：_output/tbl-s8-ergm-compare.csv、tbl-s8-ergm-coef.csv、tbl-s8-ergm-simobs.csv
# ============================================================
suppressPackageStartupMessages({library(readxl); library(igraph)})
BASE <- "D:/cgsc_dissertation/_code chapter/ch05/5.8多阶帝网"
OUT  <- file.path(BASE, "_output")
XLS  <- file.path(BASE, "ERGM分析结果_修复版v8/ERGM分析结果_修复版v8.xlsx")
TXT  <- file.path(BASE, "ERGM分析结果_修复版v8/ERGM模型结果_修复版v8.txt")

# ---- 观测统计量 ----
ed <- as.data.frame(read_excel(file.path(BASE, "多阶(1335n+2385e)边表.xlsx"), sheet = "edges2385"))
g  <- graph_from_data_frame(ed[, c("id_source", "id_target")], directed = TRUE)
obs <- c(边数 = ecount(g), 密度 = ecount(g) / (vcount(g) * (vcount(g) - 1)),
         传递性 = transitivity(g, type = "global"), 互惠性 = sum(which_mutual(g)) / 2)

# ---- 模型比较 ----
cm <- as.data.frame(read_excel(XLS, sheet = "模型比较"))
names(cm)[1:3] <- c("模型", "AIC", "BIC")
cm$模型 <- c("模型1 基础", "模型2 节点属性", "模型3 网络结构", "模型4 完整")
cm <- cm[, c("模型", "AIC", "BIC")]
cm$AIC <- round(cm$AIC, 2); cm$BIC <- round(cm$BIC, 2)
cm$版本 <- "现轮"
cm$ΔAIC <- c(NA, round(cm$AIC[-1] - cm$AIC[1], 2))
cm$ΔBIC <- c(NA, round(cm$BIC[-1] - cm$BIC[1], 2))
cm <- cm[, c("模型", "版本", "AIC", "BIC", "ΔAIC", "ΔBIC")]
print(cm)

# ---- 系数（模型3、4，解析 txt） ----
L <- readLines(TXT, encoding = "UTF-8", warn = FALSE)
grab <- function(tag) {
  i <- grep(paste0("^--- 模型", tag), L)[1]
  j <- i + grep("^---$", L[(i + 1):length(L)])[1]
  b <- trimws(L[(i + 1):(j - 1)])
  b <- b[grepl("^[A-Za-z][A-Za-z0-9._]*[[:space:]]+-?[0-9]", b)]
  p <- strsplit(b, "[[:space:]]+")
  d <- data.frame(系数 = sapply(p, `[`, 1),
                  估计 = as.numeric(sapply(p, `[`, 2)),
                  标准误 = as.numeric(sapply(p, `[`, 3)),
                  p = suppressWarnings(as.numeric(sapply(p, function(x) if (length(x) >= 6) x[6] else NA))),
                  stringsAsFactors = FALSE)
  d$p[is.na(d$p)] <- 0.0001
  d$系数 <- sub("^gwesp\\.OTP\\.fixed\\.0\\.25$", "gwesp (decay=0.25)", d$系数)
  d$系数 <- sub("^gwdsp\\.OTP\\.fixed\\.0\\.25$", "gwdsp (decay=0.25)", d$系数)
  d$系数 <- sub("^nodecov\\.layer$", "nodecov.layer", d$系数)
  d$系数 <- sub("^absdiff\\.layer$", "absdiff.layer", d$系数)
  d
}
cf <- rbind(data.frame(模型 = "模型3", grab(3), stringsAsFactors = FALSE),
            data.frame(模型 = "模型4", grab(4), stringsAsFactors = FALSE))
cf$估计 <- round(cf$估计, 4); cf$标准误 <- round(cf$标准误, 4)
cf$显著性 <- ifelse(cf$p < 0.001, "***", ifelse(cf$p < 0.01, "**", ifelse(cf$p < 0.05, "*", "ns")))
cf$p <- round(cf$p, 4)
cf <- cf[, c("模型", "系数", "估计", "标准误", "p", "显著性")]
print(cf, row.names = FALSE)

# ---- 模拟 vs 观测 ----
s9 <- as.data.frame(read_excel(XLS, sheet = "模拟统计量"))
key <- c("边数", "密度", "传递性", "互惠性")
sim <- c(边数 = mean(s9$edges), 密度 = mean(s9$density),
         传递性 = mean(s9$transitivity), 互惠性 = mean(s9$reciprocity.Mut))
so <- data.frame(指标 = key,
                 模拟 = round(as.numeric(sim[key]), 4),
                 观测 = round(as.numeric(obs[key]), 4),
                 stringsAsFactors = FALSE)
so$偏差 <- round(so$模拟 - so$观测, 4)
print(so, row.names = FALSE)

wr <- function(d, nm) write.csv(d, file.path(OUT, paste0(nm, ".csv")),
                                row.names = FALSE, fileEncoding = "UTF-8")
wr(cm, "tbl-s8-ergm-compare")
wr(cf, "tbl-s8-ergm-coef")
wr(so, "tbl-s8-ergm-simobs")
cat("\n已写出三表至：", OUT, "\n")
