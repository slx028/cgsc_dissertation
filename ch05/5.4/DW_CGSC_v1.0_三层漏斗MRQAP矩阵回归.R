# ============================================
# 澄观社会资本"三层漏斗"模型：MRQAP矩阵回归
# ============================================
# 【迁移说明 2026-11-02】DW_CGSC 第6节
#   原文件：澄观社会资本三层漏斗模型MRQAP矩阵回归.R（迁移前原件已归档，备份目录已清理）
#   数据目录：D:/cgsc_dissertation/_code chapter/ch05/5.4/6-三层漏斗数据/
#   原 possible_dirs 探测（D:/【三层漏斗】、D:/000/060TERGM、D:/cgsc/dissertation-PDF、
#   D:/【三维度分析】、getwd()）已移除；数据目录以绝对路径读取，全脚本不调用 setwd。
#   输出（MRQAP_网络描述统计.csv / QAP_相关检验结果.csv / MRQAP_结果汇总.csv /
#   三层漏斗_MRQAP_分析结果.pdf）一律写入 5.4/_output，数据目录保持只读，文件名不变。
#   分析逻辑（netlm 模型1-5、QAP置换、描述统计、gplot可视化）一律未改动。
# ============================================

# ---- 0. 包加载与设置 ----

packages <- c("sna", "asnipe", "igraph", "ggplot2", "reshape2")
for(pkg in packages) {
    if(!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

# ============================================
# 工作目录（迁移后固定指向第6节数据目录）
# ============================================

cat("【0. 工作目录设置】\n")

current_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.4/6-三层漏斗数据"
if(!dir.exists(current_dir)) {
    stop(paste("数据目录不存在，请检查路径:", current_dir))
}
# 数据目录只读；一切产出（CSV 与 PDF）写入 5.4/_output
out_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.4/_output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
cat("  ✓ 数据目录（只读）:", current_dir, "\n")
cat("  ✓ 输出目录:", out_dir, "\n")

# ============================================
# 1. 数据读取与预处理
# ============================================

cat("\n【1. 数据读取】\n")

# 安全读取函数
read_matrix_safe <- function(filename) {
    path <- file.path(current_dir, filename)
    if(!file.exists(path)) {
        stop(paste("无法找到文件:", path))
    }
    raw <- read.csv(path, check.names = FALSE, row.names = 1, stringsAsFactors = FALSE)
    mat <- as.matrix(raw)
    rn <- rownames(mat)
    mat <- apply(mat, 2, as.numeric)
    rownames(mat) <- rn
    return(mat)
}

M1 <- read_matrix_safe("M1_皇权_无向_邻接矩阵.csv")
M2 <- read_matrix_safe("M2_请法护法_无向_邻接矩阵.csv")
M3 <- read_matrix_safe("M3_著作关联_无向_邻接矩阵.csv")
M23 <- read_matrix_safe("M23_第二层合并_无向_邻接矩阵.csv")
M4 <- read_matrix_safe("M4_文人赞颂_无向_邻接矩阵.csv")

# 读取节点属性
attr_path <- file.path(current_dir, "节点属性矩阵.csv")
attr_df <- read.csv(attr_path, stringsAsFactors = FALSE)
node_attr <- attr_df$Attribute

n <- nrow(M1)
cat("  节点数:", n, "\n")
cat("  身份分布: 皇帝", sum(node_attr == 1), 
    ", 官员", sum(node_attr == 2), 
    ", 僧人", sum(node_attr == 3), 
    ", 文人", sum(node_attr == 4), "\n\n")

# ============================================
# 2. 网络描述性统计
# ============================================

cat("【2. 网络描述性统计】\n")

stats_list <- list()
matrix_names <- c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并", "M4_文人赞颂")
matrices <- list(M1, M2, M3, M23, M4)

for(idx in 1:5) {
    mat <- matrices[[idx]]
    name <- matrix_names[idx]
    
    cg_idx <- which(rownames(mat) == "A001755")
    if(length(cg_idx) == 0) cg_idx <- 1
    
    tri_idx <- lower.tri(mat, diag = TRUE)
    vals <- mat[tri_idx]
    
    edges <- sum(vals > 0)
    max_edges <- n * (n + 1) / 2
    density <- edges / max_edges
    weight_sum <- sum(vals)
    avg_weight <- ifelse(edges > 0, weight_sum / edges, 0)
    
    cg_row <- sum(mat[cg_idx, ] > 0)
    cg_degree <- cg_row
    
    stats_list[[idx]] <- data.frame(
        Matrix = name,
        Nodes = n,
        Edges = edges,
        Density_pct = round(density * 100, 2),
        Weight_Sum = round(weight_sum, 2),
        Avg_Weight = round(avg_weight, 3),
        CG_Degree = cg_degree
    )
}

stats_df <- do.call(rbind, stats_list)
print(stats_df, row.names = FALSE)
write.csv(stats_df, file.path(out_dir, "MRQAP_网络描述统计.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n  ✓ 描述统计已保存\n\n")

# ============================================
# 3. QAP矩阵相关检验
# ============================================

cat("【3. QAP矩阵相关检验】\n")

qap_correlation <- function(mat1, mat2, reps = 1000, seed = 42) {
    set.seed(seed)
    idx <- lower.tri(mat1, diag = TRUE)
    v1 <- mat1[idx]
    v2 <- mat2[idx]
    valid <- complete.cases(v1, v2)
    v1 <- v1[valid]
    v2 <- v2[valid]
    obs_cor <- cor(v1, v2, use = "complete.obs")
    perm_cors <- replicate(reps, {
        perm_v2 <- sample(v2)
        cor(v1, perm_v2, use = "complete.obs")
    })
    p_value <- mean(abs(perm_cors) >= abs(obs_cor))
    ci_lower <- quantile(perm_cors, 0.025)
    ci_upper <- quantile(perm_cors, 0.975)
    list(observed = obs_cor, p_value = p_value, perm_distribution = perm_cors,
         reps = reps, ci_lower = ci_lower, ci_upper = ci_upper)
}

qap_pairs <- list(
    list(M1, M2, "M1-M2", "皇权-请法护法"),
    list(M2, M3, "M2-M3", "请法护法-著作关联"),
    list(M1, M3, "M1-M3", "皇权-著作关联"),
    list(M1, M23, "M1-M23", "皇权-第二层合并")
)

qap_results <- list()

for(pair in qap_pairs) {
    result <- qap_correlation(pair[[1]], pair[[2]], reps = 1000)
    qap_results[[pair[[3]]]] <- result
    cat("\n  ", pair[[3]], "(", pair[[4]], "):\n", sep="")
    cat("    r=", round(result$observed, 4), ", p=", format(result$p_value, scientific = TRUE, digits = 4), "\n")
    cat("    95% CI: [", round(result$ci_lower, 4), ", ", round(result$ci_upper, 4), "]\n", sep="")
}

qap_summary <- data.frame(
    Pair = c("M1-M2", "M2-M3", "M1-M3", "M1-M23"),
    Description = c("皇权-请法护法", "请法护法-著作关联", "皇权-著作关联", "皇权-第二层合并"),
    Observed_Cor = sapply(qap_results, function(x) x$observed),
    P_Value = sapply(qap_results, function(x) x$p_value),
    CI_Lower = sapply(qap_results, function(x) x$ci_lower),
    CI_Upper = sapply(qap_results, function(x) x$ci_upper)
)

write.csv(qap_summary, file.path(out_dir, "QAP_相关检验结果.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n  ✓ QAP结果已保存\n\n")

# ============================================
# 4. MRQAP回归模型
# ============================================

cat("【4. MRQAP回归模型】\n")

safe_summary <- function(model, model_name) {
    cat("\n  ", model_name, "\n", sep="")
    cat("  ", paste(rep("=", 60), collapse = ""), "\n", sep="")
    tryCatch({
        print(summary(model))
    }, error = function(e) {
        cat("  模型输出错误:", e$message, "\n")
    })
}

cat("\n  运行模型1: M2 ~ M1 ...\n")
model1 <- netlm(M2, list(M1), nullhyp = "qap", reps = 1000)
safe_summary(model1, "模型1: M2 ~ M1 (皇权→请法护法)")

cat("\n  运行模型2: M3 ~ M2 + M1 ...\n")
model2 <- netlm(M3, list(M2, M1), nullhyp = "qap", reps = 1000)
safe_summary(model2, "模型2: M3 ~ M2 + M1 (中介效应)")

cat("\n  运行模型3: M23 ~ M1 ...\n")
model3 <- netlm(M23, list(M1), nullhyp = "qap", reps = 1000)
safe_summary(model3, "模型3: M23 ~ M1 (合并→皇权)")

cat("\n  运行模型4: M2 ~ M1 + 节点属性 ...\n")
sender_attr_mat <- matrix(0, n, n)
receiver_attr_mat <- matrix(0, n, n)
emperor_monk_mat <- matrix(0, n, n)
for(i in 1:n) {
    for(j in 1:n) {
        sender_attr_mat[i,j] <- node_attr[i]
        receiver_attr_mat[i,j] <- node_attr[j]
        if(node_attr[i] == 1 && node_attr[j] == 3) emperor_monk_mat[i,j] <- 1
    }
}
model4 <- netlm(M2, list(M1, sender_attr_mat, receiver_attr_mat, emperor_monk_mat), 
                nullhyp = "qap", reps = 1000)
safe_summary(model4, "模型4: M2 ~ M1 + 节点属性 (身份调节)")

cat("\n  运行模型5: M23 ~ M1 + 节点属性 ...\n")
model5 <- netlm(M23, list(M1, sender_attr_mat, receiver_attr_mat, emperor_monk_mat), 
                nullhyp = "qap", reps = 1000)
safe_summary(model5, "模型5: M23 ~ M1 + 节点属性 (合并+身份)")

# ============================================
# 5. 结果汇总
# ============================================

cat("\n【5. 结果汇总】\n")

get_rsq <- function(m) { y <- m$fitted.values + m$residuals; 1 - sum(m$residuals^2) / sum((y - mean(y))^2) }
get_pval <- function(m, k) { r2 <- get_rsq(m); nn <- length(m$residuals); Fs <- (r2/k) / ((1-r2)/(nn-1-k)); pf(Fs, k, nn-1-k, lower.tail=FALSE) }

results <- data.frame(
    Model = c("M2~M1", "M3~M2+M1", "M23~M1", "M2~M1+Attr", "M23~M1+Attr"),
    R2 = c(get_rsq(model1), get_rsq(model2), get_rsq(model3), get_rsq(model4), get_rsq(model5)),
    p_value = c(get_pval(model1,1), get_pval(model2,2), get_pval(model3,1), get_pval(model4,4), get_pval(model5,4))
)

print(results, row.names = FALSE)
write.csv(results, file.path(out_dir, "MRQAP_结果汇总.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n  ✓ 结果汇总已保存\n")

# ============================================
# 6. 展平回归
# ============================================

cat("\n【6. 展平回归（补充）】\n")
idx <- lower.tri(M1, diag = TRUE)
M1_vec <- M1[idx]
M2_vec <- M2[idx]
M3_vec <- M3[idx]
M23_vec <- M23[idx]

flat1 <- lm(M2_vec ~ M1_vec)
flat2 <- lm(M3_vec ~ M2_vec + M1_vec)
flat3 <- lm(M23_vec ~ M1_vec)

cat("\n  M2 ~ M1: R²=", summary(flat1)$r.squared, "\n")
cat("  M3 ~ M2+M1: R²=", summary(flat2)$r.squared, "\n")
cat("  M23 ~ M1: R²=", summary(flat3)$r.squared, "\n")

# ============================================
# 7. 可视化
# ============================================

cat("\n【7. 生成可视化】\n")

tryCatch({
    pdf(file.path(out_dir, "三层漏斗_MRQAP_分析结果.pdf"), width = 16, height = 12)
    par(mfrow = c(3, 2))
    
    gplot(M1, displaylabels = FALSE, main = "M1: 皇权矩阵", 
          edge.lwd = M1 * 2, vertex.cex = 1.5, vertex.col = "gold")
    gplot(M2, displaylabels = FALSE, main = "M2: 请法护法矩阵",
          edge.lwd = M2 * 2, vertex.cex = 1.5, vertex.col = "steelblue")
    gplot(M3, displaylabels = FALSE, main = "M3: 著作关联矩阵",
          edge.lwd = M3 * 2, vertex.cex = 1.5, vertex.col = "forestgreen")
    gplot(M23, displaylabels = FALSE, main = "M23: 合并矩阵",
          edge.lwd = M23 * 2, vertex.cex = 1.5, vertex.col = "purple")
    gplot(M4, displaylabels = FALSE, main = "M4: 文人赞颂矩阵",
          edge.lwd = M4 * 2, vertex.cex = 1.5, vertex.col = "red")
    
    hist(qap_results[["M1-M2"]]$perm_distribution, breaks = 30, 
         main = "M1-M2 QAP置换分布", xlab = "相关系数",
         col = "lightblue", border = "white")
    abline(v = qap_results[["M1-M2"]]$observed, col = "red", lwd = 2)
    
    dev.off()
    cat("  ✓ 可视化已保存: 三层漏斗_MRQAP_分析结果.pdf\n")
}, error = function(e) {
    cat("  PDF生成错误:", e$message, "\n")
})

# ============================================
# 8. 密度与中心性
# ============================================

cat("\n【8. 网络密度】\n")
cat("  M1:", round(gden(M1), 4), "\n")
cat("  M2:", round(gden(M2), 4), "\n")
cat("  M3:", round(gden(M3), 4), "\n")
cat("  M23:", round(gden(M23), 4), "\n")
cat("  M4:", round(gden(M4), 4), "\n")

# ============================================
# 9. 完成
# ============================================

cat("\n========================================\n")
cat("MRQAP分析完成！\n")
cat("========================================\n")
cat("\n生成文件:\n")
cat("  1. MRQAP_网络描述统计.csv\n")
cat("  2. QAP_相关检验结果.csv\n")
cat("  3. MRQAP_结果汇总.csv\n")
cat("  4. 三层漏斗_MRQAP_分析结果.pdf\n")
cat("\n数据目录（只读）:", current_dir, "\n")
cat("输出目录:", out_dir, "\n")
