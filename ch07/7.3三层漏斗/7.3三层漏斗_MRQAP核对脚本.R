# ============================================================
# 7.3 三层漏斗 —— 从最新 nodes85+edges(p1-p4).xlsx 重建 M1-M4
# 矩阵并复跑 MRQAP 回归 的核对脚本
# ============================================================
# 输入  : D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx
#         （edges_746 表：746 条边；nodes_total 表：85 个节点）
# 输出  : D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗/
#         M1/M2/M3/M4/M23 无向加权邻接矩阵.csv
#         节点属性矩阵.csv
#         MRQAP_网络描述统计.csv / QAP_相关检验结果.csv / MRQAP_结果汇总.csv
#         三层漏斗_MRQAP_分析结果.pdf
#         7.3三层漏斗_核对报告.txt
# ============================================================
# 层分配规则（由权威文件《三层漏斗_新数据_层分配边表.csv》(2026-10-25,
# 126 条澄观自我中心边)反推，已逐格验证与现有矩阵完全一致）：
#   M1 皇权    weight=1.00 : 遇恩得度, 历九朝, 召译不空译场, 七帝门师, 诏译赐号
#   M2 请法护法 weight=0.80 : 请法, 请法作序, 奉勅译经, 留住, 请法护法, 迎请
#   M3 著作关联 weight=0.85 : 结交最深, 《华严纲要》, 或从戒训, 为其撰著, 为其作序
#   M4 文人赞颂 weight=0.65 : 赞其德
#   M23 = pmax(M2, M3)  （并集，每格取较高层权重；43 对、Weight_Sum=35.45）
# 说明：“为其作著”(P3, 24 条) 与其余关系类型（师徒/交往/共译/同门等）
#       均不在三层漏斗的层定义内，故不进入任一矩阵。
# ============================================================

# ---------- 0. 包加载 ----------
packages <- c("readxl", "sna", "asnipe", "igraph", "ggplot2", "reshape2")
for(pkg in packages) {
    if(!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

# ---------- 路径（本地化，按需修改） ----------
input_xlsx <- "D:/cgsc_dissertation/_code chapter/ch07/_input/nodes85+edges(p1-p4).xlsx"
out_dir    <- "D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗"
# 参考目录：存放 2026-10-25 基线矩阵（仅用于核对，可为空/不存在则跳过矩阵比对）
ref_dir    <- "D:/【三层漏斗】"

if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
cat("输出目录:", out_dir, "\n")

# ---------- 1. 读取节点表 ----------
nodes <- as.data.frame(readxl::read_excel(input_xlsx, sheet = "nodes_total"))
node_id <- as.character(nodes$id)
node_label <- as.character(nodes$Label)
node_acode <- ifelse(is.na(nodes$id_CB_HSNA), "", as.character(nodes$id_CB_HSNA))
node_acode <- trimws(node_acode)
node_ident <- as.character(nodes[["身份"]])

n <- length(node_id)
cat("节点数:", n, "\n")

# 澄观 id（edges_746 中澄观=MO00，此处按 Label 定位，更稳健）
cg_id <- node_id[which(node_label == "澄观")]
if(length(cg_id) != 1) stop("未能在 nodes_total 中唯一定位澄观节点！")
cat("澄观 id:", cg_id, "\n")

# 身份 -> Attribute（1=皇帝, 2=官员, 3=僧人, 4=文人）
attr_code <- c("皇帝" = 1, "官员" = 2, "僧人" = 3, "文人" = 4)
node_attr <- as.numeric(attr_code[node_ident])
if(any(is.na(node_attr))) {
    stop("nodes_total 中存在未识别的身份值: ",
         paste(unique(node_ident[is.na(node_attr)]), collapse = ", "))
}
cat("身份分布: 皇帝", sum(node_attr == 1), ", 官员", sum(node_attr == 2),
    ", 僧人", sum(node_attr == 3), ", 文人", sum(node_attr == 4), "\n\n")

# 节点矩阵标签（复刻现有矩阵：A 码唯一且非空/非“-”时用 A 码，否则用 id）
acode_count <- table(node_acode)
make_label <- function(id, ac) {
    if(ac %in% c("", "-", "NA")) return(id)
    if(as.numeric(acode_count[ac]) == 1) return(ac)
    return(id)
}
node_label_mat <- mapply(make_label, node_id, node_acode)
if(length(unique(node_label_mat)) != n) stop("生成 85 个矩阵标签不唯一，请检查 A 码！")

# ---------- 2. 读取边表并筛选澄观自我中心边 ----------
edges <- as.data.frame(readxl::read_excel(input_xlsx, sheet = "edges_746"))
edges$source <- as.character(edges$source)
edges$target <- as.character(edges$target)
edges$relationship_type <- as.character(edges$relationship_type)

cat("edges_746 总边数:", nrow(edges), "\n")
ego <- edges[(edges$source == cg_id) | (edges$target == cg_id), ]
cat("澄观自我中心边数:", nrow(ego), "\n\n")

# ---------- 3. 层定义与矩阵构建 ----------
layer_types <- list(
    M1 = c("遇恩得度", "历九朝", "召译不空译场", "七帝门师", "诏译赐号"),
    M2 = c("请法", "请法作序", "奉勅译经", "留住", "请法护法", "迎请"),
    M3 = c("结交最深", "《华严纲要》", "或从戒训", "为其撰著", "为其作序"),
    M4 = c("赞其德")
)
layer_w <- c(M1 = 1.00, M2 = 0.80, M3 = 0.85, M4 = 0.65)
mat_names <- c(M1 = "皇权", M2 = "请法护法", M3 = "著作关联", M4 = "文人赞颂")

id_pos <- setNames(seq_len(n), node_id)   # id -> 位置

build_layer_matrix <- function(lyr) {
    M <- matrix(0, n, n, dimnames = list(node_label_mat, node_label_mat))
    rows <- ego[ego$relationship_type %in% layer_types[[lyr]], ]
    for(k in seq_len(nrow(rows))) {
        i <- id_pos[[rows$source[k]]]
        j <- id_pos[[rows$target[k]]]
        if(is.na(i) || is.na(j)) stop("层内边出现不在节点表中的 id: ",
                                      rows$source[k], "->", rows$target[k])
        M[i, j] <- layer_w[[lyr]]
        M[j, i] <- layer_w[[lyr]]
    }
    M
}

M1 <- build_layer_matrix("M1")
M2 <- build_layer_matrix("M2")
M3 <- build_layer_matrix("M3")
M4 <- build_layer_matrix("M4")
M23 <- pmax(M2, M3)   # 第二层合并 = 并集取较高权重

# 各层有向条数 / 唯一配对 核对
for(lyr in names(layer_types)) {
    m <- get(lyr)
    cat(sprintf("  %s: 有向 %d 条, 唯一配对 %d, 权重 %s\n",
                lyr,
                sum(ego$relationship_type %in% layer_types[[lyr]]),
                sum((m[lower.tri(m, diag = FALSE)] > 0)),
                format(layer_w[[lyr]], nsmall = 2)))
}
cat(sprintf("  M23: 唯一配对 %d\n", sum((M23[lower.tri(M23, diag = FALSE)] > 0))))
cat("\n")

# ---------- 4. 写出矩阵与节点属性矩阵 ----------
write_csv_mat <- function(M, file) {
    write.csv(M, file, row.names = TRUE)
}
write_csv_mat(M1,  file.path(out_dir, "M1_皇权_无向_邻接矩阵.csv"))
write_csv_mat(M2,  file.path(out_dir, "M2_请法护法_无向_邻接矩阵.csv"))
write_csv_mat(M3,  file.path(out_dir, "M3_著作关联_无向_邻接矩阵.csv"))
write_csv_mat(M23, file.path(out_dir, "M23_第二层合并_无向_邻接矩阵.csv"))
write_csv_mat(M4,  file.path(out_dir, "M4_文人赞颂_无向_邻接矩阵.csv"))

attr_df <- data.frame(Node = node_label_mat, Attribute = sprintf("%.1f", node_attr))
write.csv(attr_df, file.path(out_dir, "节点属性矩阵.csv"), row.names = FALSE)
cat("✓ 矩阵与节点属性矩阵已写入:", out_dir, "\n\n")

# ---------- 5. 与 2026-10-25 基线矩阵核对 ----------
verify_log <- character()
if(dir.exists(ref_dir)) {
    ref_files <- c(M1 = "M1_皇权_无向_邻接矩阵.csv",
                   M2 = "M2_请法护法_无向_邻接矩阵.csv",
                   M3 = "M3_著作关联_无向_邻接矩阵.csv",
                   M23 = "M23_第二层合并_无向_邻接矩阵.csv",
                   M4 = "M4_文人赞颂_无向_邻接矩阵.csv")
    for(lyr in names(ref_files)) {
        rf <- file.path(ref_dir, ref_files[[lyr]])
        if(file.exists(rf)) {
            ref <- read.csv(rf, check.names = FALSE, row.names = 1)
            ref <- as.matrix(ref)
            # 直接重读本脚本写出的矩阵文件作为核对对象
            cur <- read.csv(file.path(out_dir, ref_files[[lyr]]),
                            check.names = FALSE, row.names = 1)
            cur <- as.matrix(cur)
            # 标签做归一化（去首尾空白）后按序比对
            same_names <- isTRUE(all.equal(trimws(rownames(cur)), trimws(rownames(ref)))) &&
                          isTRUE(all.equal(trimws(colnames(cur)), trimws(colnames(ref))))
            same_val <- isTRUE(all.equal(unname(cur), unname(ref), tolerance = 1e-9))
            msg <- paste0(lyr, ": 行/列标签一致 = ", same_names,
                          " ; 数值完全一致 = ", same_val,
                          " ; 非零(重建/基线) = ",
                          sum(cur != 0), "/", sum(ref != 0))
            cat("核对矩阵 ", msg, "\n")
            verify_log <- c(verify_log, paste0("[矩阵] ", msg))
        } else {
            cat("参考矩阵不存在(跳过):", rf, "\n")
        }
    }
} else {
    cat("参考目录不存在，跳过矩阵逐格核对:", ref_dir, "\n")
}

# ---------- 6. MRQAP 分析（复刻主脚本逻辑） ----------
cat("\n【1. 网络描述性统计】\n")
stats_list <- list()
matrix_names <- c("M1_皇权", "M2_请法护法", "M3_著作关联", "M23_合并", "M4_文人赞颂")
matrices <- list(M1, M2, M3, M23, M4)
for(idx in 1:5) {
    mat <- matrices[[idx]]
    tri_idx <- lower.tri(mat, diag = TRUE)
    vals <- mat[tri_idx]
    edge_count <- sum(vals > 0)     # 注意：勿用“edges”作局部变量名，避免覆盖全局边表
    max_edges <- n * (n + 1) / 2
    density <- edge_count / max_edges
    weight_sum <- sum(vals)
    avg_weight <- ifelse(edge_count > 0, weight_sum / edge_count, 0)
    cg_row <- sum(mat[id_pos[[cg_id]], ] > 0)
    stats_list[[idx]] <- data.frame(
        Matrix = matrix_names[idx], Nodes = n, Edges = edge_count,
        Density_pct = round(density * 100, 2),
        Weight_Sum = round(weight_sum, 2),
        Avg_Weight = round(avg_weight, 3),
        CG_Degree = cg_row)
}
stats_df <- do.call(rbind, stats_list)
print(stats_df, row.names = FALSE)
write.csv(stats_df, file.path(out_dir, "MRQAP_网络描述统计.csv"), row.names = FALSE)

# QAP 相关
qap_correlation <- function(mat1, mat2, reps = 1000, seed = 42) {
    set.seed(seed)
    idx <- lower.tri(mat1, diag = TRUE)
    v1 <- mat1[idx]; v2 <- mat2[idx]
    valid <- complete.cases(v1, v2); v1 <- v1[valid]; v2 <- v2[valid]
    obs_cor <- cor(v1, v2, use = "complete.obs")
    perm_cors <- replicate(reps, { perm_v2 <- sample(v2); cor(v1, perm_v2, use = "complete.obs") })
    p_value <- mean(abs(perm_cors) >= abs(obs_cor))
    list(observed = obs_cor, p_value = p_value,
         perm_distribution = perm_cors,
         ci_lower = quantile(perm_cors, 0.025), ci_upper = quantile(perm_cors, 0.975))
}
cat("\n【2. QAP矩阵相关检验】\n")
qap_pairs <- list(list(M1, M2, "M1-M2"), list(M2, M3, "M2-M3"),
                  list(M1, M3, "M1-M3"), list(M1, M23, "M1-M23"))
qap_results <- list()
for(pair in qap_pairs) {
    res <- qap_correlation(pair[[1]], pair[[2]], reps = 1000)
    qap_results[[pair[[3]]]] <- res
    cat("  ", pair[[3]], "r=", round(res$observed, 4),
        ", p=", format(res$p_value, scientific = TRUE, digits = 4),
        ", CI[", round(res$ci_lower, 4), ", ", round(res$ci_upper, 4), "]\n")
}
qap_summary <- data.frame(
    Pair = c("M1-M2", "M2-M3", "M1-M3", "M1-M23"),
    Description = c("皇权-请法护法", "请法护法-著作关联", "皇权-著作关联", "皇权-第二层合并"),
    Observed_Cor = sapply(qap_results, function(x) x$observed),
    P_Value = sapply(qap_results, function(x) x$p_value),
    CI_Lower = sapply(qap_results, function(x) x$ci_lower),
    CI_Upper = sapply(qap_results, function(x) x$ci_upper))
write.csv(qap_summary, file.path(out_dir, "QAP_相关检验结果.csv"), row.names = FALSE)

# MRQAP 模型
cat("\n【3. MRQAP回归模型】\n")
model1 <- netlm(M2,  list(M1), nullhyp = "qap", reps = 1000)          # M2 ~ M1
model2 <- netlm(M3,  list(M2, M1), nullhyp = "qap", reps = 1000)      # M3 ~ M2 + M1
model3 <- netlm(M23, list(M1), nullhyp = "qap", reps = 1000)          # M23 ~ M1
sender_attr_mat <- matrix(0, n, n); receiver_attr_mat <- matrix(0, n, n)
emperor_monk_mat <- matrix(0, n, n)
for(i in 1:n) for(j in 1:n) {
    sender_attr_mat[i, j] <- node_attr[i]
    receiver_attr_mat[i, j] <- node_attr[j]
    if(node_attr[i] == 1 && node_attr[j] == 3) emperor_monk_mat[i, j] <- 1
}
model4 <- netlm(M2,  list(M1, sender_attr_mat, receiver_attr_mat, emperor_monk_mat),
                nullhyp = "qap", reps = 1000)                          # M2 ~ M1 + Attr
model5 <- netlm(M23, list(M1, sender_attr_mat, receiver_attr_mat, emperor_monk_mat),
                nullhyp = "qap", reps = 1000)                          # M23 ~ M1 + Attr

get_rsq <- function(m) { y <- m$fitted.values + m$residuals; 1 - sum(m$residuals^2) / sum((y - mean(y))^2) }
get_pval <- function(m, k) { r2 <- get_rsq(m); nn <- length(m$residuals)
    Fs <- (r2/k) / ((1-r2)/(nn-1-k)); pf(Fs, k, nn-1-k, lower.tail = FALSE) }
results <- data.frame(
    Model = c("M2~M1", "M3~M2+M1", "M23~M1", "M2~M1+Attr", "M23~M1+Attr"),
    R2 = c(get_rsq(model1), get_rsq(model2), get_rsq(model3), get_rsq(model4), get_rsq(model5)),
    p_value = c(get_pval(model1, 1), get_pval(model2, 2), get_pval(model3, 1),
                get_pval(model4, 4), get_pval(model5, 4)))
print(results, row.names = FALSE)
write.csv(results, file.path(out_dir, "MRQAP_结果汇总.csv"), row.names = FALSE)

# 展平回归（补充）
idx <- lower.tri(M1, diag = TRUE)
M1_vec <- M1[idx]; M2_vec <- M2[idx]; M3_vec <- M3[idx]; M23_vec <- M23[idx]
flat1 <- lm(M2_vec ~ M1_vec); flat2 <- lm(M3_vec ~ M2_vec + M1_vec); flat3 <- lm(M23_vec ~ M1_vec)
cat("\n【4. 展平回归（补充）】\n")
cat("  M2 ~ M1: R²=", summary(flat1)$r.squared, "\n")
cat("  M3 ~ M2+M1: R²=", summary(flat2)$r.squared, "\n")
cat("  M23 ~ M1: R²=", summary(flat3)$r.squared, "\n")

# 密度
cat("\n【5. 网络密度】\n")
cat("  M1:", round(gden(M1), 4), "\n")
cat("  M2:", round(gden(M2), 4), "\n")
cat("  M3:", round(gden(M3), 4), "\n")
cat("  M23:", round(gden(M23), 4), "\n")
cat("  M4:", round(gden(M4), 4), "\n")

# 可视化（复刻主脚本）
tryCatch({
    pdf(file.path(out_dir, "三层漏斗_MRQAP_分析结果.pdf"), width = 16, height = 12)
    par(mfrow = c(3, 2))
    gplot(M1,  displaylabels = FALSE, main = "M1: 皇权矩阵", edge.lwd = M1 * 2,  vertex.cex = 1.5, vertex.col = "gold")
    gplot(M2,  displaylabels = FALSE, main = "M2: 请法护法矩阵", edge.lwd = M2 * 2,  vertex.cex = 1.5, vertex.col = "steelblue")
    gplot(M3,  displaylabels = FALSE, main = "M3: 著作关联矩阵", edge.lwd = M3 * 2,  vertex.cex = 1.5, vertex.col = "forestgreen")
    gplot(M23, displaylabels = FALSE, main = "M23: 合并矩阵", edge.lwd = M23 * 2, vertex.cex = 1.5, vertex.col = "purple")
    gplot(M4,  displaylabels = FALSE, main = "M4: 文人赞颂矩阵", edge.lwd = M4 * 2,  vertex.cex = 1.5, vertex.col = "red")
    hist(qap_results[["M1-M2"]]$perm_distribution, breaks = 30,
         main = "M1-M2 QAP置换分布", xlab = "相关系数", col = "lightblue", border = "white")
    abline(v = qap_results[["M1-M2"]]$observed, col = "red", lwd = 2)
    dev.off()
    cat("  ✓ 可视化已保存: 三层漏斗_MRQAP_分析结果.pdf\n")
}, error = function(e) cat("  PDF生成错误:", e$message, "\n"))

# ---------- 7. 与 10-25 基线数值核对报告 ----------
baseline <- data.frame(
    Key = c("QAP.M1-M2", "QAP.M2-M3", "QAP.M1-M3", "QAP.M1-M23",
            "R2.M2~M1", "R2.M3~M2+M1", "R2.M23~M1", "R2.M2~M1+Attr", "R2.M23~M1+Attr",
            "Dens.M1", "Dens.M2", "Dens.M3", "Dens.M23", "Dens.M4",
            "Desc.M1.Edges", "Desc.M1.Weight", "Desc.M2.Edges", "Desc.M2.Weight",
            "Desc.M3.Edges", "Desc.M3.Weight", "Desc.M23.Edges", "Desc.M23.Weight",
            "Desc.M4.Edges", "Desc.M4.Weight"),
    Ref = c(0.3054, 0.6711, -0.0038, 0.2925,
            0.09324, 0.49836, 0.08553, 0.09476, 0.08721,
            0.0025, 0.0094, 0.005, 0.0099, 2e-4,
            9, 9.00, 42, 33.60, 21, 17.85, 43, 35.45, 1, 0.65))
cur <- c(
    qap_results[["M1-M2"]]$observed, qap_results[["M2-M3"]]$observed,
    qap_results[["M1-M3"]]$observed, qap_results[["M1-M23"]]$observed,
    results$R2,
    gden(M1), gden(M2), gden(M3), gden(M23), gden(M4),
    stats_df$Edges[1], stats_df$Weight_Sum[1], stats_df$Edges[2], stats_df$Weight_Sum[2],
    stats_df$Edges[3], stats_df$Weight_Sum[3], stats_df$Edges[4], stats_df$Weight_Sum[4],
    stats_df$Edges[5], stats_df$Weight_Sum[5])
baseline$Cur <- cur
baseline$Match <- ifelse(abs(baseline$Cur - baseline$Ref) < 5e-3 |
                         (baseline$Key %in% c("Desc.M1.Edges","Desc.M2.Edges","Desc.M3.Edges",
                                              "Desc.M23.Edges","Desc.M4.Edges") &
                          baseline$Cur == baseline$Ref),
                         "OK", "DIFF")

cat("\n\n========== 与 2026-10-25 基线数值核对 ==========\n")
print(baseline, row.names = FALSE)
n_diff <- sum(baseline$Match == "DIFF")
cat("核对结论:", ifelse(n_diff == 0, "全部一致，无需更新数值", paste(n_diff, "项不一致，请复核")), "\n")

report <- c(
    "7.3 三层漏斗 MRQAP 核对报告",
    paste("生成时间:", Sys.time()),
    paste("输入数据:", input_xlsx),
    paste("edges_746 总边数:", nrow(edges), "；澄观自我中心边数:", nrow(ego)),
    "层分配规则（M1/M2/M3/M4 权重）:",
    paste("  M1 皇权(1.00):", paste(layer_types$M1, collapse = " / ")),
    paste("  M2 请法护法(0.80):", paste(layer_types$M2, collapse = " / ")),
    paste("  M3 著作关联(0.85):", paste(layer_types$M3, collapse = " / ")),
    paste("  M4 文人赞颂(0.65):", paste(layer_types$M4, collapse = " / ")),
    "  M23 = pmax(M2, M3)（并集取较高权重）",
    paste("各层有向/配对: M1", sum(ego$relationship_type %in% layer_types$M1), "/",
          sum(M1[lower.tri(M1, diag = FALSE)] > 0),
          ", M2", sum(ego$relationship_type %in% layer_types$M2), "/",
          sum(M2[lower.tri(M2, diag = FALSE)] > 0),
          ", M3", sum(ego$relationship_type %in% layer_types$M3), "/",
          sum(M3[lower.tri(M3, diag = FALSE)] > 0),
          ", M4", sum(ego$relationship_type %in% layer_types$M4), "/",
          sum(M4[lower.tri(M4, diag = FALSE)] > 0),
          ", M23", sum(M23[lower.tri(M23, diag = FALSE)] > 0)),
    "",
    "一、矩阵核对",
    if(length(verify_log) > 0) verify_log else "  （未提供参考矩阵，跳过逐格比对）",
    "",
    "二、MRQAP 数值核对（重建 vs 2026-10-25 基线）",
    paste(sprintf("  %-18s %-12s %-12s %s", baseline$Key, format(round(baseline$Cur, 6)),
                  format(round(baseline$Ref, 6)), baseline$Match)),
    "",
    paste("核对结论:", ifelse(n_diff == 0, "全部一致，无需更新数值", paste(n_diff, "项不一致，请复核"))))
writeLines(report, file.path(out_dir, "7.3三层漏斗_核对报告.txt"))

cat("\n========================================\n")
cat("完成！全部输出已保存至:", out_dir, "\n")
cat("========================================\n")
