# ============================================================
# 澄观社会资本网络 · ch06 口径重算脚本（主352 + 稳746，统一读 v5_745）
# 用途：以 v5_745（746）为权威数据源，输出"主 352 无向 + 稳 746 有向原始"双口径
#   - 主分析：无向配对去重 352（第一节（五）ERGM 总体 + 第四节（三）三维度互回归）
#   - 稳健分析：有向原始全量 746（同两项，ERGM 用 A0 构建有向邻接矩阵、
#     互回归在有向原始边层面 n=746）
# 数据源：
#   - DW_CGSC_多版本数据库_v5_745.xlsx / sheet A0_原始数据_745（746 条有向原始边，
#     含 STR/REL/COG 多维度归属；与 all_edges_multi_dim_v2.csv 逐条一致）
#   - nodes_total.csv（85 节点属性，含"身份"列）
# 口径：
#   - 主 352 = 将 a→b 与 b→a 合并为一条无向边（按节点对聚合维度归属）
#   - 稳 746 = A0 全部有向原始边全量保留
# 说明：ERGM 要求二值邻接矩阵，故"稳746"ERGM 网络由 A0 构建有向邻接矩阵（sign 去重），
#   实际有向边数 = 唯一有向对 550；互回归"稳746"用全部 746 条原始有向边逐条（n=746）。
# 输出：CSV 结果表 + 图表，保存到本脚本同名子文件夹（_352 主 / _746 稳）
# 可复现：固定随机种子 set.seed(2026)，ERGM MCMC 估计可复现
# ============================================================

rm(list = ls())

# ---------- 0. 所需包 ----------
packages <- c(
    "dplyr", "readr", "readxl", "igraph", "network", "statnet", "intergraph", "ergm"
)
for(pkg in packages){
    if(!require(pkg, character.only = TRUE, quietly = TRUE)){
        install.packages(pkg, dependencies = TRUE)
        library(pkg, character.only = TRUE)
    }
}

# ---------- 1. 路径配置 ----------
script_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1"
out_dir    <- file.path(script_dir, "ch06_352口径重算_ERGM互回归")
if(!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

v5_file   <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"  # 权威数据源（746）
nodes_file <- "D:/cgsc_dissertation/_code chapter/ch06/nodes_total.csv"                    # 85 节点属性

cat("输出目录:", out_dir, "\n")

# ---------- 2. 读取数据（统一读 v5_745 / A0_原始数据_745） ----------
edges <- as.data.frame(readxl::read_excel(v5_file, sheet = "A0_原始数据_745"))
nodes <- read.csv(nodes_file, fileEncoding = "UTF-8-BOM",
                  stringsAsFactors = FALSE, check.names = FALSE)

# 维度归属转数值
for(col in c("STR", "REL", "COG")){
    edges[[col]] <- as.integer(edges[[col]])
}
if("Dim_Count" %in% names(edges)) edges$Dim_Count <- as.integer(edges$Dim_Count)

cat("原始总边表（稳746 口径）:", nrow(edges), "条；节点:", nrow(nodes), "个\n")
stopifnot(c("source", "target", "STR", "REL", "COG", "period") %in% names(edges))

# ---------- 3. 主分析：无向配对去重 → 352 ----------
edges$pair_key <- apply(edges[, c("source", "target")], 1,
                        function(x) paste(sort(as.character(x)), collapse = "|"))

# 同一节点对含多条原始边（多维度归属），聚合维度值：任一维度=1 则合并后仍=1
edges_352 <- edges %>%
    group_by(pair_key) %>%
    summarise(
        source = dplyr::first(source),
        target = dplyr::first(target),
        STR = max(STR), REL = max(REL), COG = max(COG),
        Dim_Count = max(Dim_Count),
        .groups = "drop"
    ) %>%
    as.data.frame()

cat("主分析无向配对去重后边数:", nrow(edges_352), "\n")
cat("  STR:", sum(edges_352$STR), "| REL:", sum(edges_352$REL),
    "| COG:", sum(edges_352$COG), "\n")

# ---------- 4. 节点属性 → type_code ----------
nodes$id <- as.character(nodes$id)
nodes$type_code <- ifelse(nodes$身份 == "皇帝", "EM",
                   ifelse(nodes$身份 == "官员", "MA",
                   ifelse(nodes$身份 == "僧人", "MO", "OT")))
node_attrs <- nodes
# nodes_total.csv 表头末尾含空列名，igraph 要求所有顶点属性必须命名，剔除空名列
node_attrs <- node_attrs[, nzchar(names(node_attrs)), drop = FALSE]
cat("身份分布:\n"); print(table(node_attrs$type_code))

# 稳746：A0 全量有向原始边（数据总表口径之一，互回归使用）
edges_746 <- edges  # 746 条有向原始，全量保留

# ---------- 5. 数据来源总表（tbl-data-overview 对应口径） ----------
overview <- data.frame(
    指标 = c("原始总边数(稳746)", "无向配对去重边数(主352)",
             "有向去重边数(ERGM稳746网络实际)", "节点数"),
    数值 = c(nrow(edges_746), nrow(edges_352),
             length(unique(apply(edges_746[, c("source","target")], 1,
                                 function(x) paste(x, collapse="|")))),
             nrow(nodes))
)
print(overview)
write.csv(overview, file.path(out_dir, "数据总表_352主746稳.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# ---------- 可视化公共函数 ----------
viz_family <- "Microsoft YaHei"
if(.Platform$OS.type == "windows"){
    tryCatch({ windowsFonts(viz_family = windowsFont(viz_family)) }, error = function(e) NULL)
}
save_viz <- function(file, expr){
    png(file, width = 1600, height = 1200, res = 150,
        type = "cairo", family = viz_family)
    on.exit(dev.off())
    expr
    invisible(NULL)
}
type_pal <- c("EM" = "#C00000", "MA" = "#1F4E79", "MO" = "#2E7D32", "OT" = "#7F7F7F")
node_cols <- function(ids){
    tc <- ifelse(grepl("^EM", ids), "EM",
           ifelse(grepl("^MA", ids), "MA",
           ifelse(grepl("^MO", ids), "MO", "OT")))
    unname(type_pal[tc])
}

# ============================================================
# 6. ERGM 总体网络 —— 主分析（352 无向）
# ============================================================
if(require("ergm", quietly = TRUE) && require("network", quietly = TRUE)){

    cat("\n===== ERGM 总体网络（主分析：352 无向去重） =====\n")

    g_all <- igraph::graph_from_data_frame(
        edges_352[, c("source", "target")],
        vertices = node_attrs, directed = FALSE)
    net_all <- intergraph::asNetwork(g_all)
    net_all %v% "type_code" <- igraph::V(g_all)$type_code

    tri_all <- summary(net_all ~ triangle)
    cat(sprintf("总体网络(主): %d 节点, %d 边, 三角形 %d\n",
                network.size(net_all), network.edgecount(net_all), tri_all))

    set.seed(2026)

    cat("【模型A1】edges\n")
    model_A1 <- ergm(net_all ~ edges,
                     control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))
    cat("  A1 edges 系数:", coef(model_A1), "\n")

    cat("【模型A2】edges + nodematch(type_code)\n")
    model_A2 <- tryCatch(
        ergm(net_all ~ edges + nodematch("type_code"),
             control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000)),
        error = function(e){ cat("  A2 退化，回退 A1\n"); model_A1 })
    cat("  A2 nodematch 系数:", tail(coef(model_A2), 1), "\n")

    cat("【模型A3】edges + nodematch + gwesp\n")
    model_A3 <- tryCatch(
        ergm(net_all ~ edges + nodematch("type_code") + gwesp(0.5, fixed = TRUE),
             control = control.ergm(MCMC.samplesize = 5000, MCMC.interval = 5000,
                                    MCMC.burnin = 20000, MCMLE.maxit = 60)),
        error = function(e){ cat("  A3 退化，回退 A2\n"); model_A2 })

    model_list <- list(model_A1, model_A2, model_A3)
    model_names <- c("A1: edges", "A2: +nodematch", "A3: +gwesp")
    comp_A <- data.frame(
        模型 = model_names,
        AIC = sapply(model_list, function(m) AIC(m)),
        BIC = sapply(model_list, function(m) BIC(m)),
        对数似然 = sapply(model_list, function(m) logLik(m))
    )
    cat("\n总体网络模型比较（主352）:\n"); print(comp_A)
    write.csv(comp_A, file.path(out_dir, "ERGM_总体网络_模型比较_352.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")

    best_idx <- which.min(comp_A$AIC)
    best_A <- model_list[[best_idx]]
    cat(sprintf("最优模型: %s (AIC=%.2f)\n", model_names[best_idx], min(comp_A$AIC)))

    coef_A <- as.data.frame(summary(best_A)$coefficients)
    coef_A <- data.frame(项 = rownames(coef_A), coef_A)
    write.csv(coef_A, file.path(out_dir, "ERGM_总体网络_最优系数_352.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
    cat("最优模型系数(主352):\n"); print(coef_A)

    # 主352 图表
    ids_all <- igraph::V(g_all)$name
    save_viz(file.path(out_dir, "fig_总体网络拓扑_352.png"), {
        par(mar = c(2, 2, 3, 2))
        plot(g_all, layout = igraph::layout_with_fr(g_all),
             vertex.color = node_cols(ids_all),
             vertex.frame.color = "grey30",
             vertex.size = ifelse(ids_all == "MO00", 15, 7),
             vertex.label = ifelse(ids_all == "MO00", "澄观", NA),
             vertex.label.cex = 1.3, vertex.label.color = "black",
             edge.color = "grey60", edge.curved = 0.1,
             main = sprintf("总体网络 ERGM 拓扑（主分析 %d 边）", nrow(edges_352)))
        legend("bottomleft",
               legend = c("皇帝(EM)", "官员(MA)", "僧人(MO)", "其他(OT)"),
               fill = unname(type_pal), cex = 1.0, bty = "n")
    })
    cat("  已保存: fig_总体网络拓扑_352.png\n")

    save_viz(file.path(out_dir, "fig_ERGM_AIC对比_352.png"), {
        par(mar = c(5, 5, 3, 2))
        bp <- barplot(comp_A$AIC, names.arg = comp_A$模型,
                      col = c("#404040", "#909090", "#D0D0D0"),
                      border = "black", ylim = c(0, max(comp_A$AIC) * 1.18),
                      main = "总体网络 ERGM 模型 AIC（主352 口径）", ylab = "AIC（越小越好）")
        text(bp, comp_A$AIC + 6, round(comp_A$AIC, 2), pos = 3)
        text(bp[best_idx], comp_A$AIC[best_idx] + 24,
             paste0("最优：", comp_A$模型[best_idx]), pos = 3, col = "#C00000", font = 2)
    })
    cat("  已保存: fig_ERGM_AIC对比_352.png\n")

    s <- summary(best_A); cf <- s$coefficients
    save_viz(file.path(out_dir, "fig_ERGM_最优系数_352.png"), {
        par(mar = c(6, 7, 3, 2))
        mp <- barplot(cf[, 1], names.arg = rownames(cf), horiz = TRUE,
                      col = "#1F4E79", border = "black",
                      xlab = "系数估计值", main = sprintf("总体网络最优模型系数（%s，主352）",
                                                        model_names[best_idx]),
                      cex.names = 0.9)
        segments(cf[, 1] - 1.96 * cf[, 2], mp, cf[, 1] + 1.96 * cf[, 2], mp, lwd = 2)
        text(cf[, 1], mp, round(cf[, 1], 3), pos = 3, cex = 0.9)
    })
    cat("  已保存: fig_ERGM_最优系数_352.png\n")

    cat("  gof 模拟中（主352 最优模型）...\n")
    gf <- gof(best_A, control = control.gof.ergm(nsim = 100, seed = 2026))
    save_viz(file.path(out_dir, "fig_ERGM_gof_352.png"), {
        par(mar = c(3, 3, 3, 2))
        plot(gf, main = sprintf("总体网络 gof（%s，主352）", model_names[best_idx]))
    })
    cat("  已保存: fig_ERGM_gof_352.png\n")

    # ============================================================
    # 6b. ERGM 总体网络 —— 稳健分析（746 有向原始）
    # A0 746 条有向原始 → 85×85 有向邻接矩阵（sign 去重 → 唯一有向对，实际边 550）
    # ============================================================
    cat("\n===== ERGM 总体网络（稳健分析：746 有向原始全量） =====\n")

    node_ids <- node_attrs$id
    mat746 <- matrix(0, nrow = length(node_ids), ncol = length(node_ids),
                     dimnames = list(node_ids, node_ids))
    for(i in 1:nrow(edges_746)){
        s <- as.character(edges_746$source[i]); t <- as.character(edges_746$target[i])
        if(s %in% node_ids && t %in% node_ids) mat746[s, t] <- 1
    }
    g_746 <- igraph::graph_from_adjacency_matrix(mat746, mode = "directed", diag = FALSE)
    net_746 <- intergraph::asNetwork(g_746)
    # 邻接矩阵建网仅含 name 顶点属性，type_code 需按节点ID映射自 node_attrs
    net_746 %v% "type_code" <- node_attrs$type_code[match(igraph::V(g_746)$name, node_attrs$id)]

    n_edges_746 <- igraph::ecount(g_746)
    cat(sprintf("稳健网络(746有向): %d 节点, 有向边 %d（唯一有向对）\n",
                igraph::vcount(g_746), n_edges_746))

    set.seed(2026)

    cat("【模型B1】edges (directed)\n")
    model_B1 <- ergm(net_746 ~ edges,
                     control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))
    cat("  B1 edges 系数:", coef(model_B1), "\n")

    cat("【模型B2】edges + nodematch(type_code) (directed)\n")
    model_B2 <- tryCatch(
        ergm(net_746 ~ edges + nodematch("type_code"),
             control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000)),
        error = function(e){ cat("  B2 退化，回退 B1\n"); model_B1 })
    cat("  B2 nodematch 系数:", tail(coef(model_B2), 1), "\n")

    cat("【模型B3】edges + nodematch + gwesp (directed)\n")
    model_B3 <- tryCatch(
        ergm(net_746 ~ edges + nodematch("type_code") + gwesp(0.5, fixed = TRUE),
             control = control.ergm(MCMC.samplesize = 5000, MCMC.interval = 5000,
                                    MCMC.burnin = 20000, MCMLE.maxit = 60)),
        error = function(e){ cat("  B3 退化，回退 B2\n"); model_B2 })

    model_list_B <- list(model_B1, model_B2, model_B3)
    model_names_B <- c("B1: edges", "B2: +nodematch", "B3: +gwesp")
    comp_B <- data.frame(
        模型 = model_names_B,
        AIC = sapply(model_list_B, function(m) AIC(m)),
        BIC = sapply(model_list_B, function(m) BIC(m)),
        对数似然 = sapply(model_list_B, function(m) logLik(m))
    )
    cat("\n稳健网络模型比较（稳746有向）:\n"); print(comp_B)
    write.csv(comp_B, file.path(out_dir, "ERGM_总体网络_模型比较_746.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")

    best_idx_B <- which.min(comp_B$AIC)
    best_B <- model_list_B[[best_idx_B]]
    cat(sprintf("稳健最优模型: %s (AIC=%.2f)\n", model_names_B[best_idx_B], min(comp_B$AIC)))

    coef_B <- as.data.frame(summary(best_B)$coefficients)
    coef_B <- data.frame(项 = rownames(coef_B), coef_B)
    write.csv(coef_B, file.path(out_dir, "ERGM_总体网络_最优系数_746.csv"),
              row.names = FALSE, fileEncoding = "UTF-8")
    cat("稳健最优模型系数(稳746):\n"); print(coef_B)

    ids_746 <- igraph::V(g_746)$name
    save_viz(file.path(out_dir, "fig_总体网络拓扑_746.png"), {
        par(mar = c(2, 2, 3, 2))
        plot(g_746, layout = igraph::layout_with_fr(g_746),
             vertex.color = node_cols(ids_746),
             vertex.frame.color = "grey30",
             vertex.size = ifelse(ids_746 == "MO00", 15, 7),
             vertex.label = ifelse(ids_746 == "MO00", "澄观", NA),
             vertex.label.cex = 1.3, vertex.label.color = "black",
             edge.color = "grey60", edge.curved = 0.1,
             main = sprintf("稳健网络 ERGM 拓扑（746 有向原始，%d 有向边）", n_edges_746))
        legend("bottomleft",
               legend = c("皇帝(EM)", "官员(MA)", "僧人(MO)", "其他(OT)"),
               fill = unname(type_pal), cex = 1.0, bty = "n")
    })
    cat("  已保存: fig_总体网络拓扑_746.png\n")

    save_viz(file.path(out_dir, "fig_ERGM_AIC对比_746.png"), {
        par(mar = c(5, 5, 3, 2))
        bp <- barplot(comp_B$AIC, names.arg = comp_B$模型,
                      col = c("#404040", "#909090", "#D0D0D0"),
                      border = "black", ylim = c(0, max(comp_B$AIC) * 1.18),
                      main = "稳健网络 ERGM 模型 AIC（稳746 有向口径）", ylab = "AIC（越小越好）")
        text(bp, comp_B$AIC + 6, round(comp_B$AIC, 2), pos = 3)
        text(bp[best_idx_B], comp_B$AIC[best_idx_B] + 24,
             paste0("最优：", comp_B$模型[best_idx_B]), pos = 3, col = "#C00000", font = 2)
    })
    cat("  已保存: fig_ERGM_AIC对比_746.png\n")

    sB <- summary(best_B); cfB <- sB$coefficients
    save_viz(file.path(out_dir, "fig_ERGM_最优系数_746.png"), {
        par(mar = c(6, 7, 3, 2))
        mp <- barplot(cfB[, 1], names.arg = rownames(cfB), horiz = TRUE,
                      col = "#C00000", border = "black",
                      xlab = "系数估计值", main = sprintf("稳健网络最优模型系数（%s，稳746）",
                                                        model_names_B[best_idx_B]),
                      cex.names = 0.9)
        segments(cfB[, 1] - 1.96 * cfB[, 2], mp, cfB[, 1] + 1.96 * cfB[, 2], mp, lwd = 2)
        text(cfB[, 1], mp, round(cfB[, 1], 3), pos = 3, cex = 0.9)
    })
    cat("  已保存: fig_ERGM_最优系数_746.png\n")

    cat("  gof 模拟中（稳746 最优模型）...\n")
    gfB <- gof(best_B, control = control.gof.ergm(nsim = 100, seed = 2026))
    save_viz(file.path(out_dir, "fig_ERGM_gof_746.png"), {
        par(mar = c(3, 3, 3, 2))
        plot(gfB, main = sprintf("稳健网络 gof（%s，稳746）", model_names_B[best_idx_B]))
    })
    cat("  已保存: fig_ERGM_gof_746.png\n")

} else {
    cat("\n⚠ ergm/network 包未安装，跳过 ERGM 分析\n")
}

# ============================================================
# 7. 三维度互回归 —— 主分析（边层面，n=352 无向）
# ============================================================
cat("\n===== 三维度互回归（主分析，n=352） =====\n")

df_reg <- edges_352
cat("主互回归样本量 n =", nrow(df_reg), "\n")

J1 <- lm(STR ~ REL + COG, data = df_reg)
J2 <- lm(REL ~ STR + COG, data = df_reg)
J3 <- lm(COG ~ STR + REL, data = df_reg)

sJ1 <- summary(J1)$coefficients
sJ2 <- summary(J2)$coefficients
sJ3 <- summary(J3)$coefficients

mutual_res <- data.frame(
    模型 = c("模型J1: 结构~关系+认知", "模型J2: 关系~结构+认知", "模型J3: 认知~结构+关系"),
    截距 = c(sJ1["(Intercept)", "Estimate"], sJ2["(Intercept)", "Estimate"], sJ3["(Intercept)", "Estimate"]),
    截距_p = c(sJ1["(Intercept)", "Pr(>|t|)"], sJ2["(Intercept)", "Pr(>|t|)"], sJ3["(Intercept)", "Pr(>|t|)"]),
    系数1 = c(sJ1["REL", "Estimate"], sJ2["STR", "Estimate"], sJ3["STR", "Estimate"]),
    系数1_变量 = c("关系", "结构", "结构"),
    系数1_p = c(sJ1["REL", "Pr(>|t|)"], sJ2["STR", "Pr(>|t|)"], sJ3["STR", "Pr(>|t|)"]),
    系数2 = c(sJ1["COG", "Estimate"], sJ2["COG", "Estimate"], sJ3["REL", "Estimate"]),
    系数2_变量 = c("认知", "认知", "关系"),
    系数2_p = c(sJ1["COG", "Pr(>|t|)"], sJ2["COG", "Pr(>|t|)"], sJ3["REL", "Pr(>|t|)"]),
    R方 = c(summary(J1)$r.squared, summary(J2)$r.squared, summary(J3)$r.squared),
    样本量 = rep(nrow(df_reg), 3),
    check.names = FALSE
)
cat("\n三维度互回归结果（主352）:\n"); print(mutual_res)
write.csv(mutual_res, file.path(out_dir, "三维度互回归_352.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

save_viz(file.path(out_dir, "fig_互回归系数_352.png"), {
    par(mar = c(8, 5, 3, 2))
    labels <- c("J1\n结构~关系+认知", "J2\n关系~结构+认知", "J3\n认知~结构+关系")
    barplot(rbind(mutual_res$系数1, mutual_res$系数2),
            beside = TRUE, names.arg = labels,
            col = c("#1F4E79", "#2E7D32"),
            border = "black", ylim = c(-0.6, 0.8),
            main = "三维度互回归系数（主352 口径）", ylab = "回归系数",
            cex.names = 0.9, legend.text = c("系数1", "系数2"),
            args.legend = list(x = "topright", bty = "n", cex = 0.9))
    abline(h = 0, col = "grey40", lty = 2)
})
cat("  已保存: fig_互回归系数_352.png\n")

# ============================================================
# 8. 三维度互回归 —— 稳健分析（有向原始全量，n=746）
# ============================================================
cat("\n===== 三维度互回归（稳健分析，n=746 有向原始） =====\n")

df_746 <- edges_746  # 746 条有向原始边逐条
cat("稳健互回归样本量 n =", nrow(df_746), "\n")

J1d <- lm(STR ~ REL + COG, data = df_746)
J2d <- lm(REL ~ STR + COG, data = df_746)
J3d <- lm(COG ~ STR + REL, data = df_746)

sJ1d <- summary(J1d)$coefficients
sJ2d <- summary(J2d)$coefficients
sJ3d <- summary(J3d)$coefficients

mutual_res_746 <- data.frame(
    模型 = c("模型J1: 结构~关系+认知", "模型J2: 关系~结构+认知", "模型J3: 认知~结构+关系"),
    截距 = c(sJ1d["(Intercept)", "Estimate"], sJ2d["(Intercept)", "Estimate"], sJ3d["(Intercept)", "Estimate"]),
    截距_p = c(sJ1d["(Intercept)", "Pr(>|t|)"], sJ2d["(Intercept)", "Pr(>|t|)"], sJ3d["(Intercept)", "Pr(>|t|)"]),
    系数1 = c(sJ1d["REL", "Estimate"], sJ2d["STR", "Estimate"], sJ3d["STR", "Estimate"]),
    系数1_变量 = c("关系", "结构", "结构"),
    系数1_p = c(sJ1d["REL", "Pr(>|t|)"], sJ2d["STR", "Pr(>|t|)"], sJ3d["STR", "Pr(>|t|)"]),
    系数2 = c(sJ1d["COG", "Estimate"], sJ2d["COG", "Estimate"], sJ3d["REL", "Estimate"]),
    系数2_变量 = c("认知", "认知", "关系"),
    系数2_p = c(sJ1d["COG", "Pr(>|t|)"], sJ2d["COG", "Pr(>|t|)"], sJ3d["REL", "Pr(>|t|)"]),
    R方 = c(summary(J1d)$r.squared, summary(J2d)$r.squared, summary(J3d)$r.squared),
    样本量 = rep(nrow(df_746), 3),
    check.names = FALSE
)
cat("\n三维度互回归结果（稳746）:\n"); print(mutual_res_746)
write.csv(mutual_res_746, file.path(out_dir, "三维度互回归_746.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

save_viz(file.path(out_dir, "fig_互回归系数_746.png"), {
    par(mar = c(8, 5, 3, 2))
    labels <- c("J1\n结构~关系+认知", "J2\n关系~结构+认知", "J3\n认知~结构+关系")
    barplot(rbind(mutual_res_746$系数1, mutual_res_746$系数2),
            beside = TRUE, names.arg = labels,
            col = c("#C00000", "#ED7D31"),
            border = "black", ylim = c(-0.6, 0.8),
            main = "三维度互回归系数（稳746 有向口径）", ylab = "回归系数",
            cex.names = 0.9, legend.text = c("系数1", "系数2"),
            args.legend = list(x = "topright", bty = "n", cex = 0.9))
    abline(h = 0, col = "grey40", lty = 2)
})
cat("  已保存: fig_互回归系数_746.png\n")

cat("\n=============================================\n")
cat("✓ 双口径重算完成。输出目录:", out_dir, "\n")
cat("  主分析(352) : 数据总表_352主746稳.csv / ERGM_*_352.csv / 三维度互回归_352.csv\n")
cat("  稳健分析(746): ERGM_*_746.csv / 三维度互回归_746.csv\n")
cat("  图表: fig_*_352.png（主）/ fig_*_746.png（稳）\n")
cat("=============================================\n")
