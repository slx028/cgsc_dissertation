# ============================================================
# 澄观社会资本网络 · 模块G：ERGM模型（源自ergm_v16）
# 独立脚本（由 0620三维度分析_完整版.R 拆分）
# 数据源：三维度边表_多维度归属.xlsx 第1张子表(edges_total_multi_dim)
#        + nodes_total.csv（节点属性），均在 ch06 根目录
# 说明：本脚本自行重建 str/rel/cog 边表与 node_attrs（源脚本模块A生成），
#       再运行 ERGM MCMC 估计（总体 + 三维度分别），输出模型比较汇总CSV，
#       并输出可视化图（网络拓扑 / AIC对比 / 系数估计 / 拟合优度gof）。
# ============================================================

rm(list = ls())

# 所需包（ERGM/statnet/network/intergraph 加载较慢属正常）
packages <- c(
    "dplyr", "readr", "readxl", "igraph", "network", "statnet", "intergraph", "ergm"
)

for(pkg in packages){
    if(!require(pkg, character.only = TRUE, quietly = TRUE)){
        install.packages(pkg, dependencies = TRUE)
        library(pkg, character.only = TRUE)
    }
}

# ============================================
# 1. 路径配置
# ============================================
data_dir <- "D:/cgsc_dissertation/_code chapter/ch06"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM"

if(!dir.exists(output_dir)){
    dir.create(output_dir, recursive = TRUE)
    cat("创建输出目录:", output_dir, "\n")
}

setwd(data_dir)
cat("工作目录设置为:", getwd(), "\n")

# ============================================
# 2. 安全读取函数（源自原脚本）
# ============================================

safe_read_csv <- function(filename, data_directory = data_dir){
    filepath <- file.path(data_directory, filename)

    if(!file.exists(filepath)){
        cat("文件不存在:", filepath, "\n")
        return(NULL)
    }

    result <- tryCatch({
        read.csv(filepath, fileEncoding = "UTF-8-BOM",
                stringsAsFactors = FALSE, check.names = FALSE)
    }, error = function(e1){
        tryCatch({
            read.csv(filepath, fileEncoding = "UTF-8",
                    stringsAsFactors = FALSE, check.names = FALSE)
        }, error = function(e2){
            tryCatch({
                read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE)
            }, error = function(e3){
                cat("无法读取文件:", filepath, "\n")
                return(NULL)
            })
        })
    })

    return(result)
}
separate_dimensions <- function(all_edges_df){
    cat("\n=== 从总边表分离三维度 ===\n")

    if(is.null(all_edges_df)){
        cat("⚠ 总边表为空\n")
        return(NULL)
    }

    cat("总边表列名:", names(all_edges_df), "\n")

    # 检查是否有维度标识列
    dim_cols <- c("STR", "REL", "COG", "str", "rel", "cog")
    found_cols <- dim_cols[dim_cols %in% names(all_edges_df)]

    if(length(found_cols) >= 3){
        cat("  使用维度列分离:", found_cols, "\n")
        # 仅用实际存在的维度列（优先大写），避免因小写列缺失导致 | logical(0) 返回空向量而分离出 0 行
        pick_dim <- function(df, col_upper, col_lower){
            col <- if(col_upper %in% names(df)) col_upper else col_lower
            df[[col]] == 1
        }
        str_edges <- all_edges_df[pick_dim(all_edges_df, "STR", "str"), c("source", "target")]
        rel_edges <- all_edges_df[pick_dim(all_edges_df, "REL", "rel"), c("source", "target")]
        cog_edges <- all_edges_df[pick_dim(all_edges_df, "COG", "cog"), c("source", "target")]
    } else {
        cat("  未找到维度标识列，尝试使用relationship_type...\n")
        return(NULL)  # 返回NULL，让build_dimension_edges处理
    }

    cat(sprintf("  分离结果：结构%d, 关系%d, 认知%d\n", nrow(str_edges), nrow(rel_edges), nrow(cog_edges)))

    return(list(STR = str_edges, REL = rel_edges, COG = cog_edges))
}

# ============================================
# 3. 重建三维度边表（源自原脚本模块A：separate_dimensions）
# ============================================
all_edges_df <- read_excel(file.path(data_dir, "三维度边表_多维度归属.xlsx"), sheet = 1)
if(is.null(all_edges_df)){
    stop("数据读取失败：三维度边表_多维度归属.xlsx 不存在")
}
dim_result <- separate_dimensions(all_edges_df)
if(is.null(dim_result)){
    stop("三维度边表分离失败：未找到 STR/REL/COG 维度列")
}
str_edges <- dim_result$STR
rel_edges <- dim_result$REL
cog_edges <- dim_result$COG
cat(sprintf("三维度边表：结构%d, 关系%d, 认知%d\n", nrow(str_edges), nrow(rel_edges), nrow(cog_edges)))

nodes <- safe_read_csv("nodes_total.csv")
# ============================================
# 4. 节点属性处理（动态兼容，源自regression + v12.7）
# ============================================
cat("\n=== 节点属性处理 ===\n")

# 统一id类型
nodes$id <- as.character(nodes$id)

# 动态查找列名
find_col <- function(pattern, names_vec){
    match <- grep(pattern, names_vec, ignore.case = TRUE, value = TRUE)
    if(length(match) > 0) return(match[1])
    return(NULL)
}

id_col <- find_col("^id$|^ID$|^节点ID$|^node_id$", names(nodes))
label_col <- find_col("label|Label|姓名|名称|name", names(nodes))
type_col <- find_col("身份|type|Type|角色|role|category", names(nodes))
birth_col <- find_col("birth|出生|生年|birth_year", names(nodes))
death_col <- find_col("death|卒年|卒|death_year|圆寂", names(nodes))
sect_col <- find_col("sect|宗派|宗|派系|lineage", names(nodes))
origin_col <- find_col("origin|籍贯|出身|place|地域|location", names(nodes))

cat("\n列名映射:\n")
cat("  id:", id_col, "\n")
cat("  label:", label_col, "\n")
cat("  type:", type_col, "\n")

# 构建节点属性表
node_attrs <- nodes
if(!is.null(id_col)) names(node_attrs)[names(node_attrs) == id_col] <- "id"
if(!is.null(label_col)) names(node_attrs)[names(node_attrs) == label_col] <- "Label"
if(!is.null(type_col)) names(node_attrs)[names(node_attrs) == type_col] <- "type"
if(!is.null(birth_col)) names(node_attrs)[names(node_attrs) == birth_col] <- "birth_year"
if(!is.null(death_col)) names(node_attrs)[names(node_attrs) == death_col] <- "death_year"
if(!is.null(sect_col)) names(node_attrs)[names(node_attrs) == sect_col] <- "sect"
if(!is.null(origin_col)) names(node_attrs)[names(node_attrs) == origin_col] <- "place_of_origin"

# 选择必要列
select_cols <- c("id", "Label", "type", "birth_year", "death_year", "sect", "place_of_origin")
existing_cols <- select_cols[select_cols %in% names(node_attrs)]
node_attrs <- node_attrs[, existing_cols, drop = FALSE]

# 创建type_code
if("type" %in% names(node_attrs)){
    node_attrs$type_code <- ifelse(
        node_attrs$type == "皇帝", "EM",
        ifelse(node_attrs$type == "官员", "MA",
        ifelse(node_attrs$type == "僧人", "MO", "OT"))
    )
} else {
    node_attrs$type_code <- substr(node_attrs$id, 1, 2)
}

node_attrs$is_chengguan <- ifelse(node_attrs$id == "MO00", 1, 0)
# ============================================
# 13. ERGM模型（源自ergm_v16）
# ============================================
cat("\n=====================================================\n")
cat("=== ERGM模型分析 ===\n")
cat("=====================================================\n")

# 检查ergm包是否可用
if(require("ergm", quietly = TRUE) && require("network", quietly = TRUE)){

    cat("\n=== 构建总体网络 ===\n")

    # 合并三维度边表，去重
    all_edges_ergm <- rbind(str_edges, rel_edges, cog_edges)
    all_edges_ergm <- all_edges_ergm[!duplicated(all_edges_ergm[, c("source", "target")]), ]

    cat(sprintf("总体网络：合并去重后 %d 条边\n", nrow(all_edges_ergm)))

    # 创建无向网络
    g_all <- igraph::graph_from_data_frame(all_edges_ergm, vertices = node_attrs, directed = FALSE)
    net_all <- intergraph::asNetwork(g_all)
    net_all %v% "type_code" <- igraph::V(g_all)$type_code

    cat(sprintf("总体network对象: %d 节点, %d 边\n", 
                network.size(net_all), network.edgecount(net_all)))

    # 检查三角形数量
    tri_count_all <- summary(net_all ~ triangle)
    cat(sprintf("  三角形数量: %d\n", tri_count_all))

    # 固定随机种子，确保 ERGM MCMC 估计可复现
    set.seed(2026)

    # 13.1 总体网络ERGM模型估计
    cat("\n=== 总体网络ERGM模型估计 ===\n")

    # 模型A1：基础模型
    cat("\n【模型A1】基础模型（edges）\n")
    model_A1 <- ergm(net_all ~ edges, 
                     control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))
    print(summary(model_A1))

    # 模型A2：同质性
    cat("\n【模型A2】加入同质性（edges + nodematch）\n")
    model_A2 <- ergm(net_all ~ edges + nodematch("type_code"),
                     control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))
    print(summary(model_A2))

    # 模型A3：局部聚类（gwesp）
    cat("\n【模型A3】加入局部聚类（edges + nodematch + gwesp）\n")
    model_A3 <- tryCatch({
        ergm(net_all ~ edges + nodematch("type_code") + gwesp(0.5, fixed = TRUE),
             control = control.ergm(MCMC.samplesize = 5000, MCMC.interval = 5000,
                                    MCMC.burnin = 20000, MCMLE.maxit = 60))
    }, error = function(e) {
        cat("  模型A3失败，回退到A2\n")
        model_A2
    })
    print(summary(model_A3))

    # 模型比较
    cat("\n=== 总体网络模型比较 ===\n")
    model_A_list <- list(model_A1, model_A2, model_A3)
    model_A_names <- c("A1: edges", "A2: +nodematch", "A3: +gwesp")

    comparison_A <- data.frame(
        模型 = model_A_names,
        AIC = sapply(model_A_list, AIC),
        BIC = sapply(model_A_list, BIC),
        对数似然 = sapply(model_A_list, logLik)
    )
    print(comparison_A)
    write.csv(comparison_A, file.path(output_dir, "ERGM_总体网络_模型比较_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")

    best_A <- model_A_list[[which.min(comparison_A$AIC)]]
    cat(sprintf("\n总体网络最优模型: %s (AIC=%.1f)\n", 
                model_A_names[which.min(comparison_A$AIC)], min(comparison_A$AIC)))

    # 13.2 三维度分别ERGM
    cat("\n=== 三维度分别ERGM ===\n")

    run_dimension_ergm <- function(edges_df, dim_name, nodes_df) {
        cat(sprintf("\n--- %s维度 (%d条边) ---\n", dim_name, nrow(edges_df)))

        if(nrow(edges_df) < 20) {
            cat(sprintf("  %s维度边数过少，跳过ERGM\n", dim_name))
            return(NULL)
        }

        g_dim <- igraph::graph_from_data_frame(edges_df, vertices = nodes_df, directed = FALSE)
        net_dim <- intergraph::asNetwork(g_dim)
        net_dim %v% "type_code" <- igraph::V(g_dim)$type_code

        cat(sprintf("  %s网络: %d节点, %d边\n", 
                    dim_name, network.size(net_dim), network.edgecount(net_dim)))

        tri_dim <- summary(net_dim ~ triangle)
        cat(sprintf("  三角形: %d\n", tri_dim))

        results <- list()

        # B1：基础
        cat(sprintf("  【%s-B1】edges\n", dim_name))
        results$B1 <- ergm(net_dim ~ edges,
                           control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))

        # B2：同质性
        cat(sprintf("  【%s-B2】edges + nodematch\n", dim_name))
        results$B2 <- ergm(net_dim ~ edges + nodematch("type_code"),
                           control = control.ergm(MCMC.samplesize = 1000, MCMC.interval = 1000))

        # B3：gwesp
        if(tri_dim >= 5) {
            cat(sprintf("  【%s-B3】尝试gwesp\n", dim_name))
            results$B3 <- tryCatch({
                ergm(net_dim ~ edges + nodematch("type_code") + gwesp(0.5, fixed = TRUE),
                     control = control.ergm(MCMC.samplesize = 3000, MCMC.interval = 3000,
                                            MCMC.burnin = 10000, MCMLE.maxit = 40))
            }, error = function(e) {
                cat(sprintf("    %s-B3退化，回退到B2\n", dim_name))
                results$B2
            })
        } else {
            cat(sprintf("  %s三角形不足，跳过gwesp\n", dim_name))
            results$B3 <- results$B2
        }

        # 模型比较
        comp <- data.frame(
            模型 = c("B1: edges", "B2: +nodematch", "B3: +gwesp"),
            AIC = c(AIC(results$B1), AIC(results$B2), AIC(results$B3)),
            BIC = c(BIC(results$B1), BIC(results$B2), BIC(results$B3))
        )
        cat(sprintf("\n  %s维度模型比较：\n", dim_name))
        print(comp)

        best_idx <- which.min(comp$AIC)
        results$best <- results[[c("B1", "B2", "B3")[best_idx]]]
        results$best_name <- comp$模型[best_idx]
        cat(sprintf("  %s最优模型: %s (AIC=%.1f)\n", 
                    dim_name, results$best_name, min(comp$AIC)))

        return(results)
    }

    # 运行三维度ERGM
    dim_results <- list()
    dim_results$STR <- run_dimension_ergm(str_edges, "结构", node_attrs)
    dim_results$REL <- run_dimension_ergm(rel_edges, "关系", node_attrs)
    dim_results$COG <- run_dimension_ergm(cog_edges, "认知", node_attrs)

    # 三维度对比汇总
    cat("\n=== 三维度ERGM对比汇总 ===\n")
    dim_summary <- data.frame(
        维度 = c("结构(STR)", "关系(REL)", "认知(COG)"),
        边数 = c(nrow(str_edges), nrow(rel_edges), nrow(cog_edges)),
        最优模型 = c(
            ifelse(is.null(dim_results$STR), "跳过", dim_results$STR$best_name),
            ifelse(is.null(dim_results$REL), "跳过", dim_results$REL$best_name),
            ifelse(is.null(dim_results$COG), "跳过", dim_results$COG$best_name)
        ),
        AIC = c(
            ifelse(is.null(dim_results$STR), NA, AIC(dim_results$STR$best)),
            ifelse(is.null(dim_results$REL), NA, AIC(dim_results$REL$best)),
            ifelse(is.null(dim_results$COG), NA, AIC(dim_results$COG$best))
        )
    )
    print(dim_summary)
    write.csv(dim_summary, file.path(output_dir, "ERGM_三维度对比汇总_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")

    # ============================================
    # 13.3 ERGM 可视化：网络拓扑 / AIC对比 / 系数估计 / 拟合优度gof
    # ============================================
    cat("\n=== ERGM 可视化输出 ===\n")

    # 中文字体（Windows）
    viz_family <- "Microsoft YaHei"
    if(.Platform$OS.type == "windows"){
        tryCatch({ windowsFonts(viz_family = windowsFont(viz_family)) }, error = function(e) NULL)
        tryCatch({ windowsFonts(SimHei = windowsFont("SimHei")) }, error = function(e) NULL)
    }
    save_viz <- function(file, expr){
        png(file, width = 1600, height = 1200, res = 150,
            type = "cairo", family = viz_family)
        on.exit(dev.off())
        expr
        invisible(NULL)
    }

    # 身份配色（EM皇帝 / MA官员 / MO僧人 / OT其他）
    type_pal <- c("EM" = "#C00000", "MA" = "#1F4E79", "MO" = "#2E7D32", "OT" = "#7F7F7F")
    node_cols <- function(ids){
        tc <- ifelse(grepl("^EM", ids), "EM",
               ifelse(grepl("^MA", ids), "MA",
               ifelse(grepl("^MO", ids), "MO", "OT")))
        unname(type_pal[tc])
    }

    # 1) 网络拓扑图（总体 + 三维度）
    plot_topo <- function(g, title, file){
        ids <- V(g)$name
        if(is.null(ids)) ids <- V(g)$id
        save_viz(file, {
            par(mar = c(2, 2, 3, 2))
            plot(g, layout = igraph::layout_with_fr(g),
                 vertex.color = node_cols(ids),
                 vertex.frame.color = "grey30",
                 vertex.size = ifelse(ids == "MO00", 15, 7),
                 vertex.label = ifelse(ids == "MO00", "澄观", NA),
                 vertex.label.cex = 1.3,
                 vertex.label.color = "black",
                 edge.color = "grey60", edge.curved = 0.1,
                 main = title)
            legend("bottomleft",
                   legend = c("皇帝(EM)", "官员(MA)", "僧人(MO)", "其他(OT)"),
                   fill = unname(type_pal), cex = 1.0, bty = "n")
        })
        cat("  已保存:", file, "\n")
    }

    # 三维度重建igraph对象（用于拓扑图）
    g_str <- igraph::graph_from_data_frame(str_edges, vertices = node_attrs, directed = FALSE)
    g_rel <- igraph::graph_from_data_frame(rel_edges, vertices = node_attrs, directed = FALSE)
    g_cog <- igraph::graph_from_data_frame(cog_edges, vertices = node_attrs, directed = FALSE)

    plot_topo(g_all, "总体网络 ERGM 拓扑（合并去重 550 边）",
              file.path(output_dir, "fig_ERGM_总体网络拓扑.png"))
    plot_topo(g_str, "结构维度 ERGM 拓扑（455 边）",
              file.path(output_dir, "fig_ERGM_结构网络拓扑.png"))
    plot_topo(g_rel, "关系维度 ERGM 拓扑（363 边）",
              file.path(output_dir, "fig_ERGM_关系网络拓扑.png"))
    plot_topo(g_cog, "认知维度 ERGM 拓扑（395 边）",
              file.path(output_dir, "fig_ERGM_认知网络拓扑.png"))

    # 2) AIC 模型对比条形图（总体三模型 + 三维度最优模型）
    save_viz(file.path(output_dir, "fig_ERGM_模型AIC对比_总体.png"), {
        par(mar = c(5, 5, 3, 2))
        bp <- barplot(comparison_A$AIC, names.arg = comparison_A$模型,
                      col = c("#404040", "#909090", "#D0D0D0"),
                      border = "black", ylim = c(0, max(comparison_A$AIC) * 1.18),
                      main = "总体网络：ERGM 模型 AIC", ylab = "AIC（越小越好）")
        text(bp, comparison_A$AIC + 6, round(comparison_A$AIC, 2), pos = 3)
        bestA <- which.min(comparison_A$AIC)
        text(bp[bestA], comparison_A$AIC[bestA] + 24,
             paste0("最优：", comparison_A$模型[bestA]), pos = 3, col = "#C00000", font = 2)
    })

    save_viz(file.path(output_dir, "fig_ERGM_模型AIC对比_三维度.png"), {
        par(mar = c(6, 5, 3, 2))
        lab2 <- paste0(dim_summary$维度, "\n", dim_summary$最优模型)
        bp2 <- barplot(dim_summary$AIC, names.arg = lab2,
                       col = c("#404040", "#B0B0B0", "#808080"),
                       border = "black", ylim = c(0, max(dim_summary$AIC, na.rm = TRUE) * 1.18),
                       main = "三维度：ERGM 最优模型 AIC", ylab = "AIC（越小越好）",
                       cex.names = 0.85)
        text(bp2, dim_summary$AIC + 6, round(dim_summary$AIC, 2), pos = 3)
    })

    # 3) 最优模型系数估计图（coef ± 1.96*SE）
    plot_coef <- function(model, title, file){
        s <- summary(model)
        cf <- s$coefficients
        nm <- rownames(cf)
        save_viz(file, {
            par(mar = c(6, 7, 3, 2))
            mp <- barplot(cf[, 1], names.arg = nm, horiz = TRUE,
                          col = "#1F4E79", border = "black",
                          xlab = "系数估计值", main = title, cex.names = 0.9)
            segments(cf[, 1] - 1.96 * cf[, 2], mp,
                     cf[, 1] + 1.96 * cf[, 2], mp, lwd = 2)
            text(cf[, 1], mp, round(cf[, 1], 3), pos = 3, cex = 0.9)
        })
    }
    plot_coef(best_A, "总体网络最优模型系数（A1: edges）",
              file.path(output_dir, "fig_ERGM_总体系数.png"))
    plot_coef(dim_results$STR$best, "结构维度最优模型系数",
              file.path(output_dir, "fig_ERGM_结构系数.png"))
    plot_coef(dim_results$REL$best, "关系维度最优模型系数",
              file.path(output_dir, "fig_ERGM_关系系数.png"))
    plot_coef(dim_results$COG$best, "认知维度最优模型系数",
              file.path(output_dir, "fig_ERGM_认知系数.png"))

    # 4) ERGM 拟合优度（gof）诊断图（最优模型）
    run_gof <- function(model, title, file){
        cat("  gof 模拟中:", title, "...\n")
        gf <- gof(model, control = control.gof.ergm(nsim = 100, seed = 2026))
        save_viz(file, {
            par(mar = c(3, 3, 3, 2))
            plot(gf, main = title)
        })
        cat("  已保存:", file, "\n")
    }
    run_gof(best_A, "总体网络 gof（A1: edges）",
            file.path(output_dir, "fig_ERGM_总体_gof.png"))
    run_gof(dim_results$STR$best, "结构维度 gof",
            file.path(output_dir, "fig_ERGM_结构_gof.png"))
    run_gof(dim_results$REL$best, "关系维度 gof",
            file.path(output_dir, "fig_ERGM_关系_gof.png"))
    run_gof(dim_results$COG$best, "认知维度 gof",
            file.path(output_dir, "fig_ERGM_认知_gof.png"))

    cat("\n✓ ERGM 可视化输出完成（4 类：网络拓扑 / AIC对比 / 系数估计 / gof诊断）\n")

    cat("\n✓ ERGM模型分析完成\n")

} else {
    cat("\n⚠ ergm/network包未安装，跳过ERGM分析\n")
    cat("  如需ERGM分析，请安装: install.packages(c('ergm', 'network', 'statnet', 'intergraph'))\n")
}

cat("\n=====================================================\n")
cat("模块G ERGM分析完成\n")
cat("输出CSV: ERGM_总体网络_模型比较_整合版.csv + ERGM_三维度对比汇总_整合版.csv\n")
cat("输出图: fig_ERGM_{总体网络,结构,关系,认知}网络拓扑.png + \n")
cat("        fig_ERGM_模型AIC对比_{总体,三维度}.png + \n")
cat("        fig_ERGM_{总体,结构,关系,认知}系数.png + \n")
cat("        fig_ERGM_{总体,结构,关系,认知}_gof.png\n")
cat("=====================================================\n")
