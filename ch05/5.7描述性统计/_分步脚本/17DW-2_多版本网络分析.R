# 迁移说明：原 5.7 描述性统计遗留脚本，输出统一改为 ch05/5.7描述性统计/output/第七节/output_第七节；数据源仍为 5.7 的 v4（746 版）多版本数据库；不调用 setwd。
# ============================================================
# DW_CGSC v1.0 澄观社会资本网络——多版本网络分析代码（修正版v2）
# 修复：igraph 2.0+兼容性（average.path.length→mean_distance）
# 修复：transitivity/constraint在不可连通图上的错误处理
# 修复：rbind列数不一致（统一NA处理）
# ============================================================

packages <- c("readxl", "dplyr", "tidyr", "igraph", "writexl", "ggplot2", "gridExtra")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}

# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\描述性统计结果\DW_CGSC_多版本网络分析代码_v2修正版.R 迁移
# 数据源/输出统一指向本节目录；分析逻辑、sheet名、列名处理均未改动
# ------------------------------------------------------------

# ============================================================
# 配置路径
# ============================================================
data_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/DW_CGSC_多版本数据库_v4.xlsx"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节/图表/分析结果"
output_xlsx <- file.path(output_dir, "DW_CGSC_网络分析结果_v2.xlsx")
output_figs <- file.path(output_dir, "figures")

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
if (!dir.exists(output_figs)) dir.create(output_figs, recursive = TRUE)

cat("
=== DW_CGSC 多版本网络分析（修正版v2）===
")

# ============================================================
# 一、读取多版本数据库
# ============================================================
cat("
=== 一、读取数据 ===
")

all_sheets <- excel_sheets(data_file)
cat("可用Sheet:", length(all_sheets), "个
")

# 读取节点表
nodes_total <- read_excel(data_file, sheet = "A2_节点表")
cat("节点表:", nrow(nodes_total), "行
")

# 建立id-身份映射
if ("身份" %in% colnames(nodes_total)) {
    id_identity <- nodes_total %>% select(id, 身份, Label) %>% distinct()
} else {
    id_identity <- nodes_total %>% select(id, Label) %>% distinct() %>% mutate(身份 = "未知")
}

# ============================================================
# 二、通用网络构建函数
# ============================================================

build_network <- function(edges_df, nodes_df, directed = FALSE, weighted = FALSE) {
    if (nrow(edges_df) == 0) return(NULL)

    if (!all(c("source", "target") %in% colnames(edges_df))) {
        cat("  【错误】缺少source/target列
")
        return(NULL)
    }

    all_nodes <- unique(c(edges_df$source, edges_df$target))
    nodes_sub <- nodes_df %>% filter(id %in% all_nodes)

    if (nrow(nodes_sub) < 2) {
        cat("  【警告】节点不足2个
")
        return(NULL)
    }

    if (!"Label" %in% colnames(nodes_sub)) nodes_sub$Label <- nodes_sub$id
    if (!"身份" %in% colnames(nodes_sub)) nodes_sub$身份 <- "未知"

    weight_col <- NULL
    if (weighted) {
        for (col in c("weight", "weight_freq", "weight_dim", "weight_type_freq")) {
            if (col %in% colnames(edges_df)) {
                weight_col <- col
                break
            }
        }
    }

    if (!is.null(weight_col)) {
        g <- graph_from_data_frame(
            d = edges_df %>% select(source, target, weight = !!sym(weight_col)),
            vertices = nodes_sub %>% select(id, Label, 身份),
            directed = directed
        )
    } else {
        g <- graph_from_data_frame(
            d = edges_df %>% select(source, target),
            vertices = nodes_sub %>% select(id, Label, 身份),
            directed = directed
        )
    }

    return(g)
}

# ============================================================
# 三、通用指标计算函数（修正版）
# ============================================================

safe_calc <- function(expr, default = NA) {
    tryCatch(expr, error = function(e) default, warning = function(w) default)
}

calc_network_metrics <- function(g, label = "") {
    if (is.null(g)) return(NULL)

    n <- vcount(g)
    m <- ecount(g)

    if (n < 2) return(NULL)

    # 基础指标（全部使用safe_calc包装）
    metrics <- data.frame(
        Label = label,
        Nodes = n,
        Edges = m,
        Density = safe_calc(edge_density(g)),
        Transitivity = safe_calc(transitivity(g, type = "global")),
        Avg_Path_Length = safe_calc(mean_distance(g)),
        Diameter = safe_calc(diameter(g)),
        Components = safe_calc(components(g)$no),
        Is_Connected = safe_calc(is_connected(g)),
        stringsAsFactors = FALSE
    )

    # 度分布
    deg <- safe_calc(degree(g), default = rep(0, n))
    metrics$Max_Degree <- max(deg, na.rm = TRUE)
    metrics$Min_Degree <- min(deg, na.rm = TRUE)
    metrics$Avg_Degree <- mean(deg, na.rm = TRUE)
    metrics$Degree_SD <- sd(deg, na.rm = TRUE)

    # 同配性
    metrics$Assortativity <- safe_calc(assortativity_degree(g))

    # 模块化（社群检测）
    comm <- safe_calc(cluster_fast_greedy(g), default = NULL)
    if (!is.null(comm)) {
        metrics$Modularity <- safe_calc(modularity(comm))
        metrics$N_Communities <- length(comm)
    } else {
        metrics$Modularity <- NA
        metrics$N_Communities <- NA
    }

    return(metrics)
}

calc_centrality <- function(g, label = "") {
    if (is.null(g)) return(NULL)

    n <- vcount(g)
    if (n < 2) return(NULL)

    node_names <- V(g)$name
    node_labels <- V(g)$Label
    node_identity <- V(g)$身份

    # 使用safe_calc计算所有中心性
    deg <- safe_calc(degree(g), default = rep(0, n))
    in_deg <- if (is_directed(g)) safe_calc(degree(g, mode = "in"), default = rep(0, n)) else rep(NA, n)
    out_deg <- if (is_directed(g)) safe_calc(degree(g, mode = "out"), default = rep(0, n)) else rep(NA, n)
    betw <- safe_calc(betweenness(g, normalized = TRUE), default = rep(0, n))
    close <- safe_calc(closeness(g), default = rep(0, n))
    eig <- safe_calc(eigen_centrality(g)$vector, default = rep(0, n))
    cons <- safe_calc(constraint(g), default = rep(NA, n))
    pr <- if (is_directed(g)) safe_calc(page_rank(g)$vector, default = rep(0, n)) else rep(NA, n)
    local_trans <- safe_calc(transitivity(g, type = "local"), default = rep(NA, n))

    centrality <- data.frame(
        id = node_names,
        Label = node_labels,
        身份 = node_identity,
        Network = label,
        Degree = deg,
        InDegree = in_deg,
        OutDegree = out_deg,
        Betweenness = betw,
        Closeness = close,
        Eigenvector = eig,
        Constraint = cons,
        PageRank = pr,
        Local_Transitivity = local_trans,
        stringsAsFactors = FALSE
    )

    return(centrality)
}

# ============================================================
# 四、分析配置
# ============================================================

cat("
=== 二、配置分析数据集 ===
")

analysis_config <- list(
    list(sheet = "A0_原始数据_746", label = "A0_746原始", directed = TRUE, weighted = FALSE),
    list(sheet = "A1_原始数据_352", label = "A1_352无向", directed = FALSE, weighted = FALSE),

    list(sheet = "D1_746_有向原始", label = "D1_有向原始", directed = TRUE, weighted = FALSE),
    list(sheet = "D2_746_无向化", label = "D2_无向化", directed = FALSE, weighted = FALSE),
    list(sheet = "D3_746_双向互惠", label = "D3_双向互惠", directed = TRUE, weighted = FALSE),
    list(sheet = "D4_746_单向非互惠", label = "D4_单向非互惠", directed = TRUE, weighted = FALSE),

    list(sheet = "W1_352_频次权重", label = "W1_频次权重", directed = FALSE, weighted = TRUE),
    list(sheet = "W2_352_二元", label = "W2_二元", directed = FALSE, weighted = FALSE),
    list(sheet = "W3_746_原始加权", label = "W3_原始加权", directed = TRUE, weighted = TRUE),
    list(sheet = "W5_352_维度加权", label = "W5_维度加权", directed = FALSE, weighted = TRUE),

    list(sheet = "R1_746_原始", label = "R1_原始", directed = TRUE, weighted = FALSE),
    list(sheet = "R2_600_类型去重", label = "R2_类型去重", directed = TRUE, weighted = FALSE),
    list(sheet = "R3_352_节点对去重", label = "R3_节点对去重", directed = FALSE, weighted = FALSE),
    list(sheet = "R4_352_主要类型保留", label = "R4_主要类型保留", directed = TRUE, weighted = FALSE),

    list(sheet = "M1_746_结构_有向", label = "M1_结构有向", directed = TRUE, weighted = FALSE),
    list(sheet = "M2_746_关系_有向", label = "M2_关系有向", directed = TRUE, weighted = FALSE),
    list(sheet = "M3_746_认知_有向", label = "M3_认知有向", directed = TRUE, weighted = FALSE),
    list(sheet = "M4_352_结构_无向", label = "M4_结构无向", directed = FALSE, weighted = FALSE),
    list(sheet = "M5_352_关系_无向", label = "M5_关系无向", directed = FALSE, weighted = FALSE),
    list(sheet = "M6_352_认知_无向", label = "M6_认知无向", directed = FALSE, weighted = FALSE),

    list(sheet = "S1_746_皇帝", label = "S1_皇帝网络", directed = TRUE, weighted = FALSE),
    list(sheet = "S2_746_官员", label = "S2_官员网络", directed = TRUE, weighted = FALSE),
    list(sheet = "S3_746_僧人", label = "S3_僧人网络", directed = TRUE, weighted = FALSE),
    list(sheet = "S4_746_跨身份", label = "S4_跨身份", directed = TRUE, weighted = FALSE),
    list(sheet = "S5_746_同身份", label = "S5_同身份", directed = TRUE, weighted = FALSE),

    list(sheet = "E1_1阶_澄观直接", label = "E1_1阶Ego", directed = FALSE, weighted = FALSE),
    list(sheet = "E2_2阶_邻居间", label = "E2_2阶Ego", directed = FALSE, weighted = FALSE)
)

# T系列：四期有向
for (p in c("P1", "P2", "P3", "P4")) {
    analysis_config[[length(analysis_config) + 1]] <- list(
        sheet = paste0("T", which(c("P1", "P2", "P3", "P4") == p), "_746_", p, "_有向"),
        label = paste0("T", which(c("P1", "P2", "P3", "P4") == p), "_", p, "有向"),
        directed = TRUE, weighted = FALSE
    )
}

# T系列：四期无向
for (p in c("P1", "P2", "P3", "P4")) {
    analysis_config[[length(analysis_config) + 1]] <- list(
        sheet = paste0("T", 4 + which(c("P1", "P2", "P3", "P4") == p), "_352_", p, "_无向"),
        label = paste0("T", 4 + which(c("P1", "P2", "P3", "P4") == p), "_", p, "无向"),
        directed = FALSE, weighted = FALSE
    )
}

cat("配置完成，共", length(analysis_config), "个数据集
")

# ============================================================
# 五、批量分析
# ============================================================
cat("
=== 三、批量网络分析 ===
")

all_metrics <- data.frame()
all_centrality <- data.frame()
all_chengguan_metrics <- data.frame()

for (i in seq_along(analysis_config)) {
    cfg <- analysis_config[[i]]
    sheet_name <- cfg$sheet

    if (!(sheet_name %in% all_sheets)) {
        cat(sprintf("  【跳过】Sheet不存在: %s
", sheet_name))
        next
    }

    edges_df <- read_excel(data_file, sheet = sheet_name)
    if (nrow(edges_df) == 0) {
        cat(sprintf("  【跳过】空数据: %s
", sheet_name))
        next
    }

    cat(sprintf("  [%2d/%2d] %s -> %s (%d行)
", 
                i, length(analysis_config), sheet_name, cfg$label, nrow(edges_df)))

    g <- build_network(edges_df, nodes_total, directed = cfg$directed, weighted = cfg$weighted)
    if (is.null(g)) next

    # 计算网络指标
    net_metrics <- calc_network_metrics(g, cfg$label)
    if (!is.null(net_metrics)) {
        all_metrics <- rbind(all_metrics, net_metrics)
    }

    # 计算中心性
    centrality <- calc_centrality(g, cfg$label)
    if (!is.null(centrality)) {
        all_centrality <- rbind(all_centrality, centrality)
    }

    # 提取澄观指标
    if ("MO00" %in% V(g)$name) {
        cg_centrality <- centrality %>% filter(id == "MO00")
        if (nrow(cg_centrality) > 0) {
            cg_row <- data.frame(
                Network = cfg$label,
                Nodes = vcount(g),
                Edges = ecount(g),
                Density = safe_calc(edge_density(g)),
                Chengguan_Degree = cg_centrality$Degree[1],
                Chengguan_Betweenness = cg_centrality$Betweenness[1],
                Chengguan_Closeness = cg_centrality$Closeness[1],
                Chengguan_Eigenvector = cg_centrality$Eigenvector[1],
                Chengguan_Constraint = cg_centrality$Constraint[1],
                stringsAsFactors = FALSE
            )
            all_chengguan_metrics <- rbind(all_chengguan_metrics, cg_row)
        }
    }
}

cat(sprintf("
成功分析: %d 个数据集
", nrow(all_metrics)))

# ============================================================
# 六、比较分析
# ============================================================
cat("
=== 四、比较分析 ===
")

# 6.1 各系列比较表
direction_comparison <- all_metrics %>% filter(grepl("^D", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Path_Length, Diameter, Avg_Degree, Assortativity)

weight_comparison <- all_metrics %>% filter(grepl("^W", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Degree, Assortativity)

redundancy_comparison <- all_metrics %>% filter(grepl("^R", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Degree, Assortativity)

dimension_comparison <- all_metrics %>% filter(grepl("^M", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Degree, Assortativity)

identity_comparison <- all_metrics %>% filter(grepl("^S", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Degree, Assortativity)

temporal_comparison <- all_metrics %>% filter(grepl("^T", Label)) %>%
    select(Label, Nodes, Edges, Density, Transitivity, Avg_Degree, Assortativity)

chengguan_comparison <- all_chengguan_metrics %>%
    mutate(
        系列 = case_when(
            grepl("^A", Network) ~ "A-基础",
            grepl("^D", Network) ~ "D-方向性",
            grepl("^W", Network) ~ "W-加权",
            grepl("^R", Network) ~ "R-去重",
            grepl("^T[1-4]", Network) ~ "T-有向时期",
            grepl("^T[5-8]", Network) ~ "T-无向时期",
            grepl("^M[1-3]", Network) ~ "M-有向维度",
            grepl("^M[4-6]", Network) ~ "M-无向维度",
            grepl("^S", Network) ~ "S-身份",
            grepl("^E", Network) ~ "E-Ego",
            TRUE ~ "其他"
        )
    )

# ============================================================
# 七、可视化
# ============================================================
cat("
=== 五、生成可视化 ===
")

# 7.1 网络密度对比
p1 <- ggplot(all_metrics %>% filter(grepl("^D|^R|^W", Label)), 
             aes(x = reorder(Label, Density), y = Density, fill = Label)) +
    geom_col() + coord_flip() +
    labs(title = "图1 网络密度对比（D/R/W系列）", x = "", y = "密度") +
    theme_minimal() + theme(legend.position = "none")
ggsave(file.path(output_figs, "fig1_density_comparison.png"), p1, width = 10, height = 6, dpi = 300)
cat("  ✓ 图1
")

# 7.2 澄观度中心性对比
p2 <- ggplot(chengguan_comparison, aes(x = reorder(Network, Chengguan_Degree), 
                                        y = Chengguan_Degree, fill = 系列)) +
    geom_col() + coord_flip() +
    labs(title = "图2 澄观度中心性对比", x = "", y = "度中心性") +
    theme_minimal()
ggsave(file.path(output_figs, "fig2_chengguan_degree.png"), p2, width = 10, height = 8, dpi = 300)
cat("  ✓ 图2
")

# 7.3 四期演化
p3_data <- temporal_comparison %>%
    mutate(Period = gsub(".*_(P[1-4]).*", "\1", Label),
           Type = ifelse(grepl("有向", Label), "有向", "无向"))
p3 <- ggplot(p3_data, aes(x = Period, y = Density, group = Type, color = Type)) +
    geom_line(linewidth = 1.2) + geom_point(size = 3) +
    labs(title = "图3 四期网络密度演化", x = "时期", y = "密度") + theme_minimal()
ggsave(file.path(output_figs, "fig3_temporal_density.png"), p3, width = 8, height = 6, dpi = 300)
cat("  ✓ 图3
")

# 7.4 三维度对比
p4_data <- dimension_comparison %>%
    mutate(Dim = gsub(".*_(结构|关系|认知).*", "\1", Label),
           Type = ifelse(grepl("有向", Label), "有向", "无向"))
p4 <- ggplot(p4_data, aes(x = Dim, y = Density, fill = Type)) +
    geom_col(position = "dodge") +
    labs(title = "图4 三维度密度对比", x = "维度", y = "密度") + theme_minimal()
ggsave(file.path(output_figs, "fig4_dimension_density.png"), p4, width = 8, height = 6, dpi = 300)
cat("  ✓ 图4
")

# 7.5 身份对比
p5 <- ggplot(identity_comparison, aes(x = reorder(Label, Density), y = Density, fill = Label)) +
    geom_col() + coord_flip() +
    labs(title = "图5 身份分层网络密度", x = "", y = "密度") +
    theme_minimal() + theme(legend.position = "none")
ggsave(file.path(output_figs, "fig5_identity_density.png"), p5, width = 8, height = 6, dpi = 300)
cat("  ✓ 图5
")

# 7.6 去重程度
p6_data <- redundancy_comparison %>%
    mutate(阶段 = factor(Label, levels = c("R1_原始", "R2_类型去重", "R3_节点对去重", "R4_主要类型保留")))
p6 <- ggplot(p6_data, aes(x = 阶段, y = Edges, group = 1)) +
    geom_line(color = "#C41E3A", linewidth = 1.2) +
    geom_point(color = "#C41E3A", size = 4) +
    geom_text(aes(label = Edges), vjust = -1, size = 3.5) +
    labs(title = "图6 去重程度对边数的影响", x = "", y = "边数") + theme_minimal()
ggsave(file.path(output_figs, "fig6_redundancy_edges.png"), p6, width = 8, height = 6, dpi = 300)
cat("  ✓ 图6
")

# ============================================================
# 八、保存结果
# ============================================================
cat("
=== 六、保存分析结果 ===
")

output_results <- list(
    "00_网络指标汇总" = all_metrics,
    "01_中心性汇总" = all_centrality,
    "02_澄观中心性汇总" = all_chengguan_metrics,
    "10_方向性比较" = direction_comparison,
    "11_加权比较" = weight_comparison,
    "12_去重比较" = redundancy_comparison,
    "13_维度比较" = dimension_comparison,
    "14_身份比较" = identity_comparison,
    "15_时期比较" = temporal_comparison,
    "16_澄观比较" = chengguan_comparison,
    "20_全部网络指标" = all_metrics %>% select(Label, Nodes, Edges, Density, Transitivity, 
                                                Avg_Path_Length, Diameter, Components, Is_Connected,
                                                Max_Degree, Min_Degree, Avg_Degree, Degree_SD,
                                                Assortativity, Modularity, N_Communities)
)

write_xlsx(output_results, path = output_xlsx)
cat(sprintf("✓ 分析结果已保存: %s
", output_xlsx))

# ============================================================
# 九、报告
# ============================================================
cat("

========== 分析完成 ==========
")
cat(sprintf("分析数据集: %d 个
", length(analysis_config)))
cat(sprintf("成功分析: %d 个
", nrow(all_metrics)))
cat(sprintf("输出文件: %s
", output_xlsx))
cat(sprintf("图表目录: %s
", output_figs))
cat("
========== 全部完成 ==========
")
