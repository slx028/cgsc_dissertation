# ============================================================
# DW_CGSC v1.0 澄观社会资本网络——多版本数据库生成代码（修正版v4）
# 修复：四期sheet缺少STR/REL/COG列，从748继承维度编码
# 修复：R4 slice_max错误
# 修复：D3双向互惠逻辑
# ============================================================

packages <- c("readxl", "dplyr", "tidyr", "writexl", "stringr")
for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
        library(pkg, character.only = TRUE)
    }
}

# ============================================================
# 配置路径（用户可修改此处）
# ============================================================
dim_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/_build_746_input/edges_746_三维度.xlsx"
node_edge_file <- "D:/cgsc_dissertation/_code chapter/ch05/5.1/nodes85+edges(p1-p4).xlsx"
output_dir <- "D:/【三版本数据库】/output"
output_xlsx <- file.path(output_dir, "DW_CGSC_多版本数据库_v4_746.xlsx")

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("
=== DW_CGSC v1.0 多版本数据库生成（修正版v4）===
")

# ============================================================
# 一、读取原始数据
# ============================================================
cat("
=== 一、读取原始数据 ===
")

all_sheets_dim <- excel_sheets(dim_file)
all_sheets_ne <- excel_sheets(node_edge_file)
cat("
【dim_file sheets】:", paste(all_sheets_dim, collapse = ", "), "
")
cat("【node_edge_file sheets】:", paste(all_sheets_ne, collapse = ", "), "
")

find_sheet <- function(sheets, pattern) {
    match_idx <- which(tolower(sheets) == tolower(pattern))
    if (length(match_idx) > 0) return(sheets[match_idx[1]])
    match_idx <- which(grepl(pattern, sheets, ignore.case = TRUE))
    if (length(match_idx) > 0) return(sheets[match_idx[1]])
    return(NULL)
}

# 1.1 读取748条
edges746_sheet <- find_sheet(all_sheets_dim, "746")
if (is.null(edges746_sheet)) edges746_sheet <- all_sheets_dim[1]
edges_746 <- read_excel(dim_file, sheet = edges746_sheet)
cat(sprintf("
【edges_746】%d 行 x %d 列，sheet='%s'
", 
            nrow(edges_746), ncol(edges_746), edges746_sheet))

# 1.2 读取节点表
nodes_sheet <- find_sheet(all_sheets_ne, "nodes_total")
if (is.null(nodes_sheet)) nodes_sheet <- all_sheets_ne[1]
nodes_total <- read_excel(node_edge_file, sheet = nodes_sheet)
cat(sprintf("【nodes_total】%d 行 x %d 列，sheet='%s'
", 
            nrow(nodes_total), ncol(nodes_total), nodes_sheet))

# 1.3 读取352条
edges352_sheet <- find_sheet(all_sheets_ne, "edges_352")
if (!is.null(edges352_sheet)) {
    edges_352_raw <- read_excel(node_edge_file, sheet = edges352_sheet)
    cat(sprintf("【edges_352】%d 行 x %d 列，sheet='%s'
", 
                nrow(edges_352_raw), ncol(edges_352_raw), edges352_sheet))
} else {
    cat("【警告】找不到edges_352 sheet
")
    edges_352_raw <- data.frame()
}

# 1.4 读取四期分离数据
periods <- c("P1", "P2", "P3", "P4")
period_edges <- list()
for (p in periods) {
    p_sheet <- find_sheet(all_sheets_ne, paste0(p, "_edges"))
    if (!is.null(p_sheet)) {
        period_edges[[p]] <- read_excel(node_edge_file, sheet = p_sheet)
        cat(sprintf("  %s_edges: %d行 x %d列, sheet='%s'
", 
                    p, nrow(period_edges[[p]]), ncol(period_edges[[p]]), p_sheet))
    } else {
        period_edges[[p]] <- data.frame()
        cat(sprintf("  %s_edges: 未找到
", p))
    }
}

# ============================================================
# 二、数据清洗与标准化
# ============================================================
cat("
=== 二、数据标准化 ===
")

# 2.1 标准化748列名
if (!"source" %in% colnames(edges_746)) {
    for (col in c("Source", "from", "From", "起点", "起点ID")) {
        if (col %in% colnames(edges_746)) {
            colnames(edges_746)[colnames(edges_746) == col] <- "source"
            break
        }
    }
}
if (!"target" %in% colnames(edges_746)) {
    for (col in c("Target", "to", "To", "终点", "终点ID")) {
        if (col %in% colnames(edges_746)) {
            colnames(edges_746)[colnames(edges_746) == col] <- "target"
            break
        }
    }
}

if (!all(c("STR", "REL", "COG") %in% colnames(edges_746))) {
    for (old in c("str", "Str", "结构", "结构维度")) {
        if (old %in% colnames(edges_746)) colnames(edges_746)[colnames(edges_746) == old] <- "STR"
    }
    for (old in c("rel", "Rel", "关系", "关系维度")) {
        if (old %in% colnames(edges_746)) colnames(edges_746)[colnames(edges_746) == old] <- "REL"
    }
    for (old in c("cog", "Cog", "认知", "认知维度")) {
        if (old %in% colnames(edges_746)) colnames(edges_746)[colnames(edges_746) == old] <- "COG"
    }
}

period_col <- NULL
for (col in c("period", "Period", "时期", "所属时期", "phase", "Phase")) {
    if (col %in% colnames(edges_746)) {
        period_col <- col
        break
    }
}
if (!is.null(period_col) && period_col != "period") {
    colnames(edges_746)[colnames(edges_746) == period_col] <- "period"
}

reltype_col <- NULL
for (col in c("relationship_type", "Relationship_Type", "关系类型", "type", "Type", "关系")) {
    if (col %in% colnames(edges_746)) {
        reltype_col <- col
        break
    }
}
if (!is.null(reltype_col) && reltype_col != "relationship_type") {
    colnames(edges_746)[colnames(edges_746) == reltype_col] <- "relationship_type"
}

cat("
【edges_746列名】:", paste(colnames(edges_746), collapse = ", "), "
")

# 2.2 为四期sheet标准化列名并继承维度编码
for (p in periods) {
    if (nrow(period_edges[[p]]) > 0) {
        # 标准化列名
        pe <- period_edges[[p]]
        if (!"source" %in% colnames(pe)) {
            for (col in c("Source", "from", "From")) {
                if (col %in% colnames(pe)) {
                    colnames(pe)[colnames(pe) == col] <- "source"
                    break
                }
            }
        }
        if (!"target" %in% colnames(pe)) {
            for (col in c("Target", "to", "To")) {
                if (col %in% colnames(pe)) {
                    colnames(pe)[colnames(pe) == col] <- "target"
                    break
                }
            }
        }

        # 检查是否有维度列
        has_dim_pe <- all(c("STR", "REL", "COG") %in% colnames(pe))

        if (!has_dim_pe && all(c("STR", "REL", "COG") %in% colnames(edges_746))) {
            # 从748继承维度编码
            pe_std <- pe %>%
                mutate(
                    pair = ifelse(source < target, 
                                  paste(source, target, sep = "-"),
                                  paste(target, source, sep = "-"))
                )

            edges_746_agg <- edges_746 %>%
                mutate(
                    pair = ifelse(source < target, 
                                  paste(source, target, sep = "-"),
                                  paste(target, source, sep = "-"))
                ) %>%
                group_by(pair) %>%
                summarise(
                    STR = max(STR, na.rm = TRUE),
                    REL = max(REL, na.rm = TRUE),
                    COG = max(COG, na.rm = TRUE),
                    Primary_Dim = first(Primary_Dim),
                    Dim_Count = first(Dim_Count),
                    .groups = "drop"
                )

            pe <- pe_std %>%
                left_join(edges_746_agg, by = "pair") %>%
                select(-pair)

            cat(sprintf("  【%s期维度编码继承】%d/%d 成功
", 
                        p, sum(!is.na(pe$STR)), nrow(pe)))
        }

        period_edges[[p]] <- pe
    }
}

# 2.3 为352继承维度编码
has_dim_352 <- all(c("STR", "REL", "COG") %in% colnames(edges_352_raw))
if (!has_dim_352 && nrow(edges_352_raw) > 0 && all(c("STR", "REL", "COG") %in% colnames(edges_746))) {
    cat("
【修复】从748继承维度编码到352
")

    edges_746_std <- edges_746 %>%
        mutate(
            pair = ifelse(source < target, 
                          paste(source, target, sep = "-"),
                          paste(target, source, sep = "-")),
            STR_agg = STR, REL_agg = REL, COG_agg = COG
        )

    edges_746_agg <- edges_746_std %>%
        group_by(pair) %>%
        summarise(
            STR = max(STR_agg, na.rm = TRUE),
            REL = max(REL_agg, na.rm = TRUE),
            COG = max(COG_agg, na.rm = TRUE),
            Primary_Dim = names(which.max(table(c(
                ifelse(STR_agg == 1, "Structural", NA),
                ifelse(REL_agg == 1, "Relational", NA),
                ifelse(COG_agg == 1, "Cognitive", NA)
            )))),
            Dim_Count = sum(STR_agg + REL_agg + COG_agg, na.rm = TRUE),
            .groups = "drop"
        )

    edges_352_std <- edges_352_raw %>%
        mutate(
            pair = ifelse(source < target,
                          paste(source, target, sep = "-"),
                          paste(target, source, sep = "-"))
        )

    edges_352 <- edges_352_std %>%
        left_join(edges_746_agg, by = "pair") %>%
        select(-pair)

    inherit_count <- sum(!is.na(edges_352$Primary_Dim))
    cat(sprintf("【继承成功率】%d/%d (%.1f%%)
", 
                inherit_count, nrow(edges_352), 100*inherit_count/nrow(edges_352)))
} else if (has_dim_352) {
    edges_352 <- edges_352_raw
    cat("【使用原始】edges_352已有维度编码
")
} else {
    edges_352 <- edges_352_raw
    cat("【警告】edges_352为空或无法继承维度编码
")
}

# ============================================================
# 三、生成所有比较数据集
# ============================================================
cat("

=== 三、生成多版本数据库 ===
")

output_sheets <- list()

# ============================================================
# 3.1 基础数据
# ============================================================
output_sheets[["A0_原始数据_746"]] <- edges_746
output_sheets[["A1_原始数据_352"]] <- edges_352
output_sheets[["A2_节点表"]] <- nodes_total
cat("
【基础数据】A0-A2 已生成
")

# ============================================================
# D系列：方向性维度
# ============================================================
cat("
--- D系列：方向性维度 ---
")

edges_746_directed <- edges_746 %>% mutate(is_directed = 1, data_version = "D1_有向原始")
output_sheets[["D1_746_有向原始"]] <- edges_746_directed
cat(sprintf("  D1: %d行
", nrow(edges_746_directed)))

edges_746_undirected <- edges_746 %>%
    mutate(
        u_source = ifelse(source < target, source, target),
        u_target = ifelse(source < target, target, source)
    ) %>%
    group_by(u_source, u_target) %>%
    summarise(
        STR = max(STR, na.rm = TRUE), REL = max(REL, na.rm = TRUE), COG = max(COG, na.rm = TRUE),
        relationship_type = first(relationship_type), period = first(period),
        Primary_Dim = first(Primary_Dim), Secondary_Dim = first(Secondary_Dim),
        Dim_Count = first(Dim_Count), directed_count = n(),
        is_directed = 0, data_version = "D2_无向化", .groups = "drop"
    ) %>% rename(source = u_source, target = u_target)
output_sheets[["D2_746_无向化"]] <- edges_746_undirected
cat(sprintf("  D2: %d行
", nrow(edges_746_undirected)))

# D3/D4: 双向互惠识别
edges_746_pair <- edges_746 %>%
    mutate(pair = ifelse(source < target, paste(source, target, sep = "-"), paste(target, source, sep = "-")))

pair_check <- edges_746_pair %>%
    select(source, target, pair) %>% distinct() %>%
    group_by(pair) %>% summarise(n_rows = n(), .groups = "drop") %>%
    mutate(is_bidirectional = n_rows >= 2)

bidirectional_pairs <- pair_check %>% filter(is_bidirectional) %>% pull(pair)

edges_746_bidirectional <- edges_746_pair %>%
    filter(pair %in% bidirectional_pairs) %>% select(-pair) %>%
    mutate(data_version = "D3_双向互惠")
output_sheets[["D3_746_双向互惠"]] <- edges_746_bidirectional
cat(sprintf("  D3: %d行 (双向互惠)
", nrow(edges_746_bidirectional)))

edges_746_unidirectional <- edges_746_pair %>%
    filter(!(pair %in% bidirectional_pairs)) %>% select(-pair) %>%
    mutate(data_version = "D4_单向非互惠")
output_sheets[["D4_746_单向非互惠"]] <- edges_746_unidirectional
cat(sprintf("  D4: %d行 (单向非互惠)
", nrow(edges_746_unidirectional)))

bidirectional_summary <- edges_746_pair %>%
    filter(pair %in% bidirectional_pairs) %>%
    group_by(pair) %>%
    summarise(
        source = first(source), target = first(target), n_edges = n(),
        relationship_types = paste(unique(relationship_type), collapse = "; "),
        periods = paste(unique(period), collapse = "; "),
        STR = max(STR), REL = max(REL), COG = max(COG), .groups = "drop"
    ) %>% select(-pair) %>% mutate(data_version = "D5_互惠对摘要")
output_sheets[["D5_746_互惠对摘要"]] <- bidirectional_summary
cat(sprintf("  D5: %d行 (互惠对摘要)
", nrow(bidirectional_summary)))

# ============================================================
# W系列：加权维度
# ============================================================
cat("
--- W系列：加权维度 ---
")

edges_352_freq <- edges_746 %>%
    mutate(pair = ifelse(source < target, paste(source, target, sep = "-"), paste(target, source, sep = "-"))) %>%
    group_by(pair) %>%
    summarise(
        weight_freq = n(),
        source = first(ifelse(source < target, source, target)),
        target = first(ifelse(source < target, target, source)),
        STR = max(STR, na.rm = TRUE), REL = max(REL, na.rm = TRUE), COG = max(COG, na.rm = TRUE),
        Primary_Dim = first(Primary_Dim), Dim_Count = first(Dim_Count), .groups = "drop"
    ) %>% select(source, target, weight_freq, everything(), -pair) %>%
    mutate(data_version = "W1_频次权重")
output_sheets[["W1_352_频次权重"]] <- edges_352_freq
cat(sprintf("  W1: %d行
", nrow(edges_352_freq)))

if (nrow(edges_352) > 0 && all(c("STR", "REL", "COG") %in% colnames(edges_352))) {
    edges_352_binary <- edges_352 %>% mutate(weight = 1, data_version = "W2_二元") %>%
        select(source, target, weight, everything())
} else {
    edges_352_binary <- edges_352_freq %>% mutate(weight = 1, data_version = "W2_二元") %>%
        select(source, target, weight, everything(), -weight_freq)
}
output_sheets[["W2_352_二元"]] <- edges_352_binary
cat(sprintf("  W2: %d行
", nrow(edges_352_binary)))

edges_746_weighted <- edges_746 %>% mutate(weight = 1, data_version = "W3_原始加权")
output_sheets[["W3_746_原始加权"]] <- edges_746_weighted
cat(sprintf("  W3: %d行
", nrow(edges_746_weighted)))

edges_746_wf <- edges_746 %>%
    group_by(source, target, relationship_type) %>%
    mutate(weight_type_freq = n()) %>% ungroup() %>%
    mutate(data_version = "W4_类型频次加权")
output_sheets[["W4_746_类型频次加权"]] <- edges_746_wf
cat(sprintf("  W4: %d行
", nrow(edges_746_wf)))

if (nrow(edges_352) > 0 && all(c("STR", "REL", "COG") %in% colnames(edges_352))) {
    edges_352_dim_weighted <- edges_352 %>%
        mutate(weight_dim = STR * 0.9 + REL * 0.6 + COG * 0.4, data_version = "W5_维度加权") %>%
        select(source, target, weight_dim, everything())
} else {
    edges_352_dim_weighted <- edges_352_freq %>%
        mutate(weight_dim = STR * 0.9 + REL * 0.6 + COG * 0.4, data_version = "W5_维度加权") %>%
        select(source, target, weight_dim, everything(), -weight_freq)
}
output_sheets[["W5_352_维度加权"]] <- edges_352_dim_weighted
cat(sprintf("  W5: %d行
", nrow(edges_352_dim_weighted)))

# ============================================================
# R系列：去重程度
# ============================================================
cat("
--- R系列：去重程度 ---
")

output_sheets[["R1_746_原始"]] <- edges_746 %>% mutate(data_version = "R1_原始")
cat(sprintf("  R1: %d行
", nrow(edges_746)))

edges_600_type <- edges_746 %>%
    group_by(source, target, relationship_type) %>%
    summarise(
        type_count = n(), STR = max(STR, na.rm = TRUE), REL = max(REL, na.rm = TRUE), COG = max(COG, na.rm = TRUE),
        period = first(period), Primary_Dim = first(Primary_Dim), Dim_Count = first(Dim_Count), .groups = "drop"
    ) %>% mutate(data_version = "R2_类型去重")
output_sheets[["R2_600_类型去重"]] <- edges_600_type
cat(sprintf("  R2: %d行
", nrow(edges_600_type)))

edges_352_pair <- edges_746_undirected %>% mutate(data_version = "R3_节点对去重")
output_sheets[["R3_352_节点对去重"]] <- edges_352_pair
cat(sprintf("  R3: %d行
", nrow(edges_352_pair)))

edges_746_type_freq <- edges_746 %>%
    mutate(pair = ifelse(source < target, paste(source, target, sep = "-"), paste(target, source, sep = "-"))) %>%
    group_by(pair, relationship_type) %>% mutate(type_freq = n()) %>% ungroup()

edges_352_type_priority <- edges_746_type_freq %>%
    group_by(pair) %>%
    slice_max(order_by = type_freq, n = 1, with_ties = FALSE) %>%
    ungroup() %>% select(-pair, -type_freq) %>% mutate(data_version = "R4_主要类型保留")
output_sheets[["R4_352_主要类型保留"]] <- edges_352_type_priority
cat(sprintf("  R4: %d行
", nrow(edges_352_type_priority)))

redundancy_comparison <- data.frame(
    版本 = c("R1_原始", "R2_类型去重", "R3_节点对去重", "R4_主要类型保留"),
    行数 = c(nrow(edges_746), nrow(edges_600_type), nrow(edges_352_pair), nrow(edges_352_type_priority)),
    去重逻辑 = c("无", "同source-target-type合并", "同source-target合并(无向)", "同source-target保留最频繁类型"),
    方向保留 = c("是", "是", "否", "是"), 类型保留 = c("全部", "同类型合并", "第一条", "最频繁类型")
)
output_sheets[["R5_去重对比表"]] <- redundancy_comparison
cat("  R5: 去重对比表已生成
")

# ============================================================
# T系列：时期分离（关键修复：四期sheet已继承维度编码）
# ============================================================
cat("
--- T系列：时期分离 ---
")

# T1-T4: 四期有向（直接使用period_edges，已继承维度编码）
for (p in periods) {
    if (nrow(period_edges[[p]]) > 0) {
        p_data <- period_edges[[p]] %>% 
            mutate(data_version = paste0("T", which(periods == p), "_746_", p, "_有向"))
    } else {
        p_data <- data.frame()
    }
    sheet_name <- paste0("T", which(periods == p), "_746_", p, "_有向")
    output_sheets[[sheet_name]] <- p_data
    cat(sprintf("  T%d: %d行 (%s期有向)
", which(periods == p), nrow(p_data), p))
}

# T5-T8: 四期无向化（从已继承维度编码的四期sheet）
for (p in periods) {
    if (nrow(period_edges[[p]]) > 0) {
        pe <- period_edges[[p]]
        # 检查是否有维度列
        has_dim_pe <- all(c("STR", "REL", "COG") %in% colnames(pe))

        if (has_dim_pe) {
            p_352 <- pe %>%
                mutate(
                    u_source = ifelse(source < target, source, target),
                    u_target = ifelse(source < target, target, source)
                ) %>%
                group_by(u_source, u_target) %>%
                summarise(
                    STR = max(STR, na.rm = TRUE), REL = max(REL, na.rm = TRUE), COG = max(COG, na.rm = TRUE),
                    relationship_type = first(relationship_type),
                    Primary_Dim = first(Primary_Dim), Dim_Count = first(Dim_Count),
                    directed_count = n(), .groups = "drop"
                ) %>%
                rename(source = u_source, target = u_target) %>%
                mutate(period = p, data_version = paste0("T", 4 + which(periods == p), "_352_", p, "_无向"))
        } else {
            # 无维度列，只做无向化
            p_352 <- pe %>%
                mutate(
                    u_source = ifelse(source < target, source, target),
                    u_target = ifelse(source < target, target, source)
                ) %>%
                group_by(u_source, u_target) %>%
                summarise(
                    relationship_type = first(relationship_type),
                    directed_count = n(), .groups = "drop"
                ) %>%
                rename(source = u_source, target = u_target) %>%
                mutate(period = p, data_version = paste0("T", 4 + which(periods == p), "_352_", p, "_无向"))
        }
    } else {
        p_352 <- data.frame()
    }

    sheet_name <- paste0("T", 4 + which(periods == p), "_352_", p, "_无向")
    output_sheets[[sheet_name]] <- p_352
    cat(sprintf("  T%d: %d行 (%s期无向)
", 4 + which(periods == p), nrow(p_352), p))
}

# T9: 四期对比汇总
temporal_summary <- data.frame()
for (p in periods) {
    t_idx <- which(periods == p)
    directed_n <- nrow(period_edges[[p]])
    undirected_sheet <- paste0("T", 4 + t_idx, "_352_", p, "_无向")
    undirected_n <- if (undirected_sheet %in% names(output_sheets)) nrow(output_sheets[[undirected_sheet]]) else 0

    temporal_summary <- rbind(temporal_summary, data.frame(
        时期 = p, 有向边数 = directed_n, 无向边数 = undirected_n,
        去重压缩率 = if (directed_n > 0) sprintf("%.1f%%", 100 * (1 - undirected_n/directed_n)) else "N/A"
    ))
}
output_sheets[["T9_四期对比汇总"]] <- temporal_summary
cat("  T9: 四期对比汇总表已生成
")

# ============================================================
# M系列：维度分离
# ============================================================
cat("
--- M系列：维度分离 ---
")

has_dim <- all(c("STR", "REL", "COG") %in% colnames(edges_746))
if (has_dim) {
    dim_names <- c("STR" = "结构", "REL" = "关系", "COG" = "认知")
    dim_cols <- c("STR", "REL", "COG")

    # M1-M3: 748三维度有向
    for (i in 1:3) {
        col <- dim_cols[i]
        dim_label <- dim_names[col]
        dim_data <- edges_746 %>% filter(!!sym(col) == 1) %>%
            mutate(data_version = paste0("M", i, "_746_", dim_label, "_有向"))
        sheet_name <- paste0("M", i, "_746_", dim_label, "_有向")
        output_sheets[[sheet_name]] <- dim_data
        cat(sprintf("  M%d: %d行 (748 %s有向)
", i, nrow(dim_data), dim_label))
    }

    # M4-M6: 352三维度无向
    if (nrow(edges_352) > 0 && all(c("STR", "REL", "COG") %in% colnames(edges_352))) {
        for (i in 1:3) {
            col <- dim_cols[i]
            dim_label <- dim_names[col]
            dim_data <- edges_352 %>% filter(!!sym(col) == 1) %>%
                mutate(data_version = paste0("M", 3 + i, "_352_", dim_label, "_无向"))
            sheet_name <- paste0("M", 3 + i, "_352_", dim_label, "_无向")
            output_sheets[[sheet_name]] <- dim_data
            cat(sprintf("  M%d: %d行 (352 %s无向)
", 3 + i, nrow(dim_data), dim_label))
        }
    } else {
        cat("  【跳过】edges_352缺少维度编码
")
    }

    # M7: 8种维度组合
    if (nrow(edges_352) > 0 && all(c("STR", "REL", "COG") %in% colnames(edges_352))) {
        dim_combo <- edges_352 %>%
            mutate(Dim_Combo = case_when(
                STR == 1 & REL == 0 & COG == 0 ~ "STR_only",
                STR == 0 & REL == 1 & COG == 0 ~ "REL_only",
                STR == 0 & REL == 0 & COG == 1 ~ "COG_only",
                STR == 1 & REL == 1 & COG == 0 ~ "STR_REL",
                STR == 1 & REL == 0 & COG == 1 ~ "STR_COG",
                STR == 0 & REL == 1 & COG == 1 ~ "REL_COG",
                STR == 1 & REL == 1 & COG == 1 ~ "ALL_3",
                TRUE ~ "None"
            ))
        output_sheets[["M7_352_维度组合"]] <- dim_combo

        combo_summary <- dim_combo %>% count(Dim_Combo) %>% rename(组合 = Dim_Combo, 边数 = n)
        output_sheets[["M7_维度组合汇总"]] <- combo_summary
        cat("  M7: 8种维度组合已生成
")
    }

    # M8: 三维度对比汇总
    m8_data <- data.frame(
        维度 = c("结构(STR)", "关系(REL)", "认知(COG)"),
        有向边数 = c(
            nrow(output_sheets[["M1_746_结构_有向"]]),
            nrow(output_sheets[["M2_746_关系_有向"]]),
            nrow(output_sheets[["M3_746_认知_有向"]])
        )
    )
    if (all(c("M4_352_结构_无向", "M5_352_关系_无向", "M6_352_认知_无向") %in% names(output_sheets))) {
        m8_data$无向边数 <- c(
            nrow(output_sheets[["M4_352_结构_无向"]]),
            nrow(output_sheets[["M5_352_关系_无向"]]),
            nrow(output_sheets[["M6_352_认知_无向"]])
        )
    } else {
        m8_data$无向边数 <- c(NA, NA, NA)
    }
    output_sheets[["M8_三维度对比汇总"]] <- m8_data
    cat("  M8: 三维度对比汇总表已生成
")

} else {
    cat("  【跳过】edges_746缺少STR/REL/COG列
")
}

# ============================================================
# S系列：身份分层
# ============================================================
cat("
--- S系列：身份分层 ---
")

if ("身份" %in% colnames(nodes_total)) {
    id_identity <- nodes_total %>% select(id, 身份) %>% distinct()

    edges_746_id <- edges_746 %>%
        left_join(id_identity %>% rename(source_id = id, source_identity = 身份), by = c("source" = "source_id")) %>%
        left_join(id_identity %>% rename(target_id = id, target_identity = 身份), by = c("target" = "target_id"))

    identity_types <- c("皇帝", "官员", "僧人")
    for (i in 1:3) {
        id_type <- identity_types[i]
        id_edges <- edges_746_id %>%
            filter(source_identity == id_type | target_identity == id_type) %>%
            mutate(data_version = paste0("S", i, "_746_", id_type))
        sheet_name <- paste0("S", i, "_746_", id_type)
        output_sheets[[sheet_name]] <- id_edges
        cat(sprintf("  S%d: %d行 (%s)
", i, nrow(id_edges), id_type))
    }

    cross_identity <- edges_746_id %>% filter(source_identity != target_identity) %>%
        mutate(cross_type = paste(source_identity, target_identity, sep = "-"), data_version = "S4_跨身份")
    output_sheets[["S4_746_跨身份"]] <- cross_identity
    cat(sprintf("  S4: %d行 (跨身份)
", nrow(cross_identity)))

    same_identity <- edges_746_id %>% filter(source_identity == target_identity) %>%
        mutate(data_version = "S5_同身份")
    output_sheets[["S5_746_同身份"]] <- same_identity
    cat(sprintf("  S5: %d行 (同身份)
", nrow(same_identity)))

    identity_cross_summary <- edges_746_id %>%
        mutate(cross_type = ifelse(source_identity == target_identity, 
                                   paste0(source_identity, "-", source_identity),
                                   paste(source_identity, target_identity, sep = "-"))) %>%
        count(cross_type) %>% rename(身份组合 = cross_type, 边数 = n)
    output_sheets[["S6_身份交叉汇总"]] <- identity_cross_summary
    cat("  S6: 身份交叉汇总表已生成
")

} else {
    cat("  【跳过】缺少'身份'列
")
}

# ============================================================
# E系列：Ego-network
# ============================================================
cat("
--- E系列：Ego-network ---
")

chengguan_attr <- nodes_total %>% filter(id == "MO00")
output_sheets[["E0_0阶_澄观属性"]] <- chengguan_attr
cat("  E0: 澄观属性
")

if (nrow(edges_352) > 0 && all(c("source", "target") %in% colnames(edges_352))) {
    edges_1st <- edges_352 %>% filter(source == "MO00" | target == "MO00") %>%
        mutate(data_version = "E1_1阶_澄观直接")
} else {
    edges_1st <- edges_746_undirected %>% filter(source == "MO00" | target == "MO00") %>%
        mutate(data_version = "E1_1阶_澄观直接")
}
output_sheets[["E1_1阶_澄观直接"]] <- edges_1st
cat(sprintf("  E1: %d行
", nrow(edges_1st)))

first_order_nodes <- unique(c(edges_1st$source, edges_1st$target))
if (nrow(edges_352) > 0 && all(c("source", "target") %in% colnames(edges_352))) {
    edges_2nd <- edges_352 %>%
        filter(source %in% first_order_nodes & target %in% first_order_nodes) %>%
        filter(!(source == "MO00" | target == "MO00")) %>%
        mutate(data_version = "E2_2阶_邻居间")
} else {
    edges_2nd <- edges_746_undirected %>%
        filter(source %in% first_order_nodes & target %in% first_order_nodes) %>%
        filter(!(source == "MO00" | target == "MO00")) %>%
        mutate(data_version = "E2_2阶_邻居间")
}
output_sheets[["E2_2阶_邻居间"]] <- edges_2nd
cat(sprintf("  E2: %d行
", nrow(edges_2nd)))

alter_nodes <- data.frame(
    id = first_order_nodes, is_chengguan = first_order_nodes == "MO00",
    order = ifelse(first_order_nodes == "MO00", 0, 1)
) %>% left_join(nodes_total, by = "id")
output_sheets[["E3_1阶邻居节点"]] <- alter_nodes
cat(sprintf("  E3: %d个节点
", nrow(alter_nodes)))

ego_summary <- data.frame(
    阶数 = c(0, 1, 2), 节点数 = c(1, length(first_order_nodes) - 1, length(unique(c(edges_2nd$source, edges_2nd$target)))),
    边数 = c(0, nrow(edges_1st), nrow(edges_2nd)),
    说明 = c("澄观自身", "直接与澄观相连", "澄观邻居之间")
)
output_sheets[["E4_Ego汇总"]] <- ego_summary
cat("  E4: Ego汇总
")

# ============================================================
# C系列：比较框架
# ============================================================
cat("
--- C系列：核心比较框架 ---
")

sheet_names_list <- names(output_sheets)
comparison_framework <- data.frame(
    系列 = character(), 编号 = character(), Sheet名称 = character(), 行数 = integer(), 数据说明 = character(),
    stringsAsFactors = FALSE
)

for (name in sheet_names_list) {
    row_count <- nrow(output_sheets[[name]])
    # 根据sheet名称推断系列和编号
    if (grepl("^A", name)) {
        series <- "A-基础"
        id <- gsub("A[0-9]_", "", name)
    } else if (grepl("^D", name)) {
        series <- "D-方向性"
        id <- gsub("D[0-9]_", "", name)
    } else if (grepl("^W", name)) {
        series <- "W-加权"
        id <- gsub("W[0-9]_", "", name)
    } else if (grepl("^R", name)) {
        series <- "R-去重"
        id <- gsub("R[0-9]_", "", name)
    } else if (grepl("^T", name)) {
        series <- "T-时期"
        id <- gsub("T[0-9]_", "", name)
    } else if (grepl("^M", name)) {
        series <- "M-维度"
        id <- gsub("M[0-9]_", "", name)
    } else if (grepl("^S", name)) {
        series <- "S-身份"
        id <- gsub("S[0-9]_", "", name)
    } else if (grepl("^E", name)) {
        series <- "E-Ego"
        id <- gsub("E[0-9]_", "", name)
    } else {
        series <- "其他"
        id <- name
    }

    comparison_framework <- rbind(comparison_framework, data.frame(
        系列 = series, 编号 = id, Sheet名称 = name, 行数 = row_count, 数据说明 = "",
        stringsAsFactors = FALSE
    ))
}

output_sheets[["C0_比较框架总表"]] <- comparison_framework
cat("  C0: 比较框架总表已生成
")

# ============================================================
# 四、保存到Excel
# ============================================================
cat("

=== 四、保存到Excel ===
")

output_sheets <- output_sheets[sapply(output_sheets, function(x) nrow(x) > 0)]

cat(sprintf("
共生成 %d 个sheet:
", length(output_sheets)))
for (name in names(output_sheets)) {
    cat(sprintf("  [%s] %d行 x %d列
", name, 
                nrow(output_sheets[[name]]), ncol(output_sheets[[name]])))
}

write_xlsx(output_sheets, path = output_xlsx)
cat(sprintf("
✓ 已保存到: %s
", output_xlsx))

# ============================================================
# 五、数据字典
# ============================================================
cat("
=== 五、生成数据字典 ===
")

data_dict <- comparison_framework %>% select(系列, 编号, Sheet名称, 行数) %>%
    mutate(数据说明 = paste(系列, "-", 编号))

output_sheets[["Z0_数据字典"]] <- data_dict
cat("  Z0: 数据字典已生成
")

write_xlsx(output_sheets, path = output_xlsx)
cat(sprintf("
✓ 最终文件已保存（含数据字典）: %s
", output_xlsx))

# ============================================================
# 六、生成报告
# ============================================================
cat("

========== 生成报告 ==========
")
cat(sprintf("输出文件: %s
", output_xlsx))
cat(sprintf("总sheet数: %d
", length(output_sheets)))
cat("
========== 全部完成 ==========
")
