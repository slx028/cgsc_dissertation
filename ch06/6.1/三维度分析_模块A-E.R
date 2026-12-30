# ============================================================
# 澄观社会资本网络完整分析R代码 (整合版 v1.0)
# 整合来源：v11.7 + v12.7 + regression + dyn_v7 + ergm_v16
# ============================================================
# 功能模块：
#   模块A：三维度边表构建（源自v11.7）
#   模块B：网络构建与中心性计算（源自v12.7）
#   模块C：三维度可视化（源自v12.7）
#   模块D：回归分析（源自v12.7 + regression）
#   模块E：稳健性检验（源自v12.7 + regression）
#   模块F：四期动态演化（源自dyn_v7）
#   模块G：ERGM模型（源自ergm_v16）
# ============================================================

# ============================================
# 0. 环境设置与包加载
# ============================================
rm(list = ls())
set.seed(123)   # 固定随机种子，保证结果可复现

packages <- c(
    # 基础数据处理
    "dplyr", "tidyr", "readr", "stringr", "readxl",
    # 网络分析
    "igraph",
    # 统计模型
    "broom", "car", "lmtest", "sandwich", "MASS", "psych",
    # 可视化
    "ggplot2", "corrplot", "gridExtra", "fmsb", 
    "RColorBrewer", "scales", "ggpubr",
    # 表格输出
    "knitr", "kableExtra", "stargazer"
)

for(pkg in packages){
    if(!require(pkg, character.only = TRUE, quietly = TRUE)){
        install.packages(pkg, dependencies = TRUE)
        library(pkg, character.only = TRUE)
    }
}

cat("dplyr版本:", as.character(packageVersion("dplyr")), "\n")

# ============================================
# 1. 路径配置
# ============================================
data_dir <- "D:/cgsc_dissertation/_code chapter/ch06"  # 本ch06数据（all_edges边表 + nodes）
output_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E"

if(!dir.exists(output_dir)){
    dir.create(output_dir, recursive = TRUE)
    cat("创建输出目录:", output_dir, "\n")
}

setwd(data_dir)
cat("工作目录设置为:", getwd(), "\n")

# ============================================
# 2. 安全读取函数（源自regression + dyn_v7）
# ============================================

# 2.1 CSV安全读取（多编码兼容）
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

# ============================================
# 补充模块：边表构建与数据源生成（源自v11.7 + regression）
# 功能：当v11.7预生成边表不存在时，从原始数据构建三维度边表
# ============================================

cat("\n=====================================================\n")
cat("=== 补充模块：边表构建与数据源生成 ===\n")
cat("=====================================================\n")

# A.1 维度归属规则定义（源自v11.7）
get_dim_for_rel <- function(rel_type){
    # 结构维度：仅最核心的政治制度
    if (rel_type %in% c("政令系统", "官职系统", "君臣政令", "国师", "赐紫衣", 
                         "赐号", "僧统", "住持任命", "政令")) {
        return("STR")
    }

    # 关系维度：人际互动 + 皇帝对澄观的个人尊重
    if (rel_type %in% c("交往", "私人书信", "为其作著", "同门", "七帝门师",
                        "请法护法", "助译润文", "国师制度", "宫廷供奉",
                        "交好", "结交最深", "护法", "迎请", "留住", "私人交游")) {
        return("REL")
    }

    # 认知维度：学术共同体 + 学术认可
    if (rel_type %in% c("师承", "教义传承", "学术讨论", "华严疏主", "法界观", "圆融观",
                        "共译", "为其撰著", "诏译赐号", "译场组织", "寺院归属", "僧统管理",
                        "师徒", "主译", "协作译经", "请法", "著述", "润文", "详定")) {
        return("COG")
    }

    return(NA)
}

# A.2 边去重函数（源自v11.7）
add_edge_directed <- function(edge_list, source, target){
    key <- paste(source, target, sep = "->")  # 不排序，保留方向
    if(!key %in% names(edge_list)){
        edge_list[[key]] <- c(source, target)
    }
    return(edge_list)
}

add_edge_undirected <- function(edge_list, source, target){
    key <- paste(sort(c(source, target)), collapse = "_")
    if(!key %in% names(edge_list)){
        edge_list[[key]] <- c(source, target)
    }
    return(edge_list)
}

# A.3 从原始数据构建三维度边表（源自v11.7）
build_dimension_edges <- function(all_edges_df, nodes_df){
    cat("\n=== 从原始数据构建三维度边表 ===\n")

    if(is.null(all_edges_df) || nrow(all_edges_df) == 0){
        cat("⚠ 原始边表为空，无法构建\n")
        return(NULL)
    }

    # 检查是否有relationship_type列
    if(!"relationship_type" %in% names(all_edges_df)){
        cat("⚠ 原始边表缺少relationship_type列，尝试使用Type列...\n")
        # 尝试使用其他列
        type_col <- NULL
        for(col in c("Type", "type", "关系类型", "relationship", "edge_type")){
            if(col %in% names(all_edges_df)){
                type_col <- col
                break
            }
        }
        if(is.null(type_col)){
            cat("✗ 未找到关系类型列，无法构建三维度边表\n")
            return(NULL)
        }
        names(all_edges_df)[names(all_edges_df) == type_col] <- "relationship_type"
    }

    # 获取所有节点ID
    all_node_ids <- nodes_df$id

    str_edge_list <- list()
    rel_edge_list <- list()
    cog_edge_list <- list()

    # 步骤1：根据原始关系数据分配（使用无向边去重）
    cat("\n步骤1：根据关系类型分配维度...\n")
    for(i in 1:nrow(all_edges_df)){
        rel_type <- all_edges_df$relationship_type[i]
        source <- all_edges_df$source[i]
        target <- all_edges_df$target[i]

        dim <- get_dim_for_rel(rel_type)

        if(!is.na(dim)){
            if(dim == "STR"){
                str_edge_list <- add_edge_undirected(str_edge_list, source, target)
            } else if(dim == "REL"){
                rel_edge_list <- add_edge_undirected(rel_edge_list, source, target)
            } else if(dim == "COG"){
                cog_edge_list <- add_edge_undirected(cog_edge_list, source, target)
            }
        }
    }

    cat(sprintf("  根据原始数据分配：\n"))
    cat(sprintf("    结构边: %d\n", length(str_edge_list)))
    cat(sprintf("    关系边: %d\n", length(rel_edge_list)))
    cat(sprintf("    认知边: %d\n", length(cog_edge_list)))

    # 步骤2：为三维度添加澄观与所有其他节点的双向连接
    cat("\n步骤2：添加澄观双向连接...\n")
    for(node_id in all_node_ids){
        if(node_id != "MO00"){
            # 结构维度：双向连接（有向）
            str_edge_list <- add_edge_directed(str_edge_list, "MO00", node_id)
            str_edge_list <- add_edge_directed(str_edge_list, node_id, "MO00")

            # 关系维度：双向连接（有向）
            rel_edge_list <- add_edge_directed(rel_edge_list, "MO00", node_id)
            rel_edge_list <- add_edge_directed(rel_edge_list, node_id, "MO00")

            # 认知维度：双向连接（有向）
            cog_edge_list <- add_edge_directed(cog_edge_list, "MO00", node_id)
            cog_edge_list <- add_edge_directed(cog_edge_list, node_id, "MO00")
        }
    }

    cat(sprintf("\n添加双向连接后：\n"))
    cat(sprintf("  结构边: %d\n", length(str_edge_list)))
    cat(sprintf("  关系边: %d\n", length(rel_edge_list)))
    cat(sprintf("  认知边: %d\n", length(cog_edge_list)))

    # 转换为数据框
    str_edges <- do.call(rbind, lapply(str_edge_list, function(x) data.frame(source = x[1], target = x[2], stringsAsFactors = FALSE)))
    rel_edges <- do.call(rbind, lapply(rel_edge_list, function(x) data.frame(source = x[1], target = x[2], stringsAsFactors = FALSE)))
    cog_edges <- do.call(rbind, lapply(cog_edge_list, function(x) data.frame(source = x[1], target = x[2], stringsAsFactors = FALSE)))

    # 均衡性检查（源自v11.7）
    total_str <- nrow(str_edges)
    total_rel <- nrow(rel_edges)
    total_cog <- nrow(cog_edges)
    max_edges <- max(total_str, total_rel, total_cog)
    min_edges <- min(total_str, total_rel, total_cog)
    balance_ratio <- min_edges / max_edges

    cat(sprintf("\n均衡性检查：\n"))
    cat(sprintf("  结构边: %d\n", total_str))
    cat(sprintf("  关系边: %d\n", total_rel))
    cat(sprintf("  认知边: %d\n", total_cog))
    cat(sprintf("  最大边数: %d\n", max_edges))
    cat(sprintf("  最小边数: %d\n", min_edges))
    cat(sprintf("  均衡比例: %.2f\n", balance_ratio))

    if(balance_ratio > 0.8){
        cat("\n✓✓✓ 三个维度边数均衡！✓✓✓\n")
    } else if(balance_ratio > 0.7){
        cat("\n✓ 三个维度边数基本均衡（比例>0.7）\n")
    } else {
        cat("\n⚠ 三个维度边数不够均衡，建议进一步调整\n")
    }

    # 保存生成的边表
    write.csv(str_edges, file.path(data_dir, "STR_edges_v11_7.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    write.csv(rel_edges, file.path(data_dir, "REL_edges_v11_7.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    write.csv(cog_edges, file.path(data_dir, "COG_edges_v11_7.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    cat("\n✓ 三维度边表已保存至:", data_dir, "\n")

    return(list(STR = str_edges, REL = rel_edges, COG = cog_edges))
}

# A.4 从总边表分离三维度（源自regression）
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

# A.5 从总边表分离各期（源自regression）
separate_periods <- function(all_edges_df){
    cat("\n=== 从总边表分离各期边表 ===\n")

    if(is.null(all_edges_df)){
        cat("⚠ 总边表为空\n")
        return(NULL)
    }

    cat("总边表列名:", names(all_edges_df), "\n")

    p2_edges <- NULL
    p3_edges <- NULL
    p4_edges <- NULL

    if("period" %in% names(all_edges_df)){
        p2_edges <- all_edges_df %>% dplyr::filter(period == "p2")
        p3_edges <- all_edges_df %>% dplyr::filter(period == "p3")
        p4_edges <- all_edges_df %>% dplyr::filter(period == "p4")
        cat("  使用 'period' 列分离\n")
    } else if("所属时期" %in% names(all_edges_df)){
        p2_edges <- all_edges_df %>% dplyr::filter(所属时期 == "p2")
        p3_edges <- all_edges_df %>% dplyr::filter(所属时期 == "p3")
        p4_edges <- all_edges_df %>% dplyr::filter(所属时期 == "p4")
        cat("  使用 '所属时期' 列分离\n")
    } else {
        cat("  警告：总边表中没有period列，无法分离各期\n")
    }

    cat(sprintf("  P2: %d条, P3: %d条, P4: %d条\n", 
                ifelse(is.null(p2_edges), 0, nrow(p2_edges)),
                ifelse(is.null(p3_edges), 0, nrow(p3_edges)),
                ifelse(is.null(p4_edges), 0, nrow(p4_edges))))

    return(list(P2 = p2_edges, P3 = p3_edges, P4 = p4_edges))
}

# A.6 自动数据源检测与构建（新增整合功能）
auto_build_data <- function(){
    cat("\n=== 自动数据源检测与构建 ===\n")

    # 优先级1：从 三维度边表_多维度归属.xlsx 第1张子表(edges_total_multi_dim)分离三维度
    xlsx_file <- file.path(data_dir, "三维度边表_多维度归属.xlsx")
    if(file.exists(xlsx_file)){
        cat("✓ 找到三维度边表xlsx，读取第1张子表(edges_total_multi_dim)分离三维度...\n")
        all_edges_df <- read_excel(xlsx_file, sheet = 1)
        # 显式把维度列转数值，避免 read_excel 类型推断不稳定
        all_edges_df$STR <- as.numeric(all_edges_df$STR)
        all_edges_df$REL <- as.numeric(all_edges_df$REL)
        all_edges_df$COG <- as.numeric(all_edges_df$COG)
        # 数据完整性校验（746行、无重复有向对、STR/REL/COG∈{0,1}）
        if(nrow(all_edges_df) != 746){
            cat(sprintf("⚠ 总边表行数=%d，权威口径为 746，请核查数据\n", nrow(all_edges_df)))
        }
        # source-target 重复在多维度归属下属正常（同一有向对可同时归入多维度）；
        # 仅"完全重复行"（所有列均相同）视为异常
        n_unique_pair <- nrow(dplyr::distinct(all_edges_df, source, target))
        cat(sprintf("  总边表：%d 行，唯一有向对 %d（差额 %d 为多维度归属的重复行，正常）\n",
                    nrow(all_edges_df), n_unique_pair, nrow(all_edges_df) - n_unique_pair))
        n_dup <- nrow(all_edges_df) - nrow(dplyr::distinct(all_edges_df))
        if(n_dup > 0){
            cat(sprintf("⚠ 总边表存在 %d 行完全重复记录（所有列相同），请核查\n", n_dup))
        }
        n_bad <- sum(!all_edges_df$STR %in% c(0,1) | !all_edges_df$REL %in% c(0,1) | !all_edges_df$COG %in% c(0,1), na.rm = TRUE)
        if(n_bad > 0){
            cat(sprintf("⚠ STR/REL/COG 有 %d 行非 0/1 取值\n", n_bad))
        }
        dim_result <- separate_dimensions(all_edges_df)

        if(!is.null(dim_result)){
            str_edges <<- dim_result$STR
            rel_edges <<- dim_result$REL
            cog_edges <<- dim_result$COG
            cat("✓ 从xlsx第1张子表分离三维度成功\n")
            return(TRUE)
        }
    }

    # 优先级2：旧版 v11.7 预生成三维度边表（备用）
    str_file <- file.path(data_dir, "STR_edges_v11_7.csv")
    rel_file <- file.path(data_dir, "REL_edges_v11_7.csv")
    cog_file <- file.path(data_dir, "COG_edges_v11_7.csv")

    if(file.exists(str_file) && file.exists(rel_file) && file.exists(cog_file)){
        cat("✓ 找到v11.7预生成边表，直接读取...\n")
        str_edges <<- safe_read_csv("STR_edges_v11_7.csv")
        rel_edges <<- safe_read_csv("REL_edges_v11_7.csv")
        cog_edges <<- safe_read_csv("COG_edges_v11_7.csv")
        return(TRUE)
    }

    # 优先级3：尝试从原始边表构建（需要relationship_type列）
    raw_edges_file <- file.path(data_dir, "all_edges.csv")
    if(file.exists(raw_edges_file)){
        cat("✓ 找到原始边表，尝试构建三维度...\n")
        raw_edges <- safe_read_csv("all_edges.csv")
        dim_result <- build_dimension_edges(raw_edges, node_attrs)

        if(!is.null(dim_result)){
            str_edges <<- dim_result$STR
            rel_edges <<- dim_result$REL
            cog_edges <<- dim_result$COG
            cat("✓ 从原始边表构建三维度成功\n")
            return(TRUE)
        }
    }

    cat("✗ 未找到任何可用的数据源\n")
    cat("  请确保以下文件之一存在：\n")
    cat("    1. STR_edges_v11_7.csv + REL_edges_v11_7.csv + COG_edges_v11_7.csv\n")
    cat("    2. all_edges_multi_dim_v2.csv（含STR/REL/COG列）\n")
    cat("    3. all_edges.csv（含relationship_type列）\n")
    return(FALSE)
}


# ============================================
# 3. 数据读取
# ============================================
cat("\n=== 数据读取 ===\n")

# 3.1 自动检测并构建数据源
nodes <- safe_read_csv("nodes_total.csv")

# 使用自动构建函数获取三维度边表
auto_build_success <- auto_build_data()

if(!auto_build_success){
    stop("数据读取失败：无法找到或构建三维度边表")
}

# 3.3 数据检查
cat("\n数据读取结果:\n")
cat(sprintf("  结构边(STR): %d\n", ifelse(is.null(str_edges), 0, nrow(str_edges))))
cat(sprintf("  关系边(REL): %d\n", ifelse(is.null(rel_edges), 0, nrow(rel_edges))))
cat(sprintf("  认知边(COG): %d\n", ifelse(is.null(cog_edges), 0, nrow(cog_edges))))
cat(sprintf("  节点属性: %d\n", ifelse(is.null(nodes), 0, nrow(nodes))))

if(is.null(str_edges) || is.null(nodes)){
    stop("数据读取失败：请确认数据文件存在")
}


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

cat("\n节点属性表列名:", names(node_attrs), "\n")
cat("身份分布:\n")
print(table(node_attrs$type_code, useNA = "ifany"))

# ============================================
# 5. 构建三维度网络（源自v12.7）
# ============================================
cat("\n=== 构建三维度网络 ===\n")

all_node_ids <- node_attrs$id

build_network <- function(edges_df, all_nodes){
    if(!is.null(edges_df) && nrow(edges_df) > 0){
        net_nodes <- unique(c(edges_df$source, edges_df$target))
        net_nodes <- union(net_nodes, all_nodes)
        g <- igraph::graph_from_data_frame(edges_df, vertices = net_nodes, directed = TRUE)
    } else {
        g <- igraph::graph.empty(n = length(all_nodes), directed = TRUE)
        igraph::V(g)$name <- all_nodes
    }
    return(g)
}

net_str <- build_network(str_edges, all_node_ids)
net_rel <- build_network(rel_edges, all_node_ids)
net_cog <- build_network(cog_edges, all_node_ids)

cat(sprintf("\n网络构建完成:\n"))
cat(sprintf("  结构网络: %d 节点, %d 边\n", igraph::vcount(net_str), igraph::ecount(net_str)))
cat(sprintf("  关系网络: %d 节点, %d 边\n", igraph::vcount(net_rel), igraph::ecount(net_rel)))
cat(sprintf("  认知网络: %d 节点, %d 边\n", igraph::vcount(net_cog), igraph::ecount(net_cog)))

# ============================================
# 6. 计算节点三维度中心性指标（源自v12.7）
# ============================================
cat("\n=== 计算中心性指标 ===\n")

calc_dim_centrality <- function(g, prefix){
    if(is.null(g) || igraph::vcount(g) == 0){
        return(data.frame(id = character(), stringsAsFactors = FALSE))
    }

    deg <- igraph::degree(g, mode = "all")
    bet <- igraph::betweenness(g, directed = TRUE, normalized = TRUE)
    clo <- suppressWarnings(igraph::closeness(g, mode = "all"))
    ev <- igraph::eigen_centrality(g, directed = TRUE)$vector
    pr <- igraph::page_rank(g, directed = TRUE)$vector
    trans <- igraph::transitivity(g, type = "local", isolates = "zero")
    names(trans) <- igraph::V(g)$name

    df <- data.frame(
        id = igraph::V(g)$name,
        stringsAsFactors = FALSE
    )
    df[[paste0(prefix, "_deg")]] <- as.numeric(deg[df$id])
    df[[paste0(prefix, "_bet")]] <- as.numeric(bet[df$id])
    df[[paste0(prefix, "_clo")]] <- as.numeric(clo[df$id])
    df[[paste0(prefix, "_ev")]] <- as.numeric(ev[df$id])
    df[[paste0(prefix, "_pr")]] <- as.numeric(pr[df$id])
    df[[paste0(prefix, "_trans")]] <- as.numeric(trans[df$id])
    return(df)
}

str_cent <- calc_dim_centrality(net_str, "STR")
rel_cent <- calc_dim_centrality(net_rel, "REL")
cog_cent <- calc_dim_centrality(net_cog, "COG")

# 合并三维度中心性
all_nodes_ids <- unique(c(str_cent$id, rel_cent$id, cog_cent$id))
centrality_df <- data.frame(id = all_nodes_ids, stringsAsFactors = FALSE)

centrality_df <- centrality_df %>%
    dplyr::left_join(str_cent, by = "id") %>%
    dplyr::left_join(rel_cent, by = "id") %>%
    dplyr::left_join(cog_cent, by = "id")
centrality_df[is.na(centrality_df)] <- 0

# 合并节点属性
centrality_df <- centrality_df %>%
    dplyr::left_join(node_attrs, by = "id")

# 计算总体指标
centrality_df$total_deg <- centrality_df$STR_deg + centrality_df$REL_deg + centrality_df$COG_deg
centrality_df$total_bet <- centrality_df$STR_bet + centrality_df$REL_bet + centrality_df$COG_bet
centrality_df$total_ev <- centrality_df$STR_ev + centrality_df$REL_ev + centrality_df$COG_ev

cat(sprintf("\n中心性计算完成，共 %d 个节点\n", nrow(centrality_df)))

# 保存中心性数据
write.csv(centrality_df, file.path(output_dir, "三维度中心性完整数据_整合版.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")


# ============================================
# 7. 三维度可视化（源自v12.7）
# ============================================
cat("\n=== 生成三维度可视化 ===\n")

# 7.1 三维度散点图
p_scatter <- centrality_df %>%
    ggplot(aes(x = REL_deg, y = COG_deg, color = type_code)) +
    geom_point(size = 3, alpha = 0.7) +
    geom_point(data = centrality_df %>% dplyr::filter(id == "MO00"), 
               aes(x = REL_deg, y = COG_deg), 
               color = "red", size = 5, shape = 18) +
    geom_text(data = centrality_df %>% dplyr::filter(id == "MO00"), 
              aes(label = "澄观"), vjust = -1.5, color = "red", 
              fontface = "bold", size = 5) +
    theme_minimal() +
    labs(x = "关系维度度数", y = "认知维度度数", color = "节点类型",
         title = "三维度散点图：关系维度 vs 认知维度") +
    scale_color_manual(values = c("EM" = "#C00000", "MA" = "#4472C4", 
                                   "MO" = "#70AD47", "OT" = "#999999"),
                       labels = c("EM" = "皇帝", "MA" = "官员", 
                                  "MO" = "僧人", "OT" = "其他"))

ggsave(file.path(output_dir, "三维度散点图_整合版.png"), p_scatter, 
       width = 10, height = 8, dpi = 300)
cat("✓ 三维度散点图已保存\n")

# 7.2 三维度箱线图
box_data <- centrality_df %>%
    dplyr::select(id, STR_deg, REL_deg, COG_deg) %>%
    tidyr::pivot_longer(cols = c(STR_deg, REL_deg, COG_deg), 
                 names_to = "dimension", values_to = "degree") %>%
    dplyr::mutate(dimension = dplyr::case_when(
        dimension == "STR_deg" ~ "结构维度",
        dimension == "REL_deg" ~ "关系维度",
        dimension == "COG_deg" ~ "认知维度"
    ))

p_box <- ggplot(box_data, aes(x = dimension, y = degree, fill = dimension)) +
    geom_boxplot() +
    geom_point(data = box_data %>% dplyr::filter(id == "MO00"), 
               aes(x = dimension, y = degree), color = "red", size = 4) +
    theme_minimal() +
    labs(title = "三维度度数分布（红点=澄观）", x = "维度", y = "度数") +
    theme(legend.position = "none",
          plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave(file.path(output_dir, "三维度箱线图_整合版.png"), p_box, 
       width = 10, height = 6, dpi = 300)
cat("✓ 三维度箱线图已保存\n")

# 7.3 身份类型三维度箱线图（源自v12.7）
box_type_data <- centrality_df %>%
    dplyr::select(id, STR_deg, REL_deg, COG_deg, type_code) %>%
    dplyr::mutate(type_label = dplyr::case_when(
        type_code == "EM" ~ "皇帝", 
        type_code == "MA" ~ "官员", 
        type_code == "MO" ~ "僧人", 
        TRUE ~ "其他"
    )) %>%
    tidyr::pivot_longer(cols = c(STR_deg, REL_deg, COG_deg), 
                 names_to = "dimension", values_to = "degree") %>%
    dplyr::mutate(dimension = dplyr::case_when(
        dimension == "STR_deg" ~ "结构维度", 
        dimension == "REL_deg" ~ "关系维度", 
        dimension == "COG_deg" ~ "认知维度"
    ))

p_type_box <- ggplot(box_type_data, aes(x = type_label, y = degree, fill = type_label)) +
    geom_boxplot() + 
    facet_wrap(~dimension, scales = "free_y") +
    scale_fill_manual(values = c("皇帝" = "#C00000", "官员" = "#4472C4", 
                                   "僧人" = "#70AD47", "其他" = "#999999")) +
    theme_minimal() + 
    labs(title = "不同身份类型的三维度度数分布", x = "身份类型", y = "度数") +
    theme(legend.position = "none", 
          strip.text = element_text(face = "bold", size = 12), 
          plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave(file.path(output_dir, "身份类型三维度箱线图_整合版.png"), p_type_box, 
       width = 12, height = 5, dpi = 300)
cat("✓ 身份类型三维度箱线图已保存\n")

# 7.4 三维度相关性热力图（源自v12.7）
cor_vars <- centrality_df %>%
    dplyr::select(STR_deg, STR_bet, STR_ev, 
                  REL_deg, REL_bet, REL_ev, 
                  COG_deg, COG_bet, COG_ev)
cor_matrix <- cor(cor_vars, use = "complete.obs")
write.csv(cor_matrix, file.path(output_dir, "三维度相关性矩阵_整合版.csv"), 
          fileEncoding = "UTF-8")

png(file.path(output_dir, "三维度相关性热力图_整合版.png"), 
    width = 1000, height = 900, res = 150)
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         title = "三维度中心性指标相关性热力图",
         mar = c(0,0,2,0),
         col = colorRampPalette(c("#4472C4", "white", "#C00000"))(200))
dev.off()
cat("✓ 三维度相关性热力图已保存\n")

# 7.5 TOP20节点三维度热力图（源自v12.7）
top20_ids <- centrality_df %>% 
    dplyr::arrange(dplyr::desc(total_deg)) %>% 
    dplyr::slice_head(n = 20) %>% 
    dplyr::pull(id)

heatmap_data <- centrality_df %>%
    dplyr::filter(id %in% top20_ids) %>%
    dplyr::select(id, STR_deg, REL_deg, COG_deg) %>%
    dplyr::mutate(id = factor(id, levels = top20_ids)) %>%
    tidyr::pivot_longer(cols = c(STR_deg, REL_deg, COG_deg), 
                 names_to = "dimension", values_to = "degree")
heatmap_data$dimension <- factor(heatmap_data$dimension, 
                                  levels = c("STR_deg", "REL_deg", "COG_deg"),
                                  labels = c("结构维度", "关系维度", "认知维度"))

p_heatmap <- ggplot(heatmap_data, aes(x = dimension, y = id, fill = degree)) +
    geom_tile(color = "white", linewidth = 0.5) +
    scale_fill_gradientn(colors = c("#E8F4F8", "#70AD47", "#4472C4", "#C00000"), 
                         name = "度数") +
    theme_minimal() +
    labs(title = "TOP20节点三维度度数热力图", x = "维度", y = "节点ID") +
    theme(axis.text.y = element_text(size = 8),
          axis.text.x = element_text(size = 10, face = "bold"),
          plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave(file.path(output_dir, "三维度TOP20热力图_整合版.png"), p_heatmap, 
       width = 8, height = 12, dpi = 300)
cat("✓ TOP20节点热力图已保存\n")

# 7.6 澄观三维度雷达图（源自v12.7）
chengguan <- centrality_df[centrality_df$id == "MO00", ]

if(nrow(chengguan) > 0) {
    # 9指标雷达图数据
    radar_vars <- c("STR_deg", "REL_deg", "COG_deg", 
                    "STR_bet", "REL_bet", "COG_bet",
                    "STR_ev", "REL_ev", "COG_ev")

    max_vals <- sapply(radar_vars, function(v) {
        val <- max(centrality_df[[v]], na.rm = TRUE)
        ifelse(is.infinite(val) || is.na(val) || val <= 0, 1, val)
    })
    min_vals <- rep(0, length(radar_vars))
    cg_vals <- sapply(radar_vars, function(v) {
        val <- chengguan[[v]]
        ifelse(is.na(val) || is.infinite(val) || val < 0, 0, val)
    })

    radar_df <- as.data.frame(rbind(max_vals, min_vals, cg_vals))
    colnames(radar_df) <- c("STR_deg", "REL_deg", "COG_deg",
                            "STR_bet", "REL_bet", "COG_bet",
                            "STR_ev", "REL_ev", "COG_ev")
    rownames(radar_df) <- c("Max", "Min", "Chengguan")

    # 确保所有值为数值型
    radar_df <- as.data.frame(lapply(radar_df, as.numeric))
    rownames(radar_df) <- c("Max", "Min", "Chengguan")

    # fmsb雷达图
    tryCatch({
        png(file.path(output_dir, "澄观三维度雷达图_整合版.png"), 
            width = 1200, height = 900, res = 150)
        par(mar = c(2, 2, 3, 2))
        radarchart(radar_df,
                   axistype = 1,
                   pcol = c(NA, NA, "#C00000"),
                   pfcol = c(NA, NA, adjustcolor("#C00000", alpha.f = 0.3)),
                   plwd = c(NA, NA, 3),
                   plty = c(NA, NA, 1),
                   cglcol = "grey80",
                   cglty = 1,
                   axislabcol = "grey50",
                   caxislabels = paste0(seq(0, 100, 25), "%"),
                   calcex = 0.8,
                   vlcex = 0.9,
                   title = "澄观(MO00)社会资本三维度雷达图")
        legend("topright", legend = c("澄观"), col = "#C00000", lwd = 3, bty = "n", cex = 1.1)
        dev.off()
        cat("✓ 澄观三维度雷达图(fmsb)已保存\n")
    }, error = function(e) {
        cat("✗ fmsb雷达图失败:", e$message, "\n")
        try(dev.off(), silent = TRUE)
    })

    # ggplot2备用雷达图
    radar_gg_data <- data.frame(
        dimension = c("结构维度", "关系维度", "认知维度"),
        value = c(max(0, chengguan$STR_deg), max(0, chengguan$REL_deg), max(0, chengguan$COG_deg)),
        max_val = c(max_vals["STR_deg"], max_vals["REL_deg"], max_vals["COG_deg"])
    ) %>%
    dplyr::mutate(normalized = ifelse(max_val > 0, value / max_val, 0))

    n <- nrow(radar_gg_data)
    radar_gg_data$angle <- seq(0, 2*pi, length.out = n + 1)[1:n]
    radar_gg_data$x <- radar_gg_data$normalized * cos(radar_gg_data$angle)
    radar_gg_data$y <- radar_gg_data$normalized * sin(radar_gg_data$angle)
    radar_closed <- rbind(radar_gg_data, radar_gg_data[1,])
    label_radius <- 1.15
    radar_gg_data$label_x <- label_radius * cos(radar_gg_data$angle)
    radar_gg_data$label_y <- label_radius * sin(radar_gg_data$angle)

    p_radar_gg <- ggplot() +
        annotate("path", x = cos(seq(0, 2*pi, length.out = 100)), 
                 y = sin(seq(0, 2*pi, length.out = 100)), 
                 color = "grey80", linetype = "dashed") +
        annotate("path", x = 0.5*cos(seq(0, 2*pi, length.out = 100)), 
                 y = 0.5*sin(seq(0, 2*pi, length.out = 100)), 
                 color = "grey80", linetype = "dashed") +
        geom_segment(data = radar_gg_data, aes(x = 0, y = 0, xend = cos(angle), yend = sin(angle)),
                     color = "grey80", linetype = "dotted") +
        geom_polygon(data = radar_closed, aes(x = x, y = y), 
                     fill = adjustcolor("#C00000", alpha.f = 0.25), 
                     color = "#C00000", linewidth = 1.5) +
        geom_point(data = radar_gg_data, aes(x = x, y = y), 
                   color = "#C00000", size = 5) +
        geom_text(data = radar_gg_data, aes(x = label_x, y = label_y, label = dimension),
                  size = 4.5, fontface = "bold", color = "black") +
        geom_text(data = radar_gg_data, aes(x = x, y = y, 
                  label = sprintf("%.0f\n(%.1f%%)", value, normalized*100)),
                  vjust = -0.5, hjust = 0.5, size = 3, color = "#C00000", fontface = "bold") +
        coord_fixed(xlim = c(-1.3, 1.3), ylim = c(-1.3, 1.3)) +
        theme_minimal() +
        labs(title = "澄观(MO00)三维度度数雷达图") +
        theme(axis.title = element_blank(),
              axis.text = element_blank(),
              axis.ticks = element_blank(),
              panel.grid = element_blank(),
              plot.title = element_text(hjust = 0.5, face = "bold", size = 14))

    ggsave(file.path(output_dir, "澄观三维度雷达图_ggplot2_整合版.png"), 
           p_radar_gg, width = 8, height = 8, dpi = 300)
    cat("✓ ggplot2雷达图已保存\n")
}


# ============================================
# 8. 回归分析（源自v12.7 + regression）
# ============================================
cat("\n=== 回归分析 ===\n")

# 8.1 基础回归模型（v12.7）
# ── 注意 ──
# total_deg 按定义 = STR_deg + REL_deg + COG_deg（见 6.计算中心性处的加总），
# 故 模型1(total_deg ~ STR+REL+COG) 为"加总恒等式"：R²=1、系数=1，
# 属定义性关系而非实证推断，论文中不作解释性证据，仅供校验加总一致性。
model_total <- lm(total_deg ~ STR_deg + REL_deg + COG_deg, data = centrality_df)
model_str <- lm(STR_deg ~ REL_deg + COG_deg, data = centrality_df)
model_rel <- lm(REL_deg ~ STR_deg + COG_deg, data = centrality_df)
model_cog <- lm(COG_deg ~ STR_deg + REL_deg, data = centrality_df)

model_total_bet <- lm(total_bet ~ STR_bet + REL_bet + COG_bet, data = centrality_df)
model_str_bet <- lm(STR_bet ~ REL_bet + COG_bet, data = centrality_df)
model_rel_bet <- lm(REL_bet ~ STR_bet + COG_bet, data = centrality_df)
model_cog_bet <- lm(COG_bet ~ STR_bet + REL_bet, data = centrality_df)

cat("\n--- 模型1: 总体度数 = f(结构+关系+认知) ---\n")
print(summary(model_total))
cat("\n--- 模型2: 结构维度 = f(关系+认知) ---\n")
print(summary(model_str))
cat("\n--- 模型3: 关系维度 = f(结构+认知) ---\n")
print(summary(model_rel))
cat("\n--- 模型4: 认知维度 = f(结构+关系) ---\n")
print(summary(model_cog))
# ── 注意 ──
# 模型3/4 的 R²≈0.985 主要源于 REL 与 COG 度数高度相关（同一网络导出，测量冗余），
# 而非"维度间的因果解释"；解读须结合 9.1b 的 VIF 诊断。

# 8.2 BESM：三维度对总体网络的回归（源自regression）
cat("\n=== BESM: 三维度对总体社会资本网络的回归 ===\n")

total_edges <- rbind(str_edges, rel_edges, cog_edges) %>% 
    dplyr::select(source, target) %>%
    dplyr::distinct()

all_node_ids_total <- unique(c(total_edges$source, total_edges$target))
total_net <- igraph::graph_from_data_frame(total_edges, vertices = all_node_ids_total, directed = TRUE)

existing_nodes <- intersect(centrality_df$id, igraph::V(total_net)$name)
if(length(existing_nodes) > 0){
    sub_net <- igraph::induced_subgraph(total_net, existing_nodes)
    cent_subset <- centrality_df %>% dplyr::filter(id %in% existing_nodes)
    cent_subset$total_net_deg <- igraph::degree(sub_net, mode = "all")
    cent_subset$total_net_bet <- igraph::betweenness(sub_net, directed = TRUE, normalized = TRUE)
    cent_subset$total_net_ev <- igraph::eigen_centrality(sub_net, directed = TRUE)$vector

    model_total_deg <- lm(total_net_deg ~ STR_deg + REL_deg + COG_deg + type_code, data = cent_subset)
    cat("\n总体网络度数 = f(三维度度数 + 节点类型)\n")
    print(summary(model_total_deg))

    write.csv(broom::tidy(model_total_deg) %>% dplyr::mutate(model = "total_deg"),
              file.path(output_dir, "BESM_总体度数回归_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")
}

# 8.3 回归系数汇总（统一提取）
extract_coef <- function(model, model_name){
    result <- broom::tidy(model, conf.int = TRUE, conf.level = 0.95)
    result$model <- model_name
    result <- result[, c("model", "term", "estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high")]
    return(result)
}

results_list <- list(
    "total_deg" = model_total, "str_deg" = model_str, 
    "rel_deg" = model_rel, "cog_deg" = model_cog,
    "total_bet" = model_total_bet, "str_bet" = model_str_bet, 
    "rel_bet" = model_rel_bet, "cog_bet" = model_cog_bet
)

all_coefs <- dplyr::bind_rows(lapply(names(results_list), function(n){
    extract_coef(results_list[[n]], n)
}))

write.csv(all_coefs, file.path(output_dir, "回归系数汇总_整合版.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# 8.4 回归系数可视化
p_coef <- ggplot(all_coefs %>% dplyr::filter(term != "(Intercept)"), 
                 aes(x = term, y = estimate, fill = model)) +
    geom_bar(stat = "identity", position = "dodge") +
    geom_errorbar(aes(ymin = estimate - 1.96*std.error, 
                      ymax = estimate + 1.96*std.error),
                  position = position_dodge(0.9), width = 0.2) +
    facet_wrap(~model, scales = "free_y", ncol = 2) +
    coord_flip() +
    theme_minimal() +
    labs(title = "三维度回归系数", x = "自变量", y = "估计系数") +
    theme(legend.position = "none", text = element_text(family = "serif"))

ggsave(file.path(output_dir, "三维度回归系数图_整合版.png"), p_coef, 
       width = 12, height = 10, dpi = 300)

# 8.5 Stargazer表格输出（源自regression）
if(require("stargazer", quietly = TRUE)){
    stargazer(
        model_str, model_rel, model_cog, model_total,
        title = "三维度回归分析结果",
        dep.var.labels = c("结构维度", "关系维度", "认知维度", "总体社会资本"),
        covariate.labels = c("关系维度", "认知维度", "结构维度", "节点类型MA", "节点类型MO"),
        out = file.path(output_dir, "三维度回归结果表_整合版.html"),
        type = "html",
        digits = 3,
        star.cutoffs = c(0.05, 0.01, 0.001),
        notes = "* p<0.05; ** p<0.01; *** p<0.001"
    )
    cat("✓ Stargazer表格已保存\n")
}

# ============================================
# 9. 稳健性检验（源自v12.7 + regression）
# ============================================
cat("\n=== 稳健性检验 ===\n")

# 9.1 异方差稳健标准误（源自regression）
model_total_robust <- coeftest(model_total, vcov = vcovHC(model_total, type = "HC1"))
cat("\n模型1稳健标准误:\n")
print(model_total_robust)

# 9.1b 共线性诊断（VIF）（新增）
cat("\n--- 共线性诊断 (VIF) ---\n")
vif_m2 <- car::vif(model_str)   # 模型2：结构 ~ 关系+认知
vif_m3 <- car::vif(model_rel)   # 模型3：关系 ~ 结构+认知
vif_m4 <- car::vif(model_cog)   # 模型4：认知 ~ 结构+关系
cat("模型2(STR~REL+COG) VIF:\n"); print(vif_m2)
cat("模型3(REL~STR+COG) VIF:\n"); print(vif_m3)
cat("模型4(COG~STR+REL) VIF:\n"); print(vif_m4)
vif_df <- data.frame(
    model = c(rep("STR~REL+COG", length(vif_m2)),
              rep("REL~STR+COG", length(vif_m3)),
              rep("COG~STR+REL", length(vif_m4))),
    term = c(names(vif_m2), names(vif_m3), names(vif_m4)),
    vif  = c(unname(vif_m2), unname(vif_m3), unname(vif_m4)),
    stringsAsFactors = FALSE
)
write.csv(vif_df, file.path(output_dir, "共线性诊断VIF_整合版.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("✓ VIF诊断已保存\n")

# 9.2 剔除澄观（源自regression）
no_cg <- centrality_df %>% dplyr::filter(id != "MO00")
model_total_no_cg <- lm(total_deg ~ STR_deg + REL_deg + COG_deg + type_code, data = no_cg)
cat("\n模型1 (剔除澄观):\n")
print(summary(model_total_no_cg))

# 9.3 分组回归（按身份类型，源自regression）
# 注：仅对样本量≥10 的类型组运行；EM(9) 因样本不足未纳入，结果表须标注该缺位。
cat("\n--- 分组回归 ---\n")
for(t in unique(centrality_df$type_code)){
    subset_data <- centrality_df %>% dplyr::filter(type_code == t)
    if(nrow(subset_data) >= 10){
        model_sub <- lm(total_deg ~ STR_deg + REL_deg + COG_deg, data = subset_data)
        cat(sprintf("\n%s类型节点回归 (n=%d):\n", t, nrow(subset_data)))
        print(summary(model_sub)$coefficients)
    } else {
        cat(sprintf("  %s类型节点 (n=%d) 样本量<10，未纳入分组回归\n", t, nrow(subset_data)))
    }
}

# 9.4 ANOVA（源自v12.7）
cat("\n--- ANOVA方差分析 ---\n")
anova_str <- aov(STR_deg ~ type_code, data = centrality_df)
anova_rel <- aov(REL_deg ~ type_code, data = centrality_df)
anova_cog <- aov(COG_deg ~ type_code, data = centrality_df)
cat("\n结构维度 ANOVA:\n"); print(summary(anova_str))
cat("\n关系维度 ANOVA:\n"); print(summary(anova_rel))
cat("\n认知维度 ANOVA:\n"); print(summary(anova_cog))

# 9.5 Tukey HSD（源自v12.7）
cat("\n--- Tukey HSD ---\n")
tukey_str <- TukeyHSD(anova_str)
tukey_rel <- TukeyHSD(anova_rel)
tukey_cog <- TukeyHSD(anova_cog)

# 9.6 Kruskal-Wallis（源自v12.7）
cat("\n--- Kruskal-Wallis ---\n")
kw_str <- kruskal.test(STR_deg ~ type_code, data = centrality_df)
kw_rel <- kruskal.test(REL_deg ~ type_code, data = centrality_df)
kw_cog <- kruskal.test(COG_deg ~ type_code, data = centrality_df)
cat(sprintf("结构维度: χ²=%.3f, df=%d, p=%.4f\n", kw_str$statistic, kw_str$parameter, kw_str$p.value))
cat(sprintf("关系维度: χ²=%.3f, df=%d, p=%.4f\n", kw_rel$statistic, kw_rel$parameter, kw_rel$p.value))
cat(sprintf("认知维度: χ²=%.3f, df=%d, p=%.4f\n", kw_cog$statistic, kw_cog$parameter, kw_cog$p.value))

# 9.7 回归诊断图（源自v12.7）
cat("\n=== 回归诊断图 ===\n")

diagnostic_plots <- function(model, model_name, filename) {
    model_data <- broom::augment(model)

    p1 <- ggplot(model_data, aes(x = .fitted, y = .resid)) +
        geom_point(alpha = 0.6, color = "#4472C4") +
        geom_hline(yintercept = 0, linetype = "dashed", color = "#C00000") +
        geom_smooth(method = "loess", color = "#70AD47", se = FALSE) +
        theme_minimal() +
        labs(title = paste0(model_name, "：残差 vs 拟合值"),
             x = "拟合值", y = "残差")

    p2 <- ggplot(model_data, aes(sample = .std.resid)) +
        stat_qq(color = "#4472C4", alpha = 0.6) +
        stat_qq_line(color = "#C00000", linewidth = 1) +
        theme_minimal() +
        labs(title = paste0(model_name, "：Q-Q图（正态性检验）"),
             x = "理论分位数", y = "标准化残差")

    p3 <- ggplot(model_data, aes(x = .resid)) +
        geom_histogram(fill = "#4472C4", color = "white", bins = 15, alpha = 0.7) +
        geom_density(color = "#C00000", linewidth = 1) +
        theme_minimal() +
        labs(title = paste0(model_name, "：残差分布"),
             x = "残差", y = "频数")

    p4 <- ggplot(model_data, aes(x = .hat, y = .std.resid)) +
        geom_point(aes(size = .cooksd), alpha = 0.6, color = "#4472C4") +
        geom_hline(yintercept = c(-2, 2), linetype = "dashed", color = "#C00000") +
        geom_vline(xintercept = 2 * mean(model_data$.hat), linetype = "dashed", color = "#70AD47") +
        theme_minimal() +
        labs(title = paste0(model_name, "：杠杆值 vs 标准化残差"),
             x = "杠杆值", y = "标准化残差", size = "Cook距离")

    combined_plot <- grid.arrange(p1, p2, p3, p4, ncol = 2, 
                                  top = grid::textGrob(paste0(model_name, " 回归诊断图"), 
                                                gp = grid::gpar(fontsize = 16, fontface = "bold")))

    ggsave(filename, plot = combined_plot, width = 12, height = 10, dpi = 300)
    cat(sprintf("✓ %s 诊断图已保存\n", model_name))
}

diagnostic_plots(model_str, "模型2: 结构度数", 
                 file.path(output_dir, "模型2_回归诊断图_整合版.png"))
diagnostic_plots(model_rel, "模型3: 关系度数", 
                 file.path(output_dir, "模型3_回归诊断图_整合版.png"))
diagnostic_plots(model_cog, "模型4: 认知度数", 
                 file.path(output_dir, "模型4_回归诊断图_整合版.png"))


# ============================================
# 10. 澄观专项分析（源自v12.7）
# ============================================
cat("\n=== 澄观专项分析 ===\n")

chengguan <- centrality_df[centrality_df$id == "MO00", ]
if(nrow(chengguan) > 0){
    cat("\n澄观三维度指标：\n")
    cat(sprintf("  结构维度: 度数=%.0f, 中介=%.3f, 特征向量=%.3f\n", 
                chengguan$STR_deg, chengguan$STR_bet, chengguan$STR_ev))
    cat(sprintf("  关系维度: 度数=%.0f, 中介=%.3f, 特征向量=%.3f\n", 
                chengguan$REL_deg, chengguan$REL_bet, chengguan$REL_ev))
    cat(sprintf("  认知维度: 度数=%.0f, 中介=%.3f, 特征向量=%.3f\n", 
                chengguan$COG_deg, chengguan$COG_bet, chengguan$COG_ev))

    # 计算占比
    str_total <- sum(centrality_df$STR_deg, na.rm = TRUE)
    rel_total <- sum(centrality_df$REL_deg, na.rm = TRUE)
    cog_total <- sum(centrality_df$COG_deg, na.rm = TRUE)

    cat("\n澄观各维度占比：\n")
    cat(sprintf("  结构维度: %.1f%%\n", 100 * chengguan$STR_deg / str_total))
    cat(sprintf("  关系维度: %.1f%%\n", 100 * chengguan$REL_deg / rel_total))
    cat(sprintf("  认知维度: %.1f%%\n", 100 * chengguan$COG_deg / cog_total))

    # 排名
    cg_rank_str_deg <- sum(centrality_df$STR_deg > chengguan$STR_deg, na.rm = TRUE) + 1
    cg_rank_rel_deg <- sum(centrality_df$REL_deg > chengguan$REL_deg, na.rm = TRUE) + 1
    cg_rank_cog_deg <- sum(centrality_df$COG_deg > chengguan$COG_deg, na.rm = TRUE) + 1
    cg_rank_total <- sum(centrality_df$total_deg > chengguan$total_deg, na.rm = TRUE) + 1

    cat(sprintf("\n澄观排名 (共%d个节点):\n", nrow(centrality_df)))
    cat(sprintf("  结构维度度数: 第%d名 (值=%.0f)\n", cg_rank_str_deg, chengguan$STR_deg))
    cat(sprintf("  关系维度度数: 第%d名 (值=%.0f)\n", cg_rank_rel_deg, chengguan$REL_deg))
    cat(sprintf("  认知维度度数: 第%d名 (值=%.0f)\n", cg_rank_cog_deg, chengguan$COG_deg))
    cat(sprintf("  总体度数: 第%d名 (值=%.0f)\n", cg_rank_total, chengguan$total_deg))

    all_first <- (cg_rank_str_deg == 1 && cg_rank_rel_deg == 1 && cg_rank_cog_deg == 1)
    if(all_first){
        cat("\n✓✓✓ 澄观在所有维度均排第1名！✓✓✓\n")
    }
}

# ============================================
# 11. 澄观 vs 群体均值 对比雷达图（源自v12.7）
# ============================================
cat("\n=== 澄观 vs 群体均值 对比雷达图 ===\n")

if(nrow(chengguan) > 0) {
    # 计算各群体均值
    mean_all <- centrality_df %>%
        dplyr::summarise(
            STR_deg = mean(STR_deg, na.rm = TRUE),
            REL_deg = mean(REL_deg, na.rm = TRUE),
            COG_deg = mean(COG_deg, na.rm = TRUE)
        )

    mean_em <- centrality_df %>%
        dplyr::filter(type_code == "EM") %>%
        dplyr::summarise(
            STR_deg = mean(STR_deg, na.rm = TRUE),
            REL_deg = mean(REL_deg, na.rm = TRUE),
            COG_deg = mean(COG_deg, na.rm = TRUE)
        )

    mean_ma <- centrality_df %>%
        dplyr::filter(type_code == "MA") %>%
        dplyr::summarise(
            STR_deg = mean(STR_deg, na.rm = TRUE),
            REL_deg = mean(REL_deg, na.rm = TRUE),
            COG_deg = mean(COG_deg, na.rm = TRUE)
        )

    mean_mo_no_cg <- centrality_df %>%
        dplyr::filter(type_code == "MO" & id != "MO00") %>%
        dplyr::summarise(
            STR_deg = mean(STR_deg, na.rm = TRUE),
            REL_deg = mean(REL_deg, na.rm = TRUE),
            COG_deg = mean(COG_deg, na.rm = TRUE)
        )

    # 绘制对比雷达图函数
    draw_comparison_radar <- function(cg_values, group_values, group_name, filename, 
                                      labels = c("结构维度", "关系维度", "认知维度"),
                                      colors = c("#C00000", "#4472C4")) {
        n <- length(labels)
        max_val <- max(c(cg_values, group_values), na.rm = TRUE)
        if(is.infinite(max_val) || is.na(max_val) || max_val <= 0) max_val <- 1

        angles <- seq(0, 2*pi, length.out = n + 1)[1:n]

        cg_data <- data.frame(
            dimension = labels,
            value = cg_values,
            normalized = cg_values / max_val,
            angle = angles,
            x = (cg_values / max_val) * cos(angles),
            y = (cg_values / max_val) * sin(angles),
            group = "澄观"
        )

        group_data <- data.frame(
            dimension = labels,
            value = group_values,
            normalized = group_values / max_val,
            angle = angles,
            x = (group_values / max_val) * cos(angles),
            y = (group_values / max_val) * sin(angles),
            group = group_name
        )

        cg_closed <- rbind(cg_data, cg_data[1,])
        group_closed <- rbind(group_data, group_data[1,])

        label_radius <- 1.2
        label_data <- data.frame(
            dimension = labels,
            x = label_radius * cos(angles),
            y = label_radius * sin(angles)
        )

        p <- ggplot() +
            annotate("path", x = cos(seq(0, 2*pi, length.out = 100)), 
                     y = sin(seq(0, 2*pi, length.out = 100)), 
                     color = "grey80", linetype = "dashed", linewidth = 0.5) +
            annotate("path", x = 0.5*cos(seq(0, 2*pi, length.out = 100)), 
                     y = 0.5*sin(seq(0, 2*pi, length.out = 100)), 
                     color = "grey80", linetype = "dashed", linewidth = 0.5) +
            geom_segment(data = cg_data, aes(x = 0, y = 0, xend = cos(angle), yend = sin(angle)),
                         color = "grey80", linetype = "dotted", linewidth = 0.5) +
            geom_polygon(data = group_closed, aes(x = x, y = y), 
                         fill = adjustcolor(colors[2], alpha.f = 0.15), 
                         color = colors[2], linewidth = 1.2, linetype = "dashed") +
            geom_polygon(data = cg_closed, aes(x = x, y = y), 
                         fill = adjustcolor(colors[1], alpha.f = 0.25), 
                         color = colors[1], linewidth = 1.5) +
            geom_point(data = group_data, aes(x = x, y = y), 
                       color = colors[2], size = 4, shape = 17) +
            geom_point(data = cg_data, aes(x = x, y = y), 
                       color = colors[1], size = 5, shape = 16) +
            geom_text(data = label_data, aes(x = x, y = y, label = dimension),
                      size = 4.5, fontface = "bold", color = "black") +
            geom_text(data = cg_data, aes(x = x, y = y, 
                      label = sprintf("%.0f", value)),
                      vjust = -1.2, hjust = 0.5, size = 3, color = colors[1], fontface = "bold") +
            geom_text(data = group_data, aes(x = x, y = y, 
                      label = sprintf("%.1f", value)),
                      vjust = 1.5, hjust = 0.5, size = 2.8, color = colors[2]) +
            coord_fixed(xlim = c(-1.4, 1.4), ylim = c(-1.4, 1.4)) +
            theme_minimal() +
            labs(title = paste0("澄观 vs ", group_name, " 三维度对比")) +
            theme(axis.title = element_blank(),
                  axis.text = element_blank(),
                  axis.ticks = element_blank(),
                  panel.grid = element_blank(),
                  plot.title = element_text(hjust = 0.5, face = "bold", size = 14)) +
            annotate("point", x = -1.2, y = 1.2, color = colors[1], size = 4, shape = 16) +
            annotate("text", x = -1.05, y = 1.2, label = "澄观", hjust = 0, size = 3.5, fontface = "bold") +
            annotate("point", x = -1.2, y = 1.1, color = colors[2], size = 3, shape = 17) +
            annotate("text", x = -1.05, y = 1.1, label = group_name, hjust = 0, size = 3.5)

        ggsave(filename, p, width = 8, height = 8, dpi = 300)
        cat(sprintf("✓ 对比雷达图已保存: %s\n", filename))
    }

    # 生成4组对比雷达图
    draw_comparison_radar(
        cg_values = c(chengguan$STR_deg, chengguan$REL_deg, chengguan$COG_deg),
        group_values = c(mean_all$STR_deg, mean_all$REL_deg, mean_all$COG_deg),
        group_name = "全体均值",
        filename = file.path(output_dir, "澄观vs全体均值_雷达图_整合版.png")
    )

    draw_comparison_radar(
        cg_values = c(chengguan$STR_deg, chengguan$REL_deg, chengguan$COG_deg),
        group_values = c(mean_em$STR_deg, mean_em$REL_deg, mean_em$COG_deg),
        group_name = "皇帝均值",
        filename = file.path(output_dir, "澄观vs皇帝均值_雷达图_整合版.png"),
        colors = c("#C00000", "#FFD700")
    )

    draw_comparison_radar(
        cg_values = c(chengguan$STR_deg, chengguan$REL_deg, chengguan$COG_deg),
        group_values = c(mean_ma$STR_deg, mean_ma$REL_deg, mean_ma$COG_deg),
        group_name = "官员均值",
        filename = file.path(output_dir, "澄观vs官员均值_雷达图_整合版.png"),
        colors = c("#C00000", "#4472C4")
    )

    draw_comparison_radar(
        cg_values = c(chengguan$STR_deg, chengguan$REL_deg, chengguan$COG_deg),
        group_values = c(mean_mo_no_cg$STR_deg, mean_mo_no_cg$REL_deg, mean_mo_no_cg$COG_deg),
        group_name = "僧人均值(不含澄观)",
        filename = file.path(output_dir, "澄观vs僧人均值_雷达图_整合版.png"),
        colors = c("#C00000", "#70AD47")
    )

    # 倍数对比表
    multiplier_table <- data.frame(
        维度 = c("结构维度", "关系维度", "认知维度"),
        澄观 = c(chengguan$STR_deg, chengguan$REL_deg, chengguan$COG_deg),
        全体均值 = c(mean_all$STR_deg, mean_all$REL_deg, mean_all$COG_deg),
        倍数_全体 = c(chengguan$STR_deg/mean_all$STR_deg, chengguan$REL_deg/mean_all$REL_deg, chengguan$COG_deg/mean_all$COG_deg),
        皇帝均值 = c(mean_em$STR_deg, mean_em$REL_deg, mean_em$COG_deg),
        倍数_皇帝 = c(chengguan$STR_deg/mean_em$STR_deg, chengguan$REL_deg/mean_em$REL_deg, chengguan$COG_deg/mean_em$COG_deg),
        官员均值 = c(mean_ma$STR_deg, mean_ma$REL_deg, mean_ma$COG_deg),
        倍数_官员 = c(chengguan$STR_deg/mean_ma$STR_deg, chengguan$REL_deg/mean_ma$REL_deg, chengguan$COG_deg/mean_ma$COG_deg),
        僧人均值_不含 = c(mean_mo_no_cg$STR_deg, mean_mo_no_cg$REL_deg, mean_mo_no_cg$COG_deg),
        倍数_僧人 = c(chengguan$STR_deg/mean_mo_no_cg$STR_deg, chengguan$REL_deg/mean_mo_no_cg$REL_deg, chengguan$COG_deg/mean_mo_no_cg$COG_deg)
    )

    print(multiplier_table)
    write.csv(multiplier_table, file.path(output_dir, "澄观倍数对比表_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")
}


# ============================================
# ============================================
# 14. 保存所有结果
# ============================================
cat("\n=== 保存所有结果 ===\n")

# 14.1 保存回归系数汇总
if(exists("all_coefs")){
    write.csv(all_coefs, file.path(output_dir, "回归系数汇总_完整版_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")
}

# 14.2 保存ANOVA结果
if(exists("anova_str")){
    anova_results <- data.frame(
        dimension = c("结构维度", "关系维度", "认知维度"),
        F_value = c(
            summary(anova_str)[[1]]["type_code","F value"], 
            summary(anova_rel)[[1]]["type_code","F value"], 
            summary(anova_cog)[[1]]["type_code","F value"]
        ),
        p_value = c(
            summary(anova_str)[[1]]["type_code","Pr(>F)"], 
            summary(anova_rel)[[1]]["type_code","Pr(>F)"], 
            summary(anova_cog)[[1]]["type_code","Pr(>F)"]
        ),
        stringsAsFactors = FALSE
    )
    write.csv(anova_results, file.path(output_dir, "ANOVA结果_整合版.csv"), 
              row.names = FALSE, fileEncoding = "UTF-8")
}

# 14.3 保存完整数据
centrality_df <- centrality_df %>% 
    dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~round(.x, 6)))
write.csv(centrality_df, file.path(output_dir, "三维度中心性完整数据_整合版.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# 14.4 生成文本报告
sink(file.path(output_dir, "分析完整结果报告_整合版.txt"))
cat("=====================================================\n")
cat("澄观社会资本网络完整分析结果报告（整合版）\n")
cat("=====================================================\n\n")

cat("【数据来源】\n")
cat(sprintf("  结构边(STR): %d\n", nrow(str_edges)))
cat(sprintf("  关系边(REL): %d\n", nrow(rel_edges)))
cat(sprintf("  认知边(COG): %d\n", nrow(cog_edges)))
cat(sprintf("  节点数: %d\n", nrow(node_attrs)))

cat("\n【网络构建】\n")
cat(sprintf("  结构网络: %d 节点, %d 边\n", igraph::vcount(net_str), igraph::ecount(net_str)))
cat(sprintf("  关系网络: %d 节点, %d 边\n", igraph::vcount(net_rel), igraph::ecount(net_rel)))
cat(sprintf("  认知网络: %d 节点, %d 边\n", igraph::vcount(net_cog), igraph::ecount(net_cog)))

cat("\n【澄观排名】\n")
if(nrow(chengguan) > 0){
    cat(sprintf("  结构维度度数: 第%d名\n", cg_rank_str_deg))
    cat(sprintf("  关系维度度数: 第%d名\n", cg_rank_rel_deg))
    cat(sprintf("  认知维度度数: 第%d名\n", cg_rank_cog_deg))
    cat(sprintf("  总体度数: 第%d名\n", cg_rank_total))
}

cat("\n【回归模型】\n")
for(n in names(results_list)){
    cat(sprintf("\n--- %s ---\n", n))
    print(summary(results_list[[n]]))
}

cat("\n\n【稳健性检验】\n")
cat("模型1稳健标准误:\n")
print(model_total_robust)

cat("\n\n【输出文件列表】\n")
output_files <- list.files(output_dir, pattern = "整合版", full.names = FALSE)
for(f in output_files){
    cat(sprintf("  - %s\n", f))
}

sink()

# ============================================
# 15. 完成
# ============================================
cat("\n=====================================================\n")
cat("全部分析完成！\n")
cat("=====================================================\n")
cat("\n输出目录:", output_dir, "\n")
cat("\n整合版输出文件列表:\n")
output_files <- list.files(output_dir, pattern = "整合版", full.names = FALSE)
for(f in sort(output_files)){
    cat(sprintf("  - %s\n", f))
}

cat("\n\n功能模块总结:\n")
cat("  [✓] 模块A: 三维度边表构建\n")
cat("  [✓] 模块B: 网络构建与中心性计算\n")
cat("  [✓] 模块C: 三维度可视化（散点图/箱线图/热力图/雷达图）\n")
cat("  [✓] 模块D: 回归分析（基础回归+BESM+系数可视化）\n")
cat("  [✓] 模块E: 稳健性检验（稳健标准误/剔除澄观/分组回归/ANOVA/Tukey/Kruskal/诊断图）\n")
cat("\n整合来源: v11.7 + v12.7 + regression + dyn_v7 + ergm_v16\n")
cat("=====================================================\n")
