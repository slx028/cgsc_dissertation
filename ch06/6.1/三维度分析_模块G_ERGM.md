source("D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E.R", echo = TRUE)
> # ============================================================
> # 澄观社会资本网络完整分析R代码 (整合版 v1.0)
> # 整合来源：v11.7 + v12.7 + regression + dyn_v7 + ergm_v1 .... [TRUNCATED] 

> set.seed(123)   # 固定随机种子，保证结果可复现

> packages <- c(
+     # 基础数据处理
+     "dplyr", "tidyr", "readr", "stringr", "readxl",
+     # 网络分析
+     "igraph",
+     # 统计模型
+     "broom", "car",  .... [TRUNCATED] 

> for(pkg in packages){
+     if(!require(pkg, character.only = TRUE, quietly = TRUE)){
+         install.packages(pkg, dependencies = TRUE)
+         .... [TRUNCATED] 
载入程序包：‘car’

The following object is masked from ‘package:dplyr’:

    recode

载入程序包：‘zoo’

The following objects are masked from ‘package:base’:

    as.Date, as.Date.numeric

载入程序包：‘MASS’

The following object is masked from ‘package:dplyr’:

    select

载入程序包：‘psych’

The following object is masked from ‘package:car’:

    logit

The following objects are masked from ‘package:ggplot2’:

    %+%, alpha

corrplot 0.95 loaded

载入程序包：‘gridExtra’

The following object is masked from ‘package:dplyr’:

    combine

载入程序包：‘scales’

The following objects are masked from ‘package:psych’:

    alpha, rescale

The following object is masked from ‘package:readr’:

    col_factor

载入程序包：‘kableExtra’

The following object is masked from ‘package:dplyr’:

    group_rows

Please cite as: 

 Hlavac, Marek (2022). stargazer: Well-Formatted Regression and Summary Statistics Tables. R package version 5.2.3. https://CRAN.R-project.org/package=stargazer > cat("dplyr版本:", as.character(packageVersion("dplyr")), "\n")
dplyr版本: 1.2.1 

> # ============================================
> # 1. 路径配置
> # ============================================
> data_dir <- "D:/cgsc_dissertation/_cod ..." ... [TRUNCATED] 

> output_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E"

> if(!dir.exists(output_dir)){
+     dir.create(output_dir, recursive = TRUE)
+     cat("创建输出目录:", output_dir, "\n")
+ }

> setwd(data_dir)

> cat("工作目录设置为:", getwd(), "\n")
工作目录设置为: D:/cgsc_dissertation/_code chapter/ch06 

> # ============================================
> # 2. 安全读取函数（源自regression + dyn_v7）
> # ============================================
> 
> # 2.1 CSV安 .... [TRUNCATED] 

> # ============================================
> # 补充模块：边表构建与数据源生成（源自v11.7 + regression）
> # 功能：当v11.7预生成边表不存在时，从原始数据构建三维度边表
> # =================== .... [TRUNCATED] 

=====================================================

> cat("=== 补充模块：边表构建与数据源生成 ===\n")
=== 补充模块：边表构建与数据源生成 ===

> cat("=====================================================\n")
=====================================================

> # A.1 维度归属规则定义（源自v11.7）
> get_dim_for_rel <- function(rel_type){
+     # 结构维度：仅最核心的政治制度
+     if (rel_type %in% c("政令系统", "官职系统", "君臣政令", "国师", "赐紫衣 ..." ... [TRUNCATED] 

> # A.2 边去重函数（源自v11.7）
> add_edge_directed <- function(edge_list, source, target){
+     key <- paste(source, target, sep = "->")  # 不排序，保留方向
+     if .... [TRUNCATED] 

> add_edge_undirected <- function(edge_list, source, target){
+     key <- paste(sort(c(source, target)), collapse = "_")
+     if(!key %in% names(edg .... [TRUNCATED] 

> # A.3 从原始数据构建三维度边表（源自v11.7）
> build_dimension_edges <- function(all_edges_df, nodes_df){
+     cat("\n=== 从原始数据构建三维度边表 ===\n")
+ 
+     if(is.null(a .... [TRUNCATED] 

> # A.4 从总边表分离三维度（源自regression）
> separate_dimensions <- function(all_edges_df){
+     cat("\n=== 从总边表分离三维度 ===\n")
+ 
+     if(is.null(all_edges_df)) .... [TRUNCATED] 

> # A.5 从总边表分离各期（源自regression）
> separate_periods <- function(all_edges_df){
+     cat("\n=== 从总边表分离各期边表 ===\n")
+ 
+     if(is.null(all_edges_df)){
+ .... [TRUNCATED] 

> # A.6 自动数据源检测与构建（新增整合功能）
> auto_build_data <- function(){
+     cat("\n=== 自动数据源检测与构建 ===\n")
+ 
+     # 优先级1：从 三维度边表_多维度归属.xlsx 第1张子表(edges_total_m .... [TRUNCATED] 

> # ============================================
> # 3. 数据读取
> # ============================================
> cat("\n=== 数据读取 ===\n")

=== 数据读取 ===

> # 3.1 自动检测并构建数据源
> nodes <- safe_read_csv("nodes_total.csv")

> # 使用自动构建函数获取三维度边表
> auto_build_success <- auto_build_data()

=== 自动数据源检测与构建 ===
✓ 找到三维度边表xlsx，读取第1张子表(edges_total_multi_dim)分离三维度...
  总边表：746 行，唯一有向对 550（差额 196 为多维度归属的重复行，正常）

=== 从总边表分离三维度 ===
总边表列名: source target label_s label_t relationship_type relationship_dir period STR REL COG Primary_Dim Secondary_Dim Dim_Count 
  使用维度列分离: STR REL COG 
  分离结果：结构455, 关系363, 认知395
✓ 从xlsx第1张子表分离三维度成功

> if(!auto_build_success){
+     stop("数据读取失败：无法找到或构建三维度边表")
+ }

> # 3.3 数据检查
> cat("\n数据读取结果:\n")

数据读取结果:

> cat(sprintf("  结构边(STR): %d\n", ifelse(is.null(str_edges), 0, nrow(str_edges))))
  结构边(STR): 455

> cat(sprintf("  关系边(REL): %d\n", ifelse(is.null(rel_edges), 0, nrow(rel_edges))))
  关系边(REL): 363

> cat(sprintf("  认知边(COG): %d\n", ifelse(is.null(cog_edges), 0, nrow(cog_edges))))
  认知边(COG): 395

> cat(sprintf("  节点属性: %d\n", ifelse(is.null(nodes), 0, nrow(nodes))))
  节点属性: 85

> if(is.null(str_edges) || is.null(nodes)){
+     stop("数据读取失败：请确认数据文件存在")
+ }

> # ============================================
> # 4. 节点属性处理（动态兼容，源自regression + v12.7）
> # ============================================
> cat("\n== ..." ... [TRUNCATED] 

=== 节点属性处理 ===

> # 统一id类型
> nodes$id <- as.character(nodes$id)

> # 动态查找列名
> find_col <- function(pattern, names_vec){
+     match <- grep(pattern, names_vec, ignore.case = TRUE, value = TRUE)
+     if(length(match .... [TRUNCATED] 

> id_col <- find_col("^id$|^ID$|^节点ID$|^node_id$", names(nodes))

> label_col <- find_col("label|Label|姓名|名称|name", names(nodes))

> type_col <- find_col("身份|type|Type|角色|role|category", names(nodes))

> birth_col <- find_col("birth|出生|生年|birth_year", names(nodes))

> death_col <- find_col("death|卒年|卒|death_year|圆寂", names(nodes))

> sect_col <- find_col("sect|宗派|宗|派系|lineage", names(nodes))

> origin_col <- find_col("origin|籍贯|出身|place|地域|location", names(nodes))

> cat("\n列名映射:\n")

列名映射:

> cat("  id:", id_col, "\n")
  id: id 

> cat("  label:", label_col, "\n")
  label: Label 

> cat("  type:", type_col, "\n")
  type: 身份 

> # 构建节点属性表
> node_attrs <- nodes

> if(!is.null(id_col)) names(node_attrs)[names(node_attrs) == id_col] <- "id"

> if(!is.null(label_col)) names(node_attrs)[names(node_attrs) == label_col] <- "Label"

> if(!is.null(type_col)) names(node_attrs)[names(node_attrs) == type_col] <- "type"

> if(!is.null(birth_col)) names(node_attrs)[names(node_attrs) == birth_col] <- "birth_year"

> if(!is.null(death_col)) names(node_attrs)[names(node_attrs) == death_col] <- "death_year"

> if(!is.null(sect_col)) names(node_attrs)[names(node_attrs) == sect_col] <- "sect"

> if(!is.null(origin_col)) names(node_attrs)[names(node_attrs) == origin_col] <- "place_of_origin"

> # 选择必要列
> select_cols <- c("id", "Label", "type", "birth_year", "death_year", "sect", "place_of_origin")

> existing_cols <- select_cols[select_cols %in% names(node_attrs)]

> node_attrs <- node_attrs[, existing_cols, drop = FALSE]

> # 创建type_code
> if("type" %in% names(node_attrs)){
+     node_attrs$type_code <- ifelse(
+         node_attrs$type == "皇帝", "EM",
+         ifelse(n .... [TRUNCATED] 

> node_attrs$is_chengguan <- ifelse(node_attrs$id == "MO00", 1, 0)

> cat("\n节点属性表列名:", names(node_attrs), "\n")

节点属性表列名: id Label type birth_year death_year sect place_of_origin type_code is_chengguan 

> cat("身份分布:\n")
身份分布:

> print(table(node_attrs$type_code, useNA = "ifany"))

EM MA MO 
 9 30 46 

> # ============================================
> # 5. 构建三维度网络（源自v12.7）
> # ============================================
> cat("\n=== 构建三维度网络 ===\n")

=== 构建三维度网络 ===

> all_node_ids <- node_attrs$id

> build_network <- function(edges_df, all_nodes){
+     if(!is.null(edges_df) && nrow(edges_df) > 0){
+         net_nodes <- unique(c(edges_df$source, .... [TRUNCATED] 

> net_str <- build_network(str_edges, all_node_ids)

> net_rel <- build_network(rel_edges, all_node_ids)

> net_cog <- build_network(cog_edges, all_node_ids)

> cat(sprintf("\n网络构建完成:\n"))

网络构建完成:

> cat(sprintf("  结构网络: %d 节点, %d 边\n", igraph::vcount(net_str), igraph::ecount(net_str)))
  结构网络: 85 节点, 455 边

> cat(sprintf("  关系网络: %d 节点, %d 边\n", igraph::vcount(net_rel), igraph::ecount(net_rel)))
  关系网络: 85 节点, 363 边

> cat(sprintf("  认知网络: %d 节点, %d 边\n", igraph::vcount(net_cog), igraph::ecount(net_cog)))
  认知网络: 85 节点, 395 边

> # ============================================
> # 6. 计算节点三维度中心性指标（源自v12.7）
> # ============================================
> cat("\n=== 计算中心性指标 == ..." ... [TRUNCATED] 

=== 计算中心性指标 ===

> calc_dim_centrality <- function(g, prefix){
+     if(is.null(g) || igraph::vcount(g) == 0){
+         return(data.frame(id = character(), stringsAsF .... [TRUNCATED] 

> str_cent <- calc_dim_centrality(net_str, "STR")

> rel_cent <- calc_dim_centrality(net_rel, "REL")

> cog_cent <- calc_dim_centrality(net_cog, "COG")

> # 合并三维度中心性
> all_nodes_ids <- unique(c(str_cent$id, rel_cent$id, cog_cent$id))

> centrality_df <- data.frame(id = all_nodes_ids, stringsAsFactors = FALSE)

> centrality_df <- centrality_df %>%
+     dplyr::left_join(str_cent, by = "id") %>%
+     dplyr::left_join(rel_cent, by = "id") %>%
+     dplyr::left .... [TRUNCATED] 

> centrality_df[is.na(centrality_df)] <- 0

> # 合并节点属性
> centrality_df <- centrality_df %>%
+     dplyr::left_join(node_attrs, by = "id")

> # 计算总体指标
> centrality_df$total_deg <- centrality_df$STR_deg + centrality_df$REL_deg + centrality_df$COG_deg

> centrality_df$total_bet <- centrality_df$STR_bet + centrality_df$REL_bet + centrality_df$COG_bet

> centrality_df$total_ev <- centrality_df$STR_ev + centrality_df$REL_ev + centrality_df$COG_ev

> cat(sprintf("\n中心性计算完成，共 %d 个节点\n", nrow(centrality_df)))

中心性计算完成，共 85 个节点

> # 保存中心性数据
> write.csv(centrality_df, file.path(output_dir, "三维度中心性完整数据_整合版.csv"), 
+           row.names = FALSE, fileEncoding = "UTF-8")

> # ============================================
> # 7. 三维度可视化（源自v12.7）
> # ============================================
> cat("\n=== 生成三维度可视化 ===\n")

=== 生成三维度可视化 ===

> # 7.1 三维度散点图
> p_scatter <- centrality_df %>%
+     ggplot(aes(x = REL_deg, y = COG_deg, color = type_code)) +
+     geom_point(size = 3, alpha = 0. .... [TRUNCATED] 

> ggsave(file.path(output_dir, "三维度散点图_整合版.png"), p_scatter, 
+        width = 10, height = 8, dpi = 300)

> cat("✓ 三维度散点图已保存\n")
✓ 三维度散点图已保存

> # 7.2 三维度箱线图
> box_data <- centrality_df %>%
+     dplyr::select(id, STR_deg, REL_deg, COG_deg) %>%
+     tidyr::pivot_longer(cols = c(STR_deg, REL_ .... [TRUNCATED] 

> p_box <- ggplot(box_data, aes(x = dimension, y = degree, fill = dimension)) +
+     geom_boxplot() +
+     geom_point(data = box_data %>% dplyr::fil .... [TRUNCATED] 

> ggsave(file.path(output_dir, "三维度箱线图_整合版.png"), p_box, 
+        width = 10, height = 6, dpi = 300)

> cat("✓ 三维度箱线图已保存\n")
✓ 三维度箱线图已保存

> # 7.3 身份类型三维度箱线图（源自v12.7）
> box_type_data <- centrality_df %>%
+     dplyr::select(id, STR_deg, REL_deg, COG_deg, type_code) %>%
+     dplyr::mutate .... [TRUNCATED] 

> p_type_box <- ggplot(box_type_data, aes(x = type_label, y = degree, fill = type_label)) +
+     geom_boxplot() + 
+     facet_wrap(~dimension, scale .... [TRUNCATED] 

> ggsave(file.path(output_dir, "身份类型三维度箱线图_整合版.png"), p_type_box, 
+        width = 12, height = 5, dpi = 300)

> cat("✓ 身份类型三维度箱线图已保存\n")
✓ 身份类型三维度箱线图已保存

> # 7.4 三维度相关性热力图（源自v12.7）
> cor_vars <- centrality_df %>%
+     dplyr::select(STR_deg, STR_bet, STR_ev, 
+                   REL_deg, REL_bet, REL_ev .... [TRUNCATED] 

> cor_matrix <- cor(cor_vars, use = "complete.obs")

> write.csv(cor_matrix, file.path(output_dir, "三维度相关性矩阵_整合版.csv"), 
+           fileEncoding = "UTF-8")

> png(file.path(output_dir, "三维度相关性热力图_整合版.png"), 
+     width = 1000, height = 900, res = 150)

> corrplot(cor_matrix, method = "color", type = "upper", 
+          addCoef.col = "black", tl.col = "black", tl.srt = 45,
+          title = "三维度中心性指 ..." ... [TRUNCATED] 

> dev.off()
null device 
          1 

> cat("✓ 三维度相关性热力图已保存\n")
✓ 三维度相关性热力图已保存

> # 7.5 TOP20节点三维度热力图（源自v12.7）
> top20_ids <- centrality_df %>% 
+     dplyr::arrange(dplyr::desc(total_deg)) %>% 
+     dplyr::slice_head(n = 20) %>% .... [TRUNCATED] 

> heatmap_data <- centrality_df %>%
+     dplyr::filter(id %in% top20_ids) %>%
+     dplyr::select(id, STR_deg, REL_deg, COG_deg) %>%
+     dplyr::mut .... [TRUNCATED] 

> heatmap_data$dimension <- factor(heatmap_data$dimension, 
+                                   levels = c("STR_deg", "REL_deg", "COG_deg"),
+         .... [TRUNCATED] 

> p_heatmap <- ggplot(heatmap_data, aes(x = dimension, y = id, fill = degree)) +
+     geom_tile(color = "white", linewidth = 0.5) +
+     scale_fill_ .... [TRUNCATED] 

> ggsave(file.path(output_dir, "三维度TOP20热力图_整合版.png"), p_heatmap, 
+        width = 8, height = 12, dpi = 300)

> cat("✓ TOP20节点热力图已保存\n")
✓ TOP20节点热力图已保存

> # 7.6 澄观三维度雷达图（源自v12.7）
> chengguan <- centrality_df[centrality_df$id == "MO00", ]

> if(nrow(chengguan) > 0) {
+     # 9指标雷达图数据
+     radar_vars <- c("STR_deg", "REL_deg", "COG_deg", 
+                     "STR_bet", "REL_bet", "COG_ ..." ... [TRUNCATED] 
✗ fmsb雷达图失败: 行类无效 
✓ ggplot2雷达图已保存

> # ============================================
> # 8. 回归分析（源自v12.7 + regression）
> # ============================================
> cat("\n=== 回归分析  ..." ... [TRUNCATED] 

=== 回归分析 ===

> # 8.1 基础回归模型（v12.7）
> # ── 注意 ──
> # total_deg 按定义 = STR_deg + REL_deg + COG_deg（见 6.计算中心性处的加总），
> # 故 模型1(total_deg ~ STR+REL+COG) 为"加总恒等式"：R²=1、系数 .... [TRUNCATED] 

> model_str <- lm(STR_deg ~ REL_deg + COG_deg, data = centrality_df)

> model_rel <- lm(REL_deg ~ STR_deg + COG_deg, data = centrality_df)

> model_cog <- lm(COG_deg ~ STR_deg + REL_deg, data = centrality_df)

> model_total_bet <- lm(total_bet ~ STR_bet + REL_bet + COG_bet, data = centrality_df)

> model_str_bet <- lm(STR_bet ~ REL_bet + COG_bet, data = centrality_df)

> model_rel_bet <- lm(REL_bet ~ STR_bet + COG_bet, data = centrality_df)

> model_cog_bet <- lm(COG_bet ~ STR_bet + REL_bet, data = centrality_df)

> cat("\n--- 模型1: 总体度数 = f(结构+关系+认知) ---\n")

--- 模型1: 总体度数 = f(结构+关系+认知) ---

> print(summary(model_total))

Call:
lm(formula = total_deg ~ STR_deg + REL_deg + COG_deg, data = centrality_df)

Residuals:
       Min         1Q     Median         3Q        Max 
-2.284e-13  6.910e-16  1.701e-15  3.262e-15  1.021e-13 

Coefficients:
             Estimate Std. Error   t value Pr(>|t|)    
(Intercept) 4.624e-15  3.749e-15 1.233e+00    0.221    
STR_deg     1.000e+00  1.999e-16 5.002e+15   <2e-16 ***
REL_deg     1.000e+00  9.684e-16 1.033e+15   <2e-16 ***
COG_deg     1.000e+00  9.328e-16 1.072e+15   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 2.829e-14 on 81 degrees of freedom
Multiple R-squared:      1,	Adjusted R-squared:      1 
F-statistic: 1.215e+32 on 3 and 81 DF,  p-value: < 2.2e-16


> cat("\n--- 模型2: 结构维度 = f(关系+认知) ---\n")

--- 模型2: 结构维度 = f(关系+认知) ---

> print(summary(model_str))

Call:
lm(formula = STR_deg ~ REL_deg + COG_deg, data = centrality_df)

Residuals:
    Min      1Q  Median      3Q     Max 
-11.252  -9.374  -2.937   3.435  82.021 

Coefficients:
            Estimate Std. Error t value Pr(>|t|)    
(Intercept)  9.21800    1.80321   5.112 2.05e-06 ***
REL_deg     -0.04444    0.53484  -0.083    0.934    
COG_deg      0.20093    0.51472   0.390    0.697    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 15.62 on 82 degrees of freedom
Multiple R-squared:  0.07077,	Adjusted R-squared:  0.0481 
F-statistic: 3.122 on 2 and 82 DF,  p-value: 0.04933


> cat("\n--- 模型3: 关系维度 = f(结构+认知) ---\n")

--- 模型3: 关系维度 = f(结构+认知) ---

> print(summary(model_rel))

Call:
lm(formula = REL_deg ~ STR_deg + COG_deg, data = centrality_df)

Residuals:
     Min       1Q   Median       3Q      Max 
-18.4217  -1.3993   0.4221   0.7699  11.3347 

Coefficients:
             Estimate Std. Error t value Pr(>|t|)    
(Intercept) -0.317630   0.426092  -0.745    0.458    
STR_deg     -0.001894   0.022800  -0.083    0.934    
COG_deg      0.955345   0.013591  70.295   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 3.226 on 82 degrees of freedom
Multiple R-squared:  0.9848,	Adjusted R-squared:  0.9844 
F-statistic:  2657 on 2 and 82 DF,  p-value: < 2.2e-16


> cat("\n--- 模型4: 认知维度 = f(结构+关系) ---\n")

--- 模型4: 认知维度 = f(结构+关系) ---

> print(summary(model_cog))

Call:
lm(formula = COG_deg ~ STR_deg + REL_deg, data = centrality_df)

Residuals:
     Min       1Q   Median       3Q      Max 
-11.8101  -0.7172  -0.4898   1.4067  19.1239 

Coefficients:
            Estimate Std. Error t value Pr(>|t|)    
(Intercept) 0.400816   0.441637   0.908    0.367    
STR_deg     0.009232   0.023649   0.390    0.697    
REL_deg     1.029655   0.014648  70.295   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 3.349 on 82 degrees of freedom
Multiple R-squared:  0.9848,	Adjusted R-squared:  0.9845 
F-statistic:  2662 on 2 and 82 DF,  p-value: < 2.2e-16


> # ── 注意 ──
> # 模型3/4 的 R²≈0.985 主要源于 REL 与 COG 度数高度相关（同一网络导出，测量冗余），
> # 而非"维度间的因果解释"；解读须结合 9.1b 的 VIF 诊断。
> 
> # 8.2 BESM：三维度对总体网络的回归（源自regression）
 .... [TRUNCATED] 

=== BESM: 三维度对总体社会资本网络的回归 ===

> total_edges <- rbind(str_edges, rel_edges, cog_edges) %>% 
+     dplyr::select(source, target) %>%
+     dplyr::distinct()

> all_node_ids_total <- unique(c(total_edges$source, total_edges$target))

> total_net <- igraph::graph_from_data_frame(total_edges, vertices = all_node_ids_total, directed = TRUE)

> existing_nodes <- intersect(centrality_df$id, igraph::V(total_net)$name)

> if(length(existing_nodes) > 0){
+     sub_net <- igraph::induced_subgraph(total_net, existing_nodes)
+     cent_subset <- centrality_df %>% dplyr::f .... [TRUNCATED] 

总体网络度数 = f(三维度度数 + 节点类型)

Call:
lm(formula = total_net_deg ~ STR_deg + REL_deg + COG_deg + type_code, 
    data = cent_subset)

Residuals:
    Min      1Q  Median      3Q     Max 
-8.8139 -1.6875 -0.2444  1.7525 11.5106 

Coefficients:
            Estimate Std. Error t value Pr(>|t|)    
(Intercept)  9.94623    1.88674   5.272 1.15e-06 ***
STR_deg      0.59002    0.03470  17.002  < 2e-16 ***
REL_deg     -0.03539    0.13353  -0.265 0.791682    
COG_deg      0.48994    0.13075   3.747 0.000339 ***
type_codeMA -7.00366    1.86002  -3.765 0.000318 ***
type_codeMO -9.42606    1.89155  -4.983 3.61e-06 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 3.393 on 79 degrees of freedom
Multiple R-squared:  0.9686,	Adjusted R-squared:  0.9666 
F-statistic: 487.5 on 5 and 79 DF,  p-value: < 2.2e-16


> # 8.3 回归系数汇总（统一提取）
> extract_coef <- function(model, model_name){
+     result <- broom::tidy(model, conf.int = TRUE, conf.level = 0.95)
+     resul .... [TRUNCATED] 

> results_list <- list(
+     "total_deg" = model_total, "str_deg" = model_str, 
+     "rel_deg" = model_rel, "cog_deg" = model_cog,
+     "total_bet" .... [TRUNCATED] 

> all_coefs <- dplyr::bind_rows(lapply(names(results_list), function(n){
+     extract_coef(results_list[[n]], n)
+ }))

> write.csv(all_coefs, file.path(output_dir, "回归系数汇总_整合版.csv"), 
+           row.names = FALSE, fileEncoding = "UTF-8")

> # 8.4 回归系数可视化
> p_coef <- ggplot(all_coefs %>% dplyr::filter(term != "(Intercept)"), 
+                  aes(x = term, y = estimate, fill = model))  .... [TRUNCATED] 

> ggsave(file.path(output_dir, "三维度回归系数图_整合版.png"), p_coef, 
+        width = 12, height = 10, dpi = 300)

> # 8.5 Stargazer表格输出（源自regression）
> if(require("stargazer", quietly = TRUE)){
+     stargazer(
+         model_str, model_rel, model_cog, model_tota .... [TRUNCATED] 

<table style="text-align:center"><caption><strong>三维度回归分析结果</strong></caption>
<tr><td colspan="5" style="border-bottom: 1px solid black"></td></tr><tr><td style="text-align:left"></td><td colspan="4"><em>Dependent variable:</em></td></tr>
<tr><td></td><td colspan="4" style="border-bottom: 1px solid black"></td></tr>
<tr><td style="text-align:left"></td><td>结构维度</td><td>关系维度</td><td>认知维度</td><td>总体社会资本</td></tr>
<tr><td style="text-align:left"></td><td>(1)</td><td>(2)</td><td>(3)</td><td>(4)</td></tr>
<tr><td colspan="5" style="border-bottom: 1px solid black"></td></tr><tr><td style="text-align:left">关系维度</td><td>-0.044</td><td></td><td>1.030<sup>***</sup></td><td>1.000<sup>***</sup></td></tr>
<tr><td style="text-align:left"></td><td>(0.535)</td><td></td><td>(0.015)</td><td>(0.000)</td></tr>
<tr><td style="text-align:left"></td><td></td><td></td><td></td><td></td></tr>
<tr><td style="text-align:left">认知维度</td><td></td><td>-0.002</td><td>0.009</td><td>1.000<sup>***</sup></td></tr>
<tr><td style="text-align:left"></td><td></td><td>(0.023)</td><td>(0.024)</td><td>(0.000)</td></tr>
<tr><td style="text-align:left"></td><td></td><td></td><td></td><td></td></tr>
<tr><td style="text-align:left">结构维度</td><td>0.201</td><td>0.955<sup>***</sup></td><td></td><td>1.000<sup>***</sup></td></tr>
<tr><td style="text-align:left"></td><td>(0.515)</td><td>(0.014)</td><td></td><td>(0.000)</td></tr>
<tr><td style="text-align:left"></td><td></td><td></td><td></td><td></td></tr>
<tr><td style="text-align:left">节点类型MA</td><td>9.218<sup>***</sup></td><td>-0.318</td><td>0.401</td><td>0.000</td></tr>
<tr><td style="text-align:left"></td><td>(1.803)</td><td>(0.426)</td><td>(0.442)</td><td>(0.000)</td></tr>
<tr><td style="text-align:left"></td><td></td><td></td><td></td><td></td></tr>
<tr><td colspan="5" style="border-bottom: 1px solid black"></td></tr><tr><td style="text-align:left">Observations</td><td>85</td><td>85</td><td>85</td><td>85</td></tr>
<tr><td style="text-align:left">R<sup>2</sup></td><td>0.071</td><td>0.985</td><td>0.985</td><td>1.000</td></tr>
<tr><td style="text-align:left">Adjusted R<sup>2</sup></td><td>0.048</td><td>0.984</td><td>0.984</td><td>1.000</td></tr>
<tr><td style="text-align:left">Residual Std. Error</td><td>15.623 (df = 82)</td><td>3.226 (df = 82)</td><td>3.349 (df = 82)</td><td>0.000 (df = 81)</td></tr>
<tr><td style="text-align:left">F Statistic</td><td>3.122<sup>*</sup> (df = 2; 82)</td><td>2,656.928<sup>***</sup> (df = 2; 82)</td><td>2,661.714<sup>***</sup> (df = 2; 82)</td><td>121,478,045,563,494,731,946,440,066,006,040.000<sup>***</sup> (df = 3; 81)</td></tr>
<tr><td colspan="5" style="border-bottom: 1px solid black"></td></tr><tr><td style="text-align:left"><em>Note:</em></td><td colspan="4" style="text-align:right"><sup>*</sup>p<0.05; <sup>**</sup>p<0.01; <sup>***</sup>p<0.001</td></tr>
<tr><td style="text-align:left"></td><td colspan="4" style="text-align:right">* p<0.05; ** p<0.01; *** p<0.001</td></tr>
</table>
✓ Stargazer表格已保存

> # ============================================
> # 9. 稳健性检验（源自v12.7 + regression）
> # ============================================
> cat("\n=== 稳健性检 ..." ... [TRUNCATED] 

=== 稳健性检验 ===

> # 9.1 异方差稳健标准误（源自regression）
> model_total_robust <- coeftest(model_total, vcov = vcovHC(model_total, type = "HC1"))

> cat("\n模型1稳健标准误:\n")

模型1稳健标准误:

> print(model_total_robust)

t test of coefficients:

              Estimate Std. Error    t value Pr(>|t|)    
(Intercept) 4.6242e-15 4.4474e-15 1.0397e+00   0.3016    
STR_deg     1.0000e+00 1.1047e-16 9.0525e+15   <2e-16 ***
REL_deg     1.0000e+00 1.3133e-15 7.6146e+14   <2e-16 ***
COG_deg     1.0000e+00 1.2830e-15 7.7944e+14   <2e-16 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1


> # 9.1b 共线性诊断（VIF）（新增）
> cat("\n--- 共线性诊断 (VIF) ---\n")

--- 共线性诊断 (VIF) ---

> vif_m2 <- car::vif(model_str)   # 模型2：结构 ~ 关系+认知

> vif_m3 <- car::vif(model_rel)   # 模型3：关系 ~ 结构+认知

> vif_m4 <- car::vif(model_cog)   # 模型4：认知 ~ 结构+关系

> cat("模型2(STR~REL+COG) VIF:\n"); print(vif_m2)
模型2(STR~REL+COG) VIF:
 REL_deg  COG_deg 
65.79757 65.79757 

> cat("模型3(REL~STR+COG) VIF:\n"); print(vif_m3)
模型3(REL~STR+COG) VIF:
 STR_deg  COG_deg 
1.076067 1.076067 

> cat("模型4(COG~STR+REL) VIF:\n"); print(vif_m4)
模型4(COG~STR+REL) VIF:
 STR_deg  REL_deg 
1.074161 1.074161 

> vif_df <- data.frame(
+     model = c(rep("STR~REL+COG", length(vif_m2)),
+               rep("REL~STR+COG", length(vif_m3)),
+               rep("C ..." ... [TRUNCATED] 

> write.csv(vif_df, file.path(output_dir, "共线性诊断VIF_整合版.csv"),
+           row.names = FALSE, fileEncoding = "UTF-8")

> cat("✓ VIF诊断已保存\n")
✓ VIF诊断已保存

> # 9.2 剔除澄观（源自regression）
> no_cg <- centrality_df %>% dplyr::filter(id != "MO00")

> model_total_no_cg <- lm(total_deg ~ STR_deg + REL_deg + COG_deg + type_code, data = no_cg)

> cat("\n模型1 (剔除澄观):\n")

模型1 (剔除澄观):

> print(summary(model_total_no_cg))

Call:
lm(formula = total_deg ~ STR_deg + REL_deg + COG_deg + type_code, 
    data = no_cg)

Residuals:
       Min         1Q     Median         3Q        Max 
-6.847e-14 -3.899e-15 -1.769e-15  2.175e-15  2.101e-13 

Coefficients:
              Estimate Std. Error    t value Pr(>|t|)    
(Intercept)  1.054e-13  1.543e-14  6.833e+00 1.64e-09 ***
STR_deg      1.000e+00  3.229e-16  3.097e+15  < 2e-16 ***
REL_deg      1.000e+00  1.473e-15  6.790e+14  < 2e-16 ***
COG_deg      1.000e+00  1.074e-15  9.308e+14  < 2e-16 ***
type_codeMA -7.138e-14  1.544e-14 -4.623e+00 1.47e-05 ***
type_codeMO -7.391e-14  1.667e-14 -4.434e+00 2.99e-05 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 2.774e-14 on 78 degrees of freedom
Multiple R-squared:      1,	Adjusted R-squared:      1 
F-statistic: 8.326e+30 on 5 and 78 DF,  p-value: < 2.2e-16


> # 9.3 分组回归（按身份类型，源自regression）
> # 注：仅对样本量≥10 的类型组运行；EM(9) 因样本不足未纳入，结果表须标注该缺位。
> cat("\n--- 分组回归 ---\n")

--- 分组回归 ---

> for(t in unique(centrality_df$type_code)){
+     subset_data <- centrality_df %>% dplyr::filter(type_code == t)
+     if(nrow(subset_data) >= 10){
+ .... [TRUNCATED] 

MO类型节点回归 (n=46):
                Estimate   Std. Error      t value     Pr(>|t|)
(Intercept) 2.933387e-14 8.762095e-16 3.347814e+01 6.428192e-32
STR_deg     1.000000e+00 1.445239e-16 6.919273e+15 0.000000e+00
REL_deg     1.000000e+00 2.499108e-16 4.001428e+15 0.000000e+00
COG_deg     1.000000e+00 2.561709e-16 3.903643e+15 0.000000e+00
  EM类型节点 (n=9) 样本量<10，未纳入分组回归

MA类型节点回归 (n=30):
                 Estimate   Std. Error       t value   Pr(>|t|)
(Intercept) -1.297268e-15 7.008372e-16 -1.851026e+00 0.07555828
STR_deg      1.000000e+00 1.091997e-16  9.157536e+15 0.00000000
REL_deg      1.000000e+00 3.114648e-16  3.210636e+15 0.00000000
COG_deg      1.000000e+00 1.637362e-16  6.107385e+15 0.00000000

> # 9.4 ANOVA（源自v12.7）
> cat("\n--- ANOVA方差分析 ---\n")

--- ANOVA方差分析 ---

> anova_str <- aov(STR_deg ~ type_code, data = centrality_df)

> anova_rel <- aov(REL_deg ~ type_code, data = centrality_df)

> anova_cog <- aov(COG_deg ~ type_code, data = centrality_df)

> cat("\n结构维度 ANOVA:\n"); print(summary(anova_str))

结构维度 ANOVA:
            Df Sum Sq Mean Sq F value   Pr(>F)    
type_code    2   8522    4261   26.84 1.08e-09 ***
Residuals   82  13018     159                     
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

> cat("\n关系维度 ANOVA:\n"); print(summary(anova_rel))

关系维度 ANOVA:
            Df Sum Sq Mean Sq F value Pr(>F)
type_code    2   1156   578.2   0.862  0.426
Residuals   82  54989   670.6               

> cat("\n认知维度 ANOVA:\n"); print(summary(anova_cog))

认知维度 ANOVA:
            Df Sum Sq Mean Sq F value Pr(>F)
type_code    2   1213   606.6   0.837  0.437
Residuals   82  59406   724.5               

> # 9.5 Tukey HSD（源自v12.7）
> cat("\n--- Tukey HSD ---\n")

--- Tukey HSD ---

> tukey_str <- TukeyHSD(anova_str)

> tukey_rel <- TukeyHSD(anova_rel)

> tukey_cog <- TukeyHSD(anova_cog)

> # 9.6 Kruskal-Wallis（源自v12.7）
> cat("\n--- Kruskal-Wallis ---\n")

--- Kruskal-Wallis ---

> kw_str <- kruskal.test(STR_deg ~ type_code, data = centrality_df)

> kw_rel <- kruskal.test(REL_deg ~ type_code, data = centrality_df)

> kw_cog <- kruskal.test(COG_deg ~ type_code, data = centrality_df)

> cat(sprintf("结构维度: χ²=%.3f, df=%d, p=%.4f\n", kw_str$statistic, kw_str$parameter, kw_str$p.value))
结构维度: χ²=25.271, df=2, p=0.0000

> cat(sprintf("关系维度: χ²=%.3f, df=%d, p=%.4f\n", kw_rel$statistic, kw_rel$parameter, kw_rel$p.value))
关系维度: χ²=9.045, df=2, p=0.0109

> cat(sprintf("认知维度: χ²=%.3f, df=%d, p=%.4f\n", kw_cog$statistic, kw_cog$parameter, kw_cog$p.value))
认知维度: χ²=6.771, df=2, p=0.0339

> # 9.7 回归诊断图（源自v12.7）
> cat("\n=== 回归诊断图 ===\n")

=== 回归诊断图 ===

> diagnostic_plots <- function(model, model_name, filename) {
+     model_data <- broom::augment(model)
+ 
+     p1 <- ggplot(model_data, aes(x = .fit .... [TRUNCATED] 

> diagnostic_plots(model_str, "模型2: 结构度数", 
+                  file.path(output_dir, "模型2_回归诊断图_整合版.png"))
`geom_smooth()` using formula = 'y ~ x'
✓ 模型2: 结构度数 诊断图已保存

> diagnostic_plots(model_rel, "模型3: 关系度数", 
+                  file.path(output_dir, "模型3_回归诊断图_整合版.png"))
`geom_smooth()` using formula = 'y ~ x'
✓ 模型3: 关系度数 诊断图已保存

> diagnostic_plots(model_cog, "模型4: 认知度数", 
+                  file.path(output_dir, "模型4_回归诊断图_整合版.png"))
`geom_smooth()` using formula = 'y ~ x'
✓ 模型4: 认知度数 诊断图已保存

> # ============================================
> # 10. 澄观专项分析（源自v12.7）
> # ============================================
> cat("\n=== 澄观专项分析 ===\n")

=== 澄观专项分析 ===

> chengguan <- centrality_df[centrality_df$id == "MO00", ]

> if(nrow(chengguan) > 0){
+     cat("\n澄观三维度指标：\n")
+     cat(sprintf("  结构维度: 度数=%.0f, 中介=%.3f, 特征向量=%.3f\n", 
+                 chengguan$STR_deg,  .... [TRUNCATED] 

澄观三维度指标：
  结构维度: 度数=43, 中介=0.155, 特征向量=0.120
  关系维度: 度数=242, 中介=0.775, 特征向量=1.000
  认知维度: 度数=250, 中介=0.694, 特征向量=1.000

澄观各维度占比：
  结构维度: 4.7%
  关系维度: 33.3%
  认知维度: 31.6%

澄观排名 (共85个节点):
  结构维度度数: 第4名 (值=43)
  关系维度度数: 第1名 (值=242)
  认知维度度数: 第1名 (值=250)
  总体度数: 第1名 (值=535)

> # ============================================
> # 11. 澄观 vs 群体均值 对比雷达图（源自v12.7）
> # ============================================
> cat("\n=== 澄观 vs ..." ... [TRUNCATED] 

=== 澄观 vs 群体均值 对比雷达图 ===

> if(nrow(chengguan) > 0) {
+     # 计算各群体均值
+     mean_all <- centrality_df %>%
+         dplyr::summarise(
+             STR_deg = mean(STR_deg, na.r .... [TRUNCATED] 
✓ 对比雷达图已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E/澄观vs全体均值_雷达图_整合版.png
✓ 对比雷达图已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E/澄观vs皇帝均值_雷达图_整合版.png
✓ 对比雷达图已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E/澄观vs官员均值_雷达图_整合版.png
✓ 对比雷达图已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E/澄观vs僧人均值_雷达图_整合版.png
      维度 澄观  全体均值 倍数_全体  皇帝均值 倍数_皇帝 官员均值 倍数_官员 僧人均值_不含 倍数_僧人
1 结构维度   43 10.705882  4.016484 39.222222  1.096317 9.933333  4.328859      4.800000  8.958333
2 关系维度  242  8.541176 28.333333  6.222222 38.892857 4.100000 59.024390      6.777778 35.704918
3 认知维度  250  9.294118 26.898734  3.444444 72.580645 5.800000 43.103448      7.444444 33.582090

> # ============================================
> # ============================================
> # 14. 保存所有结果
> # ================================= .... [TRUNCATED] 

=== 保存所有结果 ===

> # 14.1 保存回归系数汇总
> if(exists("all_coefs")){
+     write.csv(all_coefs, file.path(output_dir, "回归系数汇总_完整版_整合版.csv"), 
+               row.names = FALS .... [TRUNCATED] 

> # 14.2 保存ANOVA结果
> if(exists("anova_str")){
+     anova_results <- data.frame(
+         dimension = c("结构维度", "关系维度", "认知维度"),
+         F_value =  .... [TRUNCATED] 

> # 14.3 保存完整数据
> centrality_df <- centrality_df %>% 
+     dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~round(.x, 6)))

> write.csv(centrality_df, file.path(output_dir, "三维度中心性完整数据_整合版.csv"), 
+           row.names = FALSE, fileEncoding = "UTF-8")

> # 14.4 生成文本报告
> sink(file.path(output_dir, "分析完整结果报告_整合版.txt"))

> # ============================================
> # 15. 完成
> # ============================================
> cat("\n================================ ..." ... [TRUNCATED] 

=====================================================

> cat("全部分析完成！\n")
全部分析完成！

> cat("=====================================================\n")
=====================================================

> cat("\n输出目录:", output_dir, "\n")

输出目录: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块A-E 

> cat("\n整合版输出文件列表:\n")

整合版输出文件列表:

> output_files <- list.files(output_dir, pattern = "整合版", full.names = FALSE)

> for(f in sort(output_files)){
+     cat(sprintf("  - %s\n", f))
+ }
  - ANOVA结果_整合版.csv
  - BESM_总体度数回归_整合版.csv
  - 澄观vs官员均值_雷达图_整合版.png
  - 澄观vs皇帝均值_雷达图_整合版.png
  - 澄观vs全体均值_雷达图_整合版.png
  - 澄观vs僧人均值_雷达图_整合版.png
  - 澄观倍数对比表_整合版.csv
  - 澄观三维度雷达图_ggplot2_整合版.png
  - 澄观三维度雷达图_整合版.png
  - 分析完整结果报告_整合版.txt
  - 共线性诊断VIF_整合版.csv
  - 回归系数汇总_完整版_整合版.csv
  - 回归系数汇总_整合版.csv
  - 模型2_回归诊断图_整合版.png
  - 模型3_回归诊断图_整合版.png
  - 模型4_回归诊断图_整合版.png
  - 三维度TOP20热力图_整合版.png
  - 三维度回归结果表_整合版.html
  - 三维度回归系数图_整合版.png
  - 三维度散点图_整合版.png
  - 三维度相关性矩阵_整合版.csv
  - 三维度相关性热力图_整合版.png
  - 三维度箱线图_整合版.png
  - 三维度中心性完整数据_整合版.csv
  - 身份类型三维度箱线图_整合版.png

> cat("\n\n功能模块总结:\n")


功能模块总结:

> cat("  [✓] 模块A: 三维度边表构建\n")
  [✓] 模块A: 三维度边表构建

> cat("  [✓] 模块B: 网络构建与中心性计算\n")
  [✓] 模块B: 网络构建与中心性计算

> cat("  [✓] 模块C: 三维度可视化（散点图/箱线图/热力图/雷达图）\n")
  [✓] 模块C: 三维度可视化（散点图/箱线图/热力图/雷达图）

> cat("  [✓] 模块D: 回归分析（基础回归+BESM+系数可视化）\n")
  [✓] 模块D: 回归分析（基础回归+BESM+系数可视化）

> cat("  [✓] 模块E: 稳健性检验（稳健标准误/剔除澄观/分组回归/ANOVA/Tukey/Kruskal/诊断图）\n")
  [✓] 模块E: 稳健性检验（稳健标准误/剔除澄观/分组回归/ANOVA/Tukey/Kruskal/诊断图）

> cat("\n整合来源: v11.7 + v12.7 + regression + dyn_v7 + ergm_v16\n")

整合来源: v11.7 + v12.7 + regression + dyn_v7 + ergm_v16

> cat("=====================================================\n")
=====================================================
共有11个警告 (用warnings()来显示)
> source("D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM.R", echo = TRUE)
> # ============================================================
> # 澄观社会资本网络 · 模块G：ERGM模型（源自ergm_v16）
> # 独立脚本（由 0620三维度分析_完整版.R 拆分）
> # 数据源：三维度边表_多维 .... [TRUNCATED] 

> # 所需包（ERGM/statnet/network/intergraph 加载较慢属正常）
> packages <- c(
+     "dplyr", "readr", "readxl", "igraph", "network", "statnet", "intergraph", "erg ..." ... [TRUNCATED] 

> for(pkg in packages){
+     if(!require(pkg, character.only = TRUE, quietly = TRUE)){
+         install.packages(pkg, dependencies = TRUE)
+         .... [TRUNCATED] 
‘network’ 1.20.0 (2026-02-06), part of the Statnet Project
* ‘news(package="network")’ for changes since last version
* ‘citation("network")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

载入程序包：‘network’

The following objects are masked from ‘package:igraph’:

    %c%, %s%, add.edges, add.vertices, delete.edges, delete.vertices, get.edge.attribute, get.edges,
    get.vertex.attribute, is.bipartite, is.directed, list.edge.attributes, list.vertex.attributes,
    set.edge.attribute, set.vertex.attribute

‘ergm’ 4.12.0 (2026-02-17), part of the Statnet Project
* ‘news(package="ergm")’ for changes since last version
* ‘citation("ergm")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

‘ergm’ 4 is a major update that introduces some backwards-incompatible changes. Please type
‘news(package="ergm")’ for a list of major changes.

‘networkDynamic’ 0.12.0 (2026-04-08), part of the Statnet Project
* ‘news(package="networkDynamic")’ for changes since last version
* ‘citation("networkDynamic")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

Registered S3 method overwritten by 'tergm':
  method                   from
  simulate_formula.network ergm

‘tergm’ 4.2.2 (2025-06-15), part of the Statnet Project
* ‘news(package="tergm")’ for changes since last version
* ‘citation("tergm")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

载入程序包：‘tergm’

The following object is masked from ‘package:ergm’:

    snctrl

‘ergm.count’ 4.1.3 (2025-09-10), part of the Statnet Project
* ‘news(package="ergm.count")’ for changes since last version
* ‘citation("ergm.count")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

载入程序包：‘statnet.common’

The following object is masked from ‘package:ergm’:

    snctrl

The following object is masked from ‘package:MASS’:

    enlist

The following objects are masked from ‘package:base’:

    attr, order, replace

sna: Tools for Social Network Analysis
Version 2.8 created on 2024-09-07.
copyright (c) 2005, Carter T. Butts, University of California-Irvine
 For citation information, type citation("sna").
 Type help(package="sna") to get started.

载入程序包：‘sna’

The following objects are masked from ‘package:igraph’:

    betweenness, bonpow, closeness, components, degree, dyad.census, evcent, hierarchy, is.connected,
    neighborhood, triad.census

‘statnet’ 2019.6 (2019-06-13), part of the Statnet Project
* ‘news(package="statnet")’ for changes since last version
* ‘citation("statnet")’ for citation information
* ‘https://statnet.org’ for help, support, and other information

There are updates for the following statnet packages on CRAN:               Installed ReposVer Built                                                          
ergm           "4.12.0"  "4.12.0" "R 4.6.0; x86_64-w64-mingw32; 2026-05-04 02:49:07 UTC; windows"
ergm.count     "4.1.3"   "4.1.3"  "R 4.6.0; x86_64-w64-mingw32; 2026-04-27 12:31:40 UTC; windows"
ndtv           "0.13.4"  "0.13.4" "R 4.6.1; ; 2026-07-11 05:07:58 UTC; windows"                  
network        "1.20.0"  "1.20.0" "R 4.6.0; x86_64-w64-mingw32; 2026-05-04 02:48:34 UTC; windows"
networkDynamic "0.12.0"  "0.12.0" "R 4.6.0; x86_64-w64-mingw32; 2026-04-27 12:18:00 UTC; windows"
sna            "2.8"     "2.8"    "R 4.6.0; x86_64-w64-mingw32; 2026-05-06 03:00:18 UTC; windows"
statnet        "2019.6"  "2019.6" "R 4.6.0; ; 2026-04-27 13:11:36 UTC; windows"                  
statnet.common "4.13.0"  "4.13.0" "R 4.6.0; x86_64-w64-mingw32; 2026-04-25 14:33:27 UTC; windows"
tergm          "4.2.2"   "4.2.2"  "R 4.6.0; x86_64-w64-mingw32; 2026-05-04 03:43:57 UTC; windows"
tsna           "0.3.6"   "0.3.6"  "R 4.6.0; ; 2026-04-27 12:31:40 UTC; windows"                  
Restart R and use "statnet::update_statnet()" to get the updates.
> # ============================================
> # 1. 路径配置
> # ============================================
> data_dir <- "D:/cgsc_dissertation/_cod ..." ... [TRUNCATED] 

> output_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM"

> if(!dir.exists(output_dir)){
+     dir.create(output_dir, recursive = TRUE)
+     cat("创建输出目录:", output_dir, "\n")
+ }

> setwd(data_dir)

> cat("工作目录设置为:", getwd(), "\n")
工作目录设置为: D:/cgsc_dissertation/_code chapter/ch06 

> # ============================================
> # 2. 安全读取函数（源自原脚本）
> # ============================================
> 
> safe_read_csv <- function( .... [TRUNCATED] 

> separate_dimensions <- function(all_edges_df){
+     cat("\n=== 从总边表分离三维度 ===\n")
+ 
+     if(is.null(all_edges_df)){
+         cat("⚠ 总边表为空\n")
+   .... [TRUNCATED] 

> # ============================================
> # 3. 重建三维度边表（源自原脚本模块A：separate_dimensions）
> # ============================================
> all_e .... [TRUNCATED] 

> if(is.null(all_edges_df)){
+     stop("数据读取失败：三维度边表_多维度归属.xlsx 不存在")
+ }

> dim_result <- separate_dimensions(all_edges_df)

=== 从总边表分离三维度 ===
总边表列名: source target label_s label_t relationship_type relationship_dir period STR REL COG Primary_Dim Secondary_Dim Dim_Count 
  使用维度列分离: STR REL COG 
  分离结果：结构455, 关系363, 认知395

> if(is.null(dim_result)){
+     stop("三维度边表分离失败：未找到 STR/REL/COG 维度列")
+ }

> str_edges <- dim_result$STR

> rel_edges <- dim_result$REL

> cog_edges <- dim_result$COG

> cat(sprintf("三维度边表：结构%d, 关系%d, 认知%d\n", nrow(str_edges), nrow(rel_edges), nrow(cog_edges)))
三维度边表：结构455, 关系363, 认知395

> nodes <- safe_read_csv("nodes_total.csv")

> # ============================================
> # 4. 节点属性处理（动态兼容，源自regression + v12.7）
> # ============================================
> cat("\n== ..." ... [TRUNCATED] 

=== 节点属性处理 ===

> # 统一id类型
> nodes$id <- as.character(nodes$id)

> # 动态查找列名
> find_col <- function(pattern, names_vec){
+     match <- grep(pattern, names_vec, ignore.case = TRUE, value = TRUE)
+     if(length(match .... [TRUNCATED] 

> id_col <- find_col("^id$|^ID$|^节点ID$|^node_id$", names(nodes))

> label_col <- find_col("label|Label|姓名|名称|name", names(nodes))

> type_col <- find_col("身份|type|Type|角色|role|category", names(nodes))

> birth_col <- find_col("birth|出生|生年|birth_year", names(nodes))

> death_col <- find_col("death|卒年|卒|death_year|圆寂", names(nodes))

> sect_col <- find_col("sect|宗派|宗|派系|lineage", names(nodes))

> origin_col <- find_col("origin|籍贯|出身|place|地域|location", names(nodes))

> cat("\n列名映射:\n")

列名映射:

> cat("  id:", id_col, "\n")
  id: id 

> cat("  label:", label_col, "\n")
  label: Label 

> cat("  type:", type_col, "\n")
  type: 身份 

> # 构建节点属性表
> node_attrs <- nodes

> if(!is.null(id_col)) names(node_attrs)[names(node_attrs) == id_col] <- "id"

> if(!is.null(label_col)) names(node_attrs)[names(node_attrs) == label_col] <- "Label"

> if(!is.null(type_col)) names(node_attrs)[names(node_attrs) == type_col] <- "type"

> if(!is.null(birth_col)) names(node_attrs)[names(node_attrs) == birth_col] <- "birth_year"

> if(!is.null(death_col)) names(node_attrs)[names(node_attrs) == death_col] <- "death_year"

> if(!is.null(sect_col)) names(node_attrs)[names(node_attrs) == sect_col] <- "sect"

> if(!is.null(origin_col)) names(node_attrs)[names(node_attrs) == origin_col] <- "place_of_origin"

> # 选择必要列
> select_cols <- c("id", "Label", "type", "birth_year", "death_year", "sect", "place_of_origin")

> existing_cols <- select_cols[select_cols %in% names(node_attrs)]

> node_attrs <- node_attrs[, existing_cols, drop = FALSE]

> # 创建type_code
> if("type" %in% names(node_attrs)){
+     node_attrs$type_code <- ifelse(
+         node_attrs$type == "皇帝", "EM",
+         ifelse(n .... [TRUNCATED] 

> node_attrs$is_chengguan <- ifelse(node_attrs$id == "MO00", 1, 0)

> # ============================================
> # 13. ERGM模型（源自ergm_v16）
> # ============================================
> cat("\n================ ..." ... [TRUNCATED] 

=====================================================

> cat("=== ERGM模型分析 ===\n")
=== ERGM模型分析 ===

> cat("=====================================================\n")
=====================================================

> # 检查ergm包是否可用
> if(require("ergm", quietly = TRUE) && require("network", quietly = TRUE)){
+ 
+     cat("\n=== 构建总体网络 ===\n")
+ 
+     # 合并三维度边表，去重
 .... [TRUNCATED] 

=== 构建总体网络 ===
总体网络：合并去重后 550 条边
总体network对象: 85 节点, 550 边
  三角形数量: 708

=== 总体网络ERGM模型估计 ===

【模型A1】基础模型（edges）
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. Call:
ergm(formula = net_all ~ edges, control = control.ergm(MCMC.samplesize = 1000, 
    MCMC.interval = 1000))

Maximum Likelihood Results:

      Estimate Std. Error MCMC % z value Pr(>|z|)    
edges -2.21288    0.05614      0  -39.42   <1e-04 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

     Null Deviance: 4949  on 3570  degrees of freedom
 Residual Deviance: 2299  on 3569  degrees of freedom
 
AIC: 2301  BIC: 2307  (Smaller is better. MC Std. Err. = 0)

【模型A2】加入同质性（edges + nodematch）
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. Call:
ergm(formula = net_all ~ edges + nodematch("type_code"), control = control.ergm(MCMC.samplesize = 1000, 
    MCMC.interval = 1000))

Maximum Likelihood Results:

                    Estimate Std. Error MCMC % z value Pr(>|z|)    
edges               -2.23771    0.07457      0 -30.006   <1e-04 ***
nodematch.type_code  0.05807    0.11330      0   0.513    0.608    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

     Null Deviance: 4949  on 3570  degrees of freedom
 Residual Deviance: 2299  on 3568  degrees of freedom
 
AIC: 2303  BIC: 2315  (Smaller is better. MC Std. Err. = 0)

【模型A3】加入局部聚类（edges + nodematch + gwesp）
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Starting Monte Carlo maximum likelihood estimation (MCMLE):
Iteration 1 of at most 60:
1 Optimizing with step length 0.2002.                      
The log-likelihood improved by 9.9135.
Estimating equations are not within tolerance region.
Iteration 2 of at most 60:
1 Optimizing with step length 0.2128.                      
The log-likelihood improved by 6.4854.
Estimating equations are not within tolerance region.
Iteration 3 of at most 60:
1 Optimizing with step length 0.0668.                      
The log-likelihood improved by 14.5560.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 4 of at most 60:
1 Optimizing with step length 0.0748.                      
The log-likelihood improved by 6.6749.
Estimating equations are not within tolerance region.
Iteration 5 of at most 60:
1 Optimizing with step length 0.0786.                      
The log-likelihood improved by 4.7118.
Estimating equations are not within tolerance region.
Iteration 6 of at most 60:
1 Optimizing with step length 0.0671.
The log-likelihood improved by 4.5064.
Estimating equations are not within tolerance region.
Iteration 7 of at most 60:
1 Optimizing with step length 0.0859.
The log-likelihood improved by 6.7849.
Estimating equations are not within tolerance region.
Iteration 8 of at most 60:
1 Optimizing with step length 0.0969.
The log-likelihood improved by 7.0361.
Estimating equations are not within tolerance region.
Iteration 9 of at most 60:
1 Optimizing with step length 0.1093.
The log-likelihood improved by 5.3696.
Estimating equations are not within tolerance region.
Iteration 10 of at most 60:
1 Optimizing with step length 0.1363.
The log-likelihood improved by 4.3236.
Estimating equations are not within tolerance region.
Iteration 11 of at most 60:
1 Optimizing with step length 0.0075.
The log-likelihood improved by 76.8962.
Estimating equations are not within tolerance region.
Iteration 12 of at most 60:
警告: The following linear dependence has been detected among the model statistics:
   edges = nodematch.type_code
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0034.
The log-likelihood improved by 16.0452.
Estimating equations are not within tolerance region.
Iteration 13 of at most 60:
Post-burnin sample is constant; returning.                 模型A3失败，回退到A2
Call:
ergm(formula = net_all ~ edges + nodematch("type_code"), control = control.ergm(MCMC.samplesize = 1000, 
    MCMC.interval = 1000))

Maximum Likelihood Results:

                    Estimate Std. Error MCMC % z value Pr(>|z|)    
edges               -2.23771    0.07457      0 -30.006   <1e-04 ***
nodematch.type_code  0.05807    0.11330      0   0.513    0.608    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

     Null Deviance: 4949  on 3570  degrees of freedom
 Residual Deviance: 2299  on 3568  degrees of freedom
 
AIC: 2303  BIC: 2315  (Smaller is better. MC Std. Err. = 0)

=== 总体网络模型比较 ===
            模型      AIC      BIC  对数似然
1      A1: edges 2301.042 2307.222 -1149.521
2 A2: +nodematch 2302.780 2315.141 -1149.390
3     A3: +gwesp 2302.780 2315.141 -1149.390

总体网络最优模型: A1: edges (AIC=2301.0)

=== 三维度分别ERGM ===

--- 结构维度 (455条边) ---
  结构网络: 85节点, 455边
  三角形: 289
  【结构-B1】edges
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【结构-B2】edges + nodematch
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【结构-B3】尝试gwesp
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Starting Monte Carlo maximum likelihood estimation (MCMLE):
Iteration 1 of at most 40:
1 Optimizing with step length 0.4455.                      
The log-likelihood improved by 4.7384.
Estimating equations are not within tolerance region.
Iteration 2 of at most 40:
1 Optimizing with step length 0.9731.                      
The log-likelihood improved by 4.9281.
Estimating equations are not within tolerance region.
Iteration 3 of at most 40:
1 Optimizing with step length 1.0000.                      
The log-likelihood improved by 0.0901.
Convergence test p-value: < 0.0001. Converged with 99% confidence.
Finished MCMLE.
Evaluating log-likelihood at the estimate. Fitting the dyad-independent submodel...
Bridging between the dyad-independent submodel and the full model...
Setting up bridge sampling...
Using 16 bridges: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 .
Bridging finished.

This model was fit using MCMC.  To examine model diagnostics and check for degeneracy, use the
mcmc.diagnostics() function.  结构维度模型比较：
            模型      AIC      BIC
1      B1: edges 1777.079 1783.259
2 B2: +nodematch 1763.863 1776.223
3     B3: +gwesp 1738.191 1756.732
  结构最优模型: B3: +gwesp (AIC=1738.2)

--- 关系维度 (363条边) ---
  关系网络: 85节点, 363边
  三角形: 223
  【关系-B1】edges
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【关系-B2】edges + nodematch
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【关系-B3】尝试gwesp
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Starting Monte Carlo maximum likelihood estimation (MCMLE):
Iteration 1 of at most 40:
1 Optimizing with step length 0.1934.                      
The log-likelihood improved by 5.2121.
Estimating equations are not within tolerance region.
Iteration 2 of at most 40:
1 Optimizing with step length 0.2492.                      
The log-likelihood improved by 4.8807.
Estimating equations are not within tolerance region.
Iteration 3 of at most 40:
1 Optimizing with step length 0.2984.                      
The log-likelihood improved by 5.0202.
Estimating equations are not within tolerance region.
Iteration 4 of at most 40:
1 Optimizing with step length 0.3855.
The log-likelihood improved by 4.9001.
Estimating equations are not within tolerance region.
Iteration 5 of at most 40:
1 Optimizing with step length 0.5575.
The log-likelihood improved by 4.9225.
Estimating equations are not within tolerance region.
Iteration 6 of at most 40:
1 Optimizing with step length 0.9805.
The log-likelihood improved by 5.3537.
Estimating equations are not within tolerance region.
Iteration 7 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 2.2881.
Estimating equations are not within tolerance region.
Iteration 8 of at most 40:
1 Optimizing with step length 0.5723.
The log-likelihood improved by 2.9214.
Estimating equations are not within tolerance region.
Iteration 9 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.9455.
Estimating equations are not within tolerance region.
Iteration 10 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.2990.
Estimating equations are not within tolerance region.
Iteration 11 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.1149.
Estimating equations are not within tolerance region.
Iteration 12 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.0737.
Convergence test p-value: 0.7557. Not converged with 99% confidence; increasing sample size.
Iteration 13 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.9476.
Estimating equations are not within tolerance region.
Iteration 14 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 2.6261.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 15 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 2.6669.
Estimating equations are not within tolerance region.
Iteration 16 of at most 40:
1 Optimizing with step length 0.8538.
The log-likelihood improved by 4.7602.
Estimating equations are not within tolerance region.
Iteration 17 of at most 40:
1 Optimizing with step length 0.6861.
The log-likelihood improved by 7.9245.
Estimating equations are not within tolerance region.
Iteration 18 of at most 40:
1 Optimizing with step length 0.1922.
The log-likelihood improved by 4.9734.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 19 of at most 40:
1 Optimizing with step length 0.6157.                      
The log-likelihood improved by 7.5035.
Estimating equations are not within tolerance region.
Iteration 20 of at most 40:
1 Optimizing with step length 0.9761.                      
The log-likelihood improved by 9.9333.
Estimating equations are not within tolerance region.
Iteration 21 of at most 40:
1 Optimizing with step length 0.5957.                      
The log-likelihood improved by 5.9199.
Estimating equations are not within tolerance region.
Iteration 22 of at most 40:
1 Optimizing with step length 1.0000.                      
The log-likelihood improved by 1.0802.
Estimating equations are not within tolerance region.
Iteration 23 of at most 40:
1 Optimizing with step length 1.0000.                      
The log-likelihood improved by 0.0002.
Convergence test p-value: 0.0495. Not converged with 99% confidence; increasing sample size.
Iteration 24 of at most 40:
1 Optimizing with step length 1.0000.                      
The log-likelihood improved by 0.0030.
Convergence test p-value: 0.0160. Not converged with 99% confidence; increasing sample size.
Iteration 25 of at most 40:
1 Optimizing with step length 1.0000.                      
The log-likelihood improved by 0.0048.
Convergence test p-value: 0.0012. Converged with 99% confidence.
Finished MCMLE.
Evaluating log-likelihood at the estimate. Fitting the dyad-independent submodel...
Bridging between the dyad-independent submodel and the full model...
Setting up bridge sampling...
Using 16 bridges: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 .
Bridging finished.

This model was fit using MCMC.  To examine model diagnostics and check for degeneracy, use the
mcmc.diagnostics() function.  关系维度模型比较：
            模型      AIC      BIC
1      B1: edges 1386.830 1393.010
2 B2: +nodematch 1331.710 1344.071
3     B3: +gwesp 1126.237 1144.778
  关系最优模型: B3: +gwesp (AIC=1126.2)

--- 认知维度 (395条边) ---
  认知网络: 85节点, 395边
  三角形: 340
  【认知-B1】edges
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【认知-B2】edges + nodematch
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Evaluating log-likelihood at the estimate. 【认知-B3】尝试gwesp
Starting maximum pseudolikelihood estimation (MPLE):
Obtaining the responsible dyads.
Evaluating the predictor and response matrix.
Maximizing the pseudolikelihood.
Finished MPLE.
Starting Monte Carlo maximum likelihood estimation (MCMLE):
Iteration 1 of at most 40:
1 Optimizing with step length 0.1568.                      
The log-likelihood improved by 4.3496.
Estimating equations are not within tolerance region.
Iteration 2 of at most 40:
1 Optimizing with step length 0.3427.                      
The log-likelihood improved by 5.5075.
Estimating equations are not within tolerance region.
Iteration 3 of at most 40:
1 Optimizing with step length 0.4352.                      
The log-likelihood improved by 3.7794.
Estimating equations are not within tolerance region.
Iteration 4 of at most 40:
1 Optimizing with step length 0.7302.
The log-likelihood improved by 5.2600.
Estimating equations are not within tolerance region.
Iteration 5 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 1.2813.
Estimating equations are not within tolerance region.
Iteration 6 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 0.1312.
Estimating equations are not within tolerance region.
Iteration 7 of at most 40:
1 Optimizing with step length 1.0000.
The log-likelihood improved by 1.7221.
Estimating equations are not within tolerance region.
Iteration 8 of at most 40:
1 Optimizing with step length 0.2115.
The log-likelihood improved by 7.3858.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 9 of at most 40:
1 Optimizing with step length 0.0727.
The log-likelihood improved by 4.4482.
Estimating equations are not within tolerance region.
Iteration 10 of at most 40:
1 Optimizing with step length 0.0982.
The log-likelihood improved by 4.3030.
Estimating equations are not within tolerance region.
Iteration 11 of at most 40:
1 Optimizing with step length 0.1238.
The log-likelihood improved by 3.2239.
Estimating equations are not within tolerance region.
Iteration 12 of at most 40:
1 Optimizing with step length 0.0587.
The log-likelihood improved by 33.5857.
Estimating equations are not within tolerance region.
Iteration 13 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0034.
The log-likelihood improved by 4.6794.
Estimating equations are not within tolerance region.
Iteration 14 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0084.
The log-likelihood improved by 525572032853.0469.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 15 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length < 0.0001.
The log-likelihood improved by < 0.0001.
Estimating equations are not within tolerance region.
Iteration 16 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0131.
The log-likelihood improved by 261179465583.5938.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 17 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0184.
The log-likelihood improved by < 0.0001.
Estimating equations are not within tolerance region.
Iteration 18 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length < 0.0001.
The log-likelihood improved by < 0.0001.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 19 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0185.
The log-likelihood improved by < 0.0001.
Estimating equations are not within tolerance region.
Iteration 20 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0206.
The log-likelihood improved by < 0.0001.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 21 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0256.
The log-likelihood improved by 527093737138.5938.
Estimating equations are not within tolerance region.
Iteration 22 of at most 40:
警告: The following linear dependence has been detected among the model statistics:
   16568/10049 * edges = gwesp.fixed.0.5
This may indicate that the model is nonidentifiable.
1 Optimizing with step length 0.0295.
The log-likelihood improved by 65550385535.6011.
Estimating equations are not within tolerance region.
Estimating equations did not move closer to tolerance region more than 1 time(s) in 4 steps; increasing sample size.
Iteration 23 of at most 40:
Post-burnin sample is constant; returning.                     认知-B3退化，回退到B2

  认知维度模型比较：
            模型      AIC      BIC
1      B1: edges 1492.108 1498.288
2 B2: +nodematch 1413.910 1426.271
3     B3: +gwesp 1413.910 1426.271
  认知最优模型: B2: +nodematch (AIC=1413.9)

=== 三维度ERGM对比汇总 ===
       维度 边数       最优模型      AIC
1 结构(STR)  455     B3: +gwesp 1738.191
2 关系(REL)  363     B3: +gwesp 1126.237
3 认知(COG)  395 B2: +nodematch 1413.910

=== ERGM 可视化输出 ===
  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_总体网络拓扑.png  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_结构网络拓扑.png  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_关系网络拓扑.png  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_认知网络拓扑.png  gof 模拟中: 总体网络 gof（A1: edges） ...  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_总体_gof.png  gof 模拟中: 结构维度 gof ...  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_结构_gof.png 
  gof 模拟中: 关系维度 gof ...  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_关系_gof.png 
  gof 模拟中: 认知维度 gof ...  已保存: D:/cgsc_dissertation/_code chapter/ch06/6.1/三维度分析_模块G_ERGM/fig_ERGM_认知_gof.png 

✓ ERGM 可视化输出完成（4 类：网络拓扑 / AIC对比 / 系数估计 / gof诊断）

✓ ERGM模型分析完成

> cat("\n=====================================================\n")

=====================================================

> cat("模块G ERGM分析完成\n")
模块G ERGM分析完成

> cat("输出CSV: ERGM_总体网络_模型比较_整合版.csv + ERGM_三维度对比汇总_整合版.csv\n")
输出CSV: ERGM_总体网络_模型比较_整合版.csv + ERGM_三维度对比汇总_整合版.csv

> cat("输出图: fig_ERGM_{总体网络,结构,关系,认知}网络拓扑.png + \n")
输出图: fig_ERGM_{总体网络,结构,关系,认知}网络拓扑.png + 

> cat("        fig_ERGM_模型AIC对比_{总体,三维度}.png + \n")
        fig_ERGM_模型AIC对比_{总体,三维度}.png + 

> cat("        fig_ERGM_{总体,结构,关系,认知}系数.png + \n")
        fig_ERGM_{总体,结构,关系,认知}系数.png + 

> cat("        fig_ERGM_{总体,结构,关系,认知}_gof.png\n")
        fig_ERGM_{总体,结构,关系,认知}_gof.png

> cat("=====================================================\n")
=====================================================
警告信息:
1: In .available.both(repos, method, ...) :
  Some listed binary packages have no source
2: In ergm_MCMC_sample(s, control, theta = mcmc.init, verbose = max(verbose -  :
  Unable to reach target ESS in iterations alotted.
> save.image("D:/cgsc_dissertation/_code chapter/ch06/6.1/.RData")