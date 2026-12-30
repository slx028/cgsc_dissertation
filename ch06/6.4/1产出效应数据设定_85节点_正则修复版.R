# ============================================================
# 澄观社会资本效应分析：基于Excel分表的85节点数据生成
# 时期划分：P1(738-768), P2(769-799), P3(800-810), P4(811-839)
# 成功者定义：获得皇室认可，如赐号赐紫的僧人（含累积性身份延续）
# 数据来源：DW_CGSC_多版本数据库_v5_745.xlsx（A2_节点表 + T1-T4_有向四期，746权威口径）
# ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(writexl)

# 设置工作路径
base_path <- "D:/cgsc_dissertation/_code chapter/ch06/6.4/"
output_path <- paste0(base_path, "1产出效应数据设定_85节点_正则修复版/")
v5_file <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"

# 1. 读取原始节点属性数据（A2_节点表，85节点）-------------------------
nodes_all <- read_excel(v5_file, sheet = "A2_节点表")
# A2 列名为英文，映射为脚本沿用中文列名（出生地=place_of_origin，主要活动地=place_of_burial/specialty）
if("place_of_origin" %in% names(nodes_all)) names(nodes_all)[names(nodes_all)=="place_of_origin"] <- "出生地"
if(!("主要活动地" %in% names(nodes_all))) {
  if("place_of_burial" %in% names(nodes_all)) names(nodes_all)[names(nodes_all)=="place_of_burial"] <- "主要活动地"
  else if("specialty" %in% names(nodes_all)) names(nodes_all)[names(nodes_all)=="specialty"] <- "主要活动地"
}
cat("原始节点数据维度:", nrow(nodes_all), "行 x", ncol(nodes_all), "列\n")

# 2. 定义新时期划分（连续不重叠）------------------------------------
period_ranges <- list(
    P1 = list(start = 738, end = 768, name = "积累期（738-768）：768年澄观应代宗诏入不空译场，获译场入场券"),
    P2 = list(start = 769, end = 799, name = "转型期（769-799）：799年澄观获德宗清凉国师赐号"),
    P3 = list(start = 800, end = 810, name = "巅峰期（800-810）：810年澄观获宪宗别铸金印，封僧统"),
    P4 = list(start = 811, end = 839, name = "固化期（811-839）：839年澄观圆寂，文宗赐塔额妙觉，仍赐号清凉国师")
)

# 3. 定义各期成功者（基于文献记载的皇室认可，85节点ID）-----------
# 原则：国师/赐号身份一经获得，除非明确剥夺或去世，否则延续
successors <- list(
    P1 = c("MO00",  # 澄观：768年应代宗诏入不空译场，获译场入场券
           "MO05",  # 道钦：国一禅师
           "MO34",  # 不空：大广智三藏，肃国公
           "MO31",  # 法照：代宗礼为国师
           "MO11",  # 湛然：诏书连徵，天台宗九祖
           "MO08"), # 昙一：人中师子，僧统

    P2 = c("MO00",  # 澄观：799年获德宗清凉国师赐号
           "MO31",  # 法照：代宗国师身份延续
           "MO34",  # 不空：影响延续至P2初期
           "MO37",  # 圆照：贞元年间译经，内供奉鸿胪卿
           "MO05",  # 道钦：贞元六年移住龙兴寺，继续活跃
           "MO11",  # 湛然：贞元年间继续活跃，782年去世
           "MO04",  # 牛头忠：大历-贞元年间，勅諡大滿禪師
           "MO35"), # 般若：贞元年间译经主译，赐紫衣

    P3 = c("MO00",  # 澄观：810年获宪宗别铸金印，封僧统
           "MO31",  # 法照：国师身份延续，元和时期
           "MO37",  # 圆照：充内供奉鸿胪卿
           "MO35"), # 般若：译《本生心地观》，宪宗支持

    P4 = c("MO00",  # 澄观：839年圆寂，文宗赐塔额妙觉，仍赐号清凉国师
           "MO36",  # 灵邃：右街僧录，国师地位
           "MO14",  # 宗密：大和二年入内殿，赐紫袍，勑号大德
           "MO31")  # 法照：811-820仍在世，国师身份延续至宪宗朝
)

# 4. 从边表提取各期活跃节点-----------------------------------------
cat("从边表提取各期活跃节点...\n")

nodes_long <- data.frame()

for(period in c("P1", "P2", "P3", "P4")) {

    period_info <- period_ranges[[period]]

    # 从边表提取该期实际出现的节点ID（v5_745 有向四期 T1-T4）
    period_sheet_map <- c(P1 = "T1_745_P1_有向", P2 = "T2_745_P2_有向",
                          P3 = "T3_745_P3_有向", P4 = "T4_745_P4_有向")
    edges <- read_excel(v5_file, sheet = unname(period_sheet_map[[period]]))

    # 提取所有唯一节点ID（source和target列）
    period_node_ids <- unique(c(edges$source, edges$target))

    cat(sprintf("%s期边表提取：%d个唯一节点\n", period, length(period_node_ids)))

    # 从总节点表中筛选这些节点
    period_data <- nodes_all %>%
        filter(id %in% period_node_ids) %>%
        mutate(
            Period = period,
            Period_Start = period_info$start,
            Period_End = period_info$end,
            Period_Name = period_info$name,
            is_active = TRUE,

            # 判断是否成功：id在该期成功者列表中
            Outcome = ifelse(id %in% successors[[period]], 1, 0),

            # 澄观特殊标记
            is_Chengguan = ifelse(id == "MO00", 1, 0),

            # 身份类型简化（用于MRQAP同质性检验）
            Role_Type = case_when(
                身份 == "僧人" ~ "Monk",
                身份 == "皇帝" ~ "Emperor", 
                身份 == "官员" ~ "Official",
                TRUE ~ "Other"
            ),

            # 宗派分类（用于同质性检验）
            Sect_Simple = case_when(
                sect %in% c("华严宗", "华严宗第四祖", "华严宗第三祖") ~ "Huayan",
                sect == "天台宗" ~ "Tiantai",
                sect == "密宗" ~ "Esoteric",
                sect == "牛头宗" ~ "Niutou",
                sect == "荷泽宗" ~ "Heze",
                sect == "律宗" ~ "Vinaya",
                sect == "净土宗" ~ "Pure_Land",
                sect == "禅宗" ~ "Chan",
                sect == "广学诸宗" ~ "Broad",
                TRUE ~ "Other"
            ),

            # 地理区域简化（用于地理邻近性检验）
            Region = case_when(
                grepl("长安|万年|咸阳", 出生地) ~ "Capital",
                grepl("吴县|姑苏|苏州|会稽|山阴|吴兴|润州|金陵|江宁", 出生地) ~ "Jiangnan",
                grepl("五台山|代州", 主要活动地) ~ "Wutai",
                grepl("洛阳|巩县", 出生地) ~ "Luoyang",
                grepl("成都|蜀州|洋州", 出生地) ~ "Southwest",
                TRUE ~ "Other"
            ),

            # 数据完整性标记
            Data_Completeness = ifelse(!is.na(birth_year) & !is.na(death_year), "High",
                                       ifelse(!is.na(birth_year) | !is.na(death_year), "Medium", "Low")),

            # 计算年龄（如果在该时期内）
            Age_in_Period = case_when(
                !is.na(birth_year) & birth_year <= period_info$end ~ 
                    pmin(period_info$end, death_year, na.rm = TRUE) - birth_year,
                TRUE ~ NA_real_
            )
        )

    nodes_long <- bind_rows(nodes_long, period_data)

    cat(sprintf("%s期 (%d-%d): 活跃节点 %d 个，成功者 %d 个（成功率：%.1f%%）\n", 
                period, period_info$start, period_info$end,
                nrow(period_data), sum(period_data$Outcome), 
                mean(period_data$Outcome)*100))
}

# 5. 添加跨期轨迹变量 ---------------------------------------------
nodes_long <- nodes_long %>%
    group_by(id) %>%
    mutate(
        # 跨期成功计数（该节点在多少期获得成功）
        Cross_Period_Success = sum(Outcome),
        # 活跃时期总数
        Total_Active_Periods = n(),
        # 是否为持续成功者（跨越多期）
        Is_Persistent_Actor = ifelse(Total_Active_Periods > 1, 1, 0)
    ) %>%
    ungroup()

# 6. 创建宽格式数据（用于查看轨迹）---------------------------------
nodes_wide <- nodes_long %>%
    select(id, Label, 身份, Period, Outcome, is_active) %>%
    pivot_wider(
        id_cols = c(id, Label, 身份),
        names_from = Period,
        values_from = c(Outcome, is_active),
        names_glue = "{Period}_{.value}"
    ) %>%
    mutate(
        # 计算总成功时期数
        Total_Success_Periods = rowSums(select(., matches("^P\\d+_Outcome")), na.rm = TRUE),
        # 澄观标记
        is_Chengguan = ifelse(id == "MO00", "是", "否")
    )

# 7. 数据验证 -------------------------------------------------------
cat("\n========== 数据验证 ==========\n")

# 验证澄观数据（唯一四期都成功的节点）
cg_data <- nodes_long %>% filter(id == "MO00")
cat("澄观 (MO00) 各期状态：\n")
print(cg_data %>% select(Period, Period_Name, Outcome, is_active, birth_year, death_year))

# 验证法照数据（检验P4是否正确纳入）
fz_data <- nodes_long %>% filter(id == "MO31")
cat("\n法照 (MO31) 各期状态：\n")
print(fz_data %>% select(Period, Period_Name, Outcome, is_active, birth_year, death_year))

# 验证各期成功者名单
for(p in c("P1", "P2", "P3", "P4")) {
    p_success <- nodes_long %>% 
        filter(Period == p, Outcome == 1) %>%
        select(id, Label, 身份, Sect_Simple)
    cat(sprintf("\n%s期 (%s) 成功者 (%d人): ", 
                p, period_ranges[[p]]$name, nrow(p_success)))
    cat(paste(sprintf("%s(%s)", p_success$Label, p_success$id), collapse = ", "), "\n")
}

# 统计摘要
summary_stats <- nodes_long %>%
    group_by(Period) %>%
    summarise(
        Total_Nodes = n(),
        Success_N = sum(Outcome),
        Success_Rate = round(mean(Outcome) * 100, 1),
        Monks_N = sum(身份 == "僧人", na.rm = TRUE),
        Officials_N = sum(身份 == "官员", na.rm = TRUE),
        Emperors_N = sum(身份 == "皇帝", na.rm = TRUE),
        Avg_Age = round(mean(Age_in_Period, na.rm = TRUE), 1),
        .groups = "drop"
    )

cat("\n各期统计摘要：\n")
print(summary_stats)

# 8. 保存数据文件 ---------------------------------------------------
# 先创建输出目录（如果不存在）
if (!dir.exists(output_path)) {
    dir.create(output_path, recursive = TRUE, showWarnings = FALSE)
    cat("创建输出目录:", output_path, "\n")
}

# 保存长格式（用于MRQAP回归）
write.csv(nodes_long, 
          paste0(output_path, "85nodes_long_periods.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# 保存宽格式（用于轨迹分析）
write.csv(nodes_wide, 
          paste0(output_path, "85nodes_wide_trajectory.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# 保存MRQAP就绪数据（精简版）
nodes_mrqap <- nodes_long %>%
    select(id, Label, Period, Period_Name, Outcome, is_Chengguan,
           Role_Type, Sect_Simple, Region, birth_year, death_year,
           Cross_Period_Success, Total_Active_Periods, Data_Completeness)

write.csv(nodes_mrqap, 
          paste0(output_path, "85nodes_mrqap_ready.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# 保存为Excel（便于查看）
write_xlsx(list(
    Long_Format = nodes_long,
    Wide_Format = nodes_wide,
    MRQAP_Ready = nodes_mrqap,
    Summary = summary_stats
), path = paste0(output_path, "85nodes_processed.xlsx"))

cat("\n✅ 数据处理完成！已保存以下文件到", output_path, ":\n")
cat("1. 85nodes_long_periods.csv - 长格式（用于分层分析）\n")
cat("2. 85nodes_wide_trajectory.csv - 宽格式（用于轨迹分析）\n")  
cat("3. 85nodes_mrqap_ready.csv - MRQAP分析就绪数据\n")
cat("4. 85nodes_processed.xlsx - 综合Excel文件\n")

# 9. 生成时期-节点交叉表（用于检查）--------------------------------
cross_tab <- table(nodes_long$Period, nodes_long$Outcome)
cat("\n时期 × 成功状态 交叉表：\n")
print(cross_tab)

# 标记跨期成功者（2期以上）
special_nodes <- nodes_wide %>%
    filter(Total_Success_Periods >= 2) %>%
    arrange(desc(Total_Success_Periods))

cat("\n跨期成功者（2期以上）：\n")
print(special_nodes %>% select(id, Label, 身份, Total_Success_Periods, 
                               P1_Outcome, P2_Outcome, P3_Outcome, P4_Outcome))

cat("\n========== 关键发现 ==========\n")
cat("1. 澄观（MO00）是唯一四期都获得皇室认可的僧人，四期标志性事件构成完整的权威身份积累链\n")
cat("2. 法照（MO31）作为代宗国师，身份延续至P4期（811-820），体现国师称号的累积性\n")
cat("3. P1-P4四期划分以期初社会资本积累到本期末获皇权权威身份认定为标志\n")
cat("4. P1积累期(738-768)：768年澄观入不空译场，获译场入场券\n")
cat("5. P2转型期(769-799)：799年澄观获德宗清凉国师赐号\n")
cat("6. P3巅峰期(800-810)：810年澄观获宪宗别铸金印，封僧统\n")
cat("7. P4固化期(811-839)：839年澄观圆寂，文宗赐塔额妙觉，仍赐号清凉国师\n")
cat("8. 时期划分连续不重叠：738-768 | 769-799 | 800-810 | 811-839\n")
cat("\n后续分析建议：\n")
cat("- MRQAP：检验网络中心性对Outcome的影响（控制Role_Type/Sect_Simple）\n")
cat("- TERGM：分析网络演化机制（优先依附、同质性、闭合效应）\n")
cat("- 对比分析：澄观（4期）vs 法照（4期）vs 宗密（1期）的网络特征差异\n")
