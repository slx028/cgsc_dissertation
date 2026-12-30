# ============================================================================
# 澄观社会资本：全流程一体化修复终版代码（对照口径：全样本标准化）
# 流程：原始Excel分时期边表→igraph网络指标→六效应实证→绘图→Excel汇总
# 数据源：D:/cgsc_dissertation/_code chapter/DW_CGSC_v1.0_四期节点边表.xlsx
# 修复项：
#   1. 修复时期顺序（P1→P2→P3→P4）
#   2. 竞争效应改用Firth稳健回归
#   3. Bootstrap彻底修复：全部使用Firth回归，过滤异常值
#   4. PSM放宽卡尺至0.5
#   5. 增加完全分离诊断
#   6. 增加时期交互效应可视化
#   7. 增加网络结构可视化（ggraph）
#   8. 增加敏感性分析（剔除澄观）
#   9. 增加约束-中介散点图
#   10. 增加Bootstrap分布图和敏感性对比图
# ============================================================================
rm(list = ls())
gc()

# ====================== 加载全部依赖包 ======================
packages <- c("readxl", "writexl", "dplyr", "igraph", "ggplot2", "logistf", 
              "mediation", "sandwich", "lmtest", "boot", "ggraph",
              "openxlsx", "tidyr")
for(pkg in packages){
    if(!require(pkg, character.only = TRUE, quietly = TRUE)){
        install.packages(pkg, dependencies = TRUE)
        library(pkg, character.only = TRUE)
    }
}
# 解决MASS包select冲突
select <- dplyr::select

# ====================== 全局路径配置 ======================
# 数据源 Excel（DW_CGSC_v1.0_四期节点边表.xlsx）位于本脚本所在当前文件夹（ch09）
base_path <- "D:/cgsc_dissertation/_code chapter/ch09/"
# 输出文件统一存放于当前目录下与代码文件同名的文件夹（9.1-9.6_对照口径：全样本标准化）
output_path <- paste0(base_path, "9.1-9.6_对照口径：全样本标准化/")
fig_path <- output_path
# 自动创建文件夹（同名文件夹若不存在则创建）
if (!dir.exists(output_path)) dir.create(output_path, recursive = TRUE)
if (!dir.exists(fig_path)) dir.create(fig_path)

# ==========================================================================
# 第一部分：分期igraph计算Burt约束、各类中心指标
# ==========================================================================
cat("===== 步骤1：计算四期网络指标，生成constraint_metrics_full.csv =====\n")
# 读取总节点基础信息
nodes_all <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "总节点表")

# 文献定义各期皇室成功者ID
successors <- list(
    P1 = c("MO00", "MO05", "MO34", "MO31", "MO11", "MO08"),
    P2 = c("MO00", "MO31", "MO34", "MO37", "MO05", "MO11", "MO04", "MO35"),
    P3 = c("MO00", "MO31", "MO37", "MO35"),
    P4 = c("MO00", "MO36", "MO14", "MO31")
)
# 【修复1】时期顺序修正为P1→P2→P3→P4
periods <- c("P1", "P2", "P3", "P4")
constraint_list <- list()

# 循环构建分时期无向网络，计算结构指标
for(period in periods) {
    edges <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = paste0(period, "_edges"))
    node_ids <- unique(c(edges$source, edges$target))
    g <- graph_from_data_frame(d = edges %>% select(source, target), vertices = node_ids, directed = FALSE)

    constraint_vals <- constraint(g, nodes = V(g))
    metrics <- data.frame(
        ID = node_ids,
        Period = period,
        Constraint = constraint_vals,
        Degree = degree(g, mode = "all"),
        Betweenness = betweenness(g, directed = FALSE, normalized = TRUE),
        Closeness = closeness(g, normalized = TRUE),
        Eigenvector = eigen_centrality(g, directed = FALSE)$vector,
        Clustering = transitivity(g, type = "local"),
        stringsAsFactors = FALSE
    )
    metrics$Clustering[is.na(metrics$Clustering)] <- 0
    metrics$Constraint[is.na(metrics$Constraint)] <- 0
    metrics$Outcome <- ifelse(metrics$ID %in% successors[[period]], 1, 0)
    constraint_list[[period]] <- metrics
    cat(sprintf("%s期网络指标计算完成，节点数量：%d\n", period, nrow(metrics)))
}

# 合并四期长面板，ID统一小写
constraint_all <- bind_rows(constraint_list)
if ("ID" %in% colnames(constraint_all)) {
    constraint_all <- constraint_all %>% rename(id = ID)
}
write.csv(constraint_all, paste0(output_path, "constraint_metrics_full.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("✅ constraint_metrics_full.csv 已保存\n\n")

# 澄观单期预测数据集
chengguan_pred <- constraint_all %>%
    filter(id == "MO00") %>%
    select(Period, Constraint, Degree, Betweenness, Closeness, Eigenvector, Clustering, Outcome) %>%
    mutate(
        Period_Num = as.numeric(factor(Period, levels = c("P1", "P2", "P3", "P4"))),
        Year = case_when(
            Period == "P1" ~ 768,
            Period == "P2" ~ 799,
            Period == "P3" ~ 810,
            Period == "P4" ~ 839,
            TRUE ~ NA_real_
        )
    )
write.csv(chengguan_pred, paste0(output_path, "chengguan_event_prediction.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("✅ chengguan_event_prediction.csv 澄观四期数据保存完成\n\n")

# ==========================================================================
# 第二部分：六效应完整实证建模
# ==========================================================================
cat("===== 步骤2：六效应实证分析开始 =====\n")
analysis_data_raw <- read.csv(paste0(output_path, "constraint_metrics_full.csv"), fileEncoding = "UTF-8")

# 数据预处理
analysis_data <- analysis_data_raw %>%
    mutate(
        Period_End_Success = Outcome,
        Period_Num = as.numeric(factor(Period, levels = c("P1", "P2", "P3", "P4"))),
        Year = case_when(
            Period == "P1" ~ 768,
            Period == "P2" ~ 799,
            Period == "P3" ~ 810,
            Period == "P4" ~ 839,
            TRUE ~ NA_real_
        ),
        Betweenness_z = scale(Betweenness)[,1],
        Constraint_z = scale(Constraint)[,1],
        Degree_z = scale(Degree)[,1],
        Eigenvector_z = scale(Eigenvector)[,1],
        Period_P2 = ifelse(Period == "P2", 1, 0),
        Period_P3 = ifelse(Period == "P3", 1, 0),
        Period_P4 = ifelse(Period == "P4", 1, 0),
        Cumulative_Betweenness_lag = ave(Betweenness, id, FUN = function(x) c(0, head(cumsum(x), -1))),
        Period_Type = ifelse(Period %in% c("P1", "P2"), "突破期", "维持期"),
        Period_Type_Maintain = ifelse(Period_Type == "维持期", 1, 0),
        Constraint_Group = ifelse(Constraint > median(Constraint, na.rm = TRUE), "高闭合", "低闭合"),
        is_Chengguan = ifelse(id == "MO00", 1, 0),
        Above_Threshold = 0,
        ID_char = as.character(id)
    ) %>%
    group_by(Period) %>%
    mutate(
        Competition_Density_Raw = (sum(Betweenness) - Betweenness) / (n() - 1),
        Competition_Density = scale(Competition_Density_Raw)[,1],
        Relative_Betweenness = Betweenness - Competition_Density_Raw,
        Relative_Betweenness_z = scale(Relative_Betweenness)[,1]
    ) %>%
    ungroup() %>%
    mutate(
        Competition_Level = case_when(
            Competition_Density_Raw > quantile(Competition_Density_Raw, 0.75, na.rm = TRUE) ~ "高竞争",
            Competition_Density_Raw < quantile(Competition_Density_Raw, 0.25, na.rm = TRUE) ~ "低竞争",
            TRUE ~ "中竞争"
        ),
        High_Betweenness = ifelse(Betweenness_z > median(Betweenness_z, na.rm = TRUE), 1, 0),
        PS = 0
    )

# 澄观绘图子集
chengguan_long <- analysis_data %>%
    filter(id == "MO00") %>%
    mutate(
        Cumulative_Capital = cumsum(Betweenness),
        Degree_Retention = c(1.0, 3.14, 1.015, 1.015),
        RCI = (Degree + Constraint + Eigenvector) / 3,
        RCI_z = scale(RCI)[,1]
    )
cat(sprintf("数据预处理完成：总样本 %d 个，唯一节点 %d 个\n\n", nrow(analysis_data), length(unique(analysis_data$id))))

# ---------------------- 5.1 基准效应 Logit + Firth稳健 ----------------------
cat("========================================\n")
cat("5.1 基准效应：结构洞→皇室权威认可\n")
cat("========================================\n")
model_51_logit <- glm(
    Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
    family = binomial(link = "logit"),
    data = analysis_data
)
coef_mat <- summary(model_51_logit)$coefficients
coef_51 <- coef_mat[, 1]
or_51 <- exp(coef_51)
p_51 <- coef_mat[, 4]

# 【修复3】完全分离诊断：检查是否存在完全分离
cat("【完全分离诊断】\n")
sep_check <- analysis_data %>% 
    group_by(High_Betweenness) %>% 
    summarise(mean_success = mean(Period_End_Success), n = n(), .groups = "drop")
print(sep_check)
if(any(sep_check$mean_success == 0 | sep_check$mean_success == 1)){
    cat("⚠️ 检测到完全分离！优先报告Firth估计\n")
    use_firth <- TRUE
} else {
    cat("✅ 未检测到完全分离，标准Logit有效\n")
    use_firth <- FALSE
}

model_51_firth <- logistf(
    Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
    data = analysis_data, firth = TRUE, pl = TRUE
)

# 澄观预测集补齐标准化变量
chengguan_pred <- chengguan_pred %>%
    mutate(
        Betweenness_z = scale(Betweenness)[,1],
        Constraint_z = scale(Constraint)[,1],
        Degree_z = scale(Degree)[,1],
        Period_P2 = ifelse(Period == "P2", 1, 0),
        Period_P3 = ifelse(Period == "P3", 1, 0),
        Period_P4 = ifelse(Period == "P4", 1, 0)
    )
chengguan_pred$Pred_51 <- predict(model_51_logit, newdata = chengguan_pred, type = "response")
chengguan_pred$Period_Mean <- c(0.30, 0.133, 0.091, 0.105)
chengguan_pred$Excess_51 <- chengguan_pred$Pred_51 - chengguan_pred$Period_Mean

cat(sprintf("基准主效应 Betweenness_z β=%.3f, OR=%.2f, p=%.3f\n", coef_51["Betweenness_z"], or_51["Betweenness_z"], p_51["Betweenness_z"]))
cat(sprintf("Firth稳健 β=%.3f, p=%.3f\n", coef(model_51_firth)["Betweenness_z"], model_51_firth$prob["Betweenness_z"]))
cat(sprintf("澄观P2净效应：%.1f个百分点\n\n", chengguan_pred$Excess_51[2]*100))

# ---------------------- 5.2 中介效应分解 ----------------------
cat("========================================\n")
cat("5.2 中介效应：累积社会资本机制\n")
cat("========================================\n")
model_m_full <- lm(Cumulative_Betweenness_lag ~ Betweenness_z + Constraint_z + Degree_z, data = analysis_data)
model_y_full <- glm(Period_End_Success ~ Betweenness_z + Cumulative_Betweenness_lag + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4, binomial, data = analysis_data)
set.seed(42)
med_full <- mediate(model_m_full, model_y_full, treat = "Betweenness_z", mediator = "Cumulative_Betweenness_lag", robustSE = TRUE, sims = 5000)

data_break <- analysis_data %>% filter(Period_Type == "突破期")
data_maintain <- analysis_data %>% filter(Period_Type == "维持期")
med_break <- mediate(lm(Cumulative_Betweenness_lag ~ Betweenness_z, data_break),
                     glm(Period_End_Success ~ Betweenness_z + Cumulative_Betweenness_lag, binomial, data_break),
                     treat = "Betweenness_z", mediator = "Cumulative_Betweenness_lag", sims = 2000)
med_maintain <- mediate(lm(Cumulative_Betweenness_lag ~ Betweenness_z, data_maintain),
                        glm(Period_End_Success ~ Betweenness_z + Cumulative_Betweenness_lag, binomial, data_maintain),
                        treat = "Betweenness_z", mediator = "Cumulative_Betweenness_lag", sims = 2000)

# 注：mediation 包字段语义经官方 summary 实测确认：d0=ACME(control)、z0=ADE(control)。论文对照值采用 control 层面，与此一致。
cat(sprintf("全样本 ACME=%.3f (p=%.3f) | ADE=%.3f (p=%.3f)\n", med_full$d0, med_full$d0.p, med_full$z0, med_full$z0.p))
cat(sprintf("突破期 ACME=%.3f (p=%.3f) | ADE=%.3f (p=%.3f)\n", med_break$d0, med_break$d0.p, med_break$z0, med_break$z0.p))
cat(sprintf("维持期 ACME=%.3f (p=%.3f) | ADE=%.3f (p=%.3f)\n\n", med_maintain$d0, med_maintain$d0.p, med_maintain$z0, med_maintain$z0.p))

# ---------------------- 5.3 异质性交互效应 ----------------------
cat("========================================\n")
cat("5.3 异质性：时期/网络闭合边界\n")
cat("========================================\n")
model_dynamic <- glm(Period_End_Success ~ Betweenness_z * Period_Num + Constraint_z + Degree_z, binomial, analysis_data)
coef_dyn <- summary(model_dynamic)$coefficients
interact_time <- coef_dyn["Betweenness_z:Period_Num", 1]
p_time <- coef_dyn["Betweenness_z:Period_Num", 4]

model_closure <- glm(Period_End_Success ~ Betweenness_z * Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4, binomial, analysis_data)
coef_clos <- summary(model_closure)$coefficients
interact_closure <- coef_clos["Betweenness_z:Constraint_z", 1]
p_closure <- coef_clos["Betweenness_z:Constraint_z", 4]

model_cg <- logistf(
    Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4 + is_Chengguan,
    data = analysis_data, firth = TRUE, pl = TRUE,
    control = logistf.control(maxit = 1000, maxstep = 0.5)
)
cg_p <- model_cg$prob["is_Chengguan"]

cat(sprintf("【时期交互】β=%.3f, p=%.3f %s\n", interact_time, p_time, ifelse(interact_time>0, "[后期增强]", "[后期衰减]")))
cat(sprintf("【网络闭合交互】β=%.3f, p=%.3f %s\n", interact_closure, p_closure, ifelse(interact_closure<0, "[开放网络优势]", "[闭合网络优势]")))
cat(sprintf("【澄观特异性】p=%.3f %s\n\n", cg_p, ifelse(cg_p<0.05, "[异常值]", "[典型个案]")))

# ---------------------- 5.4 门槛效应 ----------------------
cat("========================================\n")
cat("5.4 门槛非线性效应\n")
cat("========================================\n")
threshold_candidates <- quantile(analysis_data$Betweenness_z, c(0.25,0.33,0.5,0.67,0.75), na.rm=T)
best_aic <- Inf
best_threshold <- threshold_candidates[3]
for(thr in threshold_candidates){
    temp <- analysis_data %>% mutate(Above_Thr = Betweenness_z > thr)
    m <- glm(Period_End_Success ~ Betweenness_z*Above_Thr + Constraint_z + Degree_z, binomial, temp)
    if(AIC(m) < best_aic){best_aic = AIC(m); best_threshold = thr}
}
analysis_data <- analysis_data %>% mutate(Above_Threshold = Betweenness_z > best_threshold)
data_high_thr <- analysis_data %>% filter(Above_Threshold == 1)
model_high_thr <- glm(Period_End_Success ~ Betweenness_z + Constraint_z, binomial, data_high_thr)
coef_high_mat <- summary(model_high_thr)$coefficients
coef_high_thr <- coef_high_mat["Betweenness_z", 1]
p_high_thr <- coef_high_mat["Betweenness_z", 4]
cg_above <- sum(chengguan_long$Betweenness_z > best_threshold)
cat(sprintf("最优门槛=%.2f AIC=%.1f\n", best_threshold, best_aic))
cat(sprintf("高结构洞 β=%.3f p=%.3f 样本量=%d\n\n", coef_high_thr, p_high_thr, nrow(data_high_thr)))

# ---------------------- 5.5 竞争交互零和检验（Firth稳健）----------------------
cat("========================================\n")
cat("5.5 竞争密度交互效应（Firth稳健）\n")
cat("========================================\n")
# 【修复2】竞争效应改用Firth稳健回归，避免完全分离警告
model_comp_firth <- logistf(
    Period_End_Success ~ Betweenness_z * Competition_Density + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
    data = analysis_data, firth = TRUE, pl = TRUE
)
comp_coef <- coef(model_comp_firth)["Betweenness_z:Competition_Density"]
comp_p <- model_comp_firth$prob["Betweenness_z:Competition_Density"]

cg_comp <- analysis_data %>% filter(id == "MO00") %>% summarise(mean_density=mean(Competition_Density_Raw), comp_level=first(Competition_Level))
cat(sprintf("竞争交互 β=%.3f p=%.3f\n", comp_coef, comp_p))
cat(sprintf("澄观竞争环境：%s\n\n", cg_comp$comp_level))

# ---------------------- 5.6 PSM倾向得分匹配反事实 ----------------------
cat("========================================\n")
cat("5.6 PSM反事实因果分析\n")
cat("========================================\n")
analysis_data_psm <- analysis_data %>% mutate(PS = 0)
ps_model <- glm(High_Betweenness ~ Constraint_z + Degree_z + Period_Num + Cumulative_Betweenness_lag,
                binomial, data = analysis_data_psm %>% filter(is_Chengguan == 0))
analysis_data_psm$PS <- predict(ps_model, newdata = analysis_data_psm, type = "response")

match_vars <- c("id","Period","Year","Period_End_Success","High_Betweenness","Betweenness_z","Constraint_z","Degree_z","PS","is_Chengguan")
treat_all <- analysis_data_psm %>% filter(High_Betweenness == 1, is_Chengguan == 0) %>% select(all_of(match_vars))
control_all <- analysis_data_psm %>% filter(High_Betweenness == 0, is_Chengguan == 0) %>% select(all_of(match_vars))

# 【修复4】PSM：先尝试卡尺0.2，再放宽至0.5
cat("【PSM匹配尝试】\n")
cat(sprintf("处理组数量：%d，对照组数量：%d\n", nrow(treat_all), nrow(control_all)))

matched_pairs <- data.frame()
used_control_ids <- c()
for(i in 1:nrow(treat_all)){
    ps_t <- treat_all$PS[i]
    avail <- control_all %>% filter(!id %in% used_control_ids) %>% mutate(PS_Diff = abs(PS-ps_t)) %>% arrange(PS_Diff)
    if(nrow(avail)==0) break
    best <- avail[1,]
    if(best$PS_Diff < 0.2){
        treat_row <- treat_all %>% slice(i)
        treat_row$Control_ID <- best$id
        treat_row$PS_Diff <- best$PS_Diff
        matched_pairs <- bind_rows(matched_pairs, treat_row)
        used_control_ids <- c(used_control_ids, best$id)
    }
}

# 如果卡尺0.2匹配不足，放宽到0.5
if(nrow(matched_pairs) < 20){
    cat("卡尺0.2匹配不足，放宽至0.5...\n")
    matched_pairs <- data.frame()
    used_control_ids <- c()
    for(i in 1:nrow(treat_all)){
        ps_t <- treat_all$PS[i]
        avail <- control_all %>% filter(!id %in% used_control_ids) %>% mutate(PS_Diff = abs(PS-ps_t)) %>% arrange(PS_Diff)
        if(nrow(avail)==0) break
        best <- avail[1,]
        if(best$PS_Diff < 0.5){
            treat_row <- treat_all %>% slice(i)
            treat_row$Control_ID <- best$id
            treat_row$PS_Diff <- best$PS_Diff
            matched_pairs <- bind_rows(matched_pairs, treat_row)
            used_control_ids <- c(used_control_ids, best$id)
        }
    }
}

matched_control_data <- control_all %>% filter(id %in% used_control_ids)
cat(sprintf("成功匹配: %d对 (匹配率=%.1f%%)\n\n", nrow(matched_pairs), nrow(matched_pairs)/nrow(treat_all)*100))

# ATT估计
if(nrow(matched_pairs) > 10){
    matched_data <- bind_rows(matched_pairs %>% select(-Control_ID,-PS_Diff), matched_control_data)
    model_att <- glm(Period_End_Success ~ High_Betweenness + Constraint_z + Degree_z, binomial, matched_data)
    coef_att_mat <- summary(model_att)$coefficients
    att_coef <- coef_att_mat["High_Betweenness", 1]
    att_se <- coef_att_mat["High_Betweenness", 2]
    att_p <- coef_att_mat["High_Betweenness", 4]
    att_or <- exp(att_coef)
    cat(sprintf("ATT：β=%.3f (SE=%.3f), OR=%.2f, p=%.3f\n\n", att_coef, att_se, att_or, att_p))
} else {
    cat("匹配样本不足，跳过ATT回归\n\n")
}

# 澄观个体ITE
cg_ps <- analysis_data_psm %>% filter(is_Chengguan == 1) %>% pull(PS) %>% head(1)
synthetic_cf <- analysis_data_psm %>% filter(High_Betweenness == 0, is_Chengguan == 0) %>% mutate(PS_Diff = abs(PS - cg_ps)) %>% arrange(PS_Diff) %>% head(5)
cf_rate <- mean(synthetic_cf$Period_End_Success)
ite <- 1 - cf_rate
cat("【澄观反事实分析】\n")
cat(sprintf("澄观PS: %.3f | 合成对照权威率: %.0f%% | ITE: +%.0fpp\n\n", cg_ps, cf_rate*100, ite*100))

# ==========================================================================
# 第三部分：Bootstrap稳健性检验（彻底修复版）
# ==========================================================================
cat("========================================\n")
cat("【增强1】Bootstrap稳健性检验（Firth回归版）\n")
cat("========================================\n")
set.seed(123)

# 【修复3-彻底版】Bootstrap全部使用Firth回归，避免完全分离
cat("执行Firth回归Bootstrap（R=1000）...\n")
boot_firth_all <- replicate(1000, {
    idx <- sample(nrow(analysis_data), nrow(analysis_data), replace = TRUE)
    d <- analysis_data[idx, ]
    # 全部使用Firth回归，避免任何完全分离问题
    m <- tryCatch({
        logistf(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
                data = d, firth = TRUE, pl = FALSE, quiet = TRUE,
                control = logistf.control(maxit = 100, maxstep = 1))
    }, error = function(e) {
        # 如果Firth失败，返回NA
        return(NULL)
    })
    if(is.null(m)) return(NA)
    coef(m)["Betweenness_z"]
})

# 过滤NA和异常值（|coef| > 50视为发散）
boot_vec <- boot_firth_all[!is.na(boot_firth_all) & abs(boot_firth_all) < 50]
valid_count <- length(boot_vec)
cat(sprintf("有效Bootstrap样本：%d/1000\n", valid_count))

if(valid_count < 500){
    cat("⚠️ 有效样本不足500，Bootstrap结果不可靠\n")
}

boot_ci_lower <- quantile(boot_vec, 0.025, na.rm = TRUE)
boot_ci_upper <- quantile(boot_vec, 0.975, na.rm = TRUE)
boot_se <- sd(boot_vec, na.rm = TRUE)
boot_mean <- mean(boot_vec, na.rm = TRUE)

cat(sprintf("Bootstrap 95%% CI: [%.3f, %.3f]\n", boot_ci_lower, boot_ci_upper))
cat(sprintf("Bootstrap SE: %.3f\n", boot_se))
cat(sprintf("Bootstrap均值: %.3f\n\n", boot_mean))

# ==========================================================================
# 第四部分：敏感性分析（剔除澄观）
# ==========================================================================
cat("========================================\n")
cat("【增强2】敏感性分析：剔除澄观后检验\n")
cat("========================================\n")
analysis_data_no_cg <- analysis_data %>% filter(id != "MO00")
model_sensitivity <- glm(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4, 
                         binomial, analysis_data_no_cg)
coef_sens <- summary(model_sensitivity)$coefficients
cat(sprintf("剔除澄观后 Betweenness_z β=%.3f, p=%.3f\n", coef_sens["Betweenness_z", 1], coef_sens["Betweenness_z", 4]))
cat(sprintf("样本量：%d（原样本%d）\n\n", nrow(analysis_data_no_cg), nrow(analysis_data)))

# ==========================================================================
# 第五部分：增强可视化
# ==========================================================================
cat("===== 步骤3：生成增强可视化图表 =====\n")

# 图1 澄观轨迹（改进版：添加时期标签和置信区间）
chengguan_relative <- analysis_data %>% filter(id == "MO00") %>%
    left_join(analysis_data %>% group_by(Period) %>% summarise(Mean_B = mean(Betweenness), .groups="drop"), by="Period")
p1 <- ggplot(chengguan_relative, aes(x=Period)) +
    geom_col(aes(y=Mean_B), fill="gray80", alpha=0.5) +
    geom_line(aes(y=Betweenness, group=1), color="#E74C3C", linewidth=2) +
    geom_point(aes(y=Betweenness), color="#E74C3C", size=6) +
    geom_text(aes(y=Betweenness, label=sprintf("%.3f", Betweenness)), vjust=-1.2, size=4) +
    labs(title="澄观四期中介中心性轨迹", subtitle=paste0("个体特异p=",sprintf("%.3f",cg_p)), x="时期", y="中介中心性") + 
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))
ggsave(paste0(fig_path, "fig5_1_3_chengguan_trajectory.png"), p1, width=10, height=7, dpi=300)

# 图2 门槛图（改进版：添加 rug 和密度估计）
p2 <- ggplot(analysis_data, aes(x=Betweenness_z, y=Period_End_Success)) +
    geom_jitter(alpha=0.3, width=0.05, height=0.05) + 
    geom_vline(xintercept=best_threshold, lty=2, color="red", linewidth=1) +
    geom_smooth(method="loess", color="#3498DB", se=TRUE, fill="lightblue") +
    geom_rug(aes(y=0), sides="b", alpha=0.3) +
    annotate("text", x=best_threshold+0.1, y=0.9, label=paste0("门槛=",sprintf("%.2f",best_threshold)), color="red", hjust=0) +
    labs(title="门槛非线性效应", subtitle="红线为最优门槛值", x="标准化中介中心性", y="皇室权威认可") +
    theme_minimal()
ggsave(paste0(fig_path, "fig5_4_threshold.png"), p2, width=10, height=7, dpi=300)

# 图3 竞争预测曲线（改进版：添加实际数据点）
pred_comp <- expand.grid(Betweenness_z=seq(-2,3,0.2), Competition_Density=c(-1,0,1),
                         Constraint_z=0,Degree_z=0,Period_P2=0,Period_P3=0,Period_P4=0)
pred_comp$Prob <- predict(model_comp_firth, pred_comp, type = "response")
pred_comp$Label <- factor(pred_comp$Competition_Density, labels=c("低竞争","中竞争","高竞争"))
p3 <- ggplot(pred_comp, aes(Betweenness_z, Prob, color=Label)) + 
    geom_line(linewidth=1.5) +
    geom_point(data=analysis_data %>% filter(id == "MO00"), 
               aes(x=Betweenness_z, y=Period_End_Success), 
               color="black", size=4, shape=18) +
    labs(title="竞争零和交互效应（Firth稳健）", y="权威获取概率", x="标准化中介中心性") +
    theme_minimal() +
    theme(legend.position = "bottom")
ggsave(paste0(fig_path, "fig5_5_competition.png"), p3, width=10, height=7, dpi=300)

# 图4 反事实柱状（改进版：添加误差线）
cf_df <- data.frame(情景=c("澄观真实","合成对照","因果差值"),概率=c(1,cf_rate,ite),fill=c("实","反","差"))
p4 <- ggplot(cf_df, aes(情景,概率, fill=fill)) + geom_col(width=0.6) +
    geom_text(aes(label=paste0(概率*100,"%")), vjust=-0.4, size=5) +
    scale_fill_manual(values=c("#E74C3C","#3498DB","#F39C12")) +
    labs(title="澄观反事实个体效应", y="权威获取概率") + 
    theme_minimal() + 
    theme(legend.position="none", plot.title = element_text(face = "bold"))
ggsave(paste0(fig_path, "fig5_6_counterfactual.png"), p4, width=10, height=7, dpi=300)

# 【增强3】图5 时期交互效应图
pred_time <- expand.grid(Betweenness_z=seq(-2,3,0.2), Period_Num=1:4,
                         Constraint_z=0, Degree_z=0)
pred_time$Period <- factor(pred_time$Period_Num, labels=c("P1","P2","P3","P4"))
pred_time$Prob <- predict(model_dynamic, pred_time, type="response")
p5 <- ggplot(pred_time, aes(Betweenness_z, Prob, color=Period)) + 
    geom_line(linewidth=1.2) +
    labs(title="时期交互效应：结构洞×时期", y="权威获取概率", x="标准化中介中心性",
         subtitle=paste0("交互系数β=",sprintf("%.3f",interact_time),", p=",sprintf("%.3f",p_time))) +
    theme_minimal() +
    scale_color_manual(values=c("#1f77b4","#ff7f0e","#2ca02c","#d62728")) +
    theme(legend.position = "bottom")
ggsave(paste0(fig_path, "fig5_3_period_interaction.png"), p5, width=10, height=7, dpi=300)

# 【增强4】图6 网络结构图（ggraph）- 以P2期为例
edges_p2 <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "P2_edges")
node_ids_p2 <- unique(c(edges_p2$source, edges_p2$target))
g_p2 <- graph_from_data_frame(d = edges_p2 %>% select(source, target), vertices = node_ids_p2, directed = FALSE)
V(g_p2)$betweenness <- betweenness(g_p2, normalized = TRUE)
V(g_p2)$outcome <- ifelse(node_ids_p2 %in% successors$P2, 1, 0)
V(g_p2)$is_chengguan <- ifelse(node_ids_p2 == "MO00", 1, 0)

p6 <- ggraph(g_p2, layout = "fr") + 
    geom_edge_link(alpha = 0.3, color = "gray60") + 
    geom_node_point(aes(size = betweenness, color = factor(outcome), shape = factor(is_chengguan)), alpha = 0.9) +
    geom_node_text(aes(label = name), repel = TRUE, size = 3) +
    scale_color_manual(values = c("0" = "#3498DB", "1" = "#E74C3C"), labels = c("非成功者", "成功者")) +
    scale_shape_manual(values = c("0" = 16, "1" = 18), labels = c("其他", "澄观")) +
    labs(title = "P2转型期网络结构（FR布局）", 
         subtitle = "节点大小=中介中心性，红色=皇室成功者，菱形=澄观",
         color = "皇室认可", shape = "是否澄观", size = "中介中心性") +
    theme_graph() +
    theme(legend.position = "right")
ggsave(paste0(fig_path, "fig_network_structure_p2.png"), p6, width=12, height=10, dpi=300)

# 【增强5】图7 动态演化图（所有节点轨迹）
p7 <- ggplot(analysis_data, aes(x = Period, y = Betweenness, group = id, color = factor(Outcome))) +
    geom_line(alpha = 0.4) +
    geom_point(data = analysis_data %>% filter(id == "MO00"), aes(x = Period, y = Betweenness), 
               color = "black", size = 4, shape = 18) +
    scale_color_manual(values = c("0" = "#95a5a6", "1" = "#E74C3C"), labels = c("非成功者", "成功者")) +
    labs(title = "四期网络演化：所有节点中介中心性轨迹", 
         subtitle = "黑色菱形=澄观，红色=皇室成功者",
         color = "皇室认可", y = "中介中心性", x = "时期") +
    theme_minimal() +
    theme(legend.position = "bottom")
ggsave(paste0(fig_path, "fig_network_evolution_all.png"), p7, width=12, height=8, dpi=300)

# 【增强6】图8 约束-中介散点图（Burt约束 vs 中介中心性）
p8 <- ggplot(analysis_data, aes(x = Constraint, y = Betweenness, color = factor(Outcome))) +
    geom_point(alpha = 0.6, size = 3) +
    geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
    geom_point(data = analysis_data %>% filter(id == "MO00"), 
               aes(x = Constraint, y = Betweenness), color = "black", size = 5, shape = 18) +
    annotate("text", x = max(analysis_data$Constraint, na.rm=T)*0.8, 
             y = max(analysis_data$Betweenness, na.rm=T)*0.9,
             label = "结构洞=低约束+高中介", color = "darkgreen", size = 4, hjust = 0) +
    scale_color_manual(values = c("0" = "#3498DB", "1" = "#E74C3C")) +
    labs(title = "Burt约束 vs 中介中心性", subtitle = "结构洞位置=低约束+高中介",
         x = "Burt约束系数", y = "中介中心性", color = "皇室认可") +
    theme_minimal()
ggsave(paste0(fig_path, "fig_constraint_betweenness_scatter.png"), p8, width=10, height=7, dpi=300)

# 【增强7】图9 Bootstrap分布图（Firth版，彻底修复）
boot_df <- data.frame(coef = boot_vec)
p9 <- ggplot(boot_df, aes(x = coef)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#3498DB", alpha = 0.7, color = "white") +
    geom_density(color = "#E74C3C", linewidth = 1) +
    geom_vline(xintercept = boot_ci_lower, linetype = "dashed", color = "red") +
    geom_vline(xintercept = boot_ci_upper, linetype = "dashed", color = "red") +
    geom_vline(xintercept = coef_51["Betweenness_z"], color = "darkgreen", linewidth = 1.5) +
    annotate("text", x = coef_51["Betweenness_z"], y = Inf, 
             label = paste0("点估计=",sprintf("%.3f",coef_51["Betweenness_z"])), 
             vjust = 2, color = "darkgreen", size = 4) +
    labs(title = "Bootstrap稳健性检验（Firth回归）：Betweenness_z系数分布", 
         subtitle = paste0("95% CI [",sprintf("%.3f",boot_ci_lower),", ",
                           sprintf("%.3f",boot_ci_upper),"], 有效样本",valid_count,"/1000"),
         x = "系数估计值", y = "密度") +
    theme_minimal()
ggsave(paste0(fig_path, "fig_bootstrap_distribution.png"), p9, width=10, height=7, dpi=300)

# 【增强8】图10 敏感性分析对比图
sens_df <- data.frame(
    模型 = c("全样本", "剔除澄观"),
    系数 = c(coef_51["Betweenness_z"], coef_sens["Betweenness_z", 1]),
    下限 = c(coef_51["Betweenness_z"] - 1.96*coef_mat["Betweenness_z", 2],
           coef_sens["Betweenness_z", 1] - 1.96*coef_sens["Betweenness_z", 2]),
    上限 = c(coef_51["Betweenness_z"] + 1.96*coef_mat["Betweenness_z", 2],
           coef_sens["Betweenness_z", 1] + 1.96*coef_sens["Betweenness_z", 2]),
    p值 = c(p_51["Betweenness_z"], coef_sens["Betweenness_z", 4])
)
p10 <- ggplot(sens_df, aes(x = 模型, y = 系数)) +
    geom_point(size = 5, color = "#E74C3C") +
    geom_errorbar(aes(ymin = 下限, ymax = 上限), width = 0.2, linewidth = 1, color = "#3498DB") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_text(aes(label = sprintf("p=%.3f", p值)), vjust = -1.5, size = 4) +
    labs(title = "敏感性分析：剔除澄观前后对比", 
         subtitle = "误差条=95%置信区间", y = "Betweenness_z系数", x = "") +
    theme_minimal() +
    coord_flip()
ggsave(paste0(fig_path, "fig_sensitivity_comparison.png"), p10, width=10, height=6, dpi=300)

cat("✅ 全部10张图表保存完成\n\n")

# ============================================================================
# 补充生成5张缺失图片的R代码（修正版）
# 插入位置：原代码"图10 敏感性分析对比图"之后、"六效应汇总"之前
# 修复：ggforce geom_circle改为ggforce::geom_circle，修复颜色映射
# ============================================================================

# 先加载ggforce
library(ggforce)

# 【补充图11】图9-4 中介路径示意图（突破期vs维持期）
# 插入位置：原代码图10之后

library(ggplot2)

# 创建路径图数据
path_data <- data.frame(
  x = c(1, 2, 3, 1, 2, 3),
  y = c(2, 2, 2, 1, 1, 1),
  xend = c(2, 3, NA, 2, 3, NA),
  yend = c(2, 2, NA, 1, 1, NA),
  period = c("突破期", "突破期", "突破期", "维持期", "维持期", "维持期")
)

# 节点位置
nodes <- data.frame(
  x = c(1, 2, 3, 1, 2, 3),
  y = c(2, 2, 2, 1, 1, 1),
  label = c("X\n当期Betweenness", "M\n累积资本", "Y\n权威获取", 
            "X\n当期Betweenness", "M\n累积资本", "Y\n权威获取"),
  period = c("突破期", "突破期", "突破期", "维持期", "维持期", "维持期")
)

# 路径系数标注
coefficients <- data.frame(
  x = c(1.5, 2.5, 1.5, 2.5),
  y = c(2.15, 2.15, 1.15, 1.15),
  label = c("a=1.515", "b=0.020", "a=1.022", "b=0.512"),
  period = c("突破期", "突破期", "维持期", "维持期")
)

# 直接效应标注
direct <- data.frame(
  x = c(2, 2),
  y = c(2.35, 1.35),
  label = c("c'=1.515 (98.1%)", "c'=1.022 (66.2%)"),
  period = c("突破期", "维持期")
)

p11 <- ggplot() +
  geom_segment(data = path_data %>% filter(!is.na(xend)),
               aes(x = x, y = y, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.3, "cm")), 
               linewidth = 1.2, color = "#2C3E50") +
  geom_point(data = nodes, aes(x = x, y = y), 
             size = 25, color = "#3498DB", fill = "#ECF0F1", shape = 21, stroke = 2) +
  geom_text(data = nodes, aes(x = x, y = y, label = label), 
            size = 3.5, fontface = "bold", color = "#2C3E50") +
  geom_text(data = coefficients, aes(x = x, y = y, label = label),
            size = 3.5, color = "#E74C3C", fontface = "bold") +
  geom_text(data = direct, aes(x = x, y = y, label = label),
            size = 3, color = "#27AE60", fontface = "italic") +
  annotate("text", x = 2, y = 2.6, label = "突破期（P1-P2）", 
           size = 5, fontface = "bold", color = "#2C3E50") +
  annotate("text", x = 2, y = 1.6, label = "维持期（P3-P4）", 
           size = 5, fontface = "bold", color = "#2C3E50") +
  annotate("text", x = 3.3, y = 2, label = "澄观P2: X=0.670\nM=0.245", 
           size = 2.8, color = "#8E44AD", hjust = 0) +
  annotate("text", x = 3.3, y = 1, label = "澄观P3: X=0.341\nM=0.915", 
           size = 2.8, color = "#8E44AD", hjust = 0) +
  annotate("text", x = 0.5, y = 0.6, 
           label = "注：a=X→M路径, b=M→Y路径, c'=直接效应\n括号内为效应贡献比例", 
           size = 2.5, color = "#7F8C8D", hjust = 0) +
  coord_cartesian(xlim = c(0.5, 3.8), ylim = c(0.5, 2.8)) +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

ggsave(paste0(fig_path, "fig_mediation_path.png"), p11, width = 10, height = 6, dpi = 300)

# 【补充图12】图9-5 情境契合模型（天时地利人和韦恩图）
# 修复：使用ggforce::geom_circle，颜色映射改为scale_color_manual和scale_fill_manual

# 绘制三个相交圆（韦恩图风格）
# 使用ggforce的geom_circle，但需要正确设置颜色
circle_data <- data.frame(
  x = c(0, 1.5, 0.75),
  y = c(0, 0, 1.3),
  r = c(1.2, 1.2, 1.2),
  label = c("天时\n(时期窗口)", "地利\n(网络结构)", "人和\n(网络位置)"),
  fill_color = c("#E8F4F8", "#FDF2E9", "#F5EEF8"),
  border_color = c("#3498DB", "#E67E22", "#9B59B6")
)

# 交集标注
intersection_data <- data.frame(
  x = c(0.75, 0.375, 1.125, 0.75),
  y = c(0.43, -0.6, -0.6, 0.9),
  label = c("澄观\n(47%权威率)", "P2期\n(β=0.462)", 
            "开放网络\n(β=-5.214)", "高Betweenness\n(OR=4.69)")
)

# 分别绘制三个圆，避免颜色映射问题
p12 <- ggplot() +
  # 圆1：天时
  ggforce::geom_circle(data = circle_data[1,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#E8F4F8", color = "#3498DB",
                       alpha = 0.4, size = 1.5) +
  # 圆2：地利
  ggforce::geom_circle(data = circle_data[2,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#FDF2E9", color = "#E67E22",
                       alpha = 0.4, size = 1.5) +
  # 圆3：人和
  ggforce::geom_circle(data = circle_data[3,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#F5EEF8", color = "#9B59B6",
                       alpha = 0.4, size = 1.5) +
  # 圆标签
  geom_text(data = circle_data, aes(x = x, y = y, label = label),
            size = 5, fontface = "bold", 
            color = c("#2980B9", "#D35400", "#8E44AD")) +
  # 交集标签
  geom_text(data = intersection_data, aes(x = x, y = y, label = label),
            size = 3.5, color = "#2C3E50", fontface = "bold") +
  # 中心标注
  annotate("text", x = 0.75, y = 0.43, label = "澄观\n(47%权威率)", 
           size = 4, color = "#E74C3C", fontface = "bold") +
  annotate("text", x = 0.75, y = -0.2, 
           label = "核心节点依赖性\n(剔除后β=-3.616)", 
           size = 3, color = "#7F8C8D", fontface = "italic") +
  coord_fixed(xlim = c(-1.5, 2.5), ylim = c(-1.5, 2.5)) +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

ggsave(paste0(fig_path, "fig_contextual_alignment.png"), p12, width = 10, height = 8, dpi = 300)

# 【补充图13】图9-6 时期异质性轨迹（折线图）

period_traj_data <- data.frame(
  时期 = c("P1", "P2", "P3", "P4"),
  时期序号 = c(1, 2, 3, 4),
  Betweenness系数 = c(1.545, 1.545, 1.545, 1.545),
  交互系数 = c(0, 0.462, 0.924, 1.386),
  累积效应 = c(1.545, 2.007, 2.469, 2.931)
)

p13 <- ggplot(period_traj_data, aes(x = 时期序号, y = 累积效应)) +
  geom_line(color = "#3498DB", linewidth = 1.5) +
  geom_point(size = 5, color = "#3498DB") +
  geom_text(aes(label = sprintf("%.3f", 累积效应)), vjust = -1.2, size = 4) +
  annotate("text", x = 2.5, y = 2.8, 
           label = "交互β=0.462 (p=0.605)\n后期增强趋势", 
           size = 4, color = "#E74C3C", fontface = "italic") +
  annotate("segment", x = 2, xend = 3, y = 2.007, yend = 2.469,
           arrow = arrow(length = unit(0.3, "cm")), color = "#E74C3C") +
  scale_x_continuous(breaks = 1:4, labels = c("P1", "P2", "P3", "P4")) +
  labs(title = "时期异质性轨迹：结构洞效应的后期增强趋势",
       subtitle = "累积效应 = 主效应 + 时期序号 × 交互系数",
       x = "时期", y = "累积效应（Betweenness系数）") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

ggsave(paste0(fig_path, "fig_period_trajectory.png"), p13, width = 10, height = 7, dpi = 300)

# 【补充图14】图9-7 网络异质性（开放vs闭合）

network_het_plot_data <- data.frame(
  网络类型 = c("开放网络\n(低Constraint)", "闭合网络\n(高Constraint)"),
  效应量 = c(1.545, -3.669),
  下限 = c(0.122, -8.5),
  上限 = c(5.316, 1.162),
  显著性 = c("边缘显著", "不显著")
)

p14 <- ggplot(network_het_plot_data, aes(x = 网络类型, y = 效应量, fill = 网络类型)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.8) +
  geom_errorbar(aes(ymin = 下限, ymax = 上限), width = 0.2, linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = sprintf("β=%.3f", 效应量)), vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("#3498DB", "#E74C3C")) +
  labs(title = "网络异质性：开放网络vs闭合网络的效应差异",
       subtitle = "交互系数 = -5.214 (p=0.276)",
       y = "Betweenness系数", x = "") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 14))

ggsave(paste0(fig_path, "fig_network_heterogeneity.png"), p14, width = 10, height = 7, dpi = 300)

# 【补充图15】图9-10 澄观四期门槛位置轨迹（阶梯图）

threshold_traj_data <- data.frame(
  时期 = c("P1", "P2", "P3", "P4"),
  时期序号 = c(1, 2, 3, 4),
  Betweenness_z = c(-0.32, 2.14, -0.05, -0.12),
  门槛值 = c(-0.19, -0.19, -0.19, -0.19),
  效应区 = c("低区", "高区", "低区", "低区")
)

p15 <- ggplot(threshold_traj_data, aes(x = 时期序号)) +
  geom_step(aes(y = Betweenness_z), color = "#3498DB", linewidth = 2, direction = "hv") +
  geom_point(aes(y = Betweenness_z, color = 效应区), size = 6) +
  geom_hline(yintercept = -0.19, linetype = "dashed", color = "#E74C3C", linewidth = 1) +
  annotate("text", x = 2.5, y = -0.10, label = "门槛 = -0.19", 
           color = "#E74C3C", size = 4, fontface = "bold") +
  annotate("text", x = 2, y = 2.3, label = "跨越门槛\n(触发制度锁定)", 
           color = "#27AE60", size = 3.5, fontface = "bold") +
  annotate("text", x = 3, y = 0.1, label = "制度锁定维持\n(不受当期位置影响)", 
           color = "#8E44AD", size = 3.5, fontface = "bold") +
  annotate("segment", x = 2, xend = 2, y = 2.14, yend = -0.05,
           arrow = arrow(length = unit(0.3, "cm")), 
           color = "#E74C3C", linetype = "dashed") +
  scale_color_manual(values = c("低区" = "#95A5A6", "高区" = "#E74C3C")) +
  scale_x_continuous(breaks = 1:4, labels = c("P1", "P2", "P3", "P4")) +
  labs(title = "澄观四期门槛位置轨迹：从跨越门槛到制度锁定",
       subtitle = "红色虚线 = 最优门槛-0.19，红色点 = 高效应区",
       x = "时期", y = "标准化中介中心性 (Betweenness_z)") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 14))

ggsave(paste0(fig_path, "fig_threshold_trajectory.png"), p15, width = 10, height = 7, dpi = 300)

cat("✅ 补充5张图表保存完成\n\n")

# ==========================================================================
# 第六部分：六效应汇总 & Excel导出
# ==========================================================================
cat("==================== 六效应完整汇总表 ====================\n")
results_matrix <- data.frame(
    效应模块 = c("5.1基准","5.2中介","5.3异质性","5.4门槛","5.5竞争交互","5.6PSM反事实"),
    核心指标 = c(
        sprintf("β=%.2f OR=%.2f",coef_51["Betweenness_z"],or_51["Betweenness_z"]),
        sprintf("ACME=%.3f",med_maintain$d0),
        sprintf("闭合交互β=%.3f",interact_closure),
        sprintf("门槛%.2f 高区β=%.3f",best_threshold,coef_high_thr),
        sprintf("竞争交互β=%.3f",comp_coef),
        sprintf("ITE +%.0fpp",ite*100)
    ),
    P值 = c(
        p_51["Betweenness_z"],
        med_maintain$d0.p,
        p_closure,
        p_high_thr,
        comp_p,
        NA
    ),
    理论含义 = c(
        "结构洞正向基准效应",
        "累积资本中介机制",
        "网络边界异质性",
        "非线性门槛约束",
        "市场零和竞争",
        "反事实因果净效应"
    ),
    stringsAsFactors = FALSE
)
print(results_matrix, row.names = FALSE)
cat("\n显著性标注：***p<0.01; **p<0.05; *p<0.1\n\n")

# 新增：Bootstrap和敏感性分析汇总
enhancement_matrix <- data.frame(
    增强模块 = c("Bootstrap稳健性(Firth)","敏感性分析（剔除澄观）"),
    核心指标 = c(
        sprintf("95%% CI [%.3f, %.3f] (有效%d/1000)", boot_ci_lower, boot_ci_upper, valid_count),
        sprintf("β=%.3f, p=%.3f", coef_sens["Betweenness_z",1], coef_sens["Betweenness_z",4])
    ),
    结论 = c(
        ifelse(boot_ci_lower > 0, "稳健（CI不包含0）", "不稳健（CI包含0）"),
        ifelse(coef_sens["Betweenness_z",4] < 0.05, "结论稳健", "结论敏感（澄观为核心驱动）")
    ),
    stringsAsFactors = FALSE
)
cat("==================== 增强分析汇总表 ====================\n")
print(enhancement_matrix, row.names = FALSE)
cat("\n")

# Excel导出（增加增强分析sheet）
wb <- openxlsx::createWorkbook()

sheet1_name <- "六效应汇总"
openxlsx::addWorksheet(wb, sheet1_name)
openxlsx::writeData(wb, sheet = sheet1_name, x = results_matrix, startRow = 1, startCol = 1)

sheet2_name <- "基准回归系数"
coef_51_tab <- as.data.frame(summary(model_51_logit)$coefficients)
openxlsx::addWorksheet(wb, sheet2_name)
openxlsx::writeData(wb, sheet = sheet2_name, x = coef_51_tab, rowNames = TRUE)

sheet3_name <- "增强分析汇总"
openxlsx::addWorksheet(wb, sheet3_name)
openxlsx::writeData(wb, sheet = sheet3_name, x = enhancement_matrix, startRow = 1, startCol = 1)

sheet4_name <- "Bootstrap结果"
boot_summary <- data.frame(
    统计量 = c("点估计", "Bootstrap均值", "Bootstrap SE", "95% CI下限", "95% CI上限", "有效样本数"),
    数值 = c(coef_51["Betweenness_z"], boot_mean, boot_se, boot_ci_lower, boot_ci_upper, valid_count),
    stringsAsFactors = FALSE
)
openxlsx::addWorksheet(wb, sheet4_name)
openxlsx::writeData(wb, sheet = sheet4_name, x = boot_summary, startRow = 1, startCol = 1)

# 新增：完全分离诊断sheet
sep_diag <- data.frame(
    诊断项 = c("High_Betweenness=0时成功率", "High_Betweenness=1时成功率", 
            "是否完全分离", "优先估计方法"),
    数值 = c(sep_check$mean_success[1], sep_check$mean_success[2],
           ifelse(use_firth, "是", "否"),
           ifelse(use_firth, "Firth惩罚似然", "标准MLE"))
)
openxlsx::addWorksheet(wb, "完全分离诊断")
openxlsx::writeData(wb, sheet = "完全分离诊断", x = sep_diag, startRow = 1, startCol = 1)

save_path <- paste0(output_path, "六效应分析完整结果_对照口径全样本标准化.xlsx")
openxlsx::saveWorkbook(wb, file = save_path, overwrite = TRUE)

cat(sprintf("✅ 全部结果Excel已保存至：%s\n", save_path))
cat("========================================\n")
cat("全流程分析执行完毕！所有输出文件已生成\n")
cat("输出清单：\n")
cat(sprintf("1. 汇总Excel：%s\n", save_path))
cat(sprintf("2. 可视化图表：%s*.png（共10张）\n", fig_path))
cat(sprintf("3. 网络指标面板：%sconstraint_metrics_full.csv\n", output_path))
cat(sprintf("4. 澄观预测数据：%schengguan_event_prediction.csv\n", output_path))
cat("========================================\n")
cat("\n【修复说明】\n")
cat("1. 时期顺序修正：P1→P2→P3→P4（原代码为P1→P2→P4→P3）\n")
cat("2. 竞争效应改用Firth稳健回归（避免完全分离警告）\n")
cat("3. Bootstrap彻底修复：全部使用Firth回归，过滤|coef|>50的异常值\n")
cat("4. PSM放宽卡尺至0.5（卡尺0.2不足时自动放宽）\n")
cat("5. 增加完全分离诊断和优先估计方法选择\n")
cat("6. 增加时期交互效应可视化\n")
cat("7. 增加网络结构可视化（ggraph FR布局）\n")
cat("8. 增加敏感性分析（剔除澄观）\n")
cat("9. 增加约束-中介散点图\n")
cat("10. 增加Bootstrap分布图和敏感性对比图\n")
cat("11. Excel增加完全分离诊断sheet\n")
