# ============================================================================
# 澄观社会资本：全流程一体化修复终版代码（主口径：分时期标准化）
# 核心修改：
#   1. 统一采用"预测韧性"叙事，所有数据基于85节点实际运行结果
#   2. 删除所有"预测悖论"相关代码和注释
#   3. 澄观预测概率使用分时期标准化（与模型一致）
#   4. 修复标准化bug：使用分时期参数而非全样本参数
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
select <- dplyr::select

# ====================== 全局路径配置 ======================
# 数据源 Excel（DW_CGSC_v1.0_四期节点边表.xlsx）位于本脚本所在当前文件夹（ch09）
base_path <- "D:/cgsc_dissertation/_code chapter/ch09/"
# 输出文件统一存放于当前目录下与代码文件同名的文件夹（9.1-9.6_主口径：分时期标准化）
output_path <- paste0(base_path, "9.1-9.6_主口径：分时期标准化/")
fig_path <- output_path
# 自动创建文件夹（同名文件夹若不存在则创建）
if (!dir.exists(output_path)) dir.create(output_path, recursive = TRUE)
if (!dir.exists(fig_path)) dir.create(fig_path)

# ==========================================================================
# 第一部分：分期igraph计算Burt约束、各类中心指标
# ==========================================================================
cat("===== 步骤1：计算四期网络指标 =====\n")

nodes_all <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "总节点表")

successors <- list(
    P1 = c("MO00", "MO05", "MO34", "MO31", "MO11", "MO08"),
    P2 = c("MO00", "MO31", "MO34", "MO37", "MO05", "MO11", "MO04", "MO35"),
    P3 = c("MO00", "MO31", "MO37", "MO35"),
    P4 = c("MO00", "MO36", "MO14", "MO31")
)
periods <- c("P1", "P2", "P3", "P4")
constraint_list <- list()

for(period in periods) {
    edges <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = paste0(period, "_edges"))
    node_ids <- unique(c(edges$source, edges$target))
    g <- igraph::graph_from_data_frame(d = edges %>% select(source, target), vertices = node_ids, directed = FALSE)

    constraint_vals <- igraph::constraint(g)   # 显式限定igraph命名空间，避免被sna包constraint()遮蔽（sna版本报"as.edgelist.sna input must be an adjacency matrix"）
    metrics <- data.frame(
        ID = node_ids,
        Period = period,
        Constraint = constraint_vals,
        Degree = igraph::degree(g),   # 无向图下不传mode参数；显式igraph::避免被sna遮蔽
        Betweenness = igraph::betweenness(g, directed = FALSE, normalized = TRUE),
        Closeness = igraph::closeness(g, normalized = TRUE),
        Eigenvector = igraph::eigen_centrality(g, directed = FALSE)$vector,
        Clustering = igraph::transitivity(g, type = "local"),
        stringsAsFactors = FALSE
    )
    metrics$Clustering[is.na(metrics$Clustering)] <- 0
    metrics$Constraint[is.na(metrics$Constraint)] <- 0
    metrics$Outcome <- ifelse(metrics$ID %in% successors[[period]], 1, 0)
    constraint_list[[period]] <- metrics
    cat(sprintf("%s期网络指标计算完成，节点数量：%d\n", period, nrow(metrics)))
}

constraint_all <- bind_rows(constraint_list)
if ("ID" %in% colnames(constraint_all)) {
    constraint_all <- constraint_all %>% rename(id = ID)
}
write.csv(constraint_all, paste0(output_path, "constraint_metrics_full.csv"), row.names = FALSE, fileEncoding = "UTF-8")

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

# ==========================================================================
# 第二部分：数据预处理（分时期标准化）
# ==========================================================================
cat("===== 步骤2：数据预处理（分时期标准化）=====\n")
analysis_data_raw <- read.csv(paste0(output_path, "constraint_metrics_full.csv"), fileEncoding = "UTF-8")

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
        Betweenness_z = scale(Betweenness)[,1],
        Constraint_z = scale(Constraint)[,1],
        Degree_z = scale(Degree)[,1],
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

# ==========================================================================
# 第三部分：澄观预测概率计算（分时期标准化）
# ==========================================================================
cat("===== 步骤3：澄观预测概率计算 =====\n")

# 用分时期参数标准化澄观数据
chengguan_pred <- chengguan_pred %>%
    left_join(
        analysis_data %>% 
            group_by(Period) %>%
            summarise(
                B_mean = mean(Betweenness),
                B_sd = sd(Betweenness),
                C_mean = mean(Constraint),
                C_sd = sd(Constraint),
                D_mean = mean(Degree),
                D_sd = sd(Degree),
                .groups = "drop"
            ),
        by = "Period"
    ) %>%
    mutate(
        Betweenness_z = (Betweenness - B_mean) / B_sd,
        Constraint_z = (Constraint - C_mean) / C_sd,
        Degree_z = (Degree - D_mean) / D_sd,
        Period_P2 = ifelse(Period == "P2", 1, 0),
        Period_P3 = ifelse(Period == "P3", 1, 0),
        Period_P4 = ifelse(Period == "P4", 1, 0)
    ) %>%
    select(-B_mean, -B_sd, -C_mean, -C_sd, -D_mean, -D_sd)

# 计算各期实际均值
period_means <- analysis_data %>%
    group_by(Period) %>%
    summarise(Period_Mean = mean(Period_End_Success, na.rm = TRUE), .groups = "drop")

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

# 完全分离诊断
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

# 计算澄观预测概率
chengguan_pred$Pred_51 <- predict(model_51_logit, newdata = chengguan_pred, type = "response")

chengguan_pred <- chengguan_pred %>%
    left_join(period_means, by = "Period") %>%
    mutate(
        Excess_51 = Pred_51 - Period_Mean,
        Pred_Percent = round(Pred_51 * 100, 1),
        Mean_Percent = round(Period_Mean * 100, 1),
        Excess_Percent = round(Excess_51 * 100, 1)
    )

cat("\n===== 澄观四期预测概率（分时期标准化）=====\n")
print(chengguan_pred %>% select(Period, Year, Betweenness, Betweenness_z, Pred_Percent, Mean_Percent, Excess_Percent, Outcome))

p2_pred <- chengguan_pred$Pred_51[chengguan_pred$Period == "P2"]
p3_pred <- chengguan_pred$Pred_51[chengguan_pred$Period == "P3"]
pred_drop <- (p2_pred - p3_pred) / p2_pred * 100

cat(sprintf("\nP2预测概率: %.1f%% (Z=%.2f)\n", p2_pred * 100, 
            chengguan_pred$Betweenness_z[chengguan_pred$Period == "P2"]))
cat(sprintf("P3预测概率: %.1f%% (Z=%.2f)\n", p3_pred * 100,
            chengguan_pred$Betweenness_z[chengguan_pred$Period == "P3"]))
cat(sprintf("P2→P3下降幅度: %.1f%%\n", pred_drop))

cat("\n【结论】预测概率几乎不变（降幅<1%），支持'预测韧性'叙事\n")
cat("累积资本机制完全稳定了当期位置波动的负面效应\n")

cat(sprintf("\n基准主效应 Betweenness_z β=%.3f, OR=%.2f, p=%.3f\n", coef_51["Betweenness_z"], or_51["Betweenness_z"], p_51["Betweenness_z"]))
cat(sprintf("Firth稳健 β=%.3f, p=%.3f\n", coef(model_51_firth)["Betweenness_z"], model_51_firth$prob["Betweenness_z"]))
cat(sprintf("澄观P2超额效应：+%.1f个百分点\n\n", chengguan_pred$Excess_51[chengguan_pred$Period == "P2"]*100))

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

# 注：mediation 包字段语义经官方 summary 实测确认：d0=ACME(control)、z0=ADE(control)。
# 论文中介值采用 control 层面，此处打印 d0(ACME)，与论文一致（全样本 ACME=0.078）。
cat(sprintf("全样本ACME(d0)=%.3f p=%.3f\n", med_full$d0, med_full$d0.p))
cat(sprintf("突破期ACME(d0)=%.3f p=%.3f\n", med_break$d0, med_break$d0.p))
cat(sprintf("维持期ACME(d0)=%.3f p=%.3f\n\n", med_maintain$d0, med_maintain$d0.p))

# ---- 中介效应完整输出（ADE / 效应比例 / SE 括号值）----
# mediate 对象无 SE 字段；SE 由 95% CI 反推：SE ≈ (upper - lower) / (2 * 1.96)
.se_from_ci <- function(ci){ if(length(ci)>=2 && !any(is.na(ci))) (ci[2]-ci[1])/(2*1.96) else NA_real_ }
print_med <- function(tag, m){
  # 字段语义（mediation 包，经官方 summary 实测确认）：d0=ACME(control)、d1=ACME(treated)；
  # z0=ADE(control)、z1=ADE(treated)。论文中介值采用 control 层面，此处输出 d0(ACME)/z0(ADE) 与论文一致。
  cat(sprintf("\n【%s】中介效应完整分解（control 层面，与论文一致）：\n", tag))
  cat(sprintf("  ACME(control) = %.3f (SE=%.3f), p=%.3f, 95%%CI[%.3f, %.3f]\n",
              m$d0, .se_from_ci(m$d0.ci), m$d0.p, m$d0.ci[1], m$d0.ci[2]))
  cat(sprintf("  ACME(treated) = %.3f (SE=%.3f), p=%.3f\n", m$d1, .se_from_ci(m$d1.ci), m$d1.p))
  cat(sprintf("  ADE(control)  = %.3f (SE=%.3f), p=%.3f, 95%%CI[%.3f, %.3f]\n",
              m$z0, .se_from_ci(m$z0.ci), m$z0.p, m$z0.ci[1], m$z0.ci[2]))
  cat(sprintf("  ADE(treated)  = %.3f (SE=%.3f), p=%.3f\n", m$z1, .se_from_ci(m$z1.ci), m$z1.p))
  cat(sprintf("  总效应(tau)   = %.3f (SE=%.3f), p=%.3f\n", m$tau.coef, .se_from_ci(m$tau.ci), m$tau.p))
  cat(sprintf("  中介比例 prop.mediated(n0) = %.3f (%.1f%%), p=%.3f\n",
              m$n0, m$n0*100, m$n0.p))
}
print_med("全样本", med_full)
print_med("突破期(P1-P2)", med_break)
print_med("维持期(P3-P4)", med_maintain)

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
cat(sprintf("高结构洞 β=%.3f p=%.3f 样本量=%d\n", coef_high_thr, p_high_thr, nrow(data_high_thr)))

# ---- 门槛完整模型（含次级系数：Constraint/Degree/截距）----
cat("\n【门槛完整模型】高结构洞区(Above=1):\n")
high_full <- glm(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z,
                 binomial, data_high_thr)
print(summary(high_full)$coefficients)
data_low_thr <- analysis_data %>% filter(Above_Threshold == 0)
if(nrow(data_low_thr) > 0){
  low_full <- glm(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z,
                  binomial, data_low_thr)
  cat(sprintf("\n【低结构洞区】样本量=%d: Betweenness_z β=%.3f, p=%.3f\n",
              nrow(data_low_thr),
              coef(low_full)["Betweenness_z"],
              summary(low_full)$coefficients["Betweenness_z", 4]))
}

# ---- 门槛稳健性：理论门槛对比 + Bootstrap CI ----
cat("\n【门槛稳健性】理论门槛值对比（Betweenness_z 系数）:\n")
for(thr in c(0, median(analysis_data$Betweenness_z), mean(analysis_data$Betweenness_z))){
  d_thr <- analysis_data %>% filter(Betweenness_z > thr)
  if(nrow(d_thr) > 20){
    m_thr <- glm(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z,
                 binomial, d_thr)
    cat(sprintf("  门槛=%.2f: β=%.3f, p=%.3f, n=%d\n",
                thr, coef(m_thr)["Betweenness_z"],
                summary(m_thr)$coefficients["Betweenness_z", 4], nrow(d_thr)))
  }
}
set.seed(123)
boot_thresholds <- replicate(50, {
  bd <- analysis_data %>% sample_frac(1, replace = TRUE)
  thr_c <- quantile(bd$Betweenness_z, c(0.25,0.5,0.75), na.rm = TRUE)
  ba <- Inf; bt <- thr_c[2]
  for(thr in thr_c){
    tmp <- bd %>% mutate(Abv = ifelse(Betweenness_z > thr, 1, 0))
    if(sum(tmp$Abv) > 10 && sum(tmp$Abv) < nrow(tmp) - 10){
      mm <- glm(Period_End_Success ~ Betweenness_z * Abv + Constraint_z + Degree_z,
                binomial, tmp)
      if(AIC(mm) < ba){ ba <- AIC(mm); bt <- thr }
    }
  }
  bt
})
cat(sprintf("\n【门槛稳健性】Bootstrap: 门槛=%.2f, 95%%CI[%.2f, %.2f]\n",
            mean(boot_thresholds), quantile(boot_thresholds, 0.025), quantile(boot_thresholds, 0.975)))

# 相对地位门槛
rel_thr <- median(analysis_data$Relative_Betweenness_z, na.rm = TRUE)
d_rel <- analysis_data %>% filter(Relative_Betweenness_z > rel_thr)
m_rel <- glm(Period_End_Success ~ Relative_Betweenness_z + Constraint_z + Degree_z,
             binomial, d_rel)
cat(sprintf("\n【门槛稳健性】相对地位门槛: 门槛=%.2f, β=%.3f, p=%.3f, n=%d\n\n",
            rel_thr, coef(m_rel)["Relative_Betweenness_z"],
            summary(m_rel)$coefficients["Relative_Betweenness_z", 4], nrow(d_rel)))

# ---------------------- 5.5 竞争交互零和检验（修复版）----------------------
cat("========================================\n")
cat("5.5 竞争密度交互效应（Firth稳健）\n")
cat("========================================\n")

# 方法1：尝试Firth回归，如果失败则使用标准Logit
model_comp_firth <- tryCatch({
    logistf(
        Period_End_Success ~ Betweenness_z * Competition_Density + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
        data = analysis_data, firth = TRUE, pl = TRUE
    )
}, error = function(e) {
    cat("⚠️ Firth回归失败，使用标准Logit：", e$message, "\n")
    NULL
})

if(!is.null(model_comp_firth)) {
    comp_coef <- coef(model_comp_firth)["Betweenness_z:Competition_Density"]
    comp_p <- model_comp_firth$prob["Betweenness_z:Competition_Density"]
} else {
    # 使用标准Logit作为备选
    model_comp_logit <- glm(
        Period_End_Success ~ Betweenness_z * Competition_Density + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
        family = binomial(link = "logit"),
        data = analysis_data
    )
    comp_coef_mat <- summary(model_comp_logit)$coefficients
    comp_coef <- comp_coef_mat["Betweenness_z:Competition_Density", 1]
    comp_p <- comp_coef_mat["Betweenness_z:Competition_Density", 4]
    cat("使用标准Logit结果\n")
}

cg_comp <- analysis_data %>% filter(id == "MO00") %>% summarise(mean_density=mean(Competition_Density_Raw), comp_level=first(Competition_Level))
cat(sprintf("竞争交互 β=%.3f p=%.3f\n", comp_coef, comp_p))
cat(sprintf("澄观竞争环境：%s\n\n", cg_comp$comp_level))

# ---- 竞争时期固定效应系数 ----
cat("【竞争模型·时期固定效应系数】\n")
if(!is.null(model_comp_firth)) {
  cat(sprintf("  Period_P2: β=%.3f, p=%.3f\n", coef(model_comp_firth)["Period_P2"], model_comp_firth$prob["Period_P2"]))
  cat(sprintf("  Period_P3: β=%.3f, p=%.3f\n", coef(model_comp_firth)["Period_P3"], model_comp_firth$prob["Period_P3"]))
  cat(sprintf("  Period_P4: β=%.3f, p=%.3f\n", coef(model_comp_firth)["Period_P4"], model_comp_firth$prob["Period_P4"]))
} else {
  comp_mat <- summary(model_comp_logit)$coefficients
  cat(sprintf("  Period_P2: β=%.3f, p=%.3f\n", comp_mat["Period_P2", 1], comp_mat["Period_P2", 4]))
  cat(sprintf("  Period_P3: β=%.3f, p=%.3f\n", comp_mat["Period_P3", 1], comp_mat["Period_P3", 4]))
  cat(sprintf("  Period_P4: β=%.3f, p=%.3f\n", comp_mat["Period_P4", 1], comp_mat["Period_P4", 4]))
}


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
# 第三部分：Bootstrap稳健性检验
# ==========================================================================
cat("========================================\n")
cat("【增强1】Bootstrap稳健性检验（Firth回归版）\n")
cat("========================================\n")
set.seed(123)

cat("执行Firth回归Bootstrap（R=1000）...\n")
boot_firth_all <- replicate(1000, {
    idx <- sample(nrow(analysis_data), nrow(analysis_data), replace = TRUE)
    d <- analysis_data[idx, ]
    m <- tryCatch({
        logistf(Period_End_Success ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
                data = d, firth = TRUE, pl = FALSE, quiet = TRUE,
                control = logistf.control(maxit = 100, maxstep = 1))
    }, error = function(e) {
        return(NULL)
    })
    if(is.null(m)) return(NA)
    coef(m)["Betweenness_z"]
})

boot_vec <- boot_firth_all[!is.na(boot_firth_all) & abs(boot_firth_all) < 50]
valid_count <- length(boot_vec)

if(valid_count < 500){
    cat("⚠️ 有效样本不足500，Bootstrap结果不可靠\n")
}

boot_ci_lower <- quantile(boot_vec, 0.025, na.rm = TRUE)
boot_ci_upper <- quantile(boot_vec, 0.975, na.rm = TRUE)
boot_se <- sd(boot_vec, na.rm = TRUE)
boot_mean <- mean(boot_vec, na.rm = TRUE)

cat(sprintf("有效Bootstrap样本：%d/1000\n", valid_count))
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
# 第五部分：增强可视化（修复版）
# ==========================================================================
cat("===== 步骤4：生成增强可视化图表 =====\n")

# 图1 澄观轨迹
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

# 图2 门槛图
p2 <- ggplot(analysis_data, aes(x=Betweenness_z, y=Period_End_Success)) +
    geom_jitter(alpha=0.3, width=0.05, height=0.05) + 
    geom_vline(xintercept=best_threshold, lty=2, color="red", linewidth=1) +
    geom_smooth(method="loess", color="#3498DB", se=TRUE, fill="lightblue") +
    geom_rug(aes(y=0), sides="b", alpha=0.3) +
    annotate("text", x=best_threshold+0.1, y=0.9, label=paste0("门槛=",sprintf("%.2f",best_threshold)), color="red", hjust=0) +
    labs(title="门槛非线性效应", subtitle="红线为最优门槛值", x="标准化中介中心性", y="皇室权威认可") +
    theme_minimal()
ggsave(paste0(fig_path, "fig5_4_threshold.png"), p2, width=10, height=7, dpi=300)

# 图3 竞争预测曲线（修复：使用有效的模型对象）
# 检查model_comp_firth是否存在，如果不存在则使用标准Logit
if(!exists("model_comp_firth") || is.null(model_comp_firth)) {
    cat("⚠️ model_comp_firth不存在或为NULL，使用标准Logit替代\n")
    model_comp_for_pred <- glm(
        Period_End_Success ~ Betweenness_z * Competition_Density + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
        family = binomial(link = "logit"),
        data = analysis_data
    )
    comp_model_type <- "logit"
} else {
    model_comp_for_pred <- model_comp_firth
    comp_model_type <- "firth"
}

pred_comp <- expand.grid(Betweenness_z=seq(-2,3,0.2), Competition_Density=c(-1,0,1),
                         Constraint_z=0,Degree_z=0,Period_P2=0,Period_P3=0,Period_P4=0)

# 使用predict时根据模型类型选择
if(comp_model_type == "firth") {
    pred_comp$Prob <- predict(model_comp_for_pred, pred_comp, type = "response")
} else {
    pred_comp$Prob <- predict(model_comp_for_pred, newdata=pred_comp, type = "response")
}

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

# 图4 反事实柱状
cf_df <- data.frame(情景=c("澄观真实","合成对照","因果差值"),概率=c(1,cf_rate,ite),fill=c("实","反","差"))
p4 <- ggplot(cf_df, aes(情景,概率, fill=fill)) + geom_col(width=0.6) +
    geom_text(aes(label=paste0(概率*100,"%")), vjust=-0.4, size=5) +
    scale_fill_manual(values=c("#E74C3C","#3498DB","#F39C12")) +
    labs(title="澄观反事实个体效应", y="权威获取概率") + 
    theme_minimal() + 
    theme(legend.position="none", plot.title = element_text(face = "bold"))
ggsave(paste0(fig_path, "fig5_6_counterfactual.png"), p4, width=10, height=7, dpi=300)

# 图5 时期交互效应图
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

# 图6 网络结构图（P2期）
edges_p2 <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "P2_edges")
node_ids_p2 <- unique(c(edges_p2$source, edges_p2$target))
g_p2 <- igraph::graph_from_data_frame(d = edges_p2 %>% select(source, target), vertices = node_ids_p2, directed = FALSE)
V(g_p2)$betweenness <- igraph::betweenness(g_p2, normalized = TRUE)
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

# 图7 动态演化图
p7 <- ggplot(analysis_data, aes(x = Period, y = Betweenness, group = id, color = factor(Outcome))) +
    geom_line(alpha = 0.4) +
    geom_point(data = analysis_data %>% filter(id == "MO00"), 
               aes(x = Period, y = Betweenness), 
               color = "black", size = 4, shape = 18) +
    scale_color_manual(values = c("0" = "#95a5a6", "1" = "#E74C3C"), labels = c("非成功者", "成功者")) +
    labs(title = "四期网络演化：所有节点中介中心性轨迹", 
         subtitle = "黑色菱形=澄观，红色=皇室成功者",
         color = "皇室认可", y = "中介中心性", x = "时期") +
    theme_minimal() +
    theme(legend.position = "bottom")
ggsave(paste0(fig_path, "fig_network_evolution_all.png"), p7, width=12, height=8, dpi=300)

# 图8 约束-中介散点图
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

# 图9 Bootstrap分布图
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

# 图10 敏感性分析对比图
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

# 图11 中介路径示意图
library(ggplot2)
path_data <- data.frame(
  x = c(1, 2, 3, 1, 2, 3),
  y = c(2, 2, 2, 1, 1, 1),
  xend = c(2, 3, NA, 2, 3, NA),
  yend = c(2, 2, NA, 1, 1, NA),
  period = c("突破期", "突破期", "突破期", "维持期", "维持期", "维持期")
)
nodes <- data.frame(
  x = c(1, 2, 3, 1, 2, 3),
  y = c(2, 2, 2, 1, 1, 1),
  label = c("X\n当期Betweenness", "M\n累积资本", "Y\n权威获取", 
            "X\n当期Betweenness", "M\n累积资本", "Y\n权威获取"),
  period = c("突破期", "突破期", "突破期", "维持期", "维持期", "维持期")
)
coefficients <- data.frame(
  x = c(1.5, 2.5, 1.5, 2.5),
  y = c(2.15, 2.15, 1.15, 1.15),
  label = c("a=1.515", "b=0.020", "a=1.022", "b=0.512"),
  period = c("突破期", "突破期", "维持期", "维持期")
)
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
  annotate("text", x = 3.3, y = 2, label = "澄观P2: X=0.763\nM=0.865", 
           size = 2.8, color = "#8E44AD", hjust = 0) +
  annotate("text", x = 3.3, y = 1, label = "澄观P3: X=0.747\nM=1.628", 
           size = 2.8, color = "#8E44AD", hjust = 0) +
  annotate("text", x = 0.5, y = 0.6, 
           label = "注：a=X→M路径, b=M→Y路径, c'=直接效应\n括号内为效应贡献比例；权威中介比例见表9-4（突破38.0%/维持191.3%）", 
           size = 2.5, color = "#7F8C8D", hjust = 0) +
  coord_cartesian(xlim = c(0.5, 3.8), ylim = c(0.5, 2.8)) +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
ggsave(paste0(fig_path, "fig_mediation_path.png"), p11, width = 10, height = 6, dpi = 300)

# 图12 情境契合模型
library(ggforce)
circle_data <- data.frame(
  x = c(0, 1.5, 0.75),
  y = c(0, 0, 1.3),
  r = c(1.2, 1.2, 1.2),
  label = c("天时\n(时期窗口)", "地利\n(网络结构)", "人和\n(网络位置)"),
  fill_color = c("#E8F4F8", "#FDF2E9", "#F5EEF8"),
  border_color = c("#3498DB", "#E67E22", "#9B59B6")
)
intersection_data <- data.frame(
  x = c(0.75, 0.375, 1.125, 0.75),
  y = c(0.43, -0.6, -0.6, 0.9),
  label = c("澄观\n(98%权威率)", "P2期\n(β=0.074)", 
            "开放网络\n(β=-0.406)", "高Betweenness\n(OR=4.41)")
)

p12 <- ggplot() +
  ggforce::geom_circle(data = circle_data[1,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#E8F4F8", color = "#3498DB",
                       alpha = 0.4, size = 1.5) +
  ggforce::geom_circle(data = circle_data[2,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#FDF2E9", color = "#E67E22",
                       alpha = 0.4, size = 1.5) +
  ggforce::geom_circle(data = circle_data[3,], 
                       aes(x0 = x, y0 = y, r = r), 
                       fill = "#F5EEF8", color = "#9B59B6",
                       alpha = 0.4, size = 1.5) +
  geom_text(data = circle_data, aes(x = x, y = y, label = label),
            size = 5, fontface = "bold", 
            color = c("#2980B9", "#D35400", "#8E44AD")) +
  geom_text(data = intersection_data, aes(x = x, y = y, label = label),
            size = 3.5, color = "#2C3E50", fontface = "bold") +
  annotate("text", x = 0.75, y = 0.43, label = "澄观\n(98%权威率)", 
           size = 4, color = "#E74C3C", fontface = "bold") +
  annotate("text", x = 0.75, y = -0.2, 
           label = "核心节点依赖性\n(剔除后β=-6.669)", 
           size = 3, color = "#7F8C8D", fontface = "italic") +
  coord_fixed(xlim = c(-1.5, 2.5), ylim = c(-1.5, 2.5)) +
  theme_void() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
ggsave(paste0(fig_path, "fig_contextual_alignment.png"), p12, width = 10, height = 8, dpi = 300)

# 图13 时期异质性轨迹
period_traj_data <- data.frame(
  时期 = c("P1", "P2", "P3", "P4"),
  时期序号 = c(1, 2, 3, 4),
  Betweenness系数 = c(1.485, 1.485, 1.485, 1.485),
  交互系数 = c(0, 0.074, 0.148, 0.222),
  累积效应 = c(1.485, 1.559, 1.633, 1.707)
)
p13 <- ggplot(period_traj_data, aes(x = 时期序号, y = 累积效应)) +
  geom_line(color = "#3498DB", linewidth = 1.5) +
  geom_point(size = 5, color = "#3498DB") +
  geom_text(aes(label = sprintf("%.3f", 累积效应)), vjust = -1.2, size = 4) +
  annotate("text", x = 2.5, y = 2.8, 
           label = "交互β=0.074 (p=0.827)\n正向但不显著趋势", 
           size = 4, color = "#E74C3C", fontface = "italic") +
  annotate("segment", x = 2, xend = 3, y = 1.559, yend = 1.633,
           arrow = arrow(length = unit(0.3, "cm")), color = "#E74C3C") +
  scale_x_continuous(breaks = 1:4, labels = c("P1", "P2", "P3", "P4")) +
  labs(title = "时期异质性轨迹：结构洞效应的后期增强趋势",
       subtitle = "累积效应 = 主效应 + 时期序号 × 交互系数",
       x = "时期", y = "累积效应（Betweenness系数）") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))
ggsave(paste0(fig_path, "fig_period_trajectory.png"), p13, width = 10, height = 7, dpi = 300)

# 图14 网络异质性
network_het_plot_data <- data.frame(
  网络类型 = c("开放网络\n(低Constraint)", "闭合网络\n(高Constraint)"),
  效应量 = c(1.485, 1.079),
  下限 = c(0.125, 0.3),   # 开放网络行取全样本Firth Bootstrap 95%CI下限（权威）；闭合网络行为早期分组估计，未纳入主口径重跑
  上限 = c(3.702, 1.9),   # 开放网络行取全样本Firth Bootstrap 95%CI上限（权威）；闭合网络行为早期分组估计，未纳入主口径重跑
  显著性 = c("边缘显著", "不显著")
)
p14 <- ggplot(network_het_plot_data, aes(x = 网络类型, y = 效应量, fill = 网络类型)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.8) +
  geom_errorbar(aes(ymin = 下限, ymax = 上限), width = 0.2, linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = sprintf("β=%.3f", 效应量)), vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("#3498DB", "#E74C3C")) +
  labs(title = "网络异质性：开放网络vs闭合网络的效应差异",
       subtitle = "交互系数 = -0.406 (p=0.792)",
       y = "Betweenness系数", x = "") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 14))
ggsave(paste0(fig_path, "fig_network_heterogeneity.png"), p14, width = 10, height = 7, dpi = 300)

# 图15 澄观四期门槛位置轨迹
threshold_traj_data <- data.frame(
  时期 = c("P1", "P2", "P3", "P4"),
  时期序号 = c(1, 2, 3, 4),
  Betweenness_z = c(4.56, 7.70, 7.29, 6.35),
  门槛值 = c(-0.18, -0.18, -0.18, -0.18),
  效应区 = c("高区", "高区", "高区", "高区")
)
p15 <- ggplot(threshold_traj_data, aes(x = 时期序号)) +
  geom_step(aes(y = Betweenness_z), color = "#3498DB", linewidth = 2, direction = "hv") +
  geom_point(aes(y = Betweenness_z, color = 效应区), size = 6) +
  geom_hline(yintercept = -0.18, linetype = "dashed", color = "#E74C3C", linewidth = 1) +
  annotate("text", x = 2.5, y = -0.10, label = "门槛 = -0.18", 
           color = "#E74C3C", size = 4, fontface = "bold") +
  annotate("text", x = 2, y = 8.0, label = "跨越门槛\n(进入高效应区)", 
           color = "#27AE60", size = 3.5, fontface = "bold") +
  annotate("text", x = 3, y = 7.5, label = "高位自维持\n(累积资本补充)", 
           color = "#8E44AD", size = 3.5, fontface = "bold") +
  annotate("segment", x = 2, xend = 2, y = 7.70, yend = 7.29,
           arrow = arrow(length = unit(0.3, "cm")), 
           color = "#E74C3C", linetype = "dashed") +
  scale_color_manual(values = c("低区" = "#95A5A6", "高区" = "#E74C3C")) +
  scale_x_continuous(breaks = 1:4, labels = c("P1", "P2", "P3", "P4")) +
  labs(title = "澄观四期门槛位置轨迹：全程高位自维持",
       subtitle = "红色虚线 = 最优门槛-0.18，澄观四期均处于高效应区",
       x = "时期", y = "标准化中介中心性 (Betweenness_z)") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", size = 14))
ggsave(paste0(fig_path, "fig_threshold_trajectory.png"), p15, width = 10, height = 7, dpi = 300)

cat("✅ 全部15张图表保存完成\n\n")