# ============================================================================
# 第七节 双路径机制：结构洞 vs 皇权嵌入 —— 真实口径重写版（2026-10-28）
# ----------------------------------------------------------------------------
# 【相对旧版《新建文件夹\分组比较 + Firth回归 + Logit解读 + 补充分析.R》的修正】
#  1. 皇权嵌入变量 imperial_connected 口径修正：
#     旧版：imperial_connected = ifelse(Degree > 50 | is_Chengguan==1, 1, 0)（近似，误判）
#     新版：基于 DW_CGSC 边表，若僧人(MO)当期与任一皇帝(EM)节点有直接边 → 1，否则 0
#  2. 样本口径修正：
#     旧版：未剔除皇帝(EM)、官员(MA)，含 EM 皇帝节点（13个），且因 Degree 高被误判为皇权=1
#     新版：仅保留僧人(MO)节点，剔除皇帝(EM)与官员(MA)
#  3. 说明：按"仅僧人(MO)节点"口径，样本约为 MO 僧-期数（104），
#     与论文正文"剔除皇帝(EM)后有效样本176"（176 中含 MA 官员72）不一致，
#     若据此重跑回填论文，需同步核对 qmd 第七节的样本数表述。
#  4. 依赖：readxl/dplyr/igraph/logistf/margins（缺则 install.packages）
#  5. 输出：写入本脚本当前目录下同名文件夹 9.7双路径机制_真实口径_仅僧人MO/
# ============================================================================
rm(list = ls()); gc()

packages <- c("readxl", "dplyr", "igraph", "logistf", "margins", "sandwich", "lmtest")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
select <- dplyr::select

base_path <- "D:/cgsc_dissertation/_code chapter/ch09/"
out_path  <- paste0(base_path, "9.7双路径机制_真实口径_仅僧人MO/")
if (!dir.exists(out_path)) dir.create(out_path, recursive = TRUE)

# ====================== 1. 读取网络指标（现成快照） ======================
# 列：id, Period, Constraint, Degree, Betweenness, Closeness, Eigenvector, Clustering, Outcome
metrics <- read.csv(paste0(base_path, "9.1-9.6_主口径：分时期标准化/constraint_metrics_full.csv"),
                    stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
metrics$id <- gsub("^\ufeff", "", metrics$id)   # 保险：清除可能残留的 BOM

# 仅保留僧人(MO)节点：剔除皇帝(EM)与官员(MA)
analysis <- metrics %>% filter(grepl("^MO", id))
cat("===== 样本数：仅僧人(MO) =", nrow(analysis), "，其中成功者", sum(analysis$Outcome),
    "，比例", round(mean(analysis$Outcome) * 100, 1), "%\n")

# ====================== 2. 构造真实皇权嵌入变量 ======================
# 读 DW_CGSC 边表，判断僧人(MO)当期是否与任一皇帝(EM)有直接连接边
edges <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "总边表")
emperor_monk <- edges %>%
  filter((grepl("^EM", source) & grepl("^MO", target)) |
         (grepl("^EM", target) & grepl("^MO", source))) %>%
  mutate(id = ifelse(grepl("^MO", source), source, target),
         Period = period) %>%
  distinct(id, Period) %>%
  mutate(imperial_connected = 1L)

analysis <- analysis %>%
  left_join(emperor_monk, by = c("id", "Period")) %>%
  mutate(imperial_connected = ifelse(is.na(imperial_connected), 0L, 1L),
         is_Chengguan = ifelse(id == "MO00", 1L, 0L))

cat("===== 真实皇权嵌入=1 样本数:", sum(analysis$imperial_connected), "/", nrow(analysis), "\n")

# ====================== 3. 标准化（与第七节设定一致） ======================
analysis <- analysis %>%
  mutate(
    betweenness_z = scale(Betweenness)[, 1],
    degree_z      = scale(Degree)[, 1],
    eigenvector_z = scale(Eigenvector)[, 1],
    constraint_z  = scale(Constraint)[, 1],
    period_factor = factor(Period, levels = c("P1", "P2", "P3", "P4"))
  )

write.csv(analysis, paste0(out_path, "analysis_data_real.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ====================== 4. 基准二元 Logit ======================
model_main <- glm(
  Outcome ~ betweenness_z + imperial_connected + degree_z + eigenvector_z + constraint_z + period_factor,
  family = binomial(link = "logit"), data = analysis)
cat("\n=== 基准 Logit ===\n"); print(summary(model_main))
cat("\nOR:\n"); print(exp(coef(model_main)))
main_tbl <- data.frame(Variable = names(coef(model_main)),
                       Coef = coef(model_main), OR = exp(coef(model_main)),
                       P_value = summary(model_main)$coefficients[, 4])
write.csv(main_tbl, paste0(out_path, "logit_main.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ====================== 5. Firth 惩罚似然（稀有事件） ======================
model_firth <- tryCatch(
  logistf(Outcome ~ betweenness_z + imperial_connected + degree_z + eigenvector_z + constraint_z + period_factor,
          data = analysis, firth = TRUE),
  error = function(e) { cat("Firth 未收敛：", conditionMessage(e), "\n"); NULL })
if (!is.null(model_firth)) {
  cat("\n=== Firth ===\n"); print(summary(model_firth))
  firth_tbl <- data.frame(Variable = names(model_firth$coefficients),
                          Coef = model_firth$coefficients, OR = exp(model_firth$coefficients),
                          P_value = model_firth$prob)
  write.csv(firth_tbl, paste0(out_path, "firth.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

# ====================== 6. 双路径交互模型（耦合） ======================
model_inter <- glm(
  Outcome ~ betweenness_z * imperial_connected + degree_z + eigenvector_z + constraint_z + period_factor,
  family = binomial(link = "logit"), data = analysis)
cat("\n=== 双路径交互 ===\n"); print(summary(model_inter))
write.csv(data.frame(Variable = names(coef(model_inter)), Coef = coef(model_inter),
                     OR = exp(coef(model_inter)), P_value = summary(model_inter)$coefficients[, 4]),
          paste0(out_path, "logit_interaction.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ====================== 7. 平均边际效应 AME ======================
cat("\n=== AME ===\n")
ame <- tryCatch({ summary(margins(model_main, type = "response")) },
                error = function(e) { cat("AME 失败：", conditionMessage(e), "\n"); NULL })
if (!is.null(ame)) { print(ame); write.csv(as.data.frame(ame), paste0(out_path, "ame.csv"), row.names = FALSE, fileEncoding = "UTF-8") }

# ====================== 8. 个体异质性：澄观超额溢价 ======================
model_indiv <- glm(
  Outcome ~ betweenness_z + imperial_connected + degree_z + eigenvector_z + constraint_z + period_factor + is_Chengguan,
  family = binomial(link = "logit"), data = analysis)
cat("\n=== 个体异质性（澄观 dummy）===\n"); print(summary(model_indiv))
write.csv(data.frame(Variable = names(coef(model_indiv)), Coef = coef(model_indiv),
                     OR = exp(coef(model_indiv)), P_value = summary(model_indiv)$coefficients[, 4]),
          paste0(out_path, "logit_individual.csv"), row.names = FALSE, fileEncoding = "UTF-8")

cat("\n全部完成，结果已写入：", out_path, "\n")

# ==========================================================================
# 第七节 补充可视化（仅僧人口径主分析）——供 qmd 第七节引用
# ==========================================================================
cat("\n===== 第七节可视化图表生成（仅僧人口径）=====\n")
library(ggplot2)

# ---------- 图1：平均边际效应(AME)森林图 ----------
ame_df <- as.data.frame(ame)
keep_vars <- c("imperial_connected", "betweenness_z", "degree_z", "eigenvector_z", "constraint_z")
var_labels <- c(imperial_connected = "皇权嵌入", betweenness_z = "结构洞(中介中心性)",
                degree_z = "度数中心性", eigenvector_z = "特征向量中心性", constraint_z = "结构约束")
ame_plot_df <- ame_df %>%
  filter(factor %in% keep_vars) %>%
  mutate(变量 = factor(var_labels[factor], levels = var_labels),
         显著 = ifelse(p < 0.05, "显著 (p<0.05)", "不显著"))
g_ame <- ggplot(ame_plot_df, aes(x = 变量, y = AME, color = 显著)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15, linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = sprintf("%.3f", AME)), vjust = -1.2, size = 3.5, color = "black") +
  scale_color_manual(values = c("显著 (p<0.05)" = "#E74C3C", "不显著" = "#3498DB")) +
  coord_flip() +
  labs(title = "平均边际效应(AME)——皇权嵌入支配",
       subtitle = "皇权嵌入 AME=1.987 (p=0.988)；结构洞等网络变量不显著",
       x = "", y = "平均边际效应（权威获取概率变动）", color = "") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(paste0(out_path, "fig9_AME_forest.png"), g_ame, width = 9, height = 6, dpi = 300)

# ---------- 图2：完全分离诊断交叉表 ----------
sep_cross <- analysis %>%
  group_by(imperial_connected, Outcome) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(皇权联结 = ifelse(imperial_connected == 1, "有帝王直连", "无帝王直连"),
         成功 = ifelse(Outcome == 1, "成功者", "未成功"))
n_succ <- sum(analysis$Outcome)
n_succ_link <- sum(analysis$imperial_connected == 1 & analysis$Outcome == 1)
g_sep <- ggplot(sep_cross, aes(x = 皇权联结, y = n, fill = 成功)) +
  geom_col(position = "dodge", width = 0.6) +
  geom_text(aes(label = n), position = position_dodge(0.6), vjust = -0.3, size = 4) +
  scale_fill_manual(values = c("成功者" = "#E74C3C", "未成功" = "#95A5A6")) +
  labs(title = "完全分离诊断——帝王直连与权威成功高度重合",
       subtitle = paste0("成功者", n_succ, "名中 ", n_succ_link, " 名与皇帝直接联结(≈",
                         round(n_succ_link / n_succ * 100, 1), "%)"),
       x = "", y = "僧人-期样本数", fill = "结局") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(paste0(out_path, "fig9_separation_diag.png"), g_sep, width = 8, height = 5, dpi = 300)

# ---------- 图3：基准 Logit vs Firth 系数收缩对比 ----------
keep_coef <- c("betweenness_z", "imperial_connected", "degree_z", "eigenvector_z", "constraint_z")
coef_var_labels <- c(betweenness_z = "结构洞(中介中心性)", imperial_connected = "皇权嵌入",
                     degree_z = "度数中心性", eigenvector_z = "特征向量中心性", constraint_z = "结构约束")
coef_comp <- data.frame(
  变量 = factor(rep(coef_var_labels[keep_coef], 2), levels = coef_var_labels),
  方法 = factor(rep(c("基准Logit", "Firth"), each = length(keep_coef)), levels = c("基准Logit", "Firth")),
  系数 = c(coef(model_main)[keep_coef], coef(model_firth)[keep_coef]),
  stringsAsFactors = FALSE
)
g_coef <- ggplot(coef_comp, aes(x = 变量, y = 系数, fill = 方法)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = sprintf("%.2f", 系数)),
            position = position_dodge(width = 0.7), vjust = -0.3, size = 3.2) +
  scale_fill_manual(values = c("基准Logit" = "#3498DB", "Firth" = "#E74C3C")) +
  coord_flip() +
  labs(title = "基准Logit vs Firth系数收缩对比",
       subtitle = "皇权嵌入收缩至6.67(p<0.001)；结构洞收缩至0.025(p=0.957)",
       x = "", y = "回归系数", fill = "估计方法") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave(paste0(out_path, "fig9_logit_vs_firth.png"), g_coef, width = 9, height = 6, dpi = 300)

# ---------- 图4：双路径交互模型系数图 ----------
inter_mat <- summary(model_inter)$coefficients
inter_keep <- c("betweenness_z", "imperial_connected", "betweenness_z:imperial_connected")
inter_df <- data.frame(
  项 = factor(c("结构洞(中介中心性)", "皇权嵌入", "结构洞×皇权嵌入(交互)"),
             levels = c("结构洞(中介中心性)", "皇权嵌入", "结构洞×皇权嵌入(交互)")),
  系数 = inter_mat[inter_keep, 1],
  下限 = inter_mat[inter_keep, 1] - 1.96 * inter_mat[inter_keep, 2],
  上限 = inter_mat[inter_keep, 1] + 1.96 * inter_mat[inter_keep, 2],
  p值 = inter_mat[inter_keep, 4],
  stringsAsFactors = FALSE
)
g_inter <- ggplot(inter_df, aes(x = 项, y = 系数)) +
  geom_point(size = 4, color = "#2C3E50") +
  geom_errorbar(aes(ymin = 下限, ymax = 上限), width = 0.15, linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = sprintf("β=%.2f (p=%.3f)", 系数, p值)), vjust = -1.2, size = 3.2) +
  coord_flip() +
  labs(title = "双路径交互模型（耦合叠加检验）",
       subtitle = "交互项 β=18.80 (p=1.000)——两路径更接近重合而非互补叠加",
       x = "", y = "回归系数") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))
ggsave(paste0(out_path, "fig9_interaction_coef.png"), g_inter, width = 9, height = 5, dpi = 300)

cat(sprintf("✅ 第七节可视化完成：AME森林图、完全分离诊断、Logit vs Firth、交互系数 共4张 → %s\n", out_path))
