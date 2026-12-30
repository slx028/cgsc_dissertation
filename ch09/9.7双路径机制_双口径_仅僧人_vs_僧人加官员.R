# ============================================================================
# 第七节 双口径对照：仅僧人(MO) vs 僧人+官员(MO+MA)  —— 2026-10-28
# ----------------------------------------------------------------------------
# 目的：判断前六节"结构洞显著"与第七节真实口径"结构洞不显著、皇权主导"
#       的矛盾，究竟源于样本口径还是遗漏变量(帝王直连)。
# 口径A：仅僧人(MO)，N=104，剔除EM+MA
# 口径B：僧人+官员(MO+MA)，N=176，仅剔除EM皇帝
# imperial_connected：
#   - MO 僧人：当期与任一皇帝(EM)有直接边 → 1
#   - MA 官员：当期与任一皇帝(EM)有直接边（政令系统等）→ 1
# 输出：本脚本当前目录下同名文件夹 9.7双路径机制_双口径_仅僧人_vs_僧人加官员/
# 依赖：readxl/dplyr/igraph/logistf/margins
# ============================================================================
rm(list = ls()); gc()
packages <- c("readxl", "dplyr", "igraph", "logistf", "margins")
for (pkg in packages) if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
  install.packages(pkg, dependencies = TRUE); library(pkg, character.only = TRUE)
}
select <- dplyr::select

base_path <- "D:/cgsc_dissertation/_code chapter/ch09/"
out_path  <- paste0(base_path, "9.7双路径机制_双口径_仅僧人_vs_僧人加官员/")
if (!dir.exists(out_path)) dir.create(out_path, recursive = TRUE)

# 网络指标面板读取前六节生成结果（指向主口径文件夹；主/对照口径面板内容一致，MD5相同）
metrics <- read.csv(paste0(base_path, "9.1-9.6_主口径：分时期标准化/constraint_metrics_full.csv"),
                    stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
metrics$id <- gsub("^\ufeff", "", metrics$id)

# 边表 → 真实皇帝联结（EM 与 MO/MA 直接边）
edges <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = "总边表")
emperor_link <- edges %>%
  filter((grepl("^EM", source) & grepl("^MO|^MA", target)) |
         (grepl("^EM", target) & grepl("^MO|^MA", source))) %>%
  mutate(id = ifelse(grepl("^MO|^MA", source), source, target), Period = period) %>%
  distinct(id, Period) %>% mutate(imperial_connected = 1L)

run_models <- function(analysis, label) {
  analysis <- analysis %>%
    left_join(emperor_link, by = c("id", "Period")) %>%
    mutate(imperial_connected = ifelse(is.na(imperial_connected), 0L, 1L),
           betweenness_z = scale(Betweenness)[,1],
           degree_z = scale(Degree)[,1],
           eigenvector_z = scale(Eigenvector)[,1],
           constraint_z = scale(Constraint)[,1],
           period_factor = factor(Period, levels=c("P1","P2","P3","P4")))
  cat("\n########## 口径:", label, "| N =", nrow(analysis),
      "| 成功者 =", sum(analysis$Outcome),
      "| 皇权联结 =", sum(analysis$imperial_connected), "##########\n")
  m <- glm(Outcome ~ betweenness_z + imperial_connected + degree_z + eigenvector_z +
             constraint_z + period_factor, family = binomial(link="logit"), data = analysis)
  cat("\n--- 基准 Logit ---\n"); print(summary(m)$coefficients)
  f <- tryCatch(logistf(Outcome ~ betweenness_z + imperial_connected + degree_z +
                eigenvector_z + constraint_z + period_factor, data = analysis, firth = TRUE),
                error = function(e) {cat("Firth 未收敛:", conditionMessage(e),"\n"); NULL})
  if (!is.null(f)) { cat("\n--- Firth ---\n")
    print(data.frame(Variable=names(f$coefficients), Coef=f$coefficients,
                     OR=exp(f$coefficients), P=f$prob)) }
  write.csv(analysis, paste0(out_path, "data_", label, ".csv"), row.names=FALSE, fileEncoding="UTF-8")
  # 收集双口径稳健性对比所需的 Firth 系数（皇权嵌入、结构洞）
  res <- NULL
  if (!is.null(f)) {
    f_se <- sqrt(diag(f$var))
    keep_coef <- c("imperial_connected", "betweenness_z")
    res <- data.frame(
      口径 = label,
      变量 = factor(c("皇权嵌入", "结构洞(中介中心性)"),
                   levels = c("皇权嵌入", "结构洞(中介中心性)")),
      系数 = f$coefficients[keep_coef],
      标准误 = f_se[keep_coef],
      p值 = f$prob[keep_coef],
      stringsAsFactors = FALSE
    )
  }
  return(res)
}

# 口径A：仅僧人 MO
A <- metrics %>% filter(grepl("^MO", id))
resA <- run_models(A, "MO_only")

# 口径B：僧人+官员 MO+MA（剔除EM）
B <- metrics %>% filter(grepl("^MO|^MA", id))
resB <- run_models(B, "MO_MA")

cat("\n全部完成，双口径结果已写入：", out_path, "\n")

# ==========================================================================
# 双口径稳健性对比森林图（供 qmd 第七节引用）
# ==========================================================================
library(ggplot2)
dual <- bind_rows(resA, resB)
if (nrow(dual) > 0) {
  g_dual <- ggplot(dual, aes(x = 系数, y = 口径, color = 变量)) +
    geom_point(size = 4, position = position_dodge(width = 0.4)) +
    geom_errorbar(aes(xmin = 系数 - 1.96 * 标准误, xmax = 系数 + 1.96 * 标准误),
                  width = 0.2, linewidth = 1, position = position_dodge(width = 0.4)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
    geom_text(aes(label = sprintf("%.2f (p=%.3f)", 系数, p值)),
              hjust = ifelse(dual$系数 < 0, 1.1, -0.1), size = 3.2) +
    scale_color_manual(values = c("皇权嵌入" = "#E74C3C", "结构洞(中介中心性)" = "#3498DB")) +
    labs(title = "双口径稳健性——皇权嵌入 vs 结构洞",
         subtitle = "Firth惩罚似然估计；两口径皇权嵌入均显著、结构洞均不显著",
         x = "Firth系数", y = "样本口径", color = "变量") +
    theme_minimal() +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
  ggsave(paste0(out_path, "fig9_dual_caliber_forest.png"), g_dual, width = 10, height = 5, dpi = 300)
  cat("✅ 双口径稳健性森林图已生成 → ", out_path, "\n")
} else {
  cat("⚠️ 两口径 Firth 均未收敛，跳过双口径森林图\n")
}
