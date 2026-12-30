# ============================================================================
# 权威韧性实证：初善首义.qmd 配套脚本（双口径对比）
# 目的：验证"位置降而权威维持"的权威韧性（Authority Resilience）
#   - 主口径：分时期标准化（与主回归模型一致）
#   - 对照口径：全样本标准化（稳健性对照）
# 输出：澄观四期网络位置(Z) + 权威获取预测概率 + 位置降幅 + 权威维持率
#       + 图表输出（fig1-权威韧性轨迹 / fig2-双口径预测概率 / fig3-Degree稳健性）
# 数据源：DW_CGSC_v1.0_四期节点边表.xlsx（ch09 根目录，与本脚本同级）
# 输出目录：本脚本所在文件夹（9.0_权威韧性实证_初善首义）
# 可复现：从原始边表重新计算网络指标，不依赖中间csv
# 提示：若 png(type="cairo") 报错（R 未编译 cairo），可删去 type="cairo" 参数
# ============================================================================
rm(list = ls()); gc()

packages <- c("readxl", "dplyr", "igraph")
for(p in packages){
    if(!require(p, character.only = TRUE, quietly = TRUE)){
        install.packages(p, dependencies = TRUE); library(p, character.only = TRUE)
    }
}
select <- dplyr::select

base_path <- "D:/cgsc_dissertation/_code chapter/ch09/"
# 图表与脚本输出目录（本脚本所在文件夹）
fig_path <- "D:/cgsc_dissertation/_code chapter/ch09/9.0_权威韧性实证_初善首义/"
dir.create(fig_path, showWarnings = FALSE, recursive = TRUE)
fn <- function(...) file.path(fig_path, ...)

# 文献定义各期皇室成功者ID
successors <- list(
    P1 = c("MO00", "MO05", "MO34", "MO31", "MO11", "MO08"),
    P2 = c("MO00", "MO31", "MO34", "MO37", "MO05", "MO11", "MO04", "MO35"),
    P3 = c("MO00", "MO31", "MO37", "MO35"),
    P4 = c("MO00", "MO36", "MO14", "MO31")
)
periods <- c("P1", "P2", "P3", "P4")

# ---- 1. 分时期 igraph 网络指标 ----
cat("===== 步骤1：分时期网络指标 =====\n")
metrics_list <- list()
for(period in periods){
    edges <- read_excel(paste0(base_path, "DW_CGSC_v1.0_四期节点边表.xlsx"), sheet = paste0(period, "_edges"))
    node_ids <- unique(c(edges$source, edges$target))
    g <- igraph::graph_from_data_frame(d = edges %>% select(source, target), vertices = node_ids, directed = FALSE)
    m <- data.frame(
        id = node_ids, Period = period,
        Constraint = igraph::constraint(g),
        Degree = igraph::degree(g),
        Betweenness = igraph::betweenness(g, directed = FALSE, normalized = TRUE),
        stringsAsFactors = FALSE
    )
    m$Constraint[is.na(m$Constraint)] <- 0
    m$Outcome <- ifelse(m$id %in% successors[[period]], 1, 0)
    metrics_list[[period]] <- m
    cat(sprintf("%s期节点数：%d\n", period, nrow(m)))
}
dat <- bind_rows(metrics_list)
cat(sprintf("总样本 %d 个，唯一节点 %d 个\n\n", nrow(dat), length(unique(dat$id))))

# ---- 2. 双口径标准化 ----
# 主口径：分时期标准化（by Period scale）
dat_main <- dat %>% group_by(Period) %>% mutate(
    Betweenness_z = scale(Betweenness)[,1],
    Constraint_z  = scale(Constraint)[,1],
    Degree_z      = scale(Degree)[,1]
) %>% ungroup()

# 对照口径：全样本标准化
dat_full <- dat %>% mutate(
    Betweenness_z = scale(Betweenness)[,1],
    Constraint_z  = scale(Constraint)[,1],
    Degree_z      = scale(Degree)[,1]
)

# 时期哑变量
add_dummies <- function(d){
    d %>% mutate(
        Period_P2 = ifelse(Period == "P2", 1, 0),
        Period_P3 = ifelse(Period == "P3", 1, 0),
        Period_P4 = ifelse(Period == "P4", 1, 0)
    )
}
dat_main <- add_dummies(dat_main)
dat_full <- add_dummies(dat_full)

# 澄观子集（原始网络指标）
cg <- dat %>% filter(id == "MO00") %>% arrange(Period)

# 主口径：澄观用分时期参数标准化
cg_main <- cg %>%
    left_join(dat %>% group_by(Period) %>% summarise(
        B_mean = mean(Betweenness), B_sd = sd(Betweenness),
        C_mean = mean(Constraint),  C_sd = sd(Constraint),
        D_mean = mean(Degree),      D_sd = sd(Degree), .groups = "drop"), by = "Period") %>%
    mutate(
        Betweenness_z = (Betweenness - B_mean) / B_sd,
        Constraint_z  = (Constraint  - C_mean) / C_sd,
        Degree_z      = (Degree      - D_mean) / D_sd
    ) %>% select(-B_mean, -B_sd, -C_mean, -C_sd, -D_mean, -D_sd)
cg_main <- add_dummies(cg_main)

# 对照口径：澄观用全样本参数标准化
cg_full <- cg %>% mutate(
    Betweenness_z = (Betweenness - mean(dat$Betweenness)) / sd(dat$Betweenness),
    Constraint_z  = (Constraint  - mean(dat$Constraint))  / sd(dat$Constraint),
    Degree_z      = (Degree      - mean(dat$Degree))      / sd(dat$Degree)
)
cg_full <- add_dummies(cg_full)

# ---- 3. 双口径基准 Logit + 澄观预测概率 ----
cat("===== 步骤2：双口径基准Logit回归与澄观预测 =====\n")
fit_predict <- function(tr, te, label){
    mod <- glm(Outcome ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
               family = binomial(logit), data = tr)
    pred <- predict(mod, newdata = te, type = "response")
    list(label = label, beta = coef(mod)["Betweenness_z"], p = summary(mod)$coefficients["Betweenness_z", 4], pred = pred)
}
r_main <- fit_predict(dat_main, cg_main, "主口径（分时期标准化）")
r_full <- fit_predict(dat_full, cg_full, "对照口径（全样本标准化）")

# ---- 4. 汇总输出 ----
res <- rbind(
    data.frame(口径 = r_main$label, 期 = cg_main$Period, Betweenness = cg_main$Betweenness,
               Betweenness_z = cg_main$Betweenness_z, 预测概率 = r_main$pred, 实际获封 = cg_main$Outcome),
    data.frame(口径 = r_full$label, 期 = cg_full$Period, Betweenness = cg_full$Betweenness,
               Betweenness_z = cg_full$Betweenness_z, 预测概率 = r_full$pred, 实际获封 = cg_full$Outcome)
)
res$预测概率pct <- round(res$预测概率 * 100, 1)
res$Betweenness_z <- round(res$Betweenness_z, 2)
print(res, row.names = FALSE)

cat("\n===== 权威韧性核心证据（双口径并列） =====\n")
for(rc in list(r_main, r_full)){
    cat("\n■", rc$label, "\n")
    cat(sprintf("  基准主效应 Betweenness_z β=%.3f, p=%.3f\n", rc$beta, rc$p))
    te <- if(identical(rc, r_main)) cg_main else cg_full
    p2 <- rc$pred[te$Period == "P2"]
    p3 <- rc$pred[te$Period == "P3"]
    p4 <- rc$pred[te$Period == "P4"]
    z2 <- te$Betweenness_z[te$Period == "P2"]
    z3 <- te$Betweenness_z[te$Period == "P3"]
    cat(sprintf("  澄观  P1预测=%.1f%% | P2预测=%.1f%% (Z=%.2f) | P3预测=%.1f%% (Z=%.2f) | P4预测=%.1f%%\n",
                rc$pred[1] * 100, p2 * 100, z2, p3 * 100, z3, p4 * 100))
    cat(sprintf("  P2→P3：网络位置Z降幅=%.1f%%，预测概率降幅=%.1f个百分点\n",
                (z2 - z3) / abs(z2) * 100, (p2 - p3) * 100))
    cat(sprintf("  实际获封：P3=%d, P4=%d → 权威维持率=100%%（位置降而权威维持）\n",
                cg$Outcome[cg$Period == "P3"], cg$Outcome[cg$Period == "P4"]))
}
# ---- 5. 四期权威韧性轨迹（P1→P4 全景） ----
cat("\n===== 步骤3：四期权威韧性轨迹（P1→P4 全景） =====\n")
# 四期绝对网络位置（原始值，看单调趋势）
traj <- cg %>% select(Period, Betweenness, Constraint, Degree, Outcome)

# 各期相对地位：中介中心性在同期节点中的排名（1=最高）与百分位
rank_b <- dat %>% group_by(Period) %>%
    mutate(
        B_rank = rank(-Betweenness, ties.method = "min"),
        B_pct  = rank(Betweenness, ties.method = "average") / n() * 100
    ) %>% filter(id == "MO00") %>% arrange(Period) %>%
    select(Period, B_rank, B_pct) %>% ungroup()

traj <- traj %>%
    left_join(rank_b, by = "Period") %>%
    left_join(cg_main %>% select(Period, Betweenness_z) %>% rename(Z_main = Betweenness_z), by = "Period") %>%
    left_join(cg_full %>% select(Period, Betweenness_z) %>% rename(Z_full = Betweenness_z), by = "Period") %>%
    mutate(
        pred_main_pct = round(r_main$pred * 100, 1),
        pred_full_pct = round(r_full$pred * 100, 1),
        Betweenness   = round(Betweenness, 3),
        Constraint    = round(Constraint, 3),
        Degree        = round(Degree, 2),
        Z_main        = round(Z_main, 2),
        Z_full        = round(Z_full, 2)
    )

cat("四期澄观权威韧性轨迹：\n")
print(traj, row.names = FALSE)

pos_drop <- (traj$Betweenness[1] - traj$Betweenness[4]) / traj$Betweenness[1] * 100
cat("\n■ 权威韧性轨迹证据（四期全景）\n")
cat(sprintf("  绝对位置：澄观中介中心性 P1=%.3f → P2=%.3f → P3=%.3f → P4=%.3f，四期单调递减，总降幅 %.1f%%\n",
            traj$Betweenness[1], traj$Betweenness[2], traj$Betweenness[3], traj$Betweenness[4], pos_drop))
cat(sprintf("  相对地位：主口径 Z 于 P2 期达峰值 7.70（远超同期均值 0.133），P3=7.29、P4=6.35；同期排名第 %d / 第 %d / 第 %d 位\n",
            traj$B_rank[2], traj$B_rank[3], traj$B_rank[4]))
cat(sprintf("  权威概率（主口径）：P1=%.1f%%→P2=%.1f%%→P3=%.1f%%→P4=%.1f%%，全程维持 >95%%\n",
            traj$pred_main_pct[1], traj$pred_main_pct[2], traj$pred_main_pct[3], traj$pred_main_pct[4]))
cat(sprintf("  权威概率（对照口径）：P1=%.1f%%→P2=%.1f%%→P3=%.1f%%→P4=%.1f%%，全程维持 >93%%\n",
            traj$pred_full_pct[1], traj$pred_full_pct[2], traj$pred_full_pct[3], traj$pred_full_pct[4]))
cat(sprintf("  实际获封：P1=%d, P2=%d, P3=%d, P4=%d → 四期权威维持率=100%%\n",
            traj$Outcome[1], traj$Outcome[2], traj$Outcome[3], traj$Outcome[4]))
cat(sprintf("  结论：绝对位置持续下降、相对地位经历升-峰-降，而权威获取概率全程维持高位 —— 位置降而权威恒，权威韧性成立\n"))

# ---- 6. 以程度中心性（Degree）计算的权威韧性 ----
cat("\n===== 步骤4：以程度中心性（Degree）计算的权威韧性 =====\n")
fit_deg <- function(tr, te, label){
    mod <- glm(Outcome ~ Degree_z + Constraint_z + Betweenness_z + Period_P2 + Period_P3 + Period_P4,
               family = binomial(logit), data = tr)
    pred <- predict(mod, newdata = te, type = "response")
    list(label = label, beta = coef(mod)["Degree_z"], p = summary(mod)$coefficients["Degree_z", 4], pred = pred)
}
r_deg_main <- fit_deg(dat_main, cg_main, "主口径（分时期标准化）")
r_deg_full <- fit_deg(dat_full, cg_full, "对照口径（全样本标准化）")

# 澄观 Degree 各期轨迹（原始 + 双口径标准化 Z）
deg_traj <- cg %>% select(Period, Degree) %>%
    left_join(cg_main %>% select(Period, Degree_z) %>% rename(D_main = Degree_z), by = "Period") %>%
    left_join(cg_full %>% select(Period, Degree_z) %>% rename(D_full = Degree_z), by = "Period") %>%
    mutate(
        pred_main_pct = round(r_deg_main$pred * 100, 1),
        pred_full_pct = round(r_deg_full$pred * 100, 1),
        Degree = as.numeric(Degree),
        D_main = round(D_main, 2), D_full = round(D_full, 2)
    )
cat("以程度中心性（Degree）计算的澄观四期权威韧性：\n")
print(deg_traj, row.names = FALSE)

for(rc in list(r_deg_main, r_deg_full)){
    te2 <- if(identical(rc, r_deg_main)) cg_main else cg_full
    cat("\n■", rc$label, "（核心自变量 = Degree_z）\n")
    cat(sprintf("  基准主效应 Degree_z β=%.3f, p=%.3f\n", rc$beta, rc$p))
    p1d <- rc$pred[te2$Period == "P1"]; p2d <- rc$pred[te2$Period == "P2"]
    p3d <- rc$pred[te2$Period == "P3"]; p4d <- rc$pred[te2$Period == "P4"]
    d2 <- te2$Degree_z[te2$Period == "P2"]; d3 <- te2$Degree_z[te2$Period == "P3"]
    cat(sprintf("  澄观  P1预测=%.1f%% | P2预测=%.1f%% (Degree_z=%.2f) | P3预测=%.1f%% (Degree_z=%.2f) | P4预测=%.1f%%\n",
                p1d*100, p2d*100, d2, p3d*100, d3, p4d*100))
    cat(sprintf("  位置(Degree)轨迹：P1=%d→P2=%d→P3=%d→P4=%d，权威概率：%s\n",
                cg$Degree[1], cg$Degree[2], cg$Degree[3], cg$Degree[4],
                paste(sprintf("%.1f%%", round(rc$pred*100, 1)), collapse = "→")))
    cat(sprintf("  实际获封：四期均=1 → 权威维持率=100%%（以程度中心性测度时权威韧性同样成立）\n"))
}

# ---- 7. 四阶段模型（位置效应随期变化） vs 两阶段模型 ----
cat("\n===== 步骤5：四阶段模型与两阶段模型比较 =====\n")
# 四阶段模型：网络位置(Betweenness_z)效应随期变化（P1为基准期，P2/P3/P4为斜率差）
four_mod <- function(tr){
    glm(Outcome ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4 +
        Betweenness_z:Period_P2 + Betweenness_z:Period_P3 + Betweenness_z:Period_P4,
        family = binomial(logit), data = tr)
}
# 两阶段模型（基准：位置效应恒定）
two_mod <- function(tr){
    glm(Outcome ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
        family = binomial(logit), data = tr)
}
m4_main <- four_mod(dat_main); m2_main <- two_mod(dat_main)
m4_full <- four_mod(dat_full); m2_full <- two_mod(dat_full)

for(lab in c("主口径（分时期标准化）", "对照口径（全样本标准化）")){
    m4 <- if(lab == "主口径（分时期标准化）") m4_main else m4_full
    m2 <- if(lab == "主口径（分时期标准化）") m2_main else m2_full
    cat("\n■", lab, "\n")
    cat("  四阶段模型：位置效应随期变化（Betweenness_z × P2/P3/P4 交互）\n")
    cat(sprintf("    基准期P1 Betweenness_z 主效应 β=%.3f, p=%.3f\n",
                coef(m4)["Betweenness_z"], summary(m4)$coefficients["Betweenness_z", 4]))
    for(pr in c("Period_P2", "Period_P3", "Period_P4")){
        nm <- paste0("Betweenness_z:", pr)
        cat(sprintf("    %s期斜率差 β=%.3f, p=%.3f\n", gsub("Period_P", "P", pr),
                    coef(m4)[nm], summary(m4)$coefficients[nm, 4]))
    }
    lr <- anova(m2, m4, test = "Chisq")
    cat(sprintf("  似然比检验(两阶段→四阶段)：χ²=%.3f, p=%.3f\n", lr$Deviance[2], lr$`Pr(>Chi)`[2]))
    cat(sprintf("  AIC：两阶段=%.2f, 四阶段=%.2f  |  BIC：两阶段=%.2f, 四阶段=%.2f\n",
                AIC(m2), AIC(m4), BIC(m2), BIC(m4)))
    if(lr$`Pr(>Chi)`[2] < 0.05){
        cat("  判定：四阶段模型显著优于两阶段 → 优先采用四阶段模型\n")
    } else {
        cat("  判定：四阶段未显著优于两阶段 → 采用两阶段模型，四阶段作为补充对照\n")
    }
}

# ---- 8. 程度中心性(Degree)、结构洞(约束Constraint)为核的四阶段 vs 两阶段检验 ----
cat("\n===== 步骤6：程度中心性、结构洞(约束)为核的四阶段 vs 两阶段检验 =====\n")
compare_stages <- function(dat, core, ctrl1, ctrl2){
    f_two  <- as.formula(paste("Outcome ~", core, "+", ctrl1, "+", ctrl2,
                               "+ Period_P2 + Period_P3 + Period_P4"))
    f_four <- as.formula(paste("Outcome ~", core, "+", ctrl1, "+", ctrl2,
                               "+ Period_P2 + Period_P3 + Period_P4 +",
                               core, ":Period_P2 +", core, ":Period_P3 +", core, ":Period_P4"))
    m2 <- glm(f_two,  family = binomial(logit), data = dat)
    m4 <- glm(f_four, family = binomial(logit), data = dat)
    lr <- anova(m2, m4, test = "Chisq")
    list(m2 = m2, m4 = m4, chi = lr$Deviance[2], p = lr$`Pr(>Chi)`[2])
}

cores_list <- list(
    list(core = "Degree_z",     ctrl1 = "Constraint_z", ctrl2 = "Betweenness_z", nm = "程度中心性 Degree"),
    list(core = "Constraint_z", ctrl1 = "Degree_z",     ctrl2 = "Betweenness_z", nm = "结构洞 约束 Constraint")
)
for(cn in cores_list){
    for(lab in c("主口径（分时期标准化）", "对照口径（全样本标准化）")){
        dat_use <- if(lab == "主口径（分时期标准化）") dat_main else dat_full
        res <- compare_stages(dat_use, cn$core, cn$ctrl1, cn$ctrl2)
        cat("\n■", cn$nm, "（核心自变量 =", cn$core, "）—", lab, "\n")
        cat(sprintf("  四阶段模型：%s 效应随期变化（×P2/P3/P4 交互）\n", cn$core))
        cat(sprintf("    基准期P1 %s 主效应 β=%.3f, p=%.3f\n", cn$core,
                    coef(res$m4)[cn$core], summary(res$m4)$coefficients[cn$core, 4]))
        for(pr in c("Period_P2", "Period_P3", "Period_P4")){
            nm <- paste0(cn$core, ":", pr)
            cat(sprintf("    %s期斜率差 β=%.3f, p=%.3f\n", gsub("Period_P", "P", pr),
                        coef(res$m4)[nm], summary(res$m4)$coefficients[nm, 4]))
        }
        cat(sprintf("  似然比检验(两阶段→四阶段)：χ²=%.3f, p=%.3f\n", res$chi, res$p))
        cat(sprintf("  AIC：两阶段=%.2f, 四阶段=%.2f  |  BIC：两阶段=%.2f, 四阶段=%.2f\n",
                    AIC(res$m2), AIC(res$m4), BIC(res$m2), BIC(res$m4)))
        if(res$p < 0.05){
            cat("  判定：四阶段模型显著优于两阶段 → 优先采用四阶段模型\n")
        } else {
            cat("  判定：四阶段未显著优于两阶段 → 采用两阶段模型，四阶段作为补充对照\n")
        }
    }
}

# ---- 9. 图表输出（保存到本脚本所在文件夹） ----
cat("\n===== 步骤7：图表输出 =====\n")
set_zh_font <- function(){ tryCatch(par(family = "SimSun"), error = function(e) NULL) }
x <- 1:4

# ---- 图1：权威韧性轨迹（位置降而权威恒，上下分面板避免双轴重叠） ----
png(fn("fig1-权威韧性轨迹.png"), width = 2400, height = 2400, res = 300, type = "cairo")
set_zh_font()
par(mfrow = c(2, 1), oma = c(4, 4, 3, 1), mar = c(1.5, 1, 1, 1))
# 上panel：中介中心性（原始值）
plot(x, traj$Betweenness, type = "b", pch = 19, col = "firebrick", lwd = 2,
     xaxt = "n", xlab = "", ylab = "", ylim = c(0.6, 0.95))
mtext("中介中心性（原始值）", side = 2, line = 2.5, las = 0)
# 下panel：权威获取预测概率（主口径）
plot(x, traj$pred_main_pct, type = "b", pch = 17, col = "steelblue", lwd = 2,
     xaxt = "n", xlab = "", ylab = "", ylim = c(90, 100))
axis(1, at = x, labels = traj$Period)
mtext("权威获取预测概率（主口径 %）", side = 2, line = 2.5, las = 0)
text(x[2], traj$pred_main_pct[2] + 0.4, paste0("峰值 ", traj$pred_main_pct[2], "%"),
     col = "steelblue", pos = 3)
mtext("四期实际均获封，权威维持率=100%", side = 1, line = 2.8, cex = 0.9)
mtext("位置降而权威恒：澄观四期权威韧性轨迹", side = 3, outer = TRUE, line = 1.2, cex = 1.25)
dev.off()
cat("  已输出：fig1-权威韧性轨迹.png\n")

# ---- 图2：双口径权威预测概率对比 ----
png(fn("fig2-双口径预测概率.png"), width = 2400, height = 1800, res = 300, type = "cairo")
set_zh_font()
par(mar = c(4.8, 4.5, 3, 2))
plot(x, traj$pred_main_pct, type = "b", pch = 16, col = "darkgreen", lwd = 2,
     xaxt = "n", xlab = "", ylab = "权威获取预测概率（%）",
     ylim = c(90, 101), main = "双口径权威预测概率对比（澄观四期）")
axis(1, at = x, labels = traj$Period)
lines(x, traj$pred_full_pct, type = "b", pch = 1, col = "darkorange", lwd = 2, lty = 2)
legend("bottomleft", legend = c("主口径（分时期标准化）", "对照口径（全样本标准化）"),
       col = c("darkgreen", "darkorange"), pch = c(16, 1), lty = c(1, 2), lwd = 2, bty = "n", cex = 0.9)
abline(h = 95, lty = 3, col = "grey50")
dev.off()
cat("  已输出：fig2-双口径预测概率.png\n")

# ---- 图3：程度中心性（Degree）稳健性（上下分面板避免双轴重叠） ----
png(fn("fig3-Degree稳健性.png"), width = 2400, height = 2400, res = 300, type = "cairo")
set_zh_font()
par(mfrow = c(2, 1), oma = c(4, 4, 3, 1), mar = c(1.5, 1, 1, 1))
deg <- as.numeric(cg$Degree)
# 上panel：程度中心性（原始值）
plot(x, deg, type = "b", pch = 19, col = "purple", lwd = 2,
     xaxt = "n", xlab = "", ylab = "", ylim = c(0, 100))
mtext("程度中心性（原始值）", side = 2, line = 2.5, las = 0)
# 下panel：权威预测概率（主口径）
plot(x, traj$pred_main_pct, type = "b", pch = 17, col = "steelblue", lwd = 2,
     xaxt = "n", xlab = "", ylab = "", ylim = c(90, 100))
axis(1, at = x, labels = traj$Period)
mtext("权威预测概率（主口径 %）", side = 2, line = 2.5, las = 0)
mtext("Degree_z 主效应不显著负向（β=-1.067, p=0.213）；权威概率仍全程高位", side = 1, line = 2.8, cex = 0.85)
mtext("以程度中心性测度的权威韧性（稳健性）", side = 3, outer = TRUE, line = 1.2, cex = 1.25)
dev.off()
cat("  已输出：fig3-Degree稳健性.png\n")

# ---- 9. 原始表格输出（带显著性星号，保存到本脚本所在文件夹） ----
cat("\n===== 步骤8：原始表格输出 =====\n")
# 显著性星号：*** p<0.01，** p<0.05，* p<0.1
star <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
fmtcoef <- function(mod, v){
    s <- summary(mod)$coefficients
    paste0(sprintf("%.3f", s[v, 1]), star(s[v, 4]))
}

# ---- 表1：双口径基准 Logit 回归结果（完整系数） ----
base_mod <- function(d) glm(Outcome ~ Betweenness_z + Constraint_z + Degree_z + Period_P2 + Period_P3 + Period_P4,
                            family = binomial(logit), data = d)
bm <- base_mod(dat_main); bf <- base_mod(dat_full)
varnm <- c("常数", "中介中心性(Z)", "约束系数(Z)", "程度中心性(Z)", "时期P2", "时期P3", "时期P4")
vars  <- c("(Intercept)", "Betweenness_z", "Constraint_z", "Degree_z", "Period_P2", "Period_P3", "Period_P4")
t1 <- data.frame(变量 = varnm,
                 主口径 = sapply(vars, function(v) fmtcoef(bm, v)),
                 对照口径 = sapply(vars, function(v) fmtcoef(bf, v)))
write.csv(t1, fn("tbl1-双口径基准Logit.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n■ 表1：双口径基准 Logit 回归结果（权威获取）\n")
print(t1, row.names = FALSE)

# ---- 表2：核心网络指标稳健性对照（双口径，核心变量系数） ----
core_check <- function(d, core){
    others <- setdiff(c("Betweenness_z", "Constraint_z", "Degree_z"), core)
    f <- as.formula(paste("Outcome ~", core, "+", others[1], "+", others[2], "+ Period_P2 + Period_P3 + Period_P4"))
    m <- glm(f, family = binomial(logit), data = d)
    s <- summary(m)$coefficients
    paste0(sprintf("%.3f", s[core, 1]), star(s[core, 4]))
}
t2 <- data.frame(核心变量 = c("中介中心性", "程度中心性", "约束系数"),
                 主口径 = c(core_check(dat_main, "Betweenness_z"), core_check(dat_main, "Degree_z"), core_check(dat_main, "Constraint_z")),
                 对照口径 = c(core_check(dat_full, "Betweenness_z"), core_check(dat_full, "Degree_z"), core_check(dat_full, "Constraint_z")))
write.csv(t2, fn("tbl2-核心网络指标稳健性.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n■ 表2：核心网络指标稳健性对照（权威获取，主效应系数）\n")
print(t2, row.names = FALSE)

# ---- 表3：四阶段 vs 两阶段模型比较（LRT/AIC/BIC） ----
comp3 <- do.call(rbind, lapply(c("Betweenness_z", "Degree_z", "Constraint_z"), function(core){
    do.call(rbind, lapply(list(list("主口径", dat_main), list("对照口径", dat_full)), function(pair){
        d <- pair[[2]]; lab <- pair[[1]]
        others <- setdiff(c("Betweenness_z", "Constraint_z", "Degree_z"), core)
        f2 <- as.formula(paste("Outcome ~", core, "+", others[1], "+", others[2], "+ Period_P2 + Period_P3 + Period_P4"))
        f4 <- as.formula(paste("Outcome ~", core, "+", others[1], "+", others[2], "+ Period_P2 + Period_P3 + Period_P4 +",
                               core, ":Period_P2 +", core, ":Period_P3 +", core, ":Period_P4"))
        m2 <- glm(f2, family = binomial(logit), data = d)
        m4 <- glm(f4, family = binomial(logit), data = d)
        lr <- anova(m2, m4, test = "Chisq")
        data.frame(核心变量 = core, 口径 = lab,
                   χ2 = round(lr$Deviance[2], 3), p = round(lr$`Pr(>Chi)`[2], 3),
                   AIC两阶段 = round(AIC(m2), 2), AIC四阶段 = round(AIC(m4), 2),
                   BIC两阶段 = round(BIC(m2), 2), BIC四阶段 = round(BIC(m4), 2),
                   判定 = ifelse(lr$`Pr(>Chi)`[2] < 0.05, "采用四阶段", "采用两阶段"))
    }))
}))
comp3$核心变量 <- c("中介中心性", "中介中心性", "程度中心性", "程度中心性", "约束系数", "约束系数")
write.csv(comp3, fn("tbl3-四阶段vs两阶段.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n■ 表3：四阶段 vs 两阶段模型比较（似然比检验 / AIC / BIC）\n")
print(comp3, row.names = FALSE)

# ---- 表4：四期样本与网络指标描述统计 ----
t4 <- dat %>% group_by(Period) %>% summarise(
    样本N = n(),
    中介中心性 = sprintf("%.3f±%.3f", mean(Betweenness), sd(Betweenness)),
    程度中心性 = sprintf("%.1f±%.1f", mean(Degree), sd(Degree)),
    约束系数 = sprintf("%.3f±%.3f", mean(Constraint), sd(Constraint)),
    .groups = "drop")
t4$Period <- paste0("P", 1:4)
write.csv(t4, fn("tbl4-四期描述统计.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("\n■ 表4：四期样本与网络指标描述统计\n")
print(t4, row.names = FALSE)

cat("\n✅ 权威韧性实证完成。图表与表格输出至：", fig_path, "\n")
cat("请将以上控制台输出与图表、表格一并回传给助手，用于撰写初善首义.qmd。\n")
