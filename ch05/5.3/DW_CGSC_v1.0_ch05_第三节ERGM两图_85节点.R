# ============================================================
# DW_CGSC_v1.0_ch05_第三节ERGM两图_85节点.R
# 依 85 节点 / 746 记录 / 618 弧 之三模型 ERGM 结果，重绘：
#   1) fig-model-comparison  四机制系数之三模型比较（分组柱）
#   2) fig-coef-stability    五核心系数随模型扩展之变动（点线）
# 数据来源：_output/output_三模型ERGM/三模型系数.csv
#   （DW_CGSC_v1.0_ch05_第三节三模型ERGM_85节点.R 产出）
# 注：该 CSV 第 5 列为 MCMC 接受百分比（恒 0），第 6 列为 z 值；
#     P 值由此处按 z 重算（p = 2*pnorm(-|z|)），不依赖 CSV 之列名。
# ============================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(ggplot2)
})

BASE_DIR <- "D:/cgsc_dissertation/_code chapter/ch05/5.3"
CSV      <- file.path(BASE_DIR, "_output/output_三模型ERGM", "三模型系数.csv")
IMG_DIR  <- "D:/cgsc/dissertation-PDF/images"

stopifnot(file.exists(CSV), dir.exists(IMG_DIR))

coef <- read.csv(CSV, fileEncoding = "UTF-8", check.names = FALSE)
# 实际列序：模型 | 项 | 估计值 | 标准误 | MCMC% | z
names(coef) <- c("模型", "项", "估计值", "标准误", "MCMC", "z")
coef$P值 <- 2 * pnorm(-abs(coef$z))

star <- function(p) ifelse(p < 0.001, "***",
                    ifelse(p < 0.01, "**",
                    ifelse(p < 0.05, "*", "")))
coef$标记 <- star(coef$P值)
coef$展示 <- paste0(sprintf("%.3f", coef$估计值), coef$标记)

WRITE <- function(d, file, w, h) {
  ggsave(file.path(IMG_DIR, file), d, width = w, height = h, dpi = 300)
  cat("已输出:", file.path(IMG_DIR, file), "\n")
}
THEME <- theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(size = 10, face = "bold"),
        plot.subtitle = element_text(size = 7.2, colour = "grey35"),
        plot.caption = element_text(size = 6.6, colour = "grey40"))

# ---- 图1：四机制系数 × 三模型（分组柱）----
MECH <- c("edgecov.geo_pol", "edgecov.cg_geo", "edgecov.city", "edgecov.circuit")
LMECH <- c("geo_pol\n地理×政治", "cg_geo\n澄观×地理", "city\n同城", "circuit\n同道")
names(LMECH) <- MECH

d1 <- coef[coef$项 %in% MECH, ]
d1$标签 <- factor(LMECH[as.character(d1$项)], levels = LMECH)
d1$模型 <- factor(d1$模型, levels = c("A", "B", "C"))
d1$偏移 <- ifelse(d1$估计值 >= 0, -0.55, 1.35)

p1 <- ggplot(d1, aes(x = 标签, y = 估计值, fill = 模型)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7,
           colour = "grey25", linewidth = 0.25) +
  geom_hline(yintercept = 0, linewidth = 0.45, colour = "grey20") +
  geom_text(aes(label = 展示, vjust = 偏移),
            position = position_dodge(width = 0.78),
            size = 2.5, colour = "grey10") +
  scale_fill_manual(values = c(A = "#4E79A7", B = "#E1A33B", C = "#A6A6A6")) +
  scale_y_continuous(limits = c(-0.34, 0.40), breaks = seq(-0.3, 0.3, 0.1),
                     labels = function(b) sprintf("%.1f", b)) +
  labs(x = NULL, y = "ERGM 系数估计值", fill = "模型",
       title = "ERGM 三模型之四机制系数（85 节点 / 746 条关系记录）",
       subtitle = "A 最简；B 加同城；C 再加同道。*** p<0.001；无星号示与零无异",
       caption = "注：city 与 circuit 二项在三模型中皆不显著（p=0.562、0.975），故无星号。") +
  THEME +
  theme(legend.position = "top",
        axis.text.x = element_text(size = 7.6, lineheight = 0.95))

WRITE(p1, "ergm_model_comparison_85.png", 8.2, 4.8)

# ---- 图2：五核心系数随模型扩展之变动（点线）----
KEEP <- c(MECH, "nodematch.is_monk")
LABS <- c("geo_pol（地理×政治）", "cg_geo（澄观×地理）", "city（同城）",
          "circuit（同道）", "nodematch（僧人同质）")
names(LABS) <- KEEP

d2 <- coef[coef$项 %in% KEEP, ]
d2$标签 <- factor(LABS[as.character(d2$项)], levels = LABS[KEEP])
d2$模型 <- factor(d2$模型, levels = c("A", "B", "C"))
d2$显著 <- ifelse(d2$标记 == "", "不显著", "显著")
d2$vy <- d2$估计值 + ifelse(d2$估计值 >= 0, 0.06, -0.06)
# city、circuit 二项近零，其值已见表，图上不标以避重叠
d2$展示[d2$项 %in% c("edgecov.city", "edgecov.circuit")] <- ""

p2 <- ggplot(d2, aes(x = 模型, y = 估计值, group = 标签, colour = 标签)) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey55", linetype = "dashed") +
  geom_line(linewidth = 0.55) +
  geom_point(aes(shape = 显著), size = 2.3, stroke = 0.7) +
  geom_text(aes(y = vy, label = 展示), size = 2.45, show.legend = FALSE) +
  scale_shape_manual(values = c(显著 = 16, 不显著 = 1), name = NULL) +
  scale_colour_manual(values = c("#4E79A7", "#C0504D", "#E1A33B",
                                 "#59A14F", "#8064A2")) +
  labs(x = "模型（A 最简 → B 加同城 → C 加同道）", y = "ERGM 系数估计值",
       colour = "变量",
       title = "ERGM 核心系数之三模型稳定性（85 节点 / 746 条关系记录）",
       subtitle = "实心点示显著（p<0.05），空心点示与零无异；纵轴虚线为零",
       caption = "注：nodematch（僧人同质）一项数值远高于其余四项，故与机制项同轴并列仅示其位次，比较当以同项之三模型为限。") +
  THEME +
  theme(legend.position = "right",
        legend.text = element_text(size = 7),
        legend.key.height = unit(0.42, "cm"))

WRITE(p2, "fig_ergm_coef_stability_85.png", 8.0, 4.8)

# ---- 附：极差表，供正文核对 ----
rng <- aggregate(估计值 ~ 标签, data = d2, function(v) round(diff(range(v)), 4))
print(rng)
cat("\n完成。\n")
