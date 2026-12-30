# ch07 · 7.6 第六节 分布表（三线表）
# 输入：_output/events_rem.csv（78DW 生成，38 条）
# 输出：_output/tbl_s7_6_direction.csv、tbl_s7_6_type.csv；控制台打印 kable
# 用法：Rscript 81DW_ch07_7_6_tables.R

suppressPackageStartupMessages({
  library(knitr)
})

base <- "D:/cgsc_dissertation/_code chapter/ch07/7.6/_output"
ev <- read.csv(file.path(base, "events_rem.csv"), fileEncoding = "UTF-8-BOM",
               stringsAsFactors = FALSE)

ev$period <- ifelse(ev$year <= 768, "P1",
             ifelse(ev$year <= 799, "P2",
             ifelse(ev$year <= 810, "P3", "P4")))

dir_lab <- c(them2cg = "对方发起", mutual = "双方共事", cg2them = "澄观发起")
ev$direction_lab <- dir_lab[ev$direction]

# 表一：发起方向 × 期
tab_dir <- as.data.frame.matrix(table(factor(ev$direction_lab, levels = unname(dir_lab)),
                                      factor(ev$period, levels = c("P1","P2","P3","P4"))))
tab_dir <- cbind(方向 = rownames(tab_dir), tab_dir, 合计 = rowSums(tab_dir))
rownames(tab_dir) <- NULL
tab_dir <- rbind(tab_dir, data.frame(方向 = "合计",
                                     P1 = sum(tab_dir$P1), P2 = sum(tab_dir$P2),
                                     P3 = sum(tab_dir$P3), P4 = sum(tab_dir$P4),
                                     合计 = sum(tab_dir$合计)))

# 表二：类型 × 期
type_order <- c("师承受戒","译场共事","诏请迎送","请法讲说","护法供养","撰述赠序")
tab_type <- as.data.frame.matrix(table(factor(ev$type, levels = type_order),
                                        factor(ev$period, levels = c("P1","P2","P3","P4"))))
tab_type <- cbind(类型 = rownames(tab_type), tab_type, 合计 = rowSums(tab_type))
rownames(tab_type) <- NULL
tab_type <- rbind(tab_type, data.frame(类型 = "合计",
                                       P1 = sum(tab_type$P1), P2 = sum(tab_type$P2),
                                       P3 = sum(tab_type$P3), P4 = sum(tab_type$P4),
                                       合计 = sum(tab_type$合计)))

write.csv(tab_dir,  file.path(base, "tbl_s7_6_direction.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab_type, file.path(base, "tbl_s7_6_type.csv"),      row.names = FALSE, fileEncoding = "UTF-8")

cat("\n=== tbl-s7-6-direction ===\n")
print(kable(tab_dir, booktabs = TRUE, align = "c",
            caption = sprintf("发起方向与四期分布（N = %d）", sum(tab_dir$合计[-nrow(tab_dir)]))))

cat("\n=== tbl-s7-6-type ===\n")
print(kable(tab_type, booktabs = TRUE, align = "c",
            caption = sprintf("关系类型与四期分布（N = %d）", sum(tab_type$合计[-nrow(tab_type)]))))

# 表三：两轮盘点对照（由 80DW_ch07_7_6_tables.py 生成）
inv <- read.csv(file.path(base, "tbl_s7_6_inventory.csv"),
                fileEncoding = "UTF-8-BOM", check.names = FALSE,
                stringsAsFactors = FALSE)
cat("\n=== tbl-s7-6-inventory ===\n")
print(kable(inv, booktabs = TRUE, align = c("l", "r", "r", "r", "l"),
            caption = "两轮盘点对照"))

# 表四：盘点漏斗（102 → 38 剔除账）
fun <- read.csv(file.path(base, "tbl_s7_6_funnel.csv"),
                fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
cat("\n=== tbl-s7-6-funnel ===\n")
print(kable(fun, booktabs = TRUE, align = c("l", "r", "l"),
            caption = "事件表盘点的收束过程（102 → 38）"))

# 表五：REM 四元组字段要求 vs 38 条实况（由 83DW_..._gap_tables.py 生成）
fld <- read.csv(file.path(base, "tbl_s7_6_fields.csv"),
                fileEncoding = "UTF-8-BOM", check.names = FALSE,
                stringsAsFactors = FALSE)
cat("\n=== tbl-s7-6-fields ===\n")
print(kable(fld, booktabs = TRUE, align = c("l", "l", "l", "l"),
            caption = "REM 四元组字段要求与 38 条事件的实况"))

# 表六：四个动态网络模型的最低要求与本数据缺口
alt <- read.csv(file.path(base, "tbl_s7_6_alternatives.csv"),
                fileEncoding = "UTF-8-BOM", check.names = FALSE,
                stringsAsFactors = FALSE)
cat("\n=== tbl-s7-6-alternatives ===\n")
print(kable(alt, booktabs = TRUE, align = c("l", "l", "l", "l"),
            caption = "四个动态网络模型的最低要求与本数据的缺口"))
