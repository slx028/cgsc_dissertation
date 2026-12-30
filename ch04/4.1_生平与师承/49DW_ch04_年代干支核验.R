# ============================================================================
# ch04 第一节　澄观生卒、干支与僧腊之核算
#
# 用途：正文所据之干支、虚岁、僧腊、参学跨度，皆属年份算术，最易手算致误。
#       本脚本只做三件事——干支对应、年数差、虚岁与僧腊——不作史料判断。
# 依据：干支取公元年 modulo（天干 4 mod 10、地支 4 mod 12 起算）；
#       虚岁＝卒年－生年＋1（唐代计龄含生年）；僧腊同法，自受戒之年起算。
# 输出：ch04/_output/tbl-4-1-chronology.csv、同目录 核验日志.txt
# ============================================================================

options(stringsAsFactors = FALSE)

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)][1])
SCRIPT_DIR <- dirname(normalizePath(f))
OUT <- file.path(dirname(SCRIPT_DIR), "_output")
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

gan <- c("甲", "乙", "丙", "丁", "戊", "己", "庚", "辛", "壬", "癸")
zhi <- c("子", "丑", "寅", "卯", "辰", "巳", "午", "未", "申", "酉", "戌", "亥")
ganzhi <- function(y) paste0(gan[(y - 4) %% 10 + 1], zhi[(y - 4) %% 12 + 1])

# ── 正文所记之年
birth   <- 738   # 开元二十六年，戊寅
death   <- 839   # 开成四年，己未
ordain  <- 757   # 至德二年受戒
death2  <- 838   # 《清凉山志》等作开成三年（戊午），供对照
start16 <- 746   # 9 岁出家
wuTai   <- 776   # 大历十一年，游五台

cat("=== 干支对应 ===\n")
gz <- data.frame(
  公元年 = c(birth, 838, death, 837,
             776),
  正文所记 = c("开元二十六年（生年）", "开成三年", "开成四年／己未",
               "开成二年（《释门正统》，正文判为笔误）", "大历十一年（游五台）"),
  干支 = c(ganzhi(birth), ganzhi(838), ganzhi(death), ganzhi(837), ganzhi(776)),
  check.names = FALSE
)
print(gz, row.names = FALSE)
cat("\n=== 年数 ===\n")
cat(sprintf("虚岁：%d－%d＋1 ＝ %d（正文作 102：%s）\n",
            death, birth, death - birth + 1,
            ifelse(death - birth + 1 == 102, "合", "不合")))
cat(sprintf("僧腊（卒 839）：%d－%d＋1 ＝ %d（正文作 83：%s）\n",
            death, ordain, death - ordain + 1,
            ifelse(death - ordain + 1 == 83, "合", "不合")))
cat(sprintf("僧腊（卒 838 之对照）：%d－%d＋1 ＝ %d（正文作 82：%s）\n",
            death2, ordain, death2 - ordain + 1,
            ifelse(death2 - ordain + 1 == 82, "合", "不合")))
cat(sprintf("参学跨度：%d－%d ＝ %d 年（正文作约 30 年：%s）\n",
            wuTai, start16, wuTai - start16,
            ifelse(wuTai - start16 == 30, "合", "不合")))
cat(sprintf("出家与游五台之虚岁：%d 年 %d 岁；%d 年 %d 岁\n",
            start16, start16 - birth + 1, wuTai, wuTai - birth + 1))

write.csv(gz, file.path(OUT, "tbl-4-1-chronology.csv"), row.names = FALSE, fileEncoding = "UTF-8")

log <- c(
  sprintf("生年 %d（%s）；卒年 %d（%s）；受戒 %d（%s）",
          birth, ganzhi(birth), death, ganzhi(death), ordain, ganzhi(ordain)),
  sprintf("虚岁 %d、僧腊 %d、参学跨度 %d 年", death - birth + 1,
          death - ordain + 1, wuTai - start16),
  sprintf("出家 %d 年 %d 虚岁；游五台 %d 年 %d 虚岁（正文作 40 岁）",
          start16, start16 - birth + 1, wuTai, wuTai - birth + 1)
)
writeLines(log, file.path(OUT, "4.1_核验日志.txt"), useBytes = FALSE)
cat("\n已写出 tbl-4-1-chronology.csv 与 4.1_核验日志.txt\n")
