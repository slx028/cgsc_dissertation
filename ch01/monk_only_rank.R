# ============================================================
# 僧人子集排名：CB_HSNA 无僧/俗字段（顶点属性仅 name/label/birth/death/gender/dynasty/source）
# 故用"俗人词表"反向识别：命中帝王、后妃、官衔、居士、道士、神祇等身份的节点判为俗人，
# 余者视为僧人（该库以《高僧传》系 nexus + 灯录谱系为主体）。
# 输出：C:\Users\31727\AppData\Local\Temp\monk_rank.txt（含俗人清单，供人工核对）
# ============================================================
SKIP_FULL_ANALYSIS <- TRUE
setwd("D:/cgsc_dissertation/_code chapter/ch01")
source("CB_HSNA_分析代码_路径修正.R", encoding = "UTF-8")
suppressPackageStartupMessages(library(igraph))

g <- read_cb_hsna(filepath)
lab <- trimws(as.character(V(g)$label))
deg <- degree(g)
sw <- strength(g, weights = E(g)$weight)
bt <- betweenness(g, directed = FALSE, normalized = FALSE, weights = NA)

# ---- 俗人词表（身份后缀/称号）----
lay_pat <- paste(c(
  "皇帝", "煬帝", "文帝", "武帝", "皇后", "太后", "太子", "公主", "王$", "國王", "郡王", "國公",
  "宰相", "相國", "尚書", "侍郎", "中書", "僕射", "御史", "刺史", "太守", "都督",
  "將軍", "節度", "觀察", "縣令", "參軍", "學士", "舍人", "員外", "秘書", "給事",
  "居士", "夫人", "先生", "道士", "真人", "天師", "龍王", "天子", "諸侯", "大夫",
  "神$", "鬼", "仙人", "長者", "秀才", "處士", "隱士"
), collapse = "|")
is_lay <- grepl(lay_pat, lab)

# 已知必须判为俗人的高知名度节点（帝王/士大夫），作为兜底核对
must_lay <- c("楊堅", "楊廣", "朱元璋", "蕭衍", "蕭子良", "張說", "陸象先", "盧藏用",
              "李旦", "錢鏐", "王維", "顔真卿", "柳宗元", "白居易", "韓愈", "李林甫",
              "魏徵", "房玄齡", "杜如晦", "王安石", "蘇軾", "歐陽修", "司馬光",
              "梁武帝", "隋文帝", "隋煬帝", "唐太宗", "武則天", "宋太祖", "元世祖")
is_lay[lab %in% must_lay] <- TRUE
# 词表误伤的僧人（法名含"儒"、"公"为尊称、般剌蜜帝为译师等），逐一剔除
not_lay <- c("明儒","道儒","陳儒","儒全","儒施","遁儒","令狐子儒","誌公","證公","崔公","秀公","贍公","楊漢公","般剌蜜帝","王")
is_lay[lab %in% not_lay] <- FALSE

cat(sprintf("\n判为俗人：%d 人（占 %.2f%%）；僧人 %d 人\n",
            sum(is_lay), 100 * mean(is_lay), sum(!is_lay)))

cat("\n== 被判俗人者按度排序前 40（供核对，若其中有僧人请指出）==\n")
o <- order(deg[is_lay], decreasing = TRUE)
print(data.frame(姓名 = lab[is_lay][o][1:40], 度 = deg[is_lay][o][1:40],
                 朝代 = V(g)$dynasty[is_lay][o][1:40]), row.names = FALSE)

rk <- function(x) sapply(x, function(v) sum(x > v) + 1)
pos <- match("A001755", V(g)$name)
monk <- which(!is_lay)

r_deg_all <- rk(deg); r_sw_all <- rk(sw); r_bt_all <- rk(bt)
r_deg_m <- rk(deg[monk]); r_sw_m <- rk(sw[monk]); r_bt_m <- rk(bt[monk])
mi <- match(pos, monk)

cat("\n== 澄观 ==\n")
cat(sprintf("度 %d：全网第 %d 位 → 僧人子集第 %d 位（共 %d 位僧人）\n",
            deg[pos], r_deg_all[pos], r_deg_m[mi], length(monk)))
cat(sprintf("加权度 %.0f：全网第 %d 位 → 僧人子集第 %d 位\n",
            sw[pos], r_sw_all[pos], r_sw_m[mi]))
cat(sprintf("中介 %.0f：全网第 %d 位 → 僧人子集第 %d 位\n",
            bt[pos], r_bt_all[pos], r_bt_m[mi]))

cat("\n== 僧人子集：中介中心性前 15 ==\n")
om <- monk[order(bt[monk], decreasing = TRUE)][1:15]
print(data.frame(名次 = r_bt_m[match(om, monk)], 姓名 = lab[om],
                 中介 = round(bt[om], 0), 度 = deg[om],
                 度名次_僧人 = r_deg_m[match(om, monk)]), row.names = FALSE)

cat("\n== 僧人子集：度前 10 ==\n")
od <- monk[order(deg[monk], decreasing = TRUE)][1:10]
print(data.frame(名次 = r_deg_m[match(od, monk)], 姓名 = lab[od], 度 = deg[od],
                 中介名次_僧人 = r_bt_m[match(od, monk)]), row.names = FALSE)
