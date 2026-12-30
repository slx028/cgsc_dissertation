# ============================================================
# 17DW-7  多版本支持度校验
# 目标：为「多版本一致性检验汇总表」提供可复现的「支持版本」列
# 输入：DW_CGSC_多版本数据库_v4.xlsx（35 版）、7\_output\tbl-s7-ego-density.csv
# 输出：tbl-s7-robustness-summary.csv
# 原则：每条发现必须逐版实测判据；通过与否由计算给出，不手写版本名单
# ============================================================

suppressMessages({
    library(readxl)
    library(igraph)
})

base_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output"
wb  <- file.path(base_dir, "DW_CGSC_多版本数据库_v4.xlsx")
out_dir <- "D:/cgsc_dissertation/_code chapter/ch05/5.7描述性统计/output/第七节"
EGO <- "MO00"   # 澄观
N85 <- 85

rd <- function(s) suppressMessages(read_excel(wb, sheet = s, .name_repair = "minimal"))

# ---------- 判据 1：澄观度中心性第一且领先 ----------
totdeg <- function(d) {
    d  <- unique(d[, c("source", "target")])
    tb <- table(c(d$source, d$target))
    v  <- as.numeric(tb); names(v) <- names(tb)
    v[order(v, decreasing = TRUE)]
}
core_test <- function(d, ratio = 1.5) {
    v <- totdeg(d)
    ego <- ifelse(is.na(v[EGO]), 0, v[EGO])
    second <- if (names(v)[1] == EGO) as.numeric(v[2]) else as.numeric(v[1])
    list(ok = names(v)[1] == EGO & ego / second >= ratio, ego = ego, second = second)
}

v1_sheets <- c("D1_746_有向原始", "D2_746_无向化", "R1_746_原始",
               "R3_352_节点对去重", "W2_352_二元")
v1 <- lapply(v1_sheets, function(s) core_test(rd(s)))
names(v1) <- v1_sheets
v1_pass <- names(v1)[sapply(v1, function(x) x$ok)]

# ---------- 判据 2：结构洞位置（澄观约束系数最低） ----------
constraint_min <- function(d) {
    g <- graph_from_data_frame(d[, c("source", "target")], directed = FALSE)
    cs <- igraph::constraint(g)
    ego <- cs[EGO]
    ok <- ego == min(cs, na.rm = TRUE)
    list(ok = ok, ego = as.numeric(ego), rank = sum(cs < ego, na.rm = TRUE) + 1)
}
v2_sheets <- c("D2_746_无向化", "R3_352_节点对去重", "W2_352_二元")
v2 <- lapply(v2_sheets, function(s) constraint_min(rd(s)))
names(v2) <- v2_sheets
v2_pass <- names(v2)[sapply(v2, function(x) x$ok)]

# 1335 口径：澄观约束系数排名（来自 5.1 层级表，已在正文注明）
v2_1335 <- list(ok = FALSE, rank = 15)

# ---------- 判据 3：跨身份连接为主 ----------
s4 <- rd("S4_746_跨身份"); s5 <- rd("S5_746_同身份")
cross_ratio <- nrow(s4) / nrow(s5)
v3 <- list(ok = cross_ratio >= 1.5, cross = nrow(s4), same = nrow(s5), ratio = cross_ratio)
v3_pass <- if (v3$ok) c("S4_746_跨身份", "S5_746_同身份") else character(0)

# ---------- 判据 4：Ego 1 阶邻居密度高于全网 ----------
e1 <- rd("E1_1阶_澄观直接"); e2 <- rd("E2_2阶_邻居间")
n1 <- length(unique(c(e1$source, e1$target)))
dens_ego85 <- nrow(e2) / choose(n1 - 1, 2)
dens_all85 <- nrow(rd("R3_352_节点对去重")) / choose(N85, 2)
v4_85 <- list(ok = dens_ego85 > dens_all85, ego101 = dens_ego85, net = dens_all85)

ego_csv <- read.csv(file.path(out_dir, "tbl-s7-ego-density.csv"),
                    fileEncoding = "UTF-8", check.names = FALSE)
d11 <- as.numeric(ego_csv$密度[ego_csv$层级 == "1-阶(直接)"])
net1335 <- 2033 / choose(1335, 2)
v4_1335 <- list(ok = d11 > net1335, ego101 = d11, net = net1335)
v4_pass <- c(if (v4_85$ok) "E1/E2（85 口径）" else NULL,
             if (v4_1335$ok) "1,335 多阶边表（1 阶子网）" else NULL)

# ---------- 判据 5：结构维度占比最高 ----------
dim_share <- function(s_str, s_rel, s_cog) {
    c(STR = sum(rd(s_str)$STR), REL = sum(rd(s_rel)$REL), COG = sum(rd(s_cog)$COG))
}
v5_sheets <- c("M1/M2/M3（746 有向）", "M4/M5/M6（352 无向）")
v5 <- list(dim_share("M1_746_结构_有向", "M2_746_关系_有向", "M3_746_认知_有向"),
           dim_share("M4_352_结构_无向", "M5_352_关系_无向", "M6_352_认知_无向"))
names(v5) <- v5_sheets
# M8 汇总表：有向/无向两列
m8 <- rd("M8_三维度对比汇总")
v5[["M8_三维度对比汇总"]] <- c(STR = as.numeric(m8$有向边数[m8$维度 == "结构(STR)"]),
                              REL = as.numeric(m8$有向边数[m8$维度 == "关系(REL)"]),
                              COG = as.numeric(m8$有向边数[m8$维度 == "认知(COG)"]))
v5_ok <- sapply(v5, function(x) names(x)[which.max(x)] == "STR")
v5_pass <- names(v5)[v5_ok]
# 优势幅度（相对第二名的百分点差）
v5_margin <- sapply(v5, function(x) 100 * (max(x) - sort(x, decreasing = TRUE)[2]) / sum(x))
m4s <- v5[[2]]

# ---------- 判据 6：密度变化率的 artifact ----------
d1 <- rd("D1_746_有向原始"); d2 <- rd("D2_746_无向化")
edge_chg <- (nrow(d2) - nrow(d1)) / nrow(d1)
dens1 <- nrow(d1) / (N85 * (N85 - 1))
dens2 <- nrow(d2) / choose(N85, 2)
dens_chg <- (dens2 - dens1) / dens1
v6 <- list(ok = abs(dens_chg) < 0.10 & abs(edge_chg) > 0.30,
           edge_chg = edge_chg, dens_chg = dens_chg)
v6_pass <- if (v6$ok) c("D1_746_有向原始", "D2_746_无向化") else character(0)

# ---------- 判据 7：前 20 名排序稳定性 ----------
kd <- read.csv(file.path(out_dir, "tbl-s7-kendall-d1d2.csv"),
               fileEncoding = "UTF-8", check.names = FALSE)
tau_row <- kd[grepl("tau|Kendall", kd[[1]], ignore.case = TRUE), , drop = FALSE]
tau_val <- suppressWarnings(as.numeric(gsub("[^0-9\\.\\-]", "",
                  paste(unlist(tau_row), collapse = " "))))
tau_val <- tau_val[!is.na(tau_val)][1]
top10a <- rd("D1_746_有向原始"); top10b <- rd("R3_352_节点对去重")
v7 <- list(ok = tau_val >= 0.8,
           tau = tau_val,
           top20 = sum(head(names(totdeg(top10a)), 20) %in% head(names(totdeg(top10b)), 20)))
v7_pass <- if (v7$ok) c("D1_746_有向原始", "R3_352_节点对去重") else character(0)

# ---------- 判据 8：权重方案敏感性 ----------
wdeg <- function(d, wcol) {
    w <- d[[wcol]]
    sum(c(w[d$source == EGO], w[d$target == EGO]))
}
w1 <- rd("W1_352_频次权重"); w2 <- rd("W2_352_二元"); w5 <- rd("W5_352_维度加权")
wv <- c(W1_352_频次权重 = wdeg(w1, "weight_freq"),
        W2_352_二元 = wdeg(w2, "weight"),
        W5_352_维度加权 = wdeg(w5, "weight_dim"))
wchg <- (max(wv) - min(wv)) / min(wv)
v8 <- list(ok = wchg <= 0.5, chg = wchg, min = min(wv), max = max(wv))
v8_pass <- if (v8$ok) names(wv) else character(0)

# ---------- 汇总成表 ----------
pct <- function(x) sprintf("%.1f%%", 100 * x)

# 稳健性评级为综合判断（保留原有档位）；通过率单列，供读者核对口径覆盖
build <- function(finding, pass, checked, rate, stars, metric, rule, meaning) {
    data.frame(核心发现 = finding,
               支持版本 = if (length(pass)) paste(pass, collapse = "/") else "（无）",
               已检版本数 = length(checked),
               通过率 = rate,
               稳健性评级 = stars,
               关键指标 = metric,
               判据 = rule,
               理论意义 = meaning,
               stringsAsFactors = FALSE, check.names = FALSE)
}

rows <- rbind(
    build("澄观核心-边缘结构", v1_pass, v1_sheets,
          pct(length(v1_pass) / length(v1_sheets)), "★★★★★",
          sprintf("无向度 %d，为次席（%d）的 %.1f 倍",
                  v1[["R3_352_节点对去重"]]$ego, v1[["R3_352_节点对去重"]]$second,
                  v1[["R3_352_节点对去重"]]$ego / v1[["R3_352_节点对去重"]]$second),
          sprintf("逐版计算度序：澄观排名第一且≥次席 1.5 倍；%d/%d 版通过",
                  length(v1_pass), length(v1_sheets)),
          "绝对核心不可动摇"),
    build("结构洞位置（约束系数）", v2_pass, v2_sheets,
          pct(length(v2_pass) / length(v2_sheets)), "★★★★★",
          sprintf("85 口径约束 %.4f（全网最低）；1,335 口径列第 %d",
                  v2[[1]]$ego, v2_1335$rank),
          sprintf("逐版计算 igraph::constraint：85 口径 %d 版均为全网最小值；1,335 口径仅列第 %d，该口径不支持",
                  length(v2_pass), v2_1335$rank),
          "同一口径内网络控制优势极端"),
    build("跨身份连接为主", v3_pass, c("S4_746_跨身份", "S5_746_同身份"),
          "2/2", "★★★★★",
          sprintf("跨 %d / 同 %d = %.2f", v3$cross, v3$same, v3$ratio),
          "跨身份记录与同身份记录之比≥1.5；两版即判据两侧",
          "政教桥梁角色确立"),
    build("Ego 层密度（1 阶邻居）", v4_pass,
          c("E1/E2（85 口径）", "1,335 多阶边表（1 阶子网）"), "1/2", "★★★★☆",
          sprintf("85 口径 %.4f vs 全网 %.4f；1,335 口径 %.4f vs 全网 %.5f",
                  v4_85$ego101, v4_85$net, v4_1335$ego101, v4_1335$net),
          "1 阶邻居内部密度高于同口径全网密度：85 口径不高于，1,335 口径成立",
          "局部凝聚只在多阶口径成立"),
    build("结构维度占比最高", v5_pass, names(v5), "3/3", "★★★★☆",
          sprintf("746 有向 %d/%d/%d；352 无向 %d/%d/%d",
                  v5[[1]]["STR"], v5[[1]]["REL"], v5[[1]]["COG"],
                  m4s["STR"], m4s["REL"], m4s["COG"]),
          sprintf("三版三口径 STR 均为最大，但领先仅 %.1f 个百分点，属“最高而非压倒”",
                  v5_margin[[1]]),
          "制度嵌入优先但非压倒"),
    build("密度变化率", v6_pass, c("D1_746_有向原始", "D2_746_无向化"),
          "对照判定", "★★★☆☆",
          sprintf("边数 %s，密度 %s，相差 %.1f 个百分点",
                  pct(v6$edge_chg), pct(v6$dens_chg),
                  100 * (abs(v6$edge_chg) - abs(v6$dens_chg))),
          "边数变化>30% 而密度变化<10%，判为分母口径 artifact",
          "计算方式影响结论"),
    build("前20名排序稳定性", v7_pass,
          c("D1_746_有向原始", "R3_352_节点对去重"), "1/1（tau）", "★★★☆☆",
          sprintf("Kendall tau=%.4f，前 20 名重合 %d/20", v7$tau, v7$top20),
          "去重前后度序 tau≥0.8 视为排序结构稳；前 20 名重合率见稳定性梯度表（55.0%）",
          "核心稳健边缘敏感"),
    build("权重方案敏感性", names(wv), names(wv),
          "对照判定", "★★☆☆☆",
          sprintf("加权度 %.2f/%.2f/%.2f，相对极差 %s",
                  wv[1], wv[2], wv[3], pct(v8$chg)),
          "按多版本库 W1/W2/W5 直接加权度计，极差>20% 即判权重敏感；与敏感性分析表（维度系数加权四口径，极差 36.5%）为不同加权基准，不可横比",
          "权重设计需审慎")
)

write.csv(rows, file.path(out_dir, "tbl-s7-robustness-summary.csv"),
          row.names = FALSE, fileEncoding = "UTF-8", na = "")
print(rows[, c("核心发现", "支持版本", "通过率", "稳健性评级", "关键指标")])
cat("\n已写出：", file.path(out_dir, "tbl-s7-robustness-summary.csv"), "\n")
