# ch07 引言三善结构图（紧凑版：框宽贴文字，不留大片内白）
# 左栏：初善首义（引言）；中栏：五节实证；右栏：后善末义（本章小结五答）
png("D:/cgsc_dissertation/_code chapter/ch07/7.0/ch07_fig7_three_stage.png",
    width = 1880, height = 1480, res = 150, type = "windows")
windowsFonts(zh = windowsFont("SimSun"))
par(family = "zh", mar = c(0, 0, 0, 0), xpd = NA)
plot.new(); plot.window(xlim = c(28, 132), ylim = c(19.2, 101.0))

box <- function(x0, y0, x1, y1, fill, border = "#8a8a8a", lwd = 1.1) {
  rect(x0, y0, x1, y1, col = fill, border = border, lwd = lwd)
}

MX <- 68.5                # 主栏中线（整列向左靠拢）
LX <- 50.0; RX <- 79.4    # 主栏左右缘（宽随最长行 29.37）

# ── 核心命题横幅
box(30.5, 94.6, 122, 100.2, "#EDE7F6", border = "#7E57C2", lwd = 1.4)
text(76.25, 97.4, "帝网之性（核心命题）：不谈体相，只看功能运作", cex = 1.5, font = 2)

# ── 三善之序
text(36, 90.6, "初善首义", cex = 1.5, font = 2)
text(MX, 90.6, "中善正义", cex = 1.5, font = 2)
text(109, 90.6, "后善末义", cex = 1.5, font = 2)
segments(44, 90.6, 60, 90.6, col = "#9a9a9a", lwd = 1.2)
segments(72, 90.6, 100, 90.6, col = "#9a9a9a", lwd = 1.2)
text(36, 87.2, "引言：帝网之性的提出", cex = 0.95, font = 3)
text(MX, 87.2, "五节：悖论—机制—层级—师承—多阶", cex = 0.95, font = 3)
text(109, 87.2, "本章小结：五答归总", cex = 0.95, font = 3)

# ── 1. 问题层（三问纵排；与下方各框同宽同左缘）
box(30.5, 73.2, 44.6, 86.2, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(36, 82.6, "1. 问题层", cex = 1.0, font = 2)
text(36, 77.4, "三问\n（首义所立）", cex = 0.8)
q  <- c("悖论：越成功越被稀释", "机制：局部结构生成全局", "层级：资本跨层转化")
qd <- c("四期 OR 单调递减", "互惠·同质·中心性·传递", "M1→M2→M3→M4 漏斗")
s1 <- c("第一节　主珠效应与制度稀释", "第二节　网络形成机制",
        "第三节　三层漏斗 MRQAP", "第四节　师承之网",
        "第五节　多阶网络")
s2 <- c("四期 ERGM 综合模型：OR 45.11→22.64→8.67→8.40",
        "四期 ERGM 六模型：互惠·同质·中心性·传递",
        "M1→M2→M3→M4：r 0.3054／0.6711／−0.0038",
        "141 节点 145 边：出度 37、入度 13",
        "1335 节点 2385 边：互惠·层级·传递·反星型")
# 统一框宽：以整列中字最长的一行（第一节说明行）为准，左右各留 1
wy0  <- max(strwidth("珠之为珠不在材质，而在含影、发光与交彻", cex = 1.1, font = 2),
            strwidth("不坏一多：光强不因分散而减弱，反因众珠交映而归于平淡", cex = 0.92))
secw <- sapply(1:5, function(i) max(strwidth(s1[i], cex = 1.05, font = 2),
                                    strwidth(s2[i], cex = 1.06)))
WW   <- max(c(secw, wy0)) + 2
cat("DIAG WW:", round(WW, 2), "secw:", paste(round(secw, 2), collapse = "/"),
    "wy0:", round(wy0, 2), "\n")
qy0 <- c(82.2, 77.7, 73.2); qh <- 4.0
for (i in 1:3) {
  box(MX - WW / 2, qy0[i], MX + WW / 2, qy0[i] + qh, "#E8EAF6", border = "#5C6BC0", lwd = 1.2)
  text(MX, qy0[i] + 2.8, q[i], cex = 1.15, font = 2)
  text(MX, qy0[i] + 1.05, qd[i], cex = 1.0, col = "#333333")
}

# ── 2. 实证层（五节纵排）
box(30.5, 34.4, 44.6, 72.2, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(36, 56.8, "2. 实证层", cex = 1.0, font = 2)
text(36, 51.6, "五节\n（逐节递进）", cex = 0.8)

y0 <- c(66.4, 58.4, 50.4, 42.4, 34.4); bh <- 5.8
for (i in 1:5) {
  box(MX - WW / 2, y0[i], MX + WW / 2, y0[i] + bh, "#E8F5E9", border = "#43A047", lwd = 1.2)
  text(MX, y0[i] + 4.0, s1[i], cex = 1.05, font = 2)
  text(MX, y0[i] + 1.5, s2[i], cex = 1.06, col = "#444444")
}

# ── 3. 义理层
box(30.5, 21.0, 44.6, 28.0, "#F5F5F5", border = "#9e9e9e", lwd = 1.0)
text(36, 25.7, "3. 义理层", cex = 1.0, font = 2)
text(36, 22.9, "帝网诠释\n双向互释", cex = 0.7)
box(MX - WW / 2, 21.0, MX + WW / 2, 28.0, "#ECEFF1", border = "#546E7A", lwd = 1.2)
text(MX, 25.9, "珠之为珠不在材质，而在含影、发光与交彻", cex = 1.1, font = 2)
text(MX, 22.7, "不坏一多：光强不因分散而减弱，反因众珠交映而归于平淡", cex = 0.92)
arrows(MX, 34.4, MX, 28.4, length = 0.07, angle = 22, col = "#546E7A", lwd = 1.3)

# ── 右栏：后善末义（本章小结五答）
box(96, 21.0, 122, 86.2, "#F4F1EA", border = "#8a8a8a", lwd = 1.1)
text(109, 82.4, "五答归总", cex = 0.92, font = 3)
text(109, 79.2, "性起：不是体相，而是机制", cex = 0.78)
text(109, 74.8, "一答　主珠递减", cex = 0.82, font = 2)
text(109, 72.4, "45.11→22.64→8.67→8.40", cex = 0.72, col = "#444444")
text(109, 68.4, "二答　机制之纲", cex = 0.82, font = 2)
text(109, 66.0, "互惠·同质·中心性·传递", cex = 0.72, col = "#444444")
text(109, 62.0, "三答　跨层转化", cex = 0.82, font = 2)
text(109, 59.6, "M1-M2 0.3054", cex = 0.72, col = "#444444")
text(109, 57.2, "M2-M3 0.6711", cex = 0.72, col = "#444444")
text(109, 53.2, "四答　师承之网", cex = 0.82, font = 2)
text(109, 50.8, "141 节点　出 37／入 13", cex = 0.72, col = "#444444")
text(109, 46.8, "五答　多阶涌现", cex = 0.82, font = 2)
text(109, 44.4, "跨层 82.8%（1975／2385）", cex = 0.72, col = "#444444")
text(109, 40.4, "附　结构洞之辨", cex = 0.80, font = 2)
text(109, 38.0, "嗣肇约束 0.818、中介 0", cex = 0.72, col = "#444444")
text(109, 35.6, "不是信息桥，是担保者", cex = 0.72, col = "#444444")
text(109, 29.4, "帝　网", cex = 0.95, font = 2)
text(109, 26.4, "光光相照", cex = 0.78, col = "#555555")
text(109, 24.2, "影影相含", cex = 0.78, col = "#555555")

dev.off()
cat("saved\n")
