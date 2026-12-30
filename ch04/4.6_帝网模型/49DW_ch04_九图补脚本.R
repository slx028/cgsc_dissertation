# ============================================================================
# ch04 第六节“帝网模型”九图补脚本
#   图1 帝网理想型 vs 澄观 P4(85 节点口径) 雷达
#   图2 四法界多层网络（2×2）
#   图3 四法界指标对比
#   图4 帝网概念网络映射
#   图5 帝网趋近趋势（差距分析）
#   图6 珠珠互映网络图（85 节点全网络）
#   图7 度分布对比（理想均匀 vs 实际）
#   图8 四法界演化路径（P1-P4）
#   图9 递归自相似结构（示意）
# 数据：D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx
# 输出：D:/cgsc_dissertation/images/ 同名 PNG（图1 另拷 dissertation-PDF/images）
# ============================================================================

suppressMessages({
  library(readxl); library(igraph); library(ggplot2); library(reshape2); library(dplyr)
  library(fmsb)
})

BASE <- "D:/cgsc_dissertation"
SRC  <- file.path(BASE, "_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx")
OUT  <- file.path(BASE, "_code chapter/ch04/_output")
IMG  <- file.path(BASE, "images")
PDFIMG <- "D:/cgsc/dissertation-PDF/images"
if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)

# ---------------------------------------------------------------- 数据
ed  <- read_excel(SRC, sheet = "edges_352")
nod <- read_excel(SRC, sheet = "nodes_坐标")
ed$source <- trimws(ed$source); ed$target <- trimws(ed$target)

g <- graph_from_data_frame(ed[, c("source", "target")], directed = FALSE, vertices = nod)
g <- simplify(g, remove.multiple = TRUE, remove.loops = TRUE)

deg  <- degree(g)
dens <- edge_density(g)
clus <- transitivity(g, type = "global")
apl  <- mean_distance(g, directed = FALSE)
diam <- diameter(g, directed = FALSE)
degv <- var(deg)

# 五维：密度 / 聚类 / 路径效率 / 连接度 / 中心性平衡
n <- vcount(g)
path_eff  <- 1 / apl                       # 平均路径越短、效率越高
conn      <- mean(deg) / (n - 1)
balance   <- 1 - degv / max(degv, (n - 1) * 0.25)   # 方差归一
actual <- c(dens, clus, path_eff, conn, max(balance, 0))
ideal  <- c(1, 1, 1, 1, 1)
dims   <- c("密度", "聚类系数", "路径效率", "连接度", "中心性平衡")

cat(sprintf("85 节点网络：节点 %d、边 %d、密度 %.4f、聚类 %.4f、平均路径 %.3f、度方差 %.2f\n",
            n, ecount(g), dens, clus, apl, degv))

# ---------------------------------------------------------------- 图1 雷达
rad <- data.frame(
  rbind(rep(1, 5), rep(0, 5), actual, ideal),
  row.names = c("max", "min", "实际", "理想")
)
names(rad) <- dims
png(file.path(IMG, "图1_帝网理想vs真实网络雷达图.png"), width = 8, height = 6.4,
    units = "in", res = 200)
radarchart(rad, axistype = 1,
           pcol = c("#c0392b", "#2f4f6f"), pfcol = c(scales::alpha("#c0392b", 0.22),
                                                    scales::alpha("#2f4f6f", 0.18)),
           plwd = 2, plty = c(2, 1),
           cglcol = "grey70", cglty = 1, cglwd = 0.8, axislabcol = "grey30",
           vlcex = 0.95, caxislabels = c("0", "0.25", "0.5", "0.75", "1"))
legend("topright", legend = c("帝网理想型", "澄观实际网络"), bty = "n",
       pch = 20, col = c("#c0392b", "#2f4f6f"), pt.cex = 2)
title("帝网理想型与澄观网络的五维对照", cex.main = 1.05)
dev.off()
if (dir.exists(PDFIMG)) file.copy(file.path(IMG, "图1_帝网理想vs真实网络雷达图.png"),
                                 PDFIMG, overwrite = TRUE)

# ---------------------------------------------------------------- 四法界四层
V <- V(g); L <- length(V)
cmb <- as.data.frame(t(combn(as.numeric(V), 2)))
names(cmb) <- c("a", "b")

# 事法界：实际边
shishi <- as.data.frame(ends(g, E(g), names = FALSE)); names(shishi) <- c("a", "b")

# 理法界：完全连接
lifa <- cmb

# 理事无碍：事法界边权重 0.8，其余理法界边不显（权重 0.2 视为潜在）
lishi <- shishi

# 事事无碍：事法界 + 二阶邻居补边（共邻即连）
A <- as_adjacency_matrix(g, sparse = FALSE)
CN <- (A %*% A > 0) & !(A > 0)
diag(CN) <- FALSE
extra <- which(CN, arr.ind = TRUE)
extra <- extra[extra[, 1] < extra[, 2], , drop = FALSE]
shishi2 <- rbind(shishi, data.frame(a = extra[, 1], b = extra[, 2]))

mk <- function(edges, w = NULL, name) {
  gg <- graph_from_edgelist(as.matrix(edges[, c("a", "b")]), directed = FALSE)
  gg <- add_vertices(gg, L - vcount(gg))
  gg <- simplify(gg, remove.multiple = TRUE, remove.loops = TRUE)
  list(g = gg, weight = w, name = name,
       density = edge_density(gg),
       cluster = transitivity(gg, type = "global"),
       path = mean_distance(gg, directed = FALSE),
       wmean = if (is.null(w)) 1 else w)
}
L1 <- mk(shishi,  1.0, "事法界")
L2 <- mk(lifa,    1.0, "理法界")
L3 <- mk(lishi,   0.8, "理事无碍")
L4 <- mk(shishi2, 1.2, "事事无碍")

lay <- function(gg, type = "fr") {
  co <- if (type == "circle") layout_in_circle(gg) else layout_with_fr(gg)
  data.frame(x = co[, 1], y = co[, 2], id = as.numeric(V(gg)))
}
netdf <- function(gg, name, type = "fr") {
  co <- lay(gg, type)
  e <- as.data.frame(ends(gg, E(gg), names = FALSE)); names(e) <- c("a", "b")
  e$x <- co$x[e$a]; e$y <- co$y[e$a]; e$xend <- co$x[e$b]; e$yend <- co$y[e$b]
  e$层 <- name
  e
}
# 完全图（理法界、事事无碍）边数过多，画出来只会糊成一团，故只画节点环并标注
# 每层只算一次布局，边与节点共用同一坐标
set.seed(20261118)
co1 <- layout_with_fr(L1$g)
set.seed(20261118)
co3 <- layout_with_fr(L3$g)
fitc <- function(co, r = 1.25) co / max(abs(co)) * r
co1 <- fitc(co1); co3 <- fitc(co3)
co2 <- layout_in_circle(L2$g) * 1.15
co4 <- layout_in_circle(L4$g) * 1.15

mknet <- function(gg, co, name) {
  e <- as.data.frame(ends(gg, E(gg), names = FALSE)); names(e) <- c("a", "b")
  data.frame(x = co[e$a, 1], y = co[e$a, 2], xend = co[e$b, 1], yend = co[e$b, 2], 层 = name)
}
mknode <- function(co, name) data.frame(x = co[, 1], y = co[, 2], 层 = name)

lv <- c("事法界", "理法界", "理事无碍", "事事无碍")
eall <- rbind(mknet(L1$g, co1, "事法界"), mknet(L3$g, co3, "理事无碍"))
nall <- rbind(mknode(co1, "事法界"), mknode(co2, "理法界"),
              mknode(co3, "理事无碍"), mknode(co4, "事事无碍"))
txt <- data.frame(
  层 = factor(c("理法界", "事事无碍"), levels = lv),
  x = 0, y = 1.55,
  lab = c(sprintf("完全连接：%d 条边、密度 1.000", ecount(L2$g)),
          sprintf("含二阶邻居：%d 条边、密度 1.000", ecount(L4$g)))
)
eall$层 <- factor(eall$层, levels = lv)
nall$层 <- factor(nall$层, levels = lv)

p2 <- ggplot() +
  geom_segment(data = eall, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey58", linewidth = 0.2) +
  geom_point(data = nall, aes(x = x, y = y), size = 0.7, colour = "grey20") +
  geom_text(data = txt, aes(x = x, y = y, label = lab), size = 3, colour = "grey30") +
  facet_wrap(~ 层, ncol = 2) +
  coord_fixed(xlim = c(-1.75, 1.75), ylim = c(-1.75, 1.95)) +
  labs(x = NULL, y = NULL,
       subtitle = "事法界为实际 352 条边；理事无碍仅改权重、结构不变；理法界与事事无碍为完全图，仅示节点环",
       title = "四法界的四种网络拓扑") +
  theme_bw(base_size = 11) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, size = 7.6, colour = "grey35"))
ggsave(file.path(IMG, "图2_四法界多层网络模型.png"), p2, width = 8, height = 8, dpi = 200)

# ---------------------------------------------------------------- 图3 指标对比
m3 <- data.frame(
  层 = factor(c("事法界", "理法界", "理事无碍", "事事无碍"),
              levels = c("事法界", "理法界", "理事无碍", "事事无碍")),
  密度 = c(L1$density, L2$density, L3$density, L4$density),
  聚类 = c(L1$cluster, L2$cluster, L3$cluster, L4$cluster),
  平均路径 = c(L1$path, L2$path, L3$path, L4$path),
  平均权重 = c(L1$wmean, L2$wmean, L3$wmean, L4$wmean)
)
ml <- melt(m3, id.vars = "层"); names(ml) <- c("层", "指标", "值")
p3 <- ggplot(ml, aes(x = 层, y = 值, fill = 层)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.3f", 值)), vjust = -0.4, size = 2.9) +
  facet_wrap(~ 指标, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("#8c8c8c", "#2f4f6f", "#c0392b", "#2f6f4e")) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.18))) +
  labs(x = NULL, y = NULL, title = "四法界的网络指标对比") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5), panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 15, hjust = 1))
ggsave(file.path(IMG, "图3_四法界指标对比.png"), p3, width = 8, height = 6, dpi = 200)

# ---------------------------------------------------------------- 图4 概念网络
cnode <- data.frame(
  name = c("IndrasNet", "OneBead", "MyriadBeads", "MutualContainment", "MutualPenetration",
           "MutualIdentity", "FourDharmaRealms", "ShiDharma", "LiDharma", "LiShiWuAi",
           "ShiShiWuAi", "DependentOrigination", "Emptiness", "Suchness", "BuddhaNature",
           "HuayanSutra", "ChengGuan", "SymbolicCapital"),
  group = c("本体", "本体", "本体", "关系", "关系", "关系", "框架", "框架", "框架", "框架",
            "框架", "义理", "义理", "义理", "义理", "文本", "人物", "社会"),
  stringsAsFactors = FALSE
)
cedge <- data.frame(
  from = c("IndrasNet", "IndrasNet", "IndrasNet", "OneBead", "OneBead", "MyriadBeads",
           "IndrasNet", "IndrasNet", "MutualContainment", "MutualPenetration",
           "MutualIdentity", "MutualContainment", "MutualPenetration", "MutualIdentity",
           "FourDharmaRealms", "FourDharmaRealms", "FourDharmaRealms", "FourDharmaRealms",
           "ShiDharma", "LiDharma", "LiShiWuAi", "ShiShiWuAi", "BuddhaNature",
           "DependentOrigination", "Emptiness", "Suchness", "HuayanSutra", "ChengGuan",
           "ChengGuan", "SymbolicCapital"),
  to   = c("OneBead", "MyriadBeads", "MutualContainment", "MyriadBeads", "MutualPenetration",
           "MutualIdentity", "FourDharmaRealms", "ShiShiWuAi", "MutualPenetration",
           "MutualIdentity", "ShiShiWuAi", "FourDharmaRealms", "FourDharmaRealms",
           "FourDharmaRealms", "ShiDharma", "LiDharma", "LiShiWuAi", "ShiShiWuAi",
           "DependentOrigination", "Emptiness", "BuddhaNature", "Suchness",
           "Suchness", "Emptiness", "Suchness", "IndrasNet", "ChengGuan", "HuayanSutra",
           "SymbolicCapital", "IndrasNet"),
  stringsAsFactors = FALSE
)
cg <- graph_from_data_frame(cedge, directed = FALSE, vertices = cnode)
co <- layout_with_fr(cg)
nd <- data.frame(x = co[, 1], y = co[, 2], name = V(cg)$name, group = V(cg)$group)
se <- as.data.frame(ends(cg, E(cg), names = FALSE)); names(se) <- c("from", "to")
se$x <- co[se$from, 1]; se$y <- co[se$from, 2]; se$xend <- co[se$to, 1]; se$yend <- co[se$to, 2]
nd$cx <- co[match(nd$name, V(cg)$name), 1]; nd$cy <- co[match(nd$name, V(cg)$name), 2]
cols <- c("本体" = "#c0392b", "关系" = "#e67e22", "框架" = "#2f4f6f",
          "义理" = "#2f6f4e", "文本" = "#8e6f3e", "人物" = "#6c3483", "社会" = "#117a65")
p4 <- ggplot() +
  geom_segment(data = se, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey60", linewidth = 0.3) +
  geom_point(data = nd, aes(x = cx, y = cy, colour = group), size = 3.2) +
  geom_text(data = nd, aes(x = cx, y = cy, label = name), vjust = -1.1, size = 2.8) +
  scale_colour_manual(values = cols, name = NULL) +
  coord_fixed() + labs(x = NULL, y = NULL, title = "帝网概念网络") +
  theme_bw(base_size = 11) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), plot.title = element_text(hjust = 0.5),
        legend.position = "bottom")
ggsave(file.path(IMG, "图4_帝网概念网络映射.png"), p4, width = 8, height = 7, dpi = 200)

cat(sprintf("概念网络：节点 %d、边 %d、直径 %d、平均路径 %.2f、聚类 %.3f\n",
            vcount(cg), ecount(cg), diameter(cg, directed = FALSE),
            mean_distance(cg, directed = FALSE), transitivity(cg, type = "global")))

# ---------------------------------------------------------------- 图5 差距
gap <- data.frame(维度 = factor(dims, levels = dims), 差距 = actual - ideal)
p5 <- ggplot(gap, aes(x = 维度, y = 差距, fill = 差距 > 0)) +
  geom_col(width = 0.62) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_text(aes(label = sprintf("%+.3f", 差距),
                hjust = ifelse(差距 > 0, -0.15, 1.15)), size = 3.3) +
  scale_fill_manual(values = c("TRUE" = "#c0392b", "FALSE" = "#2f4f6f"), guide = "none") +
  coord_flip() +
  scale_y_continuous(limits = c(-1.1, 0.25), expand = expansion(mult = 0.02)) +
  labs(x = NULL, y = "实际值 − 理想值", title = "澄观网络与帝网理想型的五维差距") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5), panel.grid.minor = element_blank())
ggsave(file.path(IMG, "图5_帝网趋近趋势.png"), p5, width = 8, height = 5, dpi = 200)

# ---------------------------------------------------------------- 图6 85 节点网络
grp <- ifelse(grepl("^EM", V(g)$name), "皇室",
       ifelse(grepl("^MO", V(g)$name), "僧侣",
       ifelse(grepl("^MA", V(g)$name), "朝臣", "其他")))
co6 <- layout_with_fr(g)
nd6 <- data.frame(x = co6[, 1], y = co6[, 2], id = V(g)$name, deg = deg, grp = grp,
                  lab = V(g)$Label)
se6 <- as.data.frame(ends(g, E(g), names = FALSE)); names(se6) <- c("a", "b")
se6$x <- co6[se6$a, 1]; se6$y <- co6[se6$a, 2]
se6$xend <- co6[se6$b, 1]; se6$yend <- co6[se6$b, 2]
cols6 <- c("皇室" = "#c0392b", "僧侣" = "#e67e22", "朝臣" = "#2f4f6f", "其他" = "#2f6f4e")
p6 <- ggplot() +
  geom_segment(data = se6, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey72", linewidth = 0.18) +
  geom_point(data = nd6, aes(x = x, y = y, size = deg, colour = grp), alpha = 0.85) +
  geom_text(data = nd6[nd6$deg >= 10, ], aes(x = x, y = y, label = lab),
            vjust = -1.4, size = 2.4, colour = "grey15") +
  scale_colour_manual(values = cols6, name = NULL) +
  scale_size_continuous(range = c(0.7, 5), name = "度中心性") +
  coord_fixed() + labs(x = NULL, y = NULL, title = "澄观网络（85 节点 352 边）") +
  theme_bw(base_size = 11) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), plot.title = element_text(hjust = 0.5),
        legend.position = "bottom")
ggsave(file.path(IMG, "图6_帝网珠珠互映网络图.png"), p6, width = 8.4, height = 7.6, dpi = 200)

# ---------------------------------------------------------------- 图7 度分布
d7 <- data.frame(度 = deg)
p7 <- ggplot() +
  geom_histogram(data = d7, aes(x = 度, y = ..density..), bins = 22,
                 fill = "#2f4f6f", colour = "white", alpha = 0.85) +
  geom_vline(xintercept = n - 1, colour = "#c0392b", linetype = 2, linewidth = 0.9) +
  annotate("text", x = n - 1 - 2, y = Inf, label = sprintf("理想型：全体度 = %d", n - 1),
           hjust = 1.05, vjust = 1.8, size = 3.1, colour = "#c0392b") +
  labs(x = "度", y = "密度", title = "度分布：实际网络 vs 理想均匀型") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5), panel.grid.minor = element_blank())
ggsave(file.path(IMG, "图7_度分布对比.png"), p7, width = 8, height = 5, dpi = 200)

# ---------------------------------------------------------------- 图8 演化路径
fp <- read.csv(file.path(OUT, "tbl-4-5-fourperiods.csv"), fileEncoding = "UTF-8")
lab8 <- c("P1 积累期", "P2 转型期", "P3 输出期", "P4 固化期")
z <- function(v) (v - min(v)) / (max(v) - min(v))
ev <- data.frame(
  期 = factor(lab8, levels = lab8),
  密度 = z(fp$density), 约束 = z(fp$cc_constraint), 小世界 = z(fp$sigma)
)
ml8 <- melt(ev, id.vars = "期"); names(ml8) <- c("期", "指标", "值")
p8 <- ggplot(ml8, aes(x = 期, y = 值, colour = 指标, group = 指标)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.4) +
  scale_colour_manual(values = c("密度" = "#2f4f6f", "约束" = "#c0392b", "小世界" = "#2f6f4e"),
                      name = NULL) +
  labs(x = NULL, y = "标准化值（各指标内部 min-max）",
       title = "四期网络指标的标准演化轨迹") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5), panel.grid.minor = element_blank(),
        legend.position = "bottom")
ggsave(file.path(IMG, "图8_四法界演化路径.png"), p8, width = 8, height = 5.2, dpi = 200)

# ---------------------------------------------------------------- 图9 递归示意
rec <- do.call(rbind, lapply(1:3, function(k) {
  r <- 1 / (1.6^(k - 1))
  th <- seq(0, 2 * pi, length.out = 7)[-7]
  data.frame(层 = paste0("Level ", k),
             x = r * cos(th), y = r * sin(th), r = r)
}))
center <- data.frame(x = 0, y = 0, lab = "一珠")
p9 <- ggplot() +
  lapply(1:3, function(k) NULL)
p9 <- ggplot(rec) +
  geom_point(aes(x, y, size = r), colour = "#c0392b", alpha = 0.9, show.legend = FALSE) +
  geom_text(aes(x, y, label = paste0("L", substr(层, 7, 7))), vjust = -1.2, size = 2.6) +
  geom_point(data = center, aes(x, y), size = 6, colour = "#2f4f6f") +
  geom_text(data = center, aes(x, y, label = lab), vjust = -1.6, size = 3.2) +
  facet_wrap(~ 层, ncol = 3) +
  coord_fixed() + labs(x = NULL, y = NULL, title = "递归自相似：一珠含万珠，重重无尽") +
  theme_bw(base_size = 11) +
  theme(axis.text = element_blank(), axis.ticks = element_blank(),
        panel.grid = element_blank(), plot.title = element_text(hjust = 0.5))
ggsave(file.path(IMG, "图9_帝网递归自相似结构.png"), p9, width = 9, height = 3.6, dpi = 200)

cat("\n九图已输出至", IMG, "\n")
cat("图3 指标：\n"); print(m3)

# 指标落盘，供正文代码块与表引用
write.csv(m3, file.path(OUT, "tbl-4-6-dharma-layers.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(data.frame(
  节点数 = n, 边数 = ecount(g), 密度 = dens, 全局聚类 = clus, 平均路径 = apl,
  直径 = diam, 平均度 = mean(deg), 度方差 = degv,
  理想型密度 = 1, 理想型平均度 = n - 1
), file.path(OUT, "tbl-4-6-net85.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(data.frame(节点 = V(g)$name, Label = V(g)$Label, 度 = deg, 组别 = grp),
          file.path(OUT, "tbl-4-6-net85-nodes.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("指标已写：tbl-4-6-dharma-layers / net85 / net85-nodes\n")
