# ch04 第三、四节　五重禀赋 → 网络中心性（Firth 惩罚似然 logistic 回归）
# 输入：D:/【4期85节点】/nodes85+edges(p1-p4).xlsx（sheet edges_352，352 条无向边、85 节点）
#       ch04/_input/tbl-4-3-fivecapital.csv（85 节点 × 五重禀赋指数与交互项）
# 输出：ch04/_output 之 tbl-4-3-*.csv（正文 read.csv 读之）；图在本脚本同目录
# 说明：五重禀赋编码表由作者依传记材料人工编码，指标构造见 data dictionary；
#       本脚本只做标准化、合并中心性、拟合与出表，不改动原始编码值。
suppressMessages({
  library(igraph); library(readxl); library(dplyr); library(logistf); library(fmsb); library(ggplot2)
})

SRC_EDGE <- "D:/cgsc_dissertation/_code chapter/ch04/_input/nodes85+edges(p1-p4).xlsx"
SRC_VARS <- "D:/cgsc_dissertation/_code chapter/ch04/_input/tbl-4-3-fivecapital.csv"
OUT      <- "D:/cgsc_dissertation/_code chapter/ch04/_output"
FIG      <- "D:/cgsc_dissertation/_code chapter/ch04/4.3_五重禀赋"
for (p in c(OUT, FIG)) if (!dir.exists(p)) dir.create(p, recursive = TRUE)

cat("第一步：读取数据\n")
edges_352 <- suppressMessages(read_excel(SRC_EDGE, sheet = "edges_352"))
names(edges_352) <- tolower(names(edges_352))
regression_vars <- read.csv(SRC_VARS, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
cat("  边表", nrow(edges_352), "行；禀赋表", nrow(regression_vars), "行 x", ncol(regression_vars), "列\n")

# ---- 构建无向图并计算中心性（全书统一口径：352 条去重关系边，建图时作无向） ----
g <- igraph::graph_from_data_frame(
  edges_352[, c("source", "target")], directed = FALSE)
all_ids <- unique(c(regression_vars$id, igraph::V(g)$name))
miss <- setdiff(all_ids, igraph::V(g)$name)
if (length(miss) > 0) g <- igraph::add_vertices(g, length(miss), name = miss)
cat("  网络：节点", igraph::vcount(g), "/ 边", igraph::ecount(g),
    "/ 连通", igraph::is_connected(g), "\n")

node_metrics <- data.frame(
  id          = igraph::V(g)$name,
  betweenness = igraph::betweenness(g, directed = FALSE, normalized = TRUE),
  degree      = igraph::degree(g, mode = "all"),
  degree_in   = igraph::degree(g, mode = "all"),
  degree_out  = igraph::degree(g, mode = "all"),
  pagerank    = igraph::page_rank(g, directed = FALSE)$vector,
  eigenvector = igraph::eigen_centrality(g, directed = FALSE)$vector,
  authority   = igraph::authority_score(g)$vector,
  hub         = igraph::hub_score(g)$vector,
  stringsAsFactors = FALSE
)
node_metrics$eigenvector[is.na(node_metrics$eigenvector)] <- 0
node_metrics$authority[is.na(node_metrics$authority)] <- 0
node_metrics$hub[is.na(node_metrics$hub)] <- 0

# ---- 网络基本特征（无向口径，与上述中心性一致） ----
netstats <- data.frame(
  indicator = c("节点数", "边数", "网络密度（无向）", "连通性",
                "平均路径长度（无向）", "全局传递性（无向）", "网络直径（无向）"),
  value = c(as.character(igraph::vcount(g)), as.character(igraph::ecount(g)),
            sprintf("%.4f", igraph::edge_density(g)),
            ifelse(igraph::is_connected(g), "连通（TRUE）", "非连通"),
            sprintf("%.3f", igraph::mean_distance(g)),
            sprintf("%.3f", igraph::transitivity(g, type = "global")),
            as.character(igraph::diameter(g))),
  stringsAsFactors = FALSE)

# ---- 合并、标准化、因变量 ----
analysis_df <- regression_vars %>% left_join(node_metrics, by = "id")
analysis_df$z_body  <- scale(analysis_df$body_score)[, 1]
analysis_df$z_pers  <- scale(analysis_df$personality_index)[, 1]
analysis_df$z_know  <- scale(analysis_df$knowledge_index)[, 1]
analysis_df$z_moral <- scale(analysis_df$moral_index)[, 1]
analysis_df$z_rel   <- scale(analysis_df$relation_index)[, 1]

q80 <- function(x) quantile(x, 0.8, names = FALSE)
analysis_df$is_high_betweenness <- as.integer(analysis_df$betweenness > q80(analysis_df$betweenness))
analysis_df$is_high_degree      <- as.integer(analysis_df$degree      > q80(analysis_df$degree))
analysis_df$is_high_pagerank    <- as.integer(analysis_df$pagerank    > q80(analysis_df$pagerank))
analysis_df$centrality_composite <-
  (scale(analysis_df$betweenness)[,1] + scale(analysis_df$degree)[,1] + scale(analysis_df$pagerank)[,1]) / 3
analysis_df$is_high_composite <- as.integer(analysis_df$centrality_composite > q80(analysis_df$centrality_composite))

cat("第二步：拟合六模型\n")
FM1 <- is_high_betweenness ~ z_body + z_pers + z_know + z_moral + z_rel
FM2 <- is_high_degree      ~ z_body + z_pers + z_know + z_moral + z_rel
FM3 <- is_high_pagerank    ~ z_body + z_pers + z_know + z_moral + z_rel
FM4 <- is_high_composite   ~ z_body + z_pers + z_know + z_moral + z_rel
FM5 <- is_high_composite   ~ z_body + z_pers + z_know + z_moral + z_rel +
  z_body:z_know + z_pers:z_know + z_know:z_rel
FM6 <- is_high_composite   ~ is_chengguan + z_body + z_pers + z_know
model1 <- logistf(FM1, data = analysis_df, firth = TRUE)
model2 <- logistf(FM2, data = analysis_df, firth = TRUE)
model3 <- logistf(FM3, data = analysis_df, firth = TRUE)
model4 <- logistf(FM4, data = analysis_df, firth = TRUE)
model5 <- logistf(FM5, data = analysis_df, firth = TRUE)
model6 <- logistf(FM6, data = analysis_df, firth = TRUE)

MA <- model1; MB <- model2; MC <- model3; MD <- model4; ME <- model5; MF <- model6

# ---- 系数表（六模型合并；含 95%CI 上下限） ----
coef_list <- list()
for (i in 1:6) {
  m <- get(paste0("model", i))
  coef_list[[i]] <- data.frame(
    model = c("M1 高介数","M2 高度","M3 高PageRank","M4 综合高","M5 交互","M6 澄观标识")[i],
    term  = names(m$coefficients),
    coef  = as.numeric(m$coefficients),
    se    = sqrt(diag(m$var)),
    z     = as.numeric(m$coefficients) / sqrt(diag(m$var)),
    p     = as.numeric(m$prob),
    ci_lo = as.numeric(m$ci.lower),
    ci_hi = as.numeric(m$ci.upper),
    OR    = exp(as.numeric(m$coefficients)),
    stringsAsFactors = FALSE)
}
coef_all <- do.call(rbind, coef_list)

wald <- function(m) sum((as.numeric(m$coefficients)[-1] / sqrt(diag(m$var))[-1])^2)
lrstat <- function(m) 2 * abs(m$loglik[2] - m$loglik[1])
mods <- list(model1, model2, model3, model4, model5, model6)
dfs  <- c(5, 5, 5, 5, 8, 4)
wv <- sapply(mods, wald)
lv <- sapply(mods, lrstat)
model_compare <- data.frame(
  model = c("M1 高介数","M2 高度","M3 高PageRank","M4 综合高","M5 交互","M6 澄观标识"),
  n_predictors = dfs,
  wald   = round(wv, 4),
  wald_p = round(pchisq(wv, dfs, lower.tail = FALSE), 4),
  lr     = round(lv, 2),
  lr_p   = round(pchisq(lv, dfs, lower.tail = FALSE), 4),
  stringsAsFactors = FALSE)

# ---- 描述统计、分组、排名、预测 ----
desc_vars <- c("body_score","personality_index","knowledge_index","moral_index","relation_index",
               "five_capital_index","betweenness","degree","pagerank")
desc <- data.frame(
  variable = desc_vars,
  mean     = sapply(desc_vars, function(v) round(mean(analysis_df[[v]], na.rm = TRUE), 4)),
  sd       = sapply(desc_vars, function(v) round(sd(analysis_df[[v]], na.rm = TRUE), 4)),
  min      = sapply(desc_vars, function(v) round(min(analysis_df[[v]], na.rm = TRUE), 4)),
  median   = sapply(desc_vars, function(v) round(median(analysis_df[[v]], na.rm = TRUE), 4)),
  max      = sapply(desc_vars, function(v) round(max(analysis_df[[v]], na.rm = TRUE), 4)),
  p80      = sapply(desc_vars, function(v) round(quantile(analysis_df[[v]], 0.8, names = FALSE), 4)),
  row.names = NULL, stringsAsFactors = FALSE)

hg <- data.frame(
  dependent = c("高介数","高度","高PageRank","综合高"),
  n_high    = c(sum(analysis_df$is_high_betweenness), sum(analysis_df$is_high_degree),
                sum(analysis_df$is_high_pagerank), sum(analysis_df$is_high_composite)),
  share     = round(c(mean(analysis_df$is_high_betweenness), mean(analysis_df$is_high_degree),
                      mean(analysis_df$is_high_pagerank), mean(analysis_df$is_high_composite)), 4),
  stringsAsFactors = FALSE)

cg <- analysis_df[analysis_df$id == "MO00", ]
rank_row <- data.frame(
  indicator = c("介数中心性","度中心性","PageRank"),
  value = c(round(cg$betweenness, 4), cg$degree, round(cg$pagerank, 4)),
  rank  = c(rank(-analysis_df$betweenness, ties.method = "min")[analysis_df$id == "MO00"],
            rank(-analysis_df$degree,      ties.method = "min")[analysis_df$id == "MO00"],
            rank(-analysis_df$pagerank,    ties.method = "min")[analysis_df$id == "MO00"]),
  second = c(sort(analysis_df$betweenness, decreasing = TRUE)[2] |> round(4),
             sort(analysis_df$degree, decreasing = TRUE)[2],
             sort(analysis_df$pagerank, decreasing = TRUE)[2] |> round(4)),
  p80 = c(round(q80(analysis_df$betweenness), 4), q80(analysis_df$degree), round(q80(analysis_df$pagerank), 4)),
  stringsAsFactors = FALSE)

pred_fun <- function(model, fm, nd) {
  cf <- model$coefficients
  X <- model.matrix(fm, data = nd)
  X <- X[, names(cf), drop = FALSE]
  as.vector(1 / (1 + exp(-(X %*% cf))))
}
pred <- data.frame(
  model = c("M1 高介数","M4 综合高","M6 澄观标识"),
  prob  = round(c(pred_fun(model1, FM1, cg), pred_fun(model4, FM4, cg), pred_fun(model6, FM6, cg)), 4),
  stringsAsFactors = FALSE)

# ---- 判别力（ROC/AUC）与全样本预测 ----
auc_of <- function(model, fm, y) {
  p <- pred_fun(model, fm, analysis_df)
  r <- suppressMessages(pROC::roc(y, p, quiet = TRUE))
  as.numeric(pROC::auc(r))
}
auc_tbl <- data.frame(
  model = c("M1 高介数","M2 高度","M3 高PageRank","M4 综合高","M5 交互","M6 澄观标识"),
  auc = round(c(auc_of(model1, FM1, analysis_df$is_high_betweenness),
                auc_of(model2, FM2, analysis_df$is_high_degree),
                auc_of(model3, FM3, analysis_df$is_high_pagerank),
                auc_of(model4, FM4, analysis_df$is_high_composite),
                auc_of(model5, FM5, analysis_df$is_high_composite),
                auc_of(model6, FM6, analysis_df$is_high_composite)), 3),
  stringsAsFactors = FALSE)

# 全样本预测概率（模型4 综合高），供正文节点表使用
analysis_df$pred_high <- pred_fun(model4, FM4, analysis_df)
pred_nodes <- analysis_df[, c("id","Label","identity",
                              "body_score","personality_index","knowledge_index","moral_index","relation_index",
                              "betweenness","degree","pagerank","centrality_composite",
                              "is_high_composite","pred_high")]
pred_nodes$pred_high <- round(pred_nodes$pred_high, 4)
pred_nodes$centrality_rank <- rank(-pred_nodes$centrality_composite, ties.method = "min")
pred_nodes$pred_rank <- rank(-pred_nodes$pred_high, ties.method = "min")

# 澄观相对位置（各指数在分布中的分位）
cg_pos <- data.frame(
  dimension = c("身体基质","人格基质","知识基质","道德基质","关系基质","综合"),
  value = round(c(cg$body_score, cg$personality_index, cg$knowledge_index,
                  cg$moral_index, cg$relation_index, cg$five_capital_index), 4),
  pct_rank = round(sapply(c("body_score","personality_index","knowledge_index",
                            "moral_index","relation_index","five_capital_index"),
                          function(v) mean(analysis_df[[v]] <= cg[[v]])), 4),
  rank = sapply(c("body_score","personality_index","knowledge_index",
                  "moral_index","relation_index","five_capital_index"),
                function(v) rank(-analysis_df[[v]], ties.method = "min")[analysis_df$id == "MO00"]),
  stringsAsFactors = FALSE)

# ---- 写盘 ----
w <- function(df, name) write.csv(df, file.path(OUT, name), row.names = FALSE, fileEncoding = "UTF-8")
w(coef_all,      "tbl-4-3-coef.csv")
w(netstats,      "tbl-4-3-netstats.csv")
w(model_compare, "tbl-4-3-modelcompare.csv")
w(auc_tbl,       "tbl-4-3-auc.csv")
w(desc,          "tbl-4-3-desc.csv")
w(hg,            "tbl-4-3-highgroup.csv")
w(rank_row,      "tbl-4-3-rank.csv")
w(pred,          "tbl-4-3-pred.csv")
w(pred_nodes,    "tbl-4-3-prednodes.csv")
w(cg_pos,        "tbl-4-3-cgposition.csv")
w(node_metrics,  "tbl-4-3-centrality.csv")
w(analysis_df[, c("id","Label","identity","z_body","z_pers","z_know","z_moral","z_rel",
                  "betweenness","degree","pagerank","is_high_betweenness","is_high_degree",
                  "is_high_pagerank","centrality_composite","is_high_composite")],
                 "tbl-4-3-analysis.csv")

cat("第三步：出图\n")

# 图1 Wald 对比（柱顶标值，期名与模型名分两行）
mc <- model_compare
mc$lab <- sub(" ", "\n", mc$model)
p1 <- ggplot(mc, aes(x = reorder(lab, -wald), y = wald)) +
  geom_col(fill = "#4a6fa5", width = 0.66) +
  geom_text(aes(label = sprintf("%.2f", wald)), vjust = -0.5, size = 3.1) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Wald 统计量") +
  theme_bw(base_size = 10) +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(lineheight = 1.15))
ggsave(file.path(FIG, "fig4-3-model-comparison.png"), p1, width = 6.6, height = 4.4, dpi = 150)

# 图2 三项中心性分布
lh <- rbind(
  data.frame(v = "介数中心性", x = analysis_df$betweenness),
  data.frame(v = "度中心性",   x = analysis_df$degree),
  data.frame(v = "PageRank",   x = analysis_df$pagerank))
lh$v <- factor(lh$v, levels = c("介数中心性", "度中心性", "PageRank"))
cgv <- data.frame(v = factor(c("介数中心性", "度中心性", "PageRank"), levels = levels(lh$v)),
                  x = c(cg$betweenness, cg$degree, cg$pagerank))
labs_hist <- c("介数中心性" = sprintf("介数中心性（澄观 %.3f）", cg$betweenness),
               "度中心性"   = sprintf("度中心性（澄观 %d）", as.integer(cg$degree)),
               "PageRank"   = sprintf("PageRank（澄观 %.3f）", cg$pagerank))
p2 <- ggplot(lh, aes(x)) +
  geom_histogram(bins = 15, fill = "#c8d6e8", colour = "grey55") +
  geom_vline(data = cgv, aes(xintercept = x), colour = "#a6342b", linewidth = 0.9) +
  facet_wrap(~v, ncol = 3, scales = "free", labeller = as_labeller(labs_hist)) +
  labs(x = NULL, y = "节点数") +
  theme_bw(base_size = 10)
ggsave(file.path(FIG, "fig4-3-centrality-dist.png"), p2, width = 9.6, height = 3.6, dpi = 150)

# 图3 五重禀赋雷达（轴名用中文，刻度四段；行序与正文一致）
ids <- c("MO00", "MO14", "MO34", "MO11", "MO08")
rd <- analysis_df[match(ids, analysis_df$id),
                  c("body_score","personality_index","knowledge_index","moral_index","relation_index")]
colnames(rd) <- c("身体", "人格", "知识", "道德", "关系")
rownames(rd) <- analysis_df$Label[match(ids, analysis_df$id)]
rd <- rbind(rep(1, 5), rep(0, 5), rd)
pcols <- c("#a6342b", "#2f6f4e", "#4a6fa5", "#b58a1f", "#6b4c8a")
png(file.path(FIG, "fig4-3-radar.png"), width = 1000, height = 820, res = 140)
par(mar = c(0.6, 0.6, 2.4, 0.6))
radarchart(rd, axistype = 0, seg = 4,
           vlcex = 0.95,
           title = "五重禀赋：澄观与四位高僧对比",
           pcol = pcols, plwd = 2, plty = 1)
mtext("外圈为 1，每圈 0.25", side = 1, line = -0.4, cex = 0.75, col = "grey40")
legend("topright", legend = rownames(rd)[-(1:2)],
       col = pcols, lwd = 2, bty = "n", cex = 0.85)
dev.off()

# 图5 六模型系数森林图
zh <- c(z_body = "身体", z_pers = "人格", z_know = "知识", z_moral = "道德", z_rel = "关系",
        "z_body:z_know" = "身体×知识", "z_pers:z_know" = "人格×知识",
        "z_know:z_rel" = "知识×关系", is_chengguan = "澄观标识")
cf <- coef_all[coef_all$term != "(Intercept)", ]
cf$term_zh <- ifelse(cf$term %in% names(zh), zh[cf$term], cf$term)
cf$sig <- ifelse(cf$ci_lo > 0 | cf$ci_hi < 0, "区间不含 0", "区间含 0")
p5 <- ggplot(cf, aes(y = term_zh, colour = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
  geom_segment(aes(x = ci_lo, xend = ci_hi, yend = term_zh), linewidth = 0.5) +
  geom_point(aes(x = coef), size = 1.7) +
  facet_wrap(~model, ncol = 3, scales = "free") +
  scale_colour_manual(values = c("区间不含 0" = "#a6342b", "区间含 0" = "#4a6fa5")) +
  labs(x = "系数（log-odds）", y = NULL, colour = NULL) +
  theme_bw(base_size = 9) +
  theme(legend.position = "bottom", strip.text = element_text(size = 9))
ggsave(file.path(FIG, "fig4-3-forest.png"), p5, width = 9.2, height = 6.4, dpi = 150)

# 图6 85 节点预测概率排序
pn2 <- pred_nodes[order(-pred_nodes$pred_high), ]
pn2$grp <- ifelse(pn2$id == "MO00", "澄观",
           ifelse(pn2$id %in% c("MO14","MO34","MO11","MO08","EM04","EM06","MA09"),
                  "关键节点", "其余节点"))
pn2$rk <- seq_len(nrow(pn2))
p6 <- ggplot(pn2, aes(x = rk, y = pred_high, fill = grp)) +
  geom_col(width = 0.86) +
  annotate("text", x = 1, y = pn2$pred_high[1], label = sprintf("%.3f", pn2$pred_high[1]),
           vjust = -0.5, size = 2.9, colour = "#a6342b") +
  scale_fill_manual(values = c("澄观" = "#a6342b", "关键节点" = "#4a6fa5", "其余节点" = "grey78")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = c(1, 25, 50, 75)) +
  labs(x = "节点（按预测概率降序）", y = "预测为高综合中心性的概率", fill = NULL) +
  theme_bw(base_size = 10) +
  theme(legend.position = "top")
ggsave(file.path(FIG, "fig4-3-predprob.png"), p6, width = 9, height = 3.8, dpi = 150)

# 图8 六模型 ROC
rocs <- data.frame()
for (i in 1:6) {
  m  <- get(paste0("model", i))
  fm <- get(paste0("FM", i))
  pr <- pred_fun(m, fm, analysis_df)
  y  <- analysis_df[[all.vars(fm)[1]]]
  r  <- suppressMessages(pROC::roc(y, pr, quiet = TRUE))
  rocs <- rbind(rocs, data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities,
                                 model = sprintf("M%d  AUC %.3f", i,
                                                 as.numeric(pROC::auc(r)))))
}
p8 <- ggplot(rocs, aes(x = fpr, y = tpr, colour = model)) +
  geom_line(linewidth = 0.7) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  coord_equal() +
  labs(x = "1 − 特异度", y = "敏感度", colour = NULL) +
  theme_bw(base_size = 10) +
  theme(legend.position = c(0.99, 0.02), legend.justification = c(1, 0),
        legend.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(FIG, "fig4-3-roc.png"), p8, width = 5.4, height = 4.8, dpi = 150)

cat("\n=== 核对 ===\n")
print(model_compare)
print(rank_row)
print(pred)
cat("\n完成。输出目录：", OUT, "\n")
