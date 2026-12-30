# ============================================================
# 86DW_ch08_第六节_强关系的弱功能_全流程.R
# 澄观社会资本网络（85 节点 / 746 条有向记录）：第六节「强关系的弱功能」唯一出口
#
# 用途：为 ch08 第六节（结构—关系—认知三维度社会资本分析）全部表、图与正文数字
#   提供唯一出口。本节与前五节之口径不同，须先明：
#
#   · 前五节（8.1／8.2／8.3）用「全网 85 顶点、有向记录、四支划分」；
#   · 本节用「有边节点子网、无向简单图、三维度归属（可重叠）」。
#     即：每期先取该期有边之节点为顶点集，同期同 dyad 之多条记录折为一条无向边，
#     故边数小于有向记录数；节点数亦小于 85（P1 23、P2 65、P3 57、P4 44）。
#
#   阶段 A —— 66 类 relationship_type 之三维度编码（STR／REL／COG），一行一类，
#              可与正文「维度操作化」表逐条对读；未列之类型报错中断，故无漏编；
#   阶段 B —— 总体网络（有边节点子网）四期指标：节点、边、密度、平均度、
#              澄观度数与中心性、三角形、连通分量；
#   阶段 C —— 三维度子网 × 四期指标（子网含多维归属之边，故三支边数之和大于总边数）；
#   阶段 D —— 三维度边数占比（以三支之和为分母）；
#   阶段 E —— 三维度节点类型构成（皇帝／官员／僧人），身份分层之据；
#   阶段 F —— 三角形之逐期逐维；
#   阶段 G —— 澄观三维度中心性对比与 H1–H4 判定；
#   阶段 H —— 出版级图六张；
#   阶段 I —— 汇总。
#
# 数据源（只读，禁改）：
#   D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx
#     · nodes_total ：85 行，id / Label / 身份（僧人 46、官员 30、皇帝 9）
#     · edges_746   ：746 行有向记录，source / target / relationship_type / period
#
# 指标定义（与本节正文所声明者一致，勿与他节混用）：
#   1. 图：无向图；顶点取当期有边者（孤立点不入图），故 n 为「有边节点数」（P1 23、P2 65、
#      P3 57、P4 44，合 85 人中之有记录者）。
#   2. 边数 m 取「记录数」而非去重 dyad 数——此为第六节既有口径（一条记录即一条边；
#      同期同 dyad 之重复记录不合并），故密度与平均度皆按记录数计，可与正文边数直接对读。
#   3. 密度 = 2m / [n(n-1)]；平均度 = 2m / n。
#   4. 度数中心性取简单图之邻点数（同一 dyad 之重复记录不重计），故恒 ≤ n-1。
#   5. 中介中心性取 igraph betweenness（Brandes，无权，无向）之归一值再 ×2，
#      上限 2.0——此即正文所称「理论最大值 2.0」之由来；n < 3 记 NA。
#   6. 特征向量中心性取 eigen_centrality(directed = FALSE) 之向量，幂迭代，收敛阈值 1e-6，
#      再作 L2 归一（除以向量二范数），故其值随 n 而变，不以「最大者为 1」计。
#   7. 三角形 = sum(count_triangles)/3；连通分量 = components()$no；二者按简单图计。
#   6. 维度子网：STR／REL／COG 各自取该旗标为 1 之记录；一条记录可同时入两支或多支
#      （66 类中多归属者 34 类），故三支边数之和大于总边数，占比以三支之和为分母。
#
# 产出：本目录 _output/ 下 tbl-s8-6-*.csv、_output/图表/fig-s8-6-*.png
# 运行：Rscript --encoding=UTF-8 "86DW_ch08_第六节_强关系的弱功能_全流程.R"
# 依赖：readxl、igraph
# ============================================================

suppressPackageStartupMessages({
  library(readxl); library(igraph)
})

BASE <- "D:/cgsc_dissertation/_code chapter/ch08/8.6"
OUT  <- file.path(BASE, "_output")
FIG  <- file.path(OUT, "图表")
DATA85 <- "D:/cgsc_dissertation/_code chapter/ch08/nodes85+edges(p1-p4).xlsx"

if (!dir.exists(OUT)) dir.create(OUT, recursive = TRUE)
if (!dir.exists(FIG)) dir.create(FIG, recursive = TRUE)

PERIOD <- c("P1", "P2", "P3", "P4")
PNAME  <- c(P1 = "P1 积累期（738-768）", P2 = "P2 转型期（769-799）",
            P3 = "P3 巅峰期（800-810）", P4 = "P4 固化期（811-839）")
DSHORT <- c(STR = "结构", REL = "关系", COG = "认知")

say <- function(...) cat(..., "\n")
wr <- function(df, name) {
  write.csv(df, file.path(OUT, paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  say("写出：", name, ".csv  ", nrow(df), " 行 x ", ncol(df), " 列")
}

# ============================================================
# 0. 读数据，校口径
# ============================================================
nd <- as.data.frame(readxl::read_excel(DATA85, sheet = "nodes_total"))
ed <- as.data.frame(readxl::read_excel(DATA85, sheet = "edges_746"))
names(nd)[1:2] <- c("id", "label")
names(ed)[1:2] <- c("source", "target")

stopifnot(nrow(nd) == 85, all(c("id", "label", "身份") %in% names(nd)))
stopifnot(all(c("source", "target", "relationship_type", "period") %in% names(ed)))
stopifnot(all(ed$source %in% nd$id), all(ed$target %in% nd$id))
stopifnot(!any(ed$source == ed$target))
stopifnot(all(ed$period %in% PERIOD))

ids <- nd$id
say("节点 ", nrow(nd), "（僧人 ", sum(nd$身份 == "僧人"),
    " / 官员 ", sum(nd$身份 == "官员"),
    " / 皇帝 ", sum(nd$身份 == "皇帝"), "）")
say("记录 ", nrow(ed), "；期：",
    paste(names(table(ed$period)), as.integer(table(ed$period)), sep = "=", collapse = " / "))
say("关系类型 ", length(unique(ed$relationship_type)), " 种")

# ============================================================
# 1. 三维度编码表：66 类 relationship_type -> STR / REL / COG
#    多归属者于两支或多支同时记 1；未列之类型 stop() 中断
#    编码沿本节既有判定（政令系统、父子、国师、赐紫等归结构；交好、护法、迎请等归关系；
#    师徒、主译、协作译经、请法、为其撰著等归认知；译经协作、共译、送信等兼属多维）
# ============================================================
CB <- data.frame(
  relationship_type = c(
    "《法界观玄镜》", "《华藏世界图・心镜说文》", "《华严纲要》", "《三圣圆融观》", "《正要》", "差依僧欲",
    "澄观门下四哲", "勅諡大滿禪師", "充內供奉鴻臚卿", "赐号国一", "赐紫", "賜紫衣",
    "弟子", "奉勅译经", "父子", "共请《七处九会华藏世界图心镜说文》", "共师制《演义钞》", "共同送信",
    "共译", "国师", "护法", "或从戒训", "讲法", "交好",
    "交往", "结交最深", "礼为国师", "历九朝", "留住", "门下四哲",
    "七帝门师", "请法", "请法护法", "请法作序", "请其作序", "僧统",
    "师徒", "送信", "同门", "同住五台华严寺", "为其撰著", "为其作论",
    "为其作序", "为其作著", "五台迎接", "协助", "协作译经", "译《本生心地觀》",
    "译经", "迎接", "迎请", "有表直諫", "遇恩得度", "遇恩得度、诏置开元寺",
    "赞其德", "召见", "召见赐号", "召译不空译场", "诏书连征", "诏译赐号",
    "詔書連徵", "政令系统", "政治系统", "主持", "主译", "助译润文"),
  STR = c(
    0, 0, 0, 0, 0, 1,
    0, 1, 1, 1, 1, 1,
    0, 1, 0, 0, 0, 0,
    1, 1, 0, 0, 0, 0,
    0, 0, 1, 1, 1, 0,
    1, 0, 0, 0, 0, 1,
    0, 1, 0, 0, 0, 0,
    0, 0, 0, 1, 1, 1,
    1, 0, 0, 0, 1, 1,
    0, 1, 0, 1, 1, 1,
    1, 1, 1, 1, 1, 1),
  REL = c(
    0, 0, 0, 0, 0, 0,
    1, 0, 0, 0, 0, 0,
    1, 0, 1, 0, 0, 0,
    1, 1, 1, 1, 1, 1,
    1, 1, 1, 1, 0, 1,
    1, 1, 1, 1, 1, 0,
    1, 1, 1, 1, 1, 1,
    1, 1, 0, 0, 1, 1,
    0, 1, 1, 1, 0, 0,
    1, 1, 1, 0, 0, 0,
    0, 0, 0, 1, 0, 0),
  COG = c(
    1, 1, 1, 1, 1, 0,
    0, 0, 0, 0, 0, 0,
    1, 1, 0, 1, 1, 1,
    1, 0, 1, 1, 1, 1,
    1, 1, 0, 0, 0, 1,
    1, 1, 1, 1, 1, 0,
    1, 1, 1, 0, 1, 1,
    1, 1, 1, 1, 1, 1,
    1, 0, 0, 0, 0, 0,
    1, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 1, 1),
  stringsAsFactors = FALSE
)


say("编码表 ", nrow(CB), " 类；多归属 ", sum(rowSums(CB[, c("STR","REL","COG")]) > 1), " 类")

ed <- merge(ed, CB, by = "relationship_type", all.x = TRUE, sort = FALSE)
if (any(is.na(ed$STR))) {
  miss <- unique(ed$relationship_type[is.na(ed$STR)])
  stop("以下关系类型未编维度，请补 CB：", paste(miss, collapse = " / "))
}
ed <- ed[order(ed$period, ed$source, ed$target), ]

say("三支记录数（可重叠）：结构 ", sum(ed$STR), " / 关系 ", sum(ed$REL),
    " / 认知 ", sum(ed$COG), "；记录总数 ", nrow(ed))
wr(CB, "tbl-s8-6-dim-codebook")

# 1b. 三维度之操作化摘要：每支之记录数、类型数、判据类型（专属类取前五，不足则以共有类补）
dsum <- do.call(rbind, lapply(names(DSHORT), function(d) {
  sub <- ed[ed[[d]] == 1, , drop = FALSE]
  excl <- CB[rowSums(CB[, c("STR", "REL", "COG")]) == 1 & CB[[d]] == 1, "relationship_type"]
  tb_ex <- sort(table(sub$relationship_type[sub$relationship_type %in% excl]), decreasing = TRUE)
  tb_all <- sort(table(sub$relationship_type), decreasing = TRUE)
  pick <- names(tb_ex)[1:min(5, length(tb_ex))]
  if (length(pick) < 5) {
    add <- setdiff(names(tb_all), pick)[1:(5 - length(pick))]
    pick <- c(pick, add)
  }
  data.frame(
    维度 = DSHORT[[d]],
    旗标 = d,
    记录数 = nrow(sub),
    类型数 = length(tb_all),
    其中专属类 = length(excl),
    判据类型 = paste(pick, collapse = "、"),
    占比 = sprintf("%.1f%%", 100 * nrow(sub) / sum(sapply(names(DSHORT), function(x) sum(ed[[x]])))),
    stringsAsFactors = FALSE
  )
}))
wr(dsum, "tbl-s8-6-dim-summary")
say("三支摘要：", paste(dsum$维度, dsum$记录数, sep = "=", collapse = " / "))

# ============================================================
# 2. 建图：无向简单图，顶点取当期有边者
# ============================================================
mk <- function(rows, dims = NULL, label = "") {
  if (!is.null(dims)) rows <- rows[rowSums(rows[, dims, drop = FALSE]) > 0, , drop = FALSE]
  if (nrow(rows) == 0) return(list(n = 0L, m = 0L, dcg = NA_integer_, g = NULL))
  a <- pmin(rows$source, rows$target); b <- pmax(rows$source, rows$target)
  pr <- unique(data.frame(a = a, b = b, stringsAsFactors = FALSE))
  g <- graph_from_data_frame(pr, vertices = nd[, c("id", "身份")], directed = FALSE)
  g <- delete_vertices(g, which(degree(g) == 0))
  g$label <- label
  list(n = vcount(g), m = nrow(rows),
       dcg = sum(rows$source == "MO00" | rows$target == "MO00"), g = g)
}

## 当期有边节点数（按有向记录口径亦同，折边不改节点集）
nv <- sapply(PERIOD, function(p) mk(ed[ed$period == p, , drop = FALSE])$n)
say("有边节点数：", paste(names(nv), nv, sep = "=", collapse = " / "))

# ============================================================
# 3. 指标：一张图之全套数
#    边数取「记录数」（一条记录即一条边；同期同 dyad 之重复记录不合并，此为第六节
#    既有口径，故密度与平均度按记录数计）；中心性与三角形按简单图计，重复记录不改路径。
# ============================================================
met <- function(x) {
  g <- x$g; n <- x$n; m <- x$m
  if (is.null(g) || n < 2) {
    return(list(n = n, m = m, den = NA, avg = NA, cg_deg = NA,
                cg_btw = NA, cg_eig = NA, tri = 0L, comp = n))
  }
  dens <- 2 * m / (n * (n - 1))
  avg  <- 2 * m / n
  cg_deg <- if ("MO00" %in% V(g)$name) as.numeric(degree(g, "MO00")) else NA   # 邻点数，重复记录不重计
  cg_btw <- if ("MO00" %in% V(g)$name && n >= 3) {
    as.numeric(betweenness(g, directed = FALSE, normalized = TRUE, weights = NA)["MO00"]) * 2
  } else NA   # 归一后 ×2，上限 2.0，即正文所称「理论最大值 2.0」
  eg <- eigen_centrality(g, directed = FALSE)$vector
  eg <- eg / sqrt(sum(eg^2))          # L2 归一，故值随 n 而变，不以「最大者为 1」计
  cg_eig <- if ("MO00" %in% names(eg)) as.numeric(eg[["MO00"]]) else NA
  tri <- sum(count_triangles(g)) / 3
  list(n = n, m = m, den = dens, avg = avg, cg_deg = cg_deg,
       cg_btw = cg_btw, cg_eig = cg_eig, tri = tri, comp = components(g)$no)
}

# ============================================================
# 4. 总体网络（有边节点子网）四期指标
# ============================================================
tot <- do.call(rbind, lapply(PERIOD, function(p) {
  x <- met(mk(ed[ed$period == p, , drop = FALSE], label = p))
  data.frame(期 = PERIOD[match(p, PERIOD)], 时期 = PNAME[[p]],
             节点数 = x$n, 边数 = x$m,
             密度 = round(x$den, 4), 平均度 = round(x$avg, 2),
             澄观度数 = x$cg_deg,
             澄观中介中心性 = round(x$cg_btw, 4),
             澄观特征向量中心性 = round(x$cg_eig, 4),
             三角形数量 = as.integer(round(x$tri)),
             连通分量 = x$comp,
             stringsAsFactors = FALSE)
}))
wr(tot, "tbl-s8-6-total-evolution")
say("总体：节点 ", paste(tot$节点数, collapse = "/"),
    "；边 ", paste(tot$边数, collapse = "/"),
    "；密度 ", paste(sprintf("%.4f", tot$密度), collapse = "/"))

# ============================================================
# 5. 三维度子网 × 四期指标
# ============================================================
dim_met <- do.call(rbind, lapply(PERIOD, function(p) {
  do.call(rbind, lapply(names(DSHORT), function(d) {
    z <- mk(ed[ed$period == p, , drop = FALSE], dims = d, label = paste(p, d))
    if (z$n == 0) {
      return(data.frame(期 = p, 时期 = PNAME[[p]], 维度 = DSHORT[[d]],
                        节点数 = 0L, 边数 = 0L, 密度 = NA, 平均度 = NA,
                        澄观度数 = NA, 澄观中介中心性 = NA,
                        澄观特征向量中心性 = NA, stringsAsFactors = FALSE))
    }
    x <- met(z)
    data.frame(期 = p, 时期 = PNAME[[p]], 维度 = DSHORT[[d]],
               节点数 = x$n, 边数 = x$m,
               密度 = round(x$den, 4), 平均度 = round(x$avg, 2),
               澄观度数 = x$cg_deg,
               澄观中介中心性 = round(x$cg_btw, 4),
               澄观特征向量中心性 = round(x$cg_eig, 4),
               stringsAsFactors = FALSE)
  }))
}))
wr(dim_met, "tbl-s8-6-four-period-metrics")
say("三维度：结构边 ", paste(dim_met$边数[dim_met$维度 == "结构"], collapse = "/"),
    "；关系边 ", paste(dim_met$边数[dim_met$维度 == "关系"], collapse = "/"),
    "；认知边 ", paste(dim_met$边数[dim_met$维度 == "认知"], collapse = "/"))

# ============================================================
# 6. 三维度边数占比（分母为三支之和，因一条记录可入数支）
# ============================================================
share <- do.call(rbind, lapply(PERIOD, function(p) {
  s <- sapply(names(DSHORT), function(d) sum(ed[ed$period == p, d]))
  tt <- sum(s)
  data.frame(期 = p, 时期 = PNAME[[p]],
             结构维度边数 = s[["STR"]], 关系维度边数 = s[["REL"]],
             认知维度边数 = s[["COG"]], 三支合计 = tt,
             结构占比 = sprintf("%.1f%%", 100 * s[["STR"]] / tt),
             关系占比 = sprintf("%.1f%%", 100 * s[["REL"]] / tt),
             认知占比 = sprintf("%.1f%%", 100 * s[["COG"]] / tt),
             stringsAsFactors = FALSE)
}))
## 不分期之全体（746 记录）作参照
s_all <- sapply(names(DSHORT), function(d) sum(ed[[d]]))
share <- rbind(share, data.frame(
  期 = "全体", 时期 = "746 条记录（不分期）",
  结构维度边数 = s_all[["STR"]], 关系维度边数 = s_all[["REL"]],
  认知维度边数 = s_all[["COG"]], 三支合计 = sum(s_all),
  结构占比 = sprintf("%.1f%%", 100 * s_all[["STR"]] / sum(s_all)),
  关系占比 = sprintf("%.1f%%", 100 * s_all[["REL"]] / sum(s_all)),
  认知占比 = sprintf("%.1f%%", 100 * s_all[["COG"]] / sum(s_all)),
  stringsAsFactors = FALSE
))
wr(share, "tbl-s8-6-dim-proportion")
say("占比：结构 ", paste(share$结构占比[1:4], collapse = " → "),
    "；关系 ", paste(share$关系占比[1:4], collapse = " → "),
    "；认知 ", paste(share$认知占比[1:4], collapse = " → "))

# ============================================================
# 7. 三维度节点类型构成（皇帝／官员／僧人）
# ============================================================
ntype <- do.call(rbind, lapply(PERIOD, function(p) {
  do.call(rbind, lapply(names(DSHORT), function(d) {
    z <- mk(ed[ed$period == p, , drop = FALSE], dims = d)
    if (z$n == 0) {
      return(data.frame(期 = p, 维度 = DSHORT[[d]], 皇帝 = 0L, 官员 = 0L,
                        僧人 = 0L, 合计 = 0L, 官员占比 = "—", 僧人占比 = "—",
                        stringsAsFactors = FALSE))
    }
    ty <- V(z$g)$身份
    data.frame(期 = p, 维度 = DSHORT[[d]],
               皇帝 = sum(ty == "皇帝"), 官员 = sum(ty == "官员"),
               僧人 = sum(ty == "僧人"), 合计 = length(ty),
               官员占比 = sprintf("%.1f%%", 100 * mean(ty == "官员")),
               僧人占比 = sprintf("%.1f%%", 100 * mean(ty == "僧人")),
               stringsAsFactors = FALSE)
  }))
}))
wr(ntype, "tbl-s8-6-node-type-comp")
say("结构维度官员占比：", paste(ntype$官员占比[ntype$维度 == "结构"], collapse = " / "),
    "；关系维度僧人占比：", paste(ntype$僧人占比[ntype$维度 == "关系"], collapse = " / "))

# ============================================================
# 8. 三角形之逐期逐维（另附总体，便于与 4 节对读）
# ============================================================
tri <- do.call(rbind, lapply(PERIOD, function(p) {
  one <- do.call(rbind, lapply(names(DSHORT), function(d) {
    z <- mk(ed[ed$period == p, , drop = FALSE], dims = d)
    data.frame(期 = p, 维度 = DSHORT[[d]],
               三角形数量 = if (z$n < 2) 0L else as.integer(round(met(z)$tri)),
               记录数 = z$m,
               stringsAsFactors = FALSE)
  }))
  zt <- mk(ed[ed$period == p, , drop = FALSE])
  rbind(one, data.frame(期 = p, 维度 = "总体",
                        三角形数量 = as.integer(round(met(zt)$tri)),
                        记录数 = zt$m, stringsAsFactors = FALSE))
}))
wr(tri, "tbl-s8-6-triangles")

# ============================================================
# 9. 澄观三维度中心性对比（含总体，供正文对比表）
# ============================================================
cen <- do.call(rbind, lapply(c("度数中心性", "中介中心性", "特征向量中心性"), function(k) {
  do.call(rbind, lapply(PERIOD, function(p) {
    row <- data.frame(指标 = k, 期 = p, stringsAsFactors = FALSE)
    for (d in names(DSHORT)) {
      row[[DSHORT[[d]]]] <- dim_met[[switch(k,
        "度数中心性" = "澄观度数", "中介中心性" = "澄观中介中心性",
        "特征向量中心性" = "澄观特征向量中心性")]][
          dim_met$期 == p & dim_met$维度 == DSHORT[[d]]]
      if (length(row[[DSHORT[[d]]]]) == 0) row[[DSHORT[[d]]]] <- NA
    }
    row[["总体"]] <- tot[[switch(k,
      "度数中心性" = "澄观度数", "中介中心性" = "澄观中介中心性",
      "特征向量中心性" = "澄观特征向量中心性")]][tot$期 == p]
    row
  }))
}))
wr(cen, "tbl-s8-6-centrality-comparison")

# ============================================================
# 10. H1–H4 判定：判据皆取上列各表之数，不作额外估计
# ============================================================
p1 <- function(x, p) x[share$期 == p]
h <- data.frame(
  假设 = c("H1 结构维度主导", "H2 关系-认知桥接", "H3 扩张-凝聚-固化", "H4 身份分层"),
  判据 = c(
    paste0("结构占比 ", p1(share$结构占比, "P1"), " → ", p1(share$结构占比, "P4"),
           "；结构密度 ", sprintf("%.4f", dim_met$密度[dim_met$期 == "P2" & dim_met$维度 == "结构"]),
           " → ", sprintf("%.4f", dim_met$密度[dim_met$期 == "P4" & dim_met$维度 == "结构"]),
           "；结构维度官员占比 ", p1(ntype$官员占比[ntype$维度 == "结构"], "P2"), " → ",
           p1(ntype$官员占比[ntype$维度 == "结构"], "P3")),
    paste0("澄观中介：关系 ", paste(sprintf("%.2f", dim_met$澄观中介中心性[dim_met$维度 == "关系"]), collapse = "/"),
           "，认知 ", paste(sprintf("%.2f", dim_met$澄观中介中心性[dim_met$维度 == "认知"]), collapse = "/"),
           "，结构 ", paste(sprintf("%.2f", dim_met$澄观中介中心性[dim_met$维度 == "结构"]), collapse = "/"),
           "（上限 2.0）"),
    paste0("节点 ", paste(tot$节点数, collapse = " → "),
           "；密度 ", paste(sprintf("%.4f", tot$密度), collapse = " → "),
           "；平均度 ", paste(sprintf("%.2f", tot$平均度), collapse = " → ")),
    paste0("结构维度官员占比 ", paste(ntype$官员占比[ntype$维度 == "结构"], collapse = "/"),
           "；关系维度僧人占比 ", paste(ntype$僧人占比[ntype$维度 == "关系"], collapse = "/"))
  ),
  结果 = c(
    ifelse(as.numeric(sub("%", "", p1(share$结构占比, "P4"))) >
             as.numeric(sub("%", "", p1(share$结构占比, "P1"))),
           "支持（结构占比逐期上升）", "不支持"),
    ifelse(min(dim_met$澄观中介中心性[dim_met$维度 %in% c("关系", "认知")], na.rm = TRUE) > 1.5 &&
             max(dim_met$澄观中介中心性[dim_met$维度 == "结构"], na.rm = TRUE) < 0.5,
           "支持（两支近上限、结构支甚低）", "不支持"),
    ifelse(tot$节点数[2] > tot$节点数[1] && tot$密度[2] < tot$密度[1] &&
             tot$密度[4] > tot$密度[2] && all(diff(tot$平均度) > 0),
           "支持（扩张稀释、凝聚回升）", "不支持"),
    ifelse(all(as.numeric(sub("%", "", ntype$官员占比[ntype$维度 == "结构"][2:4])) >
                 as.numeric(sub("%", "", ntype$僧人占比[ntype$维度 == "结构"][2:4]))),
           "支持（结构官员多、关系僧人众）", "不支持")
  ),
  stringsAsFactors = FALSE
)
wr(h, "tbl-s8-6-hypotheses")
for (i in seq_len(nrow(h))) say(h$假设[i], "：", h$结果[i])

## ============================================================
# 10b. 三口径对照：同一边集，三种算法
#     目的不是比大小，而是把「何处可比、何处不可比」写死：
#     · 口径①：全网 85 顶点、有向、逐记录（8.1／8.2 之口径）
#     · 口径②：有边节点子网、无向、逐记录（本节口径）
#     · 口径③：有边节点子网、无向、去重 dyad（严格几何密度）
#     三者之密度分母与边计数皆不同，故密度只在同口径内可比。
# ============================================================
lens <- do.call(rbind, lapply(PERIOD, function(p) {
  rows <- ed[ed$period == p, , drop = FALSE]
  m_rec <- nrow(rows)
  z <- mk(rows)
  a <- pmin(rows$source, rows$target); b <- pmax(rows$source, rows$target)
  m_dyad <- nrow(unique(data.frame(a = a, b = b)))
  n <- z$n
  data.frame(
    期 = p,
    口径 = c("①全网·有向·逐记录", "②子网·无向·逐记录", "③子网·无向·去重dyad"),
    顶点集 = c("85（含当期无记录者）", sprintf("%d（当期有记录者）", n),
               sprintf("%d（当期有记录者）", n)),
    边计数 = c("有向记录", "无向记录（同 dyad 重复计）", "去重 dyad"),
    边数 = c(m_rec, m_rec, m_dyad),
    密度 = round(c(m_rec / (85 * 84), 2 * m_rec / (n * (n - 1)),
                   2 * m_dyad / (n * (n - 1))), 4),
    可比性 = c("与 8.1／8.2 相接；密度分母 85×84，含孤立点",
               "本节正文所本；密度分母 n(n−1)，边按记录计，故略高于真密度",
               "同②之顶点，仅折重复记录，可作②之校验行"),
    stringsAsFactors = FALSE
  )
}))
wr(lens, "tbl-s8-6-three-lens")
say("三口径：P1 密度 ", paste(sprintf("%.4f", lens$密度[lens$期 == "P1"]), collapse = " / "),
    "；P2 ", paste(sprintf("%.4f", lens$密度[lens$期 == "P2"]), collapse = " / "))

# 名目对照：本节三维度 对 8.3 四支（口径不同、名目不同，只可并陈，不可互换占比）
P83 <- "D:/cgsc_dissertation/_code chapter/ch08/8.3/_output/tbl-s8-3-dim-share.csv"
if (file.exists(P83)) {
  s3 <- read.csv(P83, fileEncoding = "UTF-8", check.names = FALSE)
  s3 <- s3[match(PERIOD, s3$期), ]
  cw <- data.frame(
    期 = PERIOD,
    结构占比 = share$结构占比[1:4],
    关系占比 = share$关系占比[1:4],
    认知占比 = share$认知占比[1:4],
    认知加权 = sprintf("%.1f%%", 100 * s3$认知占比),
    政教加权 = sprintf("%.1f%%", 100 * s3$政教占比),
    师承加权 = sprintf("%.1f%%", 100 * s3$师承占比),
    交往加权 = sprintf("%.1f%%", 100 * s3$交往占比),
    `8.3主导维度` = s3$主导维度,
    备注 = c("名目不同、口径不同，只可并陈",
             "本节「认知」对 8.3「认知」，余无对应",
             "本节「结构」近 8.3「政教」，然不可等同",
             "本节「关系」近 8.3「交往」，然不可等同"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  wr(cw, "tbl-s8-6-dim-crosswalk")
  say("名目对照：8.3 主导维度 ", paste(cw$`8.3主导维度`, collapse = " / "))
} else {
  say("告警：未见 8.3 之 tbl-s8-3-dim-share.csv，名目对照表跳过（先跑 8.3 即有）")
}

# ============================================================
# 11. 出版级图
# ============================================================
GP <- c("grey20", "grey45", "grey65", "grey85")

## 11.1 四期三维度密度（含总体，五点折线）
png(file.path(FIG, "fig-s8-6-density.png"), width = 1900, height = 1250, res = 220)
par(mar = c(4.6, 5, 3.4, 1.6), las = 1, family = "sans")
xl <- 1:4
yl <- range(c(dim_met$密度, tot$密度), na.rm = TRUE)
plot(xl, tot$密度, type = "b", pch = 18, lwd = 2.4, col = "black", xaxt = "n",
     xlim = c(0.7, 4.5), ylim = c(0, yl[2] * 1.12),
     xlab = "", ylab = "密度", main = "四期三维度网络密度")
axis(1, at = xl, labels = PERIOD)
for (d in names(DSHORT)) {
  y <- dim_met$密度[dim_met$维度 == DSHORT[[d]]]
  lines(xl, y, type = "b", pch = c(19, 17, 15)[match(d, names(DSHORT))],
        lty = match(d, names(DSHORT)), lwd = 1.8, col = GP[match(d, names(DSHORT)) + 1])
}
legend("topright", bty = "n", cex = 0.8, lty = c(1, 1, 2, 3, 4), pch = c(18, 19, 17, 15, NA),
       lwd = c(2.4, 1.8, 1.8, 1.8, 1.8), col = c("black", GP[2:4]),
       legend = c("总体", "结构", "关系", "认知"))
dev.off()

## 11.2 总体演化：节点与边（左），密度（中），平均度（右）
png(file.path(FIG, "fig-s8-6-total-evolution.png"), width = 2400, height = 1150, res = 220)
par(mfrow = c(1, 3), mar = c(4.4, 4.8, 3.4, 1.4), las = 1, family = "sans")
mm <- rbind(tot$节点数, tot$边数)
barplot(mm, beside = TRUE, names.arg = PERIOD, col = c("grey85", "grey55"), border = "grey30",
        ylim = c(0, max(mm) * 1.16), ylab = "数量", main = "有边节点数与边数")
legend("topleft", bty = "n", cex = 0.78, fill = c("grey85", "grey55"), border = "grey30",
       legend = c("节点数", "边数"))
plot(xl, tot$密度, type = "b", pch = 19, lwd = 2, col = "grey25", xaxt = "n",
     xlim = c(0.7, 4.4), ylim = c(0, max(tot$密度) * 1.2),
     xlab = "", ylab = "密度", main = "网络密度")
axis(1, at = xl, labels = PERIOD)
text(xl, tot$密度, sprintf("%.4f", tot$密度), pos = 4, cex = 0.7, offset = 0.5)
plot(xl, tot$平均度, type = "b", pch = 17, lwd = 2, lty = 2, col = "grey25", xaxt = "n",
     xlim = c(0.7, 4.4), ylim = c(0, max(tot$平均度) * 1.2),
     xlab = "", ylab = "平均度", main = "平均度")
axis(1, at = xl, labels = PERIOD)
text(xl, tot$平均度, sprintf("%.2f", tot$平均度), pos = 2, cex = 0.7, offset = 0.5)
dev.off()

## 11.3 澄观中心性：三 panel × 四期 ×（结构／关系／认知／总体）
png(file.path(FIG, "fig-s8-6-chengguan-centrality.png"), width = 2400, height = 1000, res = 220)
par(mfrow = c(1, 3), mar = c(4.4, 4.6, 3.4, 1.2), las = 1, family = "sans")
for (k in c("度数中心性", "中介中心性", "特征向量中心性")) {
  sub <- cen[cen$指标 == k, ]
  ylim <- c(0, max(sub[, c("结构", "关系", "认知", "总体")], na.rm = TRUE) * 1.15)
  plot(xl, sub$总体, type = "b", pch = 18, lwd = 2.4, col = "black", xaxt = "n",
       xlim = c(0.7, 4.4), ylim = ylim, xlab = "", ylab = "指标值",
       main = paste0("澄观", k))
  axis(1, at = xl, labels = PERIOD)
  for (j in seq_along(c("结构", "关系", "认知"))) {
    y <- sub[[c("结构", "关系", "认知")[j]]]
    lines(xl, y, type = "b", pch = c(19, 17, 15)[j], lty = j, lwd = 1.8, col = GP[j + 1])
  }
  if (k == "度数中心性") {
    legend("topleft", bty = "n", cex = 0.72, lty = c(1, 1, 2, 3), pch = c(18, 19, 17, 15),
           lwd = c(2.4, 1.8, 1.8, 1.8), col = c("black", GP[2:4]),
           legend = c("总体", "结构", "关系", "认知"))
  }
}
dev.off()

## 11.4 三维度占比堆叠柱
png(file.path(FIG, "fig-s8-6-dim-proportion.png"), width = 1900, height = 1300, res = 220)
par(mar = c(4.6, 5, 3.6, 1.6), las = 1, family = "sans")
sm <- t(as.matrix(data.frame(
  结构 = as.numeric(sub("%", "", share$结构占比[1:4])),
  关系 = as.numeric(sub("%", "", share$关系占比[1:4])),
  认知 = as.numeric(sub("%", "", share$认知占比[1:4])))))
bp <- barplot(sm, col = c("grey55", "grey75", "grey90"), border = "grey30",
              ylim = c(0, 118), ylab = "占比（%）", xlab = "", main = "四期三维度边数占比")
for (j in seq_len(ncol(sm))) {
  yy <- cumsum(c(0, sm[, j]))[-4] + sm[, j] / 2
  text(bp[j], yy, sprintf("%.1f", sm[, j]), cex = 0.75)
}
legend("top", horiz = TRUE, bty = "n", cex = 0.8, fill = c("grey55", "grey75", "grey90"),
       border = "grey30", legend = c("结构（政令与制度身份）", "关系（情感与信任）", "认知（知识与编码）"))
dev.off()

## 11.5 节点类型构成（分维分面）
png(file.path(FIG, "fig-s8-6-node-type.png"), width = 2200, height = 1100, res = 220)
par(mfrow = c(1, 3), mar = c(4.4, 4.2, 3.4, 1.0), las = 1, family = "sans")
for (d in c("结构", "关系", "认知")) {
  s <- ntype[ntype$维度 == d, ]
  m <- rbind(皇帝 = s$皇帝, 官员 = s$官员, 僧人 = s$僧人)
  barplot(m, names.arg = PERIOD, col = c("grey20", "grey55", "grey85"), border = "grey30",
          ylim = c(0, max(colSums(m)) * 1.18), ylab = "节点数", main = paste0(d, "维度"))
  if (d == "结构") {
    legend("topleft", bty = "n", cex = 0.75, fill = c("grey20", "grey55", "grey85"),
           border = "grey30", legend = c("皇帝", "官员", "僧人"))
  }
}
dev.off()

## 11.6 三角形数量（分维分面，含总体）
png(file.path(FIG, "fig-s8-6-triangles.png"), width = 2200, height = 1100, res = 220)
par(mfrow = c(1, 3), mar = c(4.4, 4.2, 3.4, 1.0), las = 1, family = "sans")
for (d in c("结构", "关系", "认知")) {
  s <- tri[tri$维度 == d, ]
  barplot(s$三角形数量, names.arg = PERIOD, col = "grey80", border = "grey30",
          ylim = c(0, max(tri$三角形数量) * 1.15), ylab = "三角形数量",
          main = paste0(d, "维度"))
}
dev.off()

say("图六张已写至 ", FIG)

# ============================================================
# 12. 汇总
# ============================================================
say("")
say("=== 汇总 ===")
say("有边节点 / 边：", paste(tot$节点数, tot$边数, sep = "节点-", collapse = " / "))
say("密度：", paste(sprintf("%.4f", tot$密度), collapse = " / "))
say("平均度：", paste(sprintf("%.2f", tot$平均度), collapse = " / "))
say("三角形：", paste(tot$三角形数量, collapse = " / "))
say("三支记录数（可重叠）：", paste(names(s_all), s_all, sep = "=", collapse = "、"))
say("占比（结构 / 关系 / 认知）：")
for (i in 1:4) say("  ", share$期[i], "  ", share$结构占比[i], " / ",
                  share$关系占比[i], " / ", share$认知占比[i])
say("澄观中介（结构 / 关系 / 认知）：")
for (p in PERIOD) {
  v <- dim_met[dim_met$期 == p, ]
  say("  ", p, "  ", sprintf("%.4f", v$澄观中介中心性[v$维度 == "结构"]), " / ",
      sprintf("%.4f", v$澄观中介中心性[v$维度 == "关系"]), " / ",
      sprintf("%.4f", v$澄观中介中心性[v$维度 == "认知"]))
}
