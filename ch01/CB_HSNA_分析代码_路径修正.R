# ============================================================
# 汉传佛教历史社会网络分析 —— GEXF读取与指标计算
# 数据集：CB_HSNA_2021-06.gexf (Bingenheimer, 2021)
# 文件路径：D:/cgsc_dissertation/_code chapter/ch01/CB_HSNA_2021-06.gexf
# 网络口径：simple graph —— 删自环、合并平行边；E(g)$weight = E(g)$cite_count
#           = 该关系在原始数据中被重复编码的次数（关系强度）
#           原始 33976 条 → 唯一关系 26822 条（删自环 9、折叠平行边 7145）
# 朝代口径：三级标签 —— dynasty（raw，129 类原样）/ dynasty_main（单值主朝代，复合标签取
#           与生卒区间重叠最长者，无年份者退回首项并标 composite_first）/ era_group（时段聚合）
# 分期口径：唐代四期互斥归属，主口径为生卒中点；另出卒年、生年两种口径作稳健性对照；
#           无可用年份者单列 undated，不并入任何一期
# 唐代子网口径：dynasty_main == "唐"（单值标签，3493 人）；旧的"标签 U 生卒年窗"
#           并集口径（3809 人，含 322 个标签非唐者）降为对照
# 用途：博士论文《华严帝网之网：澄观社会资本实证与双层诠释》
#       研究背景（一）佛教背景 与（二）唐代佛教背景
# ============================================================

# ---- 第一部分：环境准备与包安装 ----

packages <- c("igraph", "gexf", "XML", "dplyr", "tidyr", "ggplot2", 
              "RColorBrewer", "scales", "knitr", "kableExtra",
              "patchwork", "ragg")

# CRAN镜像（若当前未设置，install.packages 会因缺镜像直接报错）
if (any(getOption("repos") == "@CRAN@") || is.null(getOption("repos"))) {
  options(repos = c(CRAN = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/"))
}

install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    # 安装失败不中断流程：缺 gexf 时由第二部分自动回退到 XML 解析
    tryCatch({
      install.packages(pkg, dependencies = TRUE)
      suppressWarnings(library(pkg, character.only = TRUE))
    }, error = function(e) {
      message(sprintf("包 %s 不可用（%s），将尝试其它方式继续", pkg, conditionMessage(e)))
    })
  }
}

invisible(sapply(packages, install_if_missing))

# ---- 第二部分：读取GEXF文件 ----

read_gexf_custom <- function(filepath) {
  if (require("gexf", quietly = TRUE)) {
    tryCatch({
      g <- read.gexf(filepath)
      edges_df <- as.data.frame(g$edges)
      nodes_df <- as.data.frame(g$nodes)
      g_igraph <- graph_from_data_frame(
        d = edges_df[, c("source", "target")],
        vertices = nodes_df,
        directed = FALSE
      )
      if ("weight" %in% colnames(edges_df)) {
        E(g_igraph)$weight <- as.numeric(edges_df$weight)
      }
      for (col in colnames(nodes_df)) {
        if (col != "id") {
          vertex_attr(g_igraph, col) <- nodes_df[[col]]
        }
      }
      return(g_igraph)
    }, error = function(e) {
      message("gexf包解析失败，使用XML方法...")
      return(NULL)
    })
  }
  return(NULL)
}

# --- GEXF 解析辅助函数 ---

# 批量读取节点/边的某个XML属性（xmlGetAttr 不接受节点集，需逐个取）
gexf_vget <- function(nodes, attr, default = NA_character_) {
  if (length(nodes) == 0) return(character(0))
  vapply(nodes, function(n) xmlGetAttr(n, attr, default = default), "")
}

# 属性声明表：attribute id -> title（如 "n@birthY" -> "birthY"）
gexf_attr_titles <- function(doc, class) {
  a <- getNodeSet(doc, sprintf("//gexf/graph/attributes[@class='%s']/attribute", class))
  if (length(a) == 0) return(character(0))
  stats::setNames(gexf_vget(a, "title", ""), gexf_vget(a, "id", ""))
}

# 取一个节点/边的 <attvalues> 子元素，返回命名向量（名称为 attribute id）
gexf_attvalues <- function(nd) {
  av <- xmlChildren(nd)[["attvalues"]]
  if (is.null(av)) return(character(0))
  kids <- xmlChildren(av)
  kids <- kids[vapply(kids, xmlName, "") == "attvalue"]
  if (length(kids) == 0) return(character(0))
  v <- gexf_vget(kids, "value", "")
  names(v) <- gexf_vget(kids, "for", "")
  v
}

# 把逐元素的属性列表整理成矩阵（行=节点/边，列=attribute id）
gexf_pivot <- function(att_list, n_rows) {
  attr_ids <- unique(unlist(lapply(att_list, names), use.names = FALSE))
  if (length(attr_ids) == 0 || n_rows == 0) return(NULL)
  m <- vapply(attr_ids, function(aid) {
    vapply(att_list, function(x) if (aid %in% names(x)) x[[aid]] else NA_character_, "")
  }, rep("", n_rows))
  colnames(m) <- attr_ids
  m
}

read_gexf_xml <- function(filepath) {
  require(XML)

  # CB_HSNA 数据集写作 <gexf xmlns="http://www.gexf.net/1.2draft">，
  # 带默认命名空间时 "//gexf/graph/..." 这类 XPath 匹配不到任何节点，
  # 故先剔除命名空间声明再解析。
  txt <- paste(readLines(filepath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  txt <- gsub('xmlns(:[A-Za-z0-9_.-]+)?="[^"]*"', "", txt, perl = TRUE)
  doc <- xmlParse(txt, encoding = "UTF-8")

  node_titles <- gexf_attr_titles(doc, "node")
  edge_titles <- gexf_attr_titles(doc, "edge")

  # ---- 节点 ----
  nodes_xml <- getNodeSet(doc, "//gexf/graph/nodes/node")
  node_ids <- gexf_vget(nodes_xml, "id", "")
  node_labels <- gexf_vget(nodes_xml, "label", "")
  node_att <- lapply(nodes_xml, gexf_attvalues)
  node_mat <- gexf_pivot(node_att, length(nodes_xml))

  nodes_df <- data.frame(id = node_ids, label = node_labels,
                         stringsAsFactors = FALSE, check.names = FALSE)

  if (!is.null(node_mat)) {
    nm <- colnames(node_mat)
    mapped <- node_titles[nm]
    # 有 title 声明的用 title，未声明的去掉 "n@" 前缀
    colnames(node_mat) <- ifelse(!is.na(mapped) & nzchar(mapped), mapped, sub("^n@", "", nm))
    att_df <- as.data.frame(node_mat, stringsAsFactors = FALSE, check.names = FALSE)

    # 分析代码使用 birth / death / dynasty 三个属性名，此处对齐数据集写法：
    #   birthY -> birth, deathY -> death, nationality（朝代/国别）-> dynasty
    aliases <- c(birthY = "birth", deathY = "death", nationality = "dynasty")
    hit <- colnames(att_df) %in% names(aliases)
    colnames(att_df)[hit] <- aliases[colnames(att_df)[hit]]

    # 生卒年转数值；数据集中 0000 表示生卒年不详，需转为 NA，否则会被当成公元0年参与分期
    for (col in intersect(c("birth", "death"), colnames(att_df))) {
      v <- suppressWarnings(as.numeric(att_df[[col]]))
      v[v == 0] <- NA
      att_df[[col]] <- v
    }
    if ("gender" %in% colnames(att_df)) {
      att_df$gender <- suppressWarnings(as.numeric(att_df$gender))
    }

    nodes_df <- cbind(nodes_df, att_df)
  }

  # ---- 边 ----
  edges_xml <- getNodeSet(doc, "//gexf/graph/edges/edge")
  e_source <- gexf_vget(edges_xml, "source", "")
  e_target <- gexf_vget(edges_xml, "target", "")
  e_weight <- gexf_vget(edges_xml, "weight", "1")
  e_type <- gexf_vget(edges_xml, "type", "")
  edge_att <- lapply(edges_xml, gexf_attvalues)
  edge_mat <- gexf_pivot(edge_att, length(edges_xml))

  edges_df <- data.frame(source = e_source, target = e_target,
                         weight = suppressWarnings(as.numeric(e_weight)),
                         stringsAsFactors = FALSE, check.names = FALSE)
  if (any(nzchar(e_type))) edges_df$edge_type <- e_type

  if (!is.null(edge_mat)) {
    nm <- colnames(edge_mat)
    mapped <- edge_titles[nm]
    colnames(edge_mat) <- ifelse(!is.na(mapped) & nzchar(mapped), mapped, sub("^e@", "", nm))
    edges_df <- cbind(edges_df, as.data.frame(edge_mat, stringsAsFactors = FALSE, check.names = FALSE))
  }

  # 检查边端点是否都在节点表中
  # 该数据集有少量边引用了未在 <nodes> 中声明的 id（如 A013544、A004261、G000111），
  # 为不丢失这些关系，将其补为顶点并用 node_source 标注来源。
  orphans <- setdiff(unique(c(edges_df$source, edges_df$target)), nodes_df$id)
  nodes_df$node_source <- "listed"
  if (length(orphans) > 0) {
    message(sprintf(
      "注意：%d个边端点未在节点表中出现（%s），已补为顶点并标注 node_source='edge_only'",
      length(orphans), paste(orphans, collapse = ", ")))
    extra <- nodes_df[rep(NA_integer_, length(orphans)), , drop = FALSE]
    extra$id <- orphans
    extra$label <- orphans
    extra$node_source <- "edge_only"
    nodes_df <- rbind(nodes_df, extra)
  }

  g <- graph_from_data_frame(d = edges_df, vertices = nodes_df, directed = FALSE)
  return(g)
}

read_cb_hsna <- function(filepath, collapse_parallel = TRUE) {
  g <- read_gexf_custom(filepath)
  if (is.null(g)) {
    g <- read_gexf_xml(filepath)
  }

  raw_edges <- ecount(g)
  if (is.null(E(g)$weight)) E(g)$weight <- rep(1, raw_edges)

  if (collapse_parallel && raw_edges > 0) {
    # 原始数据中同一对人物的关系会在多部僧传/目录中被反复编码（平行边），
    # 保留多重边会让度、密度、k-core 等指标系统性虚高
    # （如某祖师与某弟子有 49 条平行边时，k-core 会把他算成"核心度 49"）。
    # 处理：删自环，同一对人物合并为一条边，
    #       weight = cite_count = 该关系在原始数据中出现的次数（关系强度）。
    self_loops <- sum(which_loop(g))

    E(g)$cite_count <- 1
    E(g)$weight <- 1

    ea <- edge_attr_names(g)
    comb <- stats::setNames(as.list(rep("first", length(ea))), ea)
    comb[["weight"]] <- "sum"
    comb[["cite_count"]] <- "sum"

    g <- simplify(
      g,
      remove.loops = TRUE,
      remove.multiple = TRUE,
      edge.attr.comb = comb
    )

    collapsed <- raw_edges - self_loops - ecount(g)

    graph_attr(g, "raw_edges") <- raw_edges
    graph_attr(g, "self_loops_removed") <- self_loops
    graph_attr(g, "parallel_edges_collapsed") <- collapsed
    graph_attr(g, "edge_collapse") <-
      "simple graph: 删自环 + 合并平行边; weight=cite_count=平行边次数"

    message(sprintf(
      "边合并：原始%d条 -> 唯一关系%d条（删除自环%d条，折叠平行边%d条）；weight=引证次数",
      raw_edges, ecount(g), self_loops, collapsed))
    message(sprintf(
      "引证次数合计校验：%d（应等于原始非自环边数 %d）",
      sum(E(g)$cite_count), raw_edges - self_loops))
  }

  message(sprintf("成功读取网络：%d个节点，%d条边", vcount(g), ecount(g)))
  return(g)
}

# ---- 第三部分：基础网络指标计算 ----

calculate_macro_metrics <- function(g) {
  n_nodes <- vcount(g)
  n_edges <- ecount(g)
  comps <- components(g)
  n_comps <- comps$no
  giant_comp_size <- max(comps$csize)
  giant_comp_ratio <- giant_comp_size / n_nodes
  giant_comp <- induced_subgraph(g, which(comps$membership == which.max(comps$csize)))
  density <- edge_density(g, loops = FALSE)
  # 直径与平均路径一律按"跳数"计算（weights = NA）。
  # 若沿用 igraph 默认，会把 E(g)$weight（= 引证次数）当作边的路程长度，
  # 直径与平均路径随之变成"累计引证次数成本"，与论文里"55 跳"的说法不是同一个量。
  diameter_gc <- diameter(giant_comp, directed = FALSE, weights = NA)

  # 平均路径长度一律在主成分上全量计算。
  # 原先"抽取5000节点做诱导子图"的做法不可用：抽样后有大量节点在子图中失去全部
  # 邻居而变为孤立点，被 mean_distance 排除在均值之外，导致系统性低估
  # （实测同一网络抽样值在 6.9~12.2 间波动，全量真值 20.0），且未设随机种子、不可复现。
  # 本数据规模下全量约需 35 秒。
  apl <- mean_distance(giant_comp, directed = FALSE, weights = NA)

  transitivity_global <- transitivity(g, type = "global")
  transitivity_avg <- transitivity(g, type = "average")
  degrees <- degree(g)
  degree_stats <- list(
    mean = mean(degrees),
    median = median(degrees),
    max = max(degrees),
    sd = sd(degrees)
  )

  weight_stats <- NULL
  if (!is.null(E(g)$weight)) {
    weights <- E(g)$weight
    weight_stats <- list(
      mean = mean(weights),
      median = median(weights),
      max = max(weights),
      sd = sd(weights)
    )
  }

  list(
    n_nodes = n_nodes,
    n_edges = n_edges,
    n_components = n_comps,
    giant_comp_size = giant_comp_size,
    giant_comp_ratio = giant_comp_ratio,
    density = density,
    diameter = diameter_gc,
    avg_path_length = apl,
    transitivity_global = transitivity_global,
    transitivity_avg = transitivity_avg,
    degree_stats = degree_stats,
    weight_stats = weight_stats,
    giant_comp = giant_comp
  )
}

calculate_centrality <- function(g, top_n = 20) {
  degree_cent <- degree(g)
  if (!is.null(E(g)$weight)) {
    strength_cent <- strength(g, weights = E(g)$weight)
  } else {
    strength_cent <- degree_cent
  }

  # 中介中心性：网络较大时用 cutoff = 7 的路径截断近似。
  # 这是"截断"而不是"采样"：会让长度 > 7 的最短路不计入，数值系统性偏低，
  # 只能用于同一网络内部的相对排序，不可与文献里的绝对中介中心性数值直接比较。
  if (vcount(g) > 5000) {
    message("网络较大，中介中心性采用 cutoff = 7 路径截断近似（非采样，数值偏低，仅供内部相对比较）...")
    between_cent <- betweenness(g, directed = FALSE, weights = NA, cutoff = 7)
  } else {
    between_cent <- betweenness(g, directed = FALSE, weights = NA)
  }

  # closeness 在断连网络上不可直接使用，限定在主成分内计算：
  # igraph 的 closeness 按分量归一化，两节点小分量的成员必得 1.0
  # （本数据全图中 630 人取值为 1.0，全是度数为 1 的孤立对，跨分量不可比）。
  # 注意 closeness 存的是 igraph 原值 1/距离和，量级约 1e-6；
  # 若要读成"到全网的平均距离"，用 (n-1)/closeness 的反比换算。
  # eigenvector 即使限定在主成分内，仍会被网络里最密的簇主导：本数据里约 25 人的
  # 武周—玄宗译场 clique 取值 0.596~1.0（勝莊=1.0），而巨头节点只有 1e-3 量级。
  # 它度量的是"最密簇内的声望"，不能当作全网声望；全网声望请看 pagerank。
  comps_c <- components(g)
  in_gc <- comps_c$membership == which.max(comps_c$csize)
  gc_sub <- induced_subgraph(g, which(in_gc))

  closeness_cent <- rep(NA_real_, vcount(g))
  closeness_cent[in_gc] <- closeness(gc_sub, mode = "all", weights = NA)

  eigen_cent <- rep(NA_real_, vcount(g))
  eigen_cent[in_gc] <- eigen_centrality(gc_sub, directed = FALSE, weights = NULL)$vector

  pagerank <- page_rank(g, directed = FALSE)$vector

  centrality_df <- data.frame(
    node_id = V(g)$name,
    label = V(g)$label,
    degree = degree_cent,
    strength = strength_cent,
    betweenness = between_cent,
    closeness = closeness_cent,
    eigenvector = eigen_cent,
    pagerank = pagerank,
    stringsAsFactors = FALSE
  )

  if (!is.null(V(g)$dynasty)) {
    centrality_df$dynasty <- V(g)$dynasty
  }
  if (!is.null(V(g)$birth)) {
    centrality_df$birth <- as.numeric(V(g)$birth)
  }
  if (!is.null(V(g)$death)) {
    centrality_df$death <- as.numeric(V(g)$death)
  }

  top_degree <- centrality_df[order(-centrality_df$degree), ][1:top_n, ]
  top_between <- centrality_df[order(-centrality_df$betweenness), ][1:top_n, ]
  top_eigen <- centrality_df[order(-centrality_df$eigenvector), ][1:top_n, ]

  list(
    full = centrality_df,
    top_degree = top_degree,
    top_betweenness = top_between,
    top_eigenvector = top_eigen
  )
}

calculate_community <- function(g) {
  if (vcount(g) > 10000) {
    # Louvain 的起点是随机的，不设种子则每次运行的社群划分与模块度都会变
    # （同一份数据两次跑出模块度 0.9215 / 0.9227、最大社群 888 / 915）。
    # 固定种子保证结果可复现。
    set.seed(20210609)
    message("使用Louvain算法进行社群检测（seed = 20210609）...")
    comm <- cluster_louvain(g)
  } else {
    comm <- cluster_walktrap(g)
  }

  modularity_score <- modularity(g, membership(comm))
  comm_sizes <- sizes(comm)
  node_comm <- membership(comm)

  comm_density <- sapply(1:length(comm), function(i) {
    subg <- induced_subgraph(g, which(node_comm == i))
    if (vcount(subg) > 1) {
      return(edge_density(subg, loops = FALSE))
    } else {
      return(0)
    }
  })

  list(
    algorithm = ifelse(vcount(g) > 10000, "Louvain", "Walktrap"),
    n_communities = length(comm),
    modularity = modularity_score,
    sizes = comm_sizes,
    membership = node_comm,
    density = comm_density,
    communities = comm
  )
}

calculate_core_periphery <- function(g) {
  coreness <- coreness(g)
  core_table <- table(coreness)
  max_core <- max(coreness)
  core_nodes <- V(g)$name[coreness == max_core]

  list(
    coreness = coreness,
    core_table = core_table,
    max_core = max_core,
    core_nodes = core_nodes
  )
}

# ---- 第四部分：朝代分析 ----

calculate_dynasty_metrics <- function(g, dynasty_attr = "dynasty") {
  if (is.null(vertex_attr(g, dynasty_attr))) {
    stop(sprintf("节点属性'%s'不存在", dynasty_attr))
  }

  dynasties <- vertex_attr(g, dynasty_attr)
  # 缺失朝代的节点（NA）无法归入任何朝代，先剔除，避免 V(g)[NA 逻辑值] 报错
  unique_dynasties <- sort(unique(dynasties[!is.na(dynasties)]))

  dynasty_results <- list()

  for (dyn in unique_dynasties) {
    dyn_nodes <- V(g)[which(dynasties == dyn)]
    if (length(dyn_nodes) == 0) next

    subg <- induced_subgraph(g, dyn_nodes)

    metrics <- list(
      dynasty = dyn,
      n_nodes = vcount(subg),
      n_edges = ecount(subg),
      density = edge_density(subg, loops = FALSE),
      transitivity = transitivity(subg, type = "global"),
      avg_degree = mean(degree(subg)),
      max_degree = max(degree(subg)),
      diameter = if (is_connected(subg)) diameter(subg, directed = FALSE, weights = NA) else NA,
      n_components = components(subg)$no
    )

    dynasty_results[[dyn]] <- metrics
  }

  dynasty_df <- do.call(rbind, lapply(dynasty_results, function(x) {
    data.frame(
      dynasty = x$dynasty,
      n_nodes = x$n_nodes,
      n_edges = x$n_edges,
      density = x$density,
      transitivity = x$transitivity,
      avg_degree = x$avg_degree,
      max_degree = x$max_degree,
      diameter = x$diameter,
      n_components = x$n_components,
      stringsAsFactors = FALSE
    )
  }))

  rownames(dynasty_df) <- NULL

  list(
    summary = dynasty_df,
    details = dynasty_results
  )
}

extract_tang_network <- function(g, dynasty_attr = "dynasty",
                                 birth_attr = "birth", death_attr = "death",
                                 tang_start = 618, tang_end = 907,
                                 caliber = c("label", "label_union_year")) {

  caliber <- match.arg(caliber)

  # 主口径 label：朝代三级标签的 dynasty_main == "唐"（单值标签，3493 人）。
  #   论文说的"唐代人物"应由人物的朝代归属决定，而不是由其生卒年是否碰巧落在
  #   618-907 内决定。并集口径会把标签为五代十國/隋/北宋/新羅/武周/日本 等的人
  #   算作"唐"，其中武周、新羅、日本、南詔本非唐臣唐民，属口径污染。
  # 对照口径 label_union_year：旧实现的"标签 U 生卒年窗"（3809 人），仅作稳健性参照。
  if (caliber == "label") {
    dm <- vertex_attr(g, "dynasty_main")
    if (is.null(dm)) {
      if (!exists("classify_dynasty", mode = "function")) {
        stop("取 dynasty_main 失败：请先调用 classify_dynasty() 写入该属性")
      }
      dm <- classify_dynasty(g)$dynasty_main
    }
    keep <- which(!is.na(dm) & dm == "唐")
  } else {
    dynasties <- vertex_attr(g, dynasty_attr)
    keep <- which(!is.na(dynasties) & dynasties %in% c("Tang", "唐", "tang"))

    if (!is.null(vertex_attr(g, birth_attr))) {
      birth_years <- suppressWarnings(as.numeric(vertex_attr(g, birth_attr)))
      death_years <- suppressWarnings(as.numeric(vertex_attr(g, death_attr)))
      keep <- union(keep, which(
        (!is.na(birth_years) & birth_years >= tang_start & birth_years <= tang_end) |
        (!is.na(death_years) & death_years >= tang_start & death_years <= tang_end) |
        (!is.na(birth_years) & !is.na(death_years) &
         birth_years < tang_start & death_years > tang_end)
      ))
    }
  }

  tang_g <- induced_subgraph(g, keep)
  tang_g$tang_caliber <- caliber

  message(sprintf("唐代子网络（口径 %s）：%d个节点，%d条边",
                  caliber, vcount(tang_g), ecount(tang_g)))

  return(tang_g)
}

# ---- 第四部分补：朝代三级标签（raw / main / era） ----

# 常见政权的起讫年（标准纪年）。仅用于"复合标签取与生卒区间重叠最长的一项"，
# 以及时段聚合核对；未收录的标签一律不推测，退回标签首项并标注规则来源。
DYNASTY_SPAN <- list(
  "唐" = c(618, 907), "隋" = c(581, 618), "武周" = c(690, 705),
  "北宋" = c(960, 1127), "南宋" = c(1127, 1279), "五代十國" = c(907, 979),
  "遼" = c(916, 1125), "金" = c(1115, 1234), "元" = c(1271, 1368),
  "蒙古" = c(1206, 1368), "明" = c(1368, 1644), "清" = c(1644, 1912),
  "南明" = c(1644, 1662), "民國" = c(1912, 1949),
  "晉" = c(265, 420), "西晉" = c(265, 316), "東晉" = c(317, 420),
  "劉宋" = c(420, 479), "南齊" = c(479, 502), "南梁" = c(502, 557), "陳" = c(557, 589),
  "北魏" = c(386, 534), "東魏" = c(534, 550), "西魏" = c(535, 557),
  "北齊" = c(550, 577), "北周" = c(557, 581),
  "後秦" = c(384, 417), "前秦" = c(351, 394), "後趙" = c(319, 351),
  "後涼" = c(386, 403), "北涼" = c(397, 460), "南涼" = c(397, 414),
  "西涼" = c(400, 421), "南燕" = c(398, 410), "西秦" = c(385, 431),
  "前燕" = c(337, 370), "前趙" = c(304, 329), "胡夏" = c(407, 431),
  "西梁" = c(555, 587), "桓楚" = c(403, 405),
  "曹魏" = c(220, 266), "孫吳" = c(222, 280),
  "西漢" = c(-202, 8), "東漢" = c(25, 220), "漢" = c(-202, 220),
  "秦" = c(-221, -207), "西周" = c(-1046, -771), "東周" = c(-770, -256),
  "春秋" = c(-770, -476), "戰國" = c(-475, -221),
  "新羅" = c(-57, 935), "高麗" = c(918, 1392), "南詔" = c(738, 902)
)

# 时段粗分组：只做图表聚合与报告分层，不承担史实判定
ERA_GROUPS <- list(
  "汉及以前" = c("春秋", "戰國", "商", "西周", "東周", "秦", "西漢", "東漢", "漢", "虞舜", "黃帝軒轅氏"),
  "魏晋南北朝" = c("曹魏", "孫吳", "晉", "西晉", "東晉", "北魏", "東魏", "西魏", "北齊", "北周",
                 "劉宋", "南齊", "南梁", "陳", "南北朝", "南朝", "後趙", "前秦", "後秦", "後涼",
                 "北涼", "南涼", "西涼", "南燕", "西秦", "前燕", "前趙", "胡夏", "桓楚", "西梁",
                 "西燕"),
  "隋唐" = c("隋", "唐", "武周"),
  # "宋" 指赵宋（195 人中 31 名有生卒者全部落在 928-1214，无 900 年前者，非劉宋省写）；
  # 但其中 163 人生卒双缺，无法再拆北宋/南宋，故只并入时段层，dynasty_main 保留原值
  "五代宋辽金" = c("五代十國", "北宋", "南宋", "遼", "金", "宋"),
  "元" = c("元", "蒙古"),
  "明清" = c("明", "清", "南明"),
  "民国及以后" = c("民國"),
  "域外" = c("日本", "印度", "新羅", "高麗", "吐蕃諸部", "土蕃等部", "林邑", "朝鮮", "德國", "南詔")
)

classify_dynasty <- function(g) {
  dyn <- as.character(V(g)$dynasty)
  b <- suppressWarnings(as.numeric(V(g)$birth))
  d <- suppressWarnings(as.numeric(V(g)$death))
  n <- length(dyn)
  main <- rep(NA_character_, n)
  rule <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    x <- trimws(dyn[i])
    if (is.na(x) || !nzchar(x)) { rule[i] <- "missing"; next }
    if (tolower(x) == "tbd") { main[i] <- "tbd"; rule[i] <- "tbd"; next }

    toks <- strsplit(x, "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    if (length(toks) == 1) { main[i] <- toks; rule[i] <- "single"; next }

    # 复合标签：生卒双全时取与生卒区间重叠最长者；否则退回首项（可复核、不推测）
    if (!is.na(b[i]) && !is.na(d[i])) {
      ov <- vapply(toks, function(tk) {
        s <- DYNASTY_SPAN[[tk]]
        if (is.null(s)) return(-1)
        max(0, min(s[2], d[i]) - max(s[1], b[i]))
      }, numeric(1))
      if (max(ov) > 0) {
        main[i] <- toks[which.max(ov)]
        rule[i] <- "composite_overlap"
        next
      }
    }
    main[i] <- toks[1]
    rule[i] <- "composite_first"
  }

  era <- vapply(main, function(m) {
    if (is.na(m) || m == "tbd") return("未定")
    for (e in names(ERA_GROUPS)) if (m %in% ERA_GROUPS[[e]]) return(e)
    "未定"
  }, character(1))

  data.frame(
    node_id = V(g)$name,
    label = V(g)$label,
    dynasty_raw = dyn,
    dynasty_main = main,
    era_group = era,
    dynasty_rule = rule,
    stringsAsFactors = FALSE
  )
}

# 唐代分期：互斥归属（每人只进一期），主口径用生卒中点。
# 旧实现"生年在该期 或 卒年在该期 或 跨越该期"会让一人进多期，
# 四期合计 3445 > 有日期者 2088，是不可比的分母，故改为互斥队列。
calculate_tang_subperiods <- function(tang_g, birth_attr = "birth", death_attr = "death") {

  periods <- list(
    early = c(618, 712),
    high = c(713, 755),
    middle = c(756, 820),
    late = c(821, 907)
  )

  b <- suppressWarnings(as.numeric(vertex_attr(tang_g, birth_attr)))
  d <- suppressWarnings(as.numeric(vertex_attr(tang_g, death_attr)))
  mid <- ifelse(!is.na(b) & !is.na(d), (b + d) / 2, NA_real_)

  # 区间取 [起始, 末期+1)：生卒中点是半整数（如 712.5），用整数闭区间会把它漏在两期之间
  assign_period <- function(y) {
    out <- rep(NA_character_, length(y))
    for (p in names(periods)) {
      r <- periods[[p]]
      out[!is.na(y) & y >= r[1] & y < r[2] + 1] <- p
    }
    out
  }

  calibers <- list(
    midpoint = assign_period(mid),  # 主口径：生卒中点（需生卒双全）
    death = assign_period(d),       # 稳健性：卒年归属
    birth = assign_period(b)        # 对照：生年归属
  )

  build_periods <- function(assign) {
    res <- list()
    for (p in names(periods)) {
      idx <- which(!is.na(assign) & assign == p)
      if (length(idx) == 0) next
      subg <- induced_subgraph(tang_g, idx)
      res[[p]] <- list(
        period = p,
        range = periods[[p]],
        n_nodes = vcount(subg),
        n_edges = ecount(subg),
        density = edge_density(subg, loops = FALSE),
        avg_degree = mean(degree(subg)),
        transitivity = transitivity(subg, type = "global"),
        n_isolates = sum(degree(subg) == 0)
      )
    }
    res
  }

  by_caliber <- lapply(calibers, build_periods)

  caliber_df <- do.call(rbind, lapply(names(by_caliber), function(cl) {
    x <- by_caliber[[cl]]
    if (!length(x)) return(NULL)
    do.call(rbind, lapply(x, function(y) {
      data.frame(
        caliber = cl, period = y$period,
        year_from = y$range[1], year_to = y$range[2],
        n_nodes = y$n_nodes, n_edges = y$n_edges,
        density = y$density, avg_degree = y$avg_degree,
        transitivity = y$transitivity, n_isolates = y$n_isolates,
        stringsAsFactors = FALSE
      )
    }))
  }))

  undated <- data.frame(
    caliber = names(calibers),
    n_assigned = vapply(calibers, function(x) sum(!is.na(x)), integer(1)),
    n_undated = vapply(calibers, function(x) sum(is.na(x)), integer(1)),
    stringsAsFactors = FALSE
  )
  # 未入期者的两类原因分开记账：①根本没有可用年份；②有年份但落在唐的 618-907 之外
  # （中点法特有：生卒跨代者中点可能落到唐前/唐后，按中点自然归不进唐的四期）
  undated$n_missing_year <- c(
    sum(is.na(b) & is.na(d)),  # midpoint 需生卒双全
    sum(is.na(d)),             # death
    sum(is.na(b))              # birth
  )
  undated$n_out_of_window <- c(
    sum(!is.na(mid) & (mid < 618 | mid >= 908)),
    sum(!is.na(d) & (d < 618 | d >= 908)),
    sum(!is.na(b) & (b < 618 | b >= 908))
  )

  main <- by_caliber$midpoint
  attr(main, "caliber") <- "midpoint"
  attr(main, "undated") <- undated
  attr(main, "by_caliber") <- caliber_df
  main
}

# ---- 第五部分：可视化函数 ----

plot_degree_distribution <- function(g, title = "度分布") {
  degrees <- degree(g)
  dd <- degree_distribution(g, cumulative = FALSE)

  dd_df <- data.frame(
    degree = 1:length(dd),
    probability = dd
  )
  dd_df <- dd_df[dd_df$probability > 0, ]

  ggplot(dd_df, aes(x = degree, y = probability)) +
    geom_point(alpha = 0.6, color = "steelblue") +
    scale_x_log10() +
    scale_y_log10() +
    labs(
      title = title,
      x = "度 (log scale)",
      y = "概率 (log scale)"
    ) +
    theme_minimal()
}

plot_dynasty_comparison <- function(dynasty_summary) {
  p1 <- ggplot(dynasty_summary, aes(x = reorder(dynasty, -n_nodes), y = n_nodes)) +
    geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
    labs(title = "各朝代节点数", x = "朝代", y = "节点数") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  p2 <- ggplot(dynasty_summary, aes(x = reorder(dynasty, -density), y = density)) +
    geom_bar(stat = "identity", fill = "darkgreen", alpha = 0.7) +
    labs(title = "各朝代网络密度", x = "朝代", y = "密度") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  list(nodes = p1, density = p2)
}

plot_network_overview <- function(g, sample_size = 1000, vertex_size_attr = NULL) {
  if (vcount(g) > sample_size) {
    set.seed(42)
    sample_nodes <- sample(V(g), sample_size)
    g <- induced_subgraph(g, sample_nodes)
    message(sprintf("采样%d个节点进行可视化", sample_size))
  }

  if (!is.null(vertex_size_attr) && !is.null(vertex_attr(g, vertex_size_attr))) {
    V(g)$size <- sqrt(vertex_attr(g, vertex_size_attr)) * 2
  } else {
    V(g)$size <- 3
  }

  if (!is.null(V(g)$dynasty)) {
    dynasties <- V(g)$dynasty
    unique_dyn <- unique(dynasties)
    colors <- rainbow(length(unique_dyn))
    V(g)$color <- colors[match(dynasties, unique_dyn)]
  } else {
    V(g)$color <- "lightblue"
  }

  set.seed(42)
  layout <- layout_with_fr(g, niter = 1000)

  plot(g, 
       layout = layout,
       vertex.size = V(g)$size,
       vertex.color = V(g)$color,
       vertex.label = NA,
       edge.width = 0.5,
       edge.alpha = 0.3,
       main = sprintf("汉传佛教社会网络概览 (N=%d)", vcount(g)))

  if (!is.null(V(g)$dynasty)) {
    legend("topright", legend = unique_dyn, col = colors, pch = 19, cex = 0.7)
  }
}

# ---- 第五部分之二：论文插图生成（ch01 用图）----
#
# 此前脚本只落盘 CSV / RDS，不产图；ch01 正文引用的三张 CB_HSNA 图是在别处手工生成的，
# 图内数值停留在“多重边”旧口径，与 simple graph 的正文和表格对不上。
# 这里统一由脚本出图，数据与表格同源（同一份 g / tang_g），避免图文不一致。
# 中文字体用 Windows 自带的 Microsoft YaHei；出图用 ragg::agg_png（CJK 支持稳定，
# 不依赖 cairo；用 png() 默认设备中文会变成豆腐块）。

PAPER_FONT <- "Microsoft YaHei"

# 时代窗口子网：生卒与窗口有交集、且至少一年已知。
# ch01 的 738—839 与 P1—P4 四期表即按此规则重建（与“唐子网 3493 标签法”是两个口径，
# 四期为重叠窗口，节点可跨期重复，故四期节点数之和大于 1604）。
window_subgraph <- function(g, year_from, year_to,
                            birth_attr = "birth", death_attr = "death") {
  b <- suppressWarnings(as.numeric(vertex_attr(g, birth_attr)))
  d <- suppressWarnings(as.numeric(vertex_attr(g, death_attr)))
  keep <- (!is.na(b) | !is.na(d)) &
    (is.na(b) | b <= year_to) & (is.na(d) | d >= year_from)
  induced_subgraph(g, which(keep))
}

save_paper_png <- function(plot_obj, path, width_mm = 180, height_mm = 120, res = 300) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  ragg::agg_png(path, width = width_mm, height = height_mm, units = "mm",
                res = res, background = "white")
  on.exit(dev.off(), add = TRUE)
  print(plot_obj)
  invisible(path)
}

paper_theme <- function() {
  ggplot2::theme_minimal(base_family = PAPER_FONT, base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 11))
}

# 三张图对应 ch01 中的 fig6_buddhist_background、fig8_chengguan_era_comparison、
# fig_periods_evolution。单张出错不影响其余两图，失败原因逐条汇报。
generate_paper_figures <- function(g, tang_g, macro, tang_macro,
                                   dynasty_main_summary, dynasty_era_summary,
                                   fig_dir = "output") {
  drawn <- character(0)
  failed <- character(0)
  attempt <- function(name, expr) {
    ok <- tryCatch({ force(expr); TRUE }, error = function(e) {
      failed <<- c(failed, sprintf("%s：%s", name, conditionMessage(e)))
      FALSE
    })
    if (ok) drawn <<- c(drawn, name)
    invisible(ok)
  }

  # 图一：朝代分布（dynasty_main 节点数前 12）＋时代归并（era_group）密度
  attempt("fig6_buddhist_background.png", {
    d1 <- dynasty_main_summary[order(-dynasty_main_summary$n_nodes), ]
    d1 <- utils::head(d1, 12)
    p_nodes <- ggplot2::ggplot(d1, ggplot2::aes(x = stats::reorder(dynasty, n_nodes), y = n_nodes)) +
      ggplot2::geom_col(fill = "#3b6ea5", width = 0.68) +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "节点数",
                    title = "(a) 各朝代节点数（dynasty_main，前 12）") +
      paper_theme()

    e1 <- dynasty_era_summary[order(-dynasty_era_summary$density), ]
    p_dens <- ggplot2::ggplot(e1, ggplot2::aes(x = stats::reorder(dynasty, -density), y = density)) +
      ggplot2::geom_col(fill = "#7a9e6f", width = 0.68) +
      ggplot2::labs(x = NULL, y = NULL,
                    title = "(b) 各时代归并（era_group）网络密度") +
      paper_theme() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 40, hjust = 1),
                     plot.margin = ggplot2::margin(t = 4, r = 6, b = 4, l = 8, unit = "mm"))

    fig <- patchwork::wrap_plots(p_nodes, p_dens, ncol = 1, heights = c(1.15, 1))
    save_paper_png(fig, file.path(fig_dir, "fig6_buddhist_background.png"),
                   width_mm = 180, height_mm = 215)
  })

  # 图二：唐代子网 vs 全网（密度、聚类、平均度、主成分占比）
  attempt("fig8_chengguan_era_comparison.png", {
    cmp <- data.frame(
      指标 = factor(rep(c("密度（×10⁻³）", "全局聚类系数", "平均度", "主成分节点占比（%）"), each = 2),
                    levels = c("密度（×10⁻³）", "全局聚类系数", "平均度", "主成分节点占比（%）")),
      网络 = factor(rep(c("全网", "唐子网"), 4),
                    levels = c("全网", "唐子网")),
      数值 = c(macro$density * 1e3, tang_macro$density * 1e3,
               macro$transitivity_global, tang_macro$transitivity_global,
               macro$degree_stats$mean, mean(igraph::degree(tang_g)),
               macro$giant_comp_ratio * 100, tang_macro$giant_comp_ratio * 100),
      stringsAsFactors = FALSE
    )
    p_cmp <- ggplot2::ggplot(cmp, ggplot2::aes(x = 网络, y = 数值, fill = 网络)) +
      ggplot2::geom_col(width = 0.6) +
      ggplot2::geom_text(ggplot2::aes(label = formatC(数值, format = "g", digits = 3)),
                         vjust = -0.4, size = 3.2, family = PAPER_FONT) +
      ggplot2::facet_wrap(~指标, ncol = 4, scales = "free_y") +
      ggplot2::scale_fill_manual(values = c("全网" = "#9aa7b4", "唐子网" = "#3b6ea5")) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.22))) +
      ggplot2::labs(x = NULL, y = NULL,
                    title = "唐代子网络（3,493 节点）与全网的结构指标对比") +
      paper_theme() +
      ggplot2::theme(legend.position = "none",
                     axis.text.x = ggplot2::element_text(size = 8.5),
                     panel.spacing = ggplot2::unit(8, "mm"),
                     plot.margin = ggplot2::margin(t = 4, r = 6, b = 4, l = 4, unit = "mm"))
    save_paper_png(p_cmp, file.path(fig_dir, "fig8_chengguan_era_comparison.png"),
                   width_mm = 180, height_mm = 95)
  })

  # 图三：四期（重叠窗口）密度与聚类系数
  windows <- list(c(738, 768), c(769, 799), c(800, 811), c(812, 839))
  wdat <- do.call(rbind, lapply(seq_along(windows), function(i) {
    s <- window_subgraph(g, windows[[i]][1], windows[[i]][2])
    data.frame(
      period = sprintf("P%d", i),
      year_from = windows[[i]][1],
      year_to = windows[[i]][2],
      label = sprintf("P%d (%d—%d)", i, windows[[i]][1], windows[[i]][2]),
      n_nodes = igraph::vcount(s),
      n_edges = igraph::ecount(s),
      density = igraph::edge_density(s),
      transitivity = igraph::transitivity(s, type = "global"),
      avg_degree = mean(igraph::degree(s)),
      max_degree = max(igraph::degree(s)),
      stringsAsFactors = FALSE
    )
  }))
  message(sprintf("四期窗口：%s",
                  paste(sprintf("%s %d节点/%d边 密度%.6f 聚类%.4f",
                                wdat$label, wdat$n_nodes, wdat$n_edges,
                                wdat$density, wdat$transitivity), collapse = "；")))

  attempt("fig_periods_evolution.png", {
    p_d <- ggplot2::ggplot(wdat, ggplot2::aes(x = label, y = density, group = 1)) +
      ggplot2::geom_line(color = "#3b6ea5", linewidth = 0.7) +
      ggplot2::geom_point(color = "#3b6ea5", size = 2.6) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.5f", density)),
                         vjust = -1, size = 3, family = PAPER_FONT) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.16))) +
      ggplot2::labs(x = NULL, y = "网络密度", title = "(a) 四期窗口网络密度") +
      paper_theme() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))

    p_t <- ggplot2::ggplot(wdat, ggplot2::aes(x = label, y = transitivity, group = 1)) +
      ggplot2::geom_line(color = "#7a9e6f", linewidth = 0.7) +
      ggplot2::geom_point(color = "#7a9e6f", size = 2.6) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.4f", transitivity)),
                         vjust = -1, size = 3, family = PAPER_FONT) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.16))) +
      ggplot2::labs(x = NULL, y = "全局聚类系数", title = "(b) 四期窗口全局聚类系数") +
      paper_theme() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))

    fig <- patchwork::wrap_plots(p_d, p_t, ncol = 2)
    save_paper_png(fig, file.path(fig_dir, "fig_periods_evolution.png"),
                   width_mm = 190, height_mm = 100)
  })

  list(drawn = drawn, failed = failed, windows = wdat)
}

# ---- 第六部分：主分析流程 ----

run_full_analysis <- function(filepath, output_dir = "./output") {

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  message("=== 步骤1：读取GEXF文件 ===")
  g <- read_cb_hsna(filepath)

  message("\n=== 步骤2：计算宏观拓扑指标 ===")
  macro <- calculate_macro_metrics(g)

  cat("\n【宏观拓扑指标】\n")
  cat(sprintf("网络规模：%d个节点，%d条边\n", macro$n_nodes, macro$n_edges))
  cat(sprintf("连通分量：%d个，主成分占比：%.2f%%\n", 
              macro$n_components, macro$giant_comp_ratio * 100))
  cat(sprintf("网络密度：%.6f\n", macro$density))
  cat(sprintf("主成分直径：%d\n", macro$diameter))
  cat(sprintf("平均路径长度：%.2f\n", macro$avg_path_length))
  cat(sprintf("全局聚类系数：%.4f\n", macro$transitivity_global))
  cat(sprintf("平均聚类系数：%.4f\n", macro$transitivity_avg))
  cat(sprintf("平均度：%.2f，最大度：%d\n", 
              macro$degree_stats$mean, macro$degree_stats$max))

  message("\n=== 步骤3：计算中心性指标 ===")
  centrality <- calculate_centrality(g, top_n = 20)

  cat("\n【度中心性Top 10】\n")
  print(head(centrality$top_degree[, c("label", "degree", "dynasty")], 10))

  cat("\n【中介中心性Top 10】\n")
  print(head(centrality$top_betweenness[, c("label", "betweenness", "dynasty")], 10))

  message("\n=== 步骤4：社群结构分析 ===")
  community <- calculate_community(g)

  cat(sprintf("\n检测到%d个社群，模块度：%.4f\n", 
              community$n_communities, community$modularity))
  cat("\n社群规模分布（Top 10）：\n")
  print(sort(community$sizes, decreasing = TRUE)[1:10])

  message("\n=== 步骤5：核心-边缘分析 ===")
  core_peri <- calculate_core_periphery(g)

  cat(sprintf("\n最大k-core：%d\n", core_peri$max_core))
  cat(sprintf("核心节点数：%d\n", length(core_peri$core_nodes)))

  message("\n=== 步骤6：朝代比较分析 ===")
  dynasty <- calculate_dynasty_metrics(g)

  # 朝代三级标签：raw（129 类，原样保留）/ main（单值主朝代）/ era（时段聚合）
  dyn3 <- classify_dynasty(g)
  V(g)$dynasty_main <- dyn3$dynasty_main
  V(g)$era_group <- dyn3$era_group
  dynasty_main <- calculate_dynasty_metrics(g, dynasty_attr = "dynasty_main")
  dynasty_era <- calculate_dynasty_metrics(g, dynasty_attr = "era_group")

  cat("\n【各朝代网络指标（raw，129 类原样）】\n")
  print(dynasty$summary)

  cat(sprintf("\n【朝代三级标签核对】共 %d 人：single %d、composite_overlap %d、composite_first %d、tbd %d、missing %d\n",
              nrow(dyn3),
              sum(dyn3$dynasty_rule == "single"),
              sum(dyn3$dynasty_rule == "composite_overlap"),
              sum(dyn3$dynasty_rule == "composite_first"),
              sum(dyn3$dynasty_rule == "tbd"),
              sum(dyn3$dynasty_rule == "missing")))
  cat(sprintf("归并后节点数合计 %d / %d（差额 %d 为无 dynasty 标签者）\n",
              sum(dynasty_main$summary$n_nodes), vcount(g),
              vcount(g) - sum(dynasty_main$summary$n_nodes)))

  cat("\n【按时段聚合的网络指标（仅列 n_nodes >= 50）】\n")
  era_show <- dynasty_era$summary[dynasty_era$summary$n_nodes >= 50, ]
  print(era_show[order(-era_show$n_nodes), ], row.names = FALSE)

  cat("\n【按单一主朝代汇总（n_nodes >= 100）】\n")
  main_show <- dynasty_main$summary[dynasty_main$summary$n_nodes >= 100, ]
  print(main_show[order(-main_show$n_nodes), ], row.names = FALSE)

  message("\n=== 步骤7：唐代子网络分析 ===")
  # 主口径：dynasty_main == "唐"（单值标签）。旧并集口径可比性差，见下方对照。
  tang_g <- extract_tang_network(g, caliber = "label")
  tang_g_alt <- extract_tang_network(g, caliber = "label_union_year")

  extra_ids <- setdiff(V(tang_g_alt)$name, V(tang_g)$name)
  only_ids  <- setdiff(V(tang_g)$name, V(tang_g_alt)$name)
  cat(sprintf("\n唐代节点口径：标签法 %d 人；并集法 %d 人。\n", vcount(tang_g), vcount(tang_g_alt)))
  cat(sprintf("  并集法多收 %d 人（标签非唐，多为五代十國/隋/北宋/新羅/武周 等，仅作对照）\n",
              length(extra_ids)))
  cat(sprintf("  标签法独有 %d 人（复合标签含唐但生卒双缺，并集法按年份取不到而漏掉）\n",
              length(only_ids)))
  cat("节点数小于 5000，唐子网的中介中心性为精确值（未用 cutoff = 7 截断），\n")
  cat("  与全网（18130 节点、cutoff = 7）的 betweenness 不可直接相减比较。\n")

  tang_macro <- calculate_macro_metrics(tang_g)
  tang_cent <- calculate_centrality(tang_g, top_n = 20)
  tang_comm <- calculate_community(tang_g)
  tang_periods <- calculate_tang_subperiods(tang_g)

  cat("\n【唐代子网络宏观指标】\n")
  cat(sprintf("节点数：%d，边数：%d\n", tang_macro$n_nodes, tang_macro$n_edges))
  cat(sprintf("密度：%.6f，直径：%d\n", tang_macro$density, tang_macro$diameter))
  cat(sprintf("聚类系数：%.4f\n", tang_macro$transitivity_global))

  cat("\n【唐代中心性Top 10】\n")
  print(head(tang_cent$top_degree[, c("label", "degree", "betweenness")], 10))

  cat("\n【唐代分期分析（互斥口径：生卒中点归属，每人只进一期）】\n")
  for (p in names(tang_periods)) {
    x <- tang_periods[[p]]
    cat(sprintf("%s (%d-%d)：%d节点，%d边，密度%.4f，平均度%.2f，孤立点%d\n",
                x$period, x$range[1], x$range[2], x$n_nodes, x$n_edges,
                x$density, x$avg_degree, x$n_isolates))
  }
  cat("\n三口径对照（每口径内部互斥，undated 为未入期者）：\n")
  print(attr(tang_periods, "undated"), row.names = FALSE)
  cat("（n_missing_year = 该口径所需年份缺失；n_out_of_window = 有年份但落在 618-907 之外，\n")
  cat("  中点法特有：生卒跨代者中点可能落到唐前或唐后，故无法归入唐的四期）\n")
  cat("\n各口径分期明细：\n")
  print(attr(tang_periods, "by_caliber"), row.names = FALSE)

  message("\n=== 步骤8：保存结果 ===")

  # 落盘降级：Windows 上若某 CSV 正被 Excel 打开，写入会 Permission denied 并让整段
  # 保存中断（其余文件都写不出来）。改为逐个写、失败记录文件名并继续，末尾统一汇报，
  # 避免"因为一个被占用的文件，整批产物都没更新"。
  skipped <- character(0)
  safe_write_csv <- function(df, name) {
    p <- file.path(output_dir, name)
    ok <- tryCatch({ write.csv(df, p, row.names = FALSE); TRUE },
                   error = function(e) FALSE)
    if (!ok) {
      skipped <<- c(skipped, name)
      warning(sprintf("跳过 %s：文件被占用或无写权限（关闭后重跑即可补齐）", name),
              call. = FALSE)
    }
    invisible(ok)
  }

  saveRDS(macro, file.path(output_dir, "macro_metrics.rds"))
  saveRDS(tang_macro, file.path(output_dir, "tang_macro_metrics.rds"))
  safe_write_csv(centrality$full, "centrality_full.csv")
  safe_write_csv(tang_cent$full, "tang_centrality_full.csv")
  safe_write_csv(dynasty$summary, "dynasty_summary.csv")
  safe_write_csv(tang_cent$top_degree, "tang_top_degree.csv")
  safe_write_csv(tang_cent$top_betweenness, "tang_top_betweenness.csv")

  # 朝代三级标签：逐人明细（含取值规则，便于复核）+ 两条汇总
  safe_write_csv(dyn3, "dynasty_three_level.csv")
  safe_write_csv(dynasty_main$summary, "dynasty_summary_main.csv")
  safe_write_csv(dynasty_era$summary, "dynasty_summary_era.csv")

  # 唐代分期结果落盘：三线表脚本末尾注释的 Quarto 示例读 output/tang_periods.rds，
  # 此前只在返回值里、没有写成文件，会报文件不存在。
  saveRDS(tang_periods, file.path(output_dir, "tang_periods.rds"))
  period_tab <- do.call(rbind, lapply(tang_periods, function(x) {
    data.frame(
      period = x$period,
      year_from = x$range[1],
      year_to = x$range[2],
      n_nodes = x$n_nodes,
      n_edges = x$n_edges,
      density = x$density,
      avg_degree = x$avg_degree,
      transitivity = x$transitivity,
      n_isolates = x$n_isolates,
      stringsAsFactors = FALSE
    )
  }))
  safe_write_csv(period_tab, "tang_periods_summary.csv")
  safe_write_csv(attr(tang_periods, "by_caliber"), "tang_periods_3caliber.csv")
  safe_write_csv(attr(tang_periods, "undated"), "tang_periods_undated.csv")

  # 论文插图与四期窗口明细：图与表同源，避免图内数字与正文不一致。
  # 图与 CSV 同目录（output/），不再单独建 figures/ 子目录。
  message("\n=== 步骤9：生成论文插图 ===")
  fig_dir <- output_dir
  figs <- generate_paper_figures(
    g = g, tang_g = tang_g, macro = macro, tang_macro = tang_macro,
    dynasty_main_summary = dynasty_main$summary,
    dynasty_era_summary = dynasty_era$summary,
    fig_dir = fig_dir
  )
  safe_write_csv(figs$windows, "window_periods_summary.csv")
  if (length(figs$drawn) > 0) {
    message(sprintf("已生成 %d 张图（%s）：%s", length(figs$drawn), fig_dir,
                    paste(figs$drawn, collapse = "、")))
  }
  if (length(figs$failed) > 0) {
    warning(sprintf("以下图未生成：%s", paste(figs$failed, collapse = "；")), call. = FALSE)
  }

  if (length(skipped) == 0) {
    message(sprintf("\n所有结果已保存至：%s", output_dir))
  } else {
    message(sprintf("\n结果已保存至：%s（另有 %d 个文件因被占用未写入：%s）",
                    output_dir, length(skipped), paste(skipped, collapse = "、")))
  }

  list(
    graph = g,
    tang_graph = tang_g,
    macro = macro,
    centrality = centrality,
    community = community,
    core_periphery = core_peri,
    dynasty = dynasty,
    dynasty_main = dynasty_main,
    dynasty_era = dynasty_era,
    dynasty_three_level = dyn3,
    tang_macro = tang_macro,
    tang_centrality = tang_cent,
    tang_community = tang_comm,
    tang_periods = tang_periods,
    figures = figs
  )
}

# ---- 第七部分：快速执行示例 ----

# 数据文件路径
filepath <- "D:/cgsc_dissertation/_code chapter/ch01/CB_HSNA_2021-06.gexf"
output_dir <- "D:/cgsc_dissertation/_code chapter/ch01/output"

# 直接运行本脚本时自动执行完整分析；
# 若由其他脚本 source() 调用，调用方会先设 SKIP_FULL_ANALYSIS <- TRUE，
# 则此处跳过，避免同一份分析被重复执行两遍。
if (!exists("SKIP_FULL_ANALYSIS", inherits = TRUE)) {
  results <- run_full_analysis(filepath, output_dir = output_dir)
}

# 如果只需要快速查看数据结构：
# g <- read_cb_hsna(filepath)
# summary(g)
# vertex_attr_names(g)
# edge_attr_names(g)
