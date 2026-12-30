# ==============================================================================
# 澄观三维度四期演化（权威口径版）—— 替代旧引擎模块F（dyn_v7 无向）
# 数据源：DW_CGSC_多版本数据库_v5_745.xlsx（权威）
#   节点表 A2_节点表（85人，身份列"身份"）
#   四期有向边表 T1-T4_745_P1-P4_有向（各含 STR/REL/COG 维度归属列）
# 口径：有向、权威维度归属（一条边可同时属多维度，多归属重叠计数保留）
# 输出：三维度分析_模块F_四期_权威v5/
# ==============================================================================
suppressMessages({library(readxl); library(igraph)})

excel_file <- "D:/cgsc_dissertation/_code chapter/ch06/DW_CGSC_多版本数据库_v5_745.xlsx"
out_dir <- "D:/cgsc_dissertation/_code chapter/ch06/6.5/三维度分析_模块F_四期_权威v5"
if(!dir.exists(out_dir)) dir.create(out_dir, recursive=TRUE)

cat("=== 权威口径 v5_745 三维度四期演化 ===\n")
nodes <- read_excel(excel_file, sheet="A2_节点表")
node_identity <- setNames(nodes$身份, nodes$id)
cat("节点表:", nrow(nodes), "人；澄观MO00身份:", node_identity[["MO00"]], "\n")

edges_sheets <- c(P1="T1_745_P1_有向", P2="T2_745_P2_有向",
                  P3="T3_745_P3_有向", P4="T4_745_P4_有向")
period_labels <- c("P1积累期","P2转型期","P3巅峰期","P4固化期")
dims <- c("STR","REL","COG")
dim_names <- c("结构","关系","认知")

rows <- list()
for(pi in 1:4){
  d <- read_excel(excel_file, sheet=edges_sheets[[pi]])
  cat("\n", period_labels[pi], "(", edges_sheets[[pi]], ") 总边", nrow(d),
      "  STR", sum(d$STR), "  REL", sum(d$REL), "  COG", sum(d$COG), "\n", sep="")
  for(di in 1:3){
    dcol <- dims[di]
    sub <- d[d[[dcol]]==1, c("source","target")]
    # 有向图（全85节点），再取活跃子图
    g <- graph_from_data_frame(sub, directed=TRUE, vertices=data.frame(name=nodes$id))
    active <- names(which(degree(g)>0))
    g2 <- induced_subgraph(g, active)
    n <- vcount(g2); e <- ecount(g2)
    density <- if(n>1) e/(n*(n-1)) else NA            # 有向密度
    avg_deg <- if(n>0) 2*e/n else NA                  # 平均度（总度数/节点）
    cg_deg <- if("MO00" %in% V(g2)$name) degree(g2,"MO00",mode="total") else 0
    cg_bet <- if("MO00" %in% V(g2)$name) betweenness(g2,v="MO00",directed=TRUE,normalized=FALSE) else 0
    cg_eig <- 0
    if("MO00" %in% V(g2)$name){
      cg_eig <- tryCatch(eigen_centrality(g2, directed=TRUE)$vector["MO00"],
                         error=function(er) NA)
    }
    tri <- if(e>0) length(triangles(g2)) else 0       # 有向图三角（igraph按无向三角计数）
    comp <- components(g2, mode="weak")
    idact <- V(g2)$name
    rows[[length(rows)+1]] <- data.frame(
      时期=period_labels[pi], 维度=dim_names[di],
      节点数=n, 边数=e, 密度=round(density,4), 平均度=round(avg_deg,2),
      澄观度数=cg_deg, 澄观中介=round(cg_bet,2), 澄观特征向量=round(cg_eig,4),
      三角=tri, 分量=comp$no, 最大分量=max(comp$csize),
      皇帝=sum(node_identity[idact]=="皇帝"), 官员=sum(node_identity[idact]=="官员"),
      僧人=sum(node_identity[idact]=="僧人"),
      check.names=FALSE)
    cat("  ",dim_names[di],": 节点",n," 边",e," 密度",round(density,4),
        " 均度",round(avg_deg,2)," 澄观度",cg_deg," 澄观中介",round(cg_bet,2),
        " 澄观特征",round(cg_eig,4),"\n")
  }
}
metrics_df <- do.call(rbind, rows)
cat("\n=== metrics_df（权威有向口径）===\n")
print(metrics_df)

# 维度边占比（不互斥，多归属重复计数）
dim_prop <- do.call(rbind, lapply(1:4, function(pi){
  d <- read_excel(excel_file, sheet=edges_sheets[[pi]])
  tot <- nrow(d)
  data.frame(时期=period_labels[pi], 维度内总边数=tot,
     结构=round(sum(d$STR)/tot*100,1), 关系=round(sum(d$REL)/tot*100,1),
     认知=round(sum(d$COG)/tot*100,1), check.names=FALSE)
}))
cat("\n=== 维度边占比（%，多归属重复计数）===\n")
print(dim_prop)

write.csv(metrics_df, file.path(out_dir,"四期三维度指标_整合版_权威v5.csv"),
          row.names=FALSE, fileEncoding="UTF-8")
write.csv(dim_prop, file.path(out_dir,"四期三维度边占比_权威v5.csv"),
          row.names=FALSE, fileEncoding="UTF-8")
save(metrics_df, dim_prop, node_identity, file=file.path(out_dir,"三维度分析_模块F_权威v5.RData"))
cat("\n✓ 已输出到：", out_dir, "\n")
