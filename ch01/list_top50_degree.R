# ============================================================
# CB_HSNA 全网度中心性前 50 位（含第 50 位同度者，实际 52 行）
# 口径与主分析一致：read_cb_hsna() 读 GEXF → 删自环、折叠平行边
# 名次按“度降序”，同度并列取最小名次（如弘礼、杨广同为 80 → 并列第 10/11）
# 两步产出：
#   1) 本脚本 → output/top50_degree_source.csv（纯 UTF-8，标签为原始繁体）
#   2) t2s_top50_labels.py → output/top50_degree_cbhsna.csv（opencc 转简体 + BOM）
# ============================================================

SKIP_FULL_ANALYSIS <- TRUE
local({
  here <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),
                   error = function(e) getwd())
  assign("HERE", here, envir = globalenv())
})
if (!exists("HERE")) HERE <- getwd()
source(file.path(HERE, "CB_HSNA_分析代码_路径修正.R"), encoding = "UTF-8")

suppressPackageStartupMessages(library(igraph))

out_dir <- file.path(HERE, "output")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

g <- read_cb_hsna(filepath)
deg <- degree(g)
lab <- trimws(as.character(V(g)$label))   # 原始繁体标签，繁体转简体交给 opencc 后处理

# 取“前 50 位”时把第 50 位的同度者一并纳入，避免同度被截成半组
# （本次：第 50 位的度为 47，同度者 4 人，故实际列为 52 人、覆盖第 1–49 位）
o <- order(deg, decreasing = TRUE)
cutoff <- deg[o[50]]
top <- o[deg[o] >= cutoff]

df <- data.frame(
  rank = sapply(top, function(i) sum(deg > deg[i]) + 1),
  node_id = V(g)$name[top],
  label_raw = lab[top],
  degree = deg[top],
  birth = V(g)$birth[top],
  death = V(g)$death[top],
  dynasty = V(g)$dynasty[top],
  stringsAsFactors = FALSE
)

# 截断点自检：第 50 位的度、同度人数、实际列数
d50 <- cutoff
cat(sprintf("第 50 位的度 = %d；全网度 ≥ %d 者共 %d 人；本表实际 %d 人\n",
            d50, d50, sum(deg >= d50), nrow(df)))
cat(sprintf("覆盖名次 1–%d；澄观名次 %d（度 %d）\n",
            max(df$rank), sum(deg > deg["A001755"]) + 1, deg["A001755"]))
cat(sprintf("全网 %d 人，平均度 %.2f，最大度 %d\n",
            vcount(g), mean(deg), max(deg)))

f <- file.path(out_dir, "top50_degree_source.csv")
con <- file(f, open = "w", encoding = "UTF-8")
write.csv(df, con, row.names = FALSE)          # 纯 UTF-8；BOM 由 t2s_top50_labels.py 写最终表时加
close(con)
cat("已生成：", f, "\n")

print(df, row.names = FALSE)
