# ============================================================
# 澄观多阶网络 ERGM 结果保存与恢复（RData格式）
# 运行环境：在ERGM分析代码运行完毕后执行
# ------------------------------------------------------------
# 迁移说明：2026-11-02 自 D:\【三版本数据库】\保存ERGM结果为RData.R 迁移
# 【配对】必须在同一会话紧接运行 DW_CGSC_v1.0_多阶网络ERGM分析.R（脚本9）之后执行，
#   本脚本不读取数据、不重算模型，仅保存上一脚本留在会话中的 model1-4/net/sim_nets 等对象；
#   输出 ERGM分析结果_修复版v8.RData 落入脚本9设定的 output_dir（ERGM分析结果_修复版v8/）。
# ============================================================

# ========== 第一部分：保存当前工作空间 ==========

# 定义要保存的关键对象
save_objects <- c(
  # 原始数据
  "nodes_raw", "nodes", "edges",

  # 网络对象
  "g_igraph", "net",

  # 节点属性
  "vertex_attrs", "layer_num", "layer_char",

  # 描述性统计
  "degree_in", "degree_out", "degree_total",
  "betweenness_vals", "eigen_vals",

  # ERGM模型（核心对象，保存这些可避免重新运行耗时模型）
  "model1", "model2", "model3", "model4",

  # 模型比较
  "model_comparison",

  # 模拟网络
  "sim_nets", "sim_stats_df",

  # 观测统计量
  "obs_stats",

  # 路径变量
  "base_path", "output_dir", "file_path"
)

# 检查哪些对象存在于当前环境
existing_objects <- save_objects[sapply(save_objects, exists)]
missing_objects <- save_objects[!sapply(save_objects, exists)]

cat("===== 保存ERGM分析结果 =====\n")
cat("将保存的对象:", length(existing_objects), "个\n")
if(length(missing_objects) > 0){
  cat("缺失的对象:", paste(missing_objects, collapse = ", "), "\n")
}

# 保存到RData文件
rdata_file <- file.path(output_dir, "ERGM分析结果_修复版v8.RData")
save(list = existing_objects, file = rdata_file)

cat("\nRData文件已保存:", rdata_file, "\n")
if(file.exists(rdata_file)){
  cat("文件大小:", round(file.size(rdata_file) / 1024 / 1024, 2), "MB\n")
  cat("保存时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
}

# ========== 第二部分：将来恢复数据的方法 ==========

cat("\n===== 将来恢复数据的方法 =====\n")
cat("在新的R会话中，运行以下代码即可恢复所有对象:\n\n")
cat("load('", rdata_file, "')\n", sep = "")
cat("\n")
cat("恢复后可直接使用以下对象:\n")
cat("  ✓ model1, model2, model3, model4  — ERGM模型对象（可直接summary、simulate）\n")
cat("  ✓ net                              — network网络对象（1335节点）\n")
cat("  ✓ g_igraph                         — igraph网络对象\n")
cat("  ✓ sim_nets                         — 100个模拟网络（list格式）\n")
cat("  ✓ sim_stats_df                     — 模拟网络统计量（data.frame）\n")
cat("  ✓ model_comparison                 — 模型比较表（AIC/BIC）\n")
cat("  ✓ nodes, edges                     — 原始节点/边数据\n")
cat("  ✓ degree_in/out/total              — 度分布\n")
cat("  ✓ betweenness_vals, eigen_vals     — 中心性指标\n")
cat("\n")
cat("示例用法:\n")
cat("  summary(model4)          # 查看模型4摘要\n")
cat("  simulate(model4, nsim=10)  # 基于模型4生成10个模拟网络\n")
cat("  AIC(model1, model2, model3, model4)  # 比较模型\n")

cat("\n===== 保存完成 =====\n")
