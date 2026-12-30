suppressMessages(library(readxl))
SRC <- "D:/【著作】/可视化输出/表1_澄观著作一览表.csv"
OUT <- "D:/cgsc_dissertation/_code chapter/ch04/_output"

w <- read.csv(SRC, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
w <- w[, c("序号", "著作名称", "存佚", "卷数", "写作时间", "著作原因", "法界归属")]
w <- w[order(w$序号), ]
cat("著作条数", nrow(w), "| 现存", sum(w$存佚 == "现存"), "| 亡佚", sum(w$存佚 == "亡佚"), "\n")
print(table(w$法界归属))

write.csv(w, file.path(OUT, "tbl-4-9-works.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("已写出 tbl-4-9-works.csv\n")
