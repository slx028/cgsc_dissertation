out <- 'D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗/_label_diag.txt'
cur <- read.csv('D:/cgsc_dissertation/_code chapter/ch07/7.3三层漏斗/M1_皇权_无向_邻接矩阵.csv', check.names=FALSE, row.names=1)
ref <- read.csv('D:/【三层漏斗】/M1_皇权_无向_邻接矩阵.csv', check.names=FALSE, row.names=1)
cr <- rownames(cur); rr <- rownames(ref)
lines <- c(paste('cur rownames typeof:', typeof(cr), ' ref typeof:', typeof(rr)),
           paste('cur length:', length(cr), ' ref length:', length(rr)),
           paste('identical:', identical(cr, rr)),
           paste('identical colnames:', identical(colnames(cur), colnames(ref))))
d <- which(cr != rr | is.na(cr) != is.na(rr))
lines <- c(lines, paste('diff count:', length(d)))
for(i in head(d, 30)) lines <- c(lines, sprintf('pos %d cur=[%s](na=%s) ref=[%s](na=%s) equal=%s', i, cr[i], is.na(cr[i]), rr[i], is.na(rr[i]), isTRUE(cr[i]==rr[i])))
writeLines(lines, out)
cat('DONE\n')
