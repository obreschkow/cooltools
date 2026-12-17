# Order in vrepeat is candidate then starting build for each workload.
root <- "tools/kde2/results/"
id <- commandArgs(TRUE)[1]
read <- function(p) read.csv(paste0(root,p,".csv"),header=FALSE)
r <- read(paste0("vrepeat",id))
a <- r[seq(2,16,2),]
z <- r[seq(1,15,2),]
prior <- read(paste0("vfocus",id))
stopifnot(nrow(r)==16,all(a[1:3]==z[1:3]),all(z[1:3]==prior[1:3]))
report <- data.frame(algorithm=a$V1,masked=a$V2==1,old_ms=a$V4,new_ms=z$V4,
                     speedup=a$V4/z$V4,old_R_MiB=a$V5,new_R_MiB=z$V5,
                     heap_saved=a$V5-z$V5,old_RSS_MiB=a$V6,new_RSS_MiB=z$V6,
                     RSS_saved=a$V6-z$V6)
write.csv(report,paste0(root,"vector-results",id,".csv"),row.names=FALSE)
print(report,digits=4)
