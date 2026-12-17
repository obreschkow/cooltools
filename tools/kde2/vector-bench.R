# Run from repository root. Supply libraries for 7179c4d and ceb0aea and a new CSV path.
args <- commandArgs(TRUE)
reverse <- identical(args[4],"reverse")
stopifnot(length(args) %in% 3:4,!file.exists(args[3]))
# Reuse the frozen workload generator and memory probes, with the mask optional.
code <- readLines("tools/kde2/run.R")
stopifnot(sum(grepl("a$vmask <-",code,fixed=TRUE))==1)
code <- sub("a$vmask <-","if (Sys.getenv('KDE_MASK')=='yes') a$vmask <-",code,fixed=TRUE)
worker <- tempfile(fileext=".R")
writeLines(code,worker)
rows <- if(reverse) 26:30 else c(25:30,45:48)
for (j in rows) for(mask in c("no","yes")) {
  for(k in if(xor(j%%2==0,reverse)) 1:2 else 2:1) {
    Sys.setenv(KDE_LIB=args[k],KDE_MASK=mask)
    f <- tempfile()
    stopifnot(system2(file.path(R.home("bin"),"Rscript"),
      c("--vanilla",shQuote(worker),"worker",j,shQuote(f)))==0)
    row <- data.frame(build=c("7179c4d","ceb0aea")[k],mask=mask,readRDS(f))
    fresh <- !file.exists(args[3])
    write.table(row,args[3],sep=",",row.names=FALSE,col.names=fresh,append=!fresh)
    cat(j,mask,k,row$median_ms,"\n")
  }
}
