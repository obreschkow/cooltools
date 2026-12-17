# From the package root, pass the last accepted cycle number on the command line.
root <- "tools/kde2/"
read <- function(id,header=TRUE) read.csv(paste0(root,"results/",id,".csv"),header=header)
last <- commandArgs(TRUE)[1]
x <- read(last)
start <- read(15)
base <- read.csv(paste0(root,"baseline.csv"))
stopifnot(nrow(x)==48,identical(x[1:7],start[1:7]),identical(x[1:7],base[1:7]))
cat("# Density trials 16–30\n\n")
cat("From aa96791 through accepted trial",last,"on kde2-optimisation. See DENSITY-LOG.md for trial decisions.\n\n")
cat("Times are median milliseconds. Memory columns show MiB saved in peak R heap and process RSS. Negative savings mean higher measured peaks. Treat differences below 1% as negligible. RSS includes process startup and native allocations and varies between fresh sessions.\n\n")
cat("|Algorithm|Scenario|Start|End|Speedup|R saved|RSS saved|vs 7179c4d|R saved vs original|RSS saved vs original|\n|---|---|---:|---:|---:|---:|---:|---:|---:|---:|\n")
for(i in seq_len(48)) {
  a <- start[i,]; z <- x[i,]; b <- base[i,]
  cat(sprintf("|%s|%s|%.3f|%.3f|%.2fx|%.1f|%.1f|%.2fx|%.1f|%.1f|\n",
    z$algorithm,z$scenario,a$median_ms,z$median_ms,a$median_ms/z$median_ms,
    a$R_peak_MiB-z$R_peak_MiB,a$RSS_MiB-z$RSS_MiB,b$median_ms/z$median_ms,
    b$R_peak_MiB-z$R_peak_MiB,b$RSS_MiB-z$RSS_MiB))
}
cat("\n## Supplemental density comparisons with aa96791\n\n")
cat("Five samples at 10M and three at 100M. The 100M generator avoids exact grid edges. All paired output hashes must match.\n\n")
cat("|Algorithm|N|Grid|Threads|Start|End|Speedup|R saved|RSS saved|\n|---|---:|---:|---:|---:|---:|---:|---:|---:|\n")
old <- rbind(read("grids15",FALSE),read("largegrid15",FALSE))
new <- read("gridsFinal30",FALSE)
stopifnot(nrow(new)==24)
row <- function(id,N,n,t,a,z) {
  cat(sprintf("|%s|%s|%d|%d|%.1f|%.1f|%.2fx|%.1f|%.1f|\n",
    x$algorithm[id+1],N,n,t,a[1],z[1],a[1]/z[1],a[2]-z[2],a[3]-z[3]))
}
for(i in seq_len(nrow(new))) {
  z <- new[i,]
  a <- old[old$V1==z$V1 & old$V2==z$V2 & old$V3==z$V3,]
  stopifnot(nrow(a)==1,a$V4==z$V4,a$V5==z$V5)
  row(z$V1,"10M",z$V2,z$V3,unlist(a[6:8]),unlist(z[6:8]))
}
for(i in 0:3) {
  a <- read(paste0("scale15-",i))
  z <- read(paste0("scaleFinal30-",i))
  stopifnot(a$md5==z$md5,z$md5==read(paste0("scale5new-",i))$md5)
  row(i,"100M",512,1,unlist(a[2:4])*c(1000,1,1),unlist(z[2:4])*c(1000,1,1))
}
