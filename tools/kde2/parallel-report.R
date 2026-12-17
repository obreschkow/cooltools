# Run from the package root with the final accepted trial number.
root <- "tools/kde2/results/"
read <- function(name, header=TRUE) read.csv(paste0(root,name,".csv"),header=header)
last <- commandArgs(TRUE)[1]
x <- read(last)
start <- read("30b")
base <- read.csv("tools/kde2/baseline.csv")
stopifnot(nrow(x)==48,identical(x[1:7],start[1:7]),identical(x[1:7],base[1:7]))
cat("# Parallel density trials 31–40\n\n")
cat("Start 7b46ddb, final accepted trial",paste0(last,"."),"Measurements use matched thread counts. Runtime columns are median milliseconds. Memory columns are MiB saved in peak R heap and process RSS. Negative savings indicate higher observed memory use.\n\n")
cat("## Weighted density, 512²\n\n")
cat("|Particles|Algorithm|Threads|Start|End|Speedup|R saved|RSS saved|\n|---|---|---:|---:|---:|---:|---:|---:|\n")
g <- read("gridFinalP",FALSE)
s <- read("scaleFinalP",FALSE)
stopifnot(nrow(g)==12,nrow(s)==6)
for (i in seq(1,12,2)) {
  a <- g[i,]; z <- g[i+1,]
  stopifnot(all(a[1:5]==z[1:5]))
  cat(sprintf("|10M|%s|%d|%.2f|%.2f|%.2fx|%.1f|%.1f|\n",
    x$algorithm[a$V1+1],a$V3,a$V6,z$V6,a$V6/z$V6,a$V7-z$V7,a$V8-z$V8))
}
for (i in seq(1,6,2)) {
  a <- s[i+1,]; z <- s[i,]
  stopifnot(a$V1==z$V1,a$V5==z$V5)
  cat(sprintf("|100M|%s|8|%.2f|%.2f|%.2fx|%.1f|%.1f|\n",
    x$algorithm[a$V1+1],1000*a$V2,1000*z$V2,a$V2/z$V2,a$V3-z$V3,a$V4-z$V4))
}
cat("\nFive samples for 10M and three for 100M. The latter generator avoids exact boundaries. See PARALLEL-LOG.md for repeats and thresholds.\n\n")
cat("## Standard single-thread suite\n\n")
cat("|Algorithm|Scenario|Start|End|Speedup|R saved|RSS saved|Speedup vs 7179c4d|R saved vs original|RSS saved vs original|\n|---|---|---:|---:|---:|---:|---:|---:|---:|---:|\n")
for (i in seq_len(48)) {
  a <- start[i,]; z <- x[i,]; b <- base[i,]
  cat(sprintf("|%s|%s|%.3f|%.3f|%.2fx|%.1f|%.1f|%.2fx|%.1f|%.1f|\n",
    z$algorithm,z$scenario,a$median_ms,z$median_ms,a$median_ms/z$median_ms,
    a$R_peak_MiB-z$R_peak_MiB,a$RSS_MiB-z$RSS_MiB,b$median_ms/z$median_ms,
    b$R_peak_MiB-z$R_peak_MiB,b$RSS_MiB-z$RSS_MiB))
}
