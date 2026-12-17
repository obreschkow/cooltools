root <- "tools/kde2"
read <- function(id) read.csv(file.path(root,"results",paste0(id,".csv")))
base <- read.csv(file.path(root,"baseline.csv"))
start <- read(5)
trial <- read(15)
confirm <- read("confirm15")
ref <- read("14b")
for(x in list(start,ref,trial,confirm)) stopifnot(nrow(x)==48,identical(base[1:7],x[1:7]))
s <- function(x) x$median_ms/trial$median_ms
saved <- function(x,key) 100*(1-trial[[key]]/x[[key]])
limits <- function(x) x$R_peak_MiB>base$R_peak_MiB*1.2 | x$RSS_MiB>base$RSS_MiB*1.2
cat("# Density optimisation results\n\n")
cat("The primary measurements come from results/15.csv. The separate repeat is confirm15.csv.\n",
    "Each time is the median of five warm calls in milliseconds. The speed and memory\n",
    "columns compare the primary run with 9104063. Positive memory savings mean a\n",
    "lower peak. The last column flags either run exceeding 120% of an original\n",
    "7179c4d peak. See comparison15.csv for original and cycle 14 comparisons.\n\n",sep="")
cat("| Scenario | Algorithm | Start ms | Final ms | Repeat ms | Speedup | Heap saved | RSS saved | Over cap |\n",
    "|---|---|---:|---:|---:|---:|---:|---:|---|\n",sep="")
flag <- ifelse(limits(trial),ifelse(limits(confirm),"Both","Primary"),ifelse(limits(confirm),"Repeat",""))
for(j in 1:48) cat(sprintf("| %s | %s | %.2f | %.2f | %.2f | %.2f× | %+.1f%% | %+.1f%% | %s |\n",
 trial$scenario[j],trial$algorithm[j],start$median_ms[j],trial$median_ms[j],confirm$median_ms[j],
 s(start)[j],saved(start,"R_peak_MiB")[j],saved(start,"RSS_MiB")[j],flag[j]))
cat("\n## 100 million particles\n\n")
cat("Weighted 512 × 512 density, one thread, median of three calls. The fixed-point\n",
    "sample excludes exact cell edges. All four serialized output digests match.\n\n",sep="")
cat("| Algorithm | Start s | Final s | Speedup | Heap MiB before → after | RSS MiB before → after |\n",
    "|---|---:|---:|---:|---:|---:|\n",sep="")
for(i in 0:3){
 x <- read(paste0("scale5new-",i))
 y <- read(paste0("scale15-",i))
 stopifnot(identical(x$md5,y$md5))
 cat(sprintf("| %s | %.3f | %.3f | %.2f× | %.0f → %.0f | %.0f → %.0f |\n",
 trial$algorithm[i+1],x$median_s,y$median_s,x$median_s/y$median_s,
 x$R_peak_MiB,y$R_peak_MiB,x$RSS_MiB,y$RSS_MiB))
}
