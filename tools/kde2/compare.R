# Positive memory deltas require investigation even if runtime improves.
baseline <- read.csv("tools/kde2/baseline.csv")
candidate <- read.csv(commandArgs(TRUE)[1])
key <- function(x) paste(x$algorithm,x$scenario)
source("tools/kde2/mandatory.R")
for (x in list(baseline,candidate)) {
  required <- match(key(mandatory),key(x))
  if (anyNA(required))
    stop("Missing mandatory cases: ",paste(key(mandatory)[is.na(required)],collapse=", "))
  for (nm in names(mandatory))
    stopifnot(all(x[[nm]][required]==mandatory[[nm]]),nm %in% names(x))
}
idx <- match(key(candidate),key(baseline))
stopifnot(!anyNA(idx), !anyDuplicated(idx), length(idx)>0)
ref <- baseline[idx,]
for (nm in names(ref)[1:7]) stopifnot(all(ref[[nm]]==candidate[[nm]]))
for (x in list(ref,candidate)) {
  times <- as.matrix(x[paste0("X",1:5)])
  stopifnot(all(is.finite(times)), all(times>0),
            all(abs(apply(times,1,median)-x$median_ms)<1e-7),
            all(x$R_peak_MiB>0),all(x$RSS_MiB>0))
}
print(data.frame(candidate[1:2],speedup=ref$median_ms/candidate$median_ms,
                 delta_R_MiB=candidate$R_peak_MiB-ref$R_peak_MiB,
                 delta_RSS_MiB=candidate$RSS_MiB-ref$RSS_MiB),digits=4)
if (length(idx)!=nrow(baseline)) message("Partial comparison only")
