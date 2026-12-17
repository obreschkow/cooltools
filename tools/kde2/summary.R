# Render the primary run as measured, without selecting faster repeats.
args <- commandArgs(TRUE)
root <- "tools/kde2"
base <- read.csv(file.path(root,"baseline.csv"))
trial <- read.csv(file.path(root,"results",paste0(args[1],".csv")))
stopifnot(nrow(trial)==48,identical(base[1:7],trial[1:7]))
heap <- trial$R_peak_MiB/base$R_peak_MiB
rss <- trial$RSS_MiB/base$RSS_MiB
stopifnot(all(heap<=1.2),all(rss<=1.2))
cat("# Cumulative kde2 measurements\n\n")
cat("Cycle",args[1],"full sweep against the original 48 cases. Times are median milliseconds.\n",
    "Speedup is original divided by final. Positive memory savings mean a lower peak.\n",
    "Rows include noise and unchanged paths. Consult OPTIMISATION.md and the raw\n",
    "control and repeat CSVs before interpreting differences.\n\n",sep=" ")
cat("| Scenario | Algorithm | Original ms | Final ms | Speedup | R heap saved | RSS saved |\n")
cat("|---|---|---:|---:|---:|---:|---:|\n")
for (j in seq_len(nrow(trial))) {
  cat(sprintf("| %s | %s | %.2f | %.2f | %.2f× | %+.1f%% | %+.1f%% |\n",
              trial$scenario[j],trial$algorithm[j],base$median_ms[j],trial$median_ms[j],
              base$median_ms[j]/trial$median_ms[j],100*(1-heap[j]),100*(1-rss[j])))
}
