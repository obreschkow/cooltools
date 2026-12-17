args <- commandArgs(TRUE)
root <- "tools/kde2"
.libPaths(c(Sys.getenv("KDE_LIB"), .libPaths()))
library(cooltools, lib.loc=Sys.getenv("KDE_LIB"))
alg <- c("histogram","gaussian","local","regional","knn","manual")
cases <- expand.grid(algorithm=alg, scenario=c("small","dense","sparse","scalar","vector","large"),
                     stringsAsFactors=FALSE)
i <- match(cases$scenario, unique(cases$scenario))
cases$N <- c(10000,100000,100000,100000,100000,1000001)[i]
cases$n <- c(64,256,512,256,256,512)[i]
cases$distribution <- c("uniform","uniform","clusters","clusters","uniform","uniform")[i]
cases$weighted <- i %in% c(3,4,5,6)
cases$threads <- 1L
source("tools/kde2/mandatory.R")
cases <- rbind(cases, mandatory)
i <- match(cases$scenario, unique(cases$scenario))

measure <- function(j) {
  dyn.load(Sys.getenv("KDE_RSS"))
  s <- cases[j,]
  set.seed(718 + i[j])
  N <- s$N
  x <- matrix(runif(2*N),N)
  if (s$distribution=="clusters")
    x <- matrix(rnorm(2*N, sample(c(.2,.5,.8),2*N,TRUE),.035),N)
  a <- list(x=x,n=s$n,xlim=0:1,ylim=0:1,nthreads=s$threads,algorithm=s$algorithm)
  if (s$weighted) a$w <- runif(N,.1,2)
  if (s$algorithm=="manual") a$sigma <- runif(N,.5,4)/s$n
  if (s$scenario %in% c("scalar","scalar10m")) a$v <- sin(x[,1]*10)
  if (s$scenario %in% c("vector","vector10m")) {
    a$v <- x-.5
    a$vmask <- x[,1]>.4
  }
  run <- function() invisible(do.call(kde2,a))
  run()
  times <- peaks <- numeric(5)
  for (k in seq_along(times)) {
    gc.info <- gc(reset=TRUE)
    start <- as.numeric(Sys.time())
    run()
    times[k] <- (as.numeric(Sys.time())-start)*1000
    peaks[k] <- sum(gc()[,match("max used",colnames(gc.info))+1])
  }
  data.frame(s, median_ms=median(times), R_peak_MiB=max(peaks),
             RSS_MiB=.Call("peak_rss"), t(times))
}

if (args[1]=="worker") {
  saveRDS(measure(as.integer(args[2])),args[3])
} else if (args[1]=="bench") {
  path <- args[2]
  if (is.na(path) || file.exists(path)) stop("Supply a new CSV path")
  rows <- if (length(args)>2) which(cases$scenario %in% c(args[-(1:2)], mandatory$scenario)) else seq_len(nrow(cases))
  stopifnot(length(rows)>0)
  for (j in rows) {
    f <- tempfile()
    status <- system2(file.path(R.home("bin"),"Rscript"),
                      c("--vanilla","tools/kde2/run.R","worker",j,shQuote(f)))
    if (status!=0) stop("Failed case ",j)
    row <- readRDS(f)
    write.table(row,path,sep=",",row.names=FALSE,col.names=j==rows[1],append=j!=rows[1])
    cat(j,row$algorithm,row$scenario,row$median_ms,"ms\n")
  }
} else source("tools/kde2/regression.R")
