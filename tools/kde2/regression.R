stopifnot(args[1] %in% c("test","record"))
fixture <- file.path(root,"reference.rds")
record <- args[1]=="record"
if (record && file.exists(fixture)) stop("Reference exists")
ref <- if (!record) readRDS(fixture)
results <- list()
check <- function(name,value) {
  force(value)
  if (!record && !identical(value,ref[[name]],num.eq=FALSE,single.NA=FALSE))
    stop(name,": ",paste(head(all.equal(ref[[name]],value,tolerance=0)),collapse=" "))
  results[[name]] <<- value
}
check("interface",formals(kde2))
set.seed(922)
x <- rbind(matrix(runif(240),120),c(.25,.25),c(.25,.25),c(-.03,.4),
           c(1.02,.2),c(.1,1),c(0,0),c(2,2))
N <- nrow(x)
w <- rep_len(c(0,.25,1,3,12),N)
v <- x-.25
mask <- x[,1]>.3
base <- list(x=x,n=16,xlim=0:1,ylim=c(0,.75),nthreads=1L)
for (a in alg) {
  b <- base
  b$algorithm <- a
  if (a=="manual") b$sigma <- rep_len(c(0,.02,.06,.2),N)
  for (weighted in c(FALSE,TRUE)) for (kind in c("density","scalar","vector","scalarmasked","transportmasked")) {
    p <- b
    if (weighted) p$w <- w
    if (kind!="density") p$v <- if (startsWith(kind,"scalar")) v[,1] else v
    if (endsWith(kind,"masked")) {
      p$vmask <- mask
      p$reflect <- c("left","right","top","bottom")
      p$probability <- TRUE
    }
    z <- do.call(kde2,p)
    stopifnot(all(dim(z$field)==c(16,12)),all(is.finite(z$field)))
    if (kind!="density") stopifnot(!is.null(z[[switch(kind,vector="transport",kind)]]))
    if (isTRUE(p$probability)) stopifnot(abs(sum(z$field)*z$dpixel^2-1)<1e-12)
    check(paste(a,weighted,kind),z)
  }
  for (method in c("direct","fft")) {
    p <- b
    p$n <- NULL
    p$dx <- .07
    p$method <- method
    p$algorithm <- match(a,alg)-1
    p$w <- 2
    p$v <- v
    p$vmask <- rep(method=="fft",N)
    p$neff <- 4
    p$sigma.min <- .01
    p$sigma.max <- .06
    p$sub <- 1L
    check(paste(a,method),do.call(kde2,p))
  }
  check(paste(a,"outside"),kde2(x+10,n=10,xlim=0:1,ylim=0:1,algorithm=a,
                                 sigma=.05,v=v,vmask=mask,nthreads=1))
}
check("single",kde2(matrix(c(1,2),1),algorithm=0,n=8))
check("integer",kde2(matrix(1:20,10),algorithm=0,n=8,w=1:10))
check("default algorithm",kde2(x,n=24,nthreads=1L))
check("zero weights",kde2(x,w=0,algorithm=0,n=12))
check("parallel",kde2(x,n=32,nthreads=2L,algorithm="local",v=v))
bad <- list(list(w=-1),list(w=1:3),list(v=1:3),list(vmask=mask),
            list(v=v,vmask=rep(NA,N)),list(nthreads=-1),list(dx=.1),
            list(algorithm=6),list(algorithm="manual"),list(algorithm=5,sigma=-1),
            list(neff=0),list(n=0),list(sub=0),list(xlim=1:0),list(method="bad"))
for (j in seq_along(bad)) {
  err <- tryCatch(do.call(kde2,modifyList(base,bad[[j]])),error=conditionMessage)
  stopifnot(is.character(err))
  check(paste("error",j),err)
}
if (record) saveRDS(results,fixture,compress="xz") else stopifnot(identical(names(results),names(ref)))
cat(length(results),"checks passed\n")

# Cross the one-million-row transport chunk boundary. Only the last
# particle is masked in. Unit area cells make mass and flux exact.
m <- 1000001L
last <- seq_len(m)==m
z <- kde2(matrix(.5,m,2),w=1+last,n=2,xlim=c(0,2),ylim=c(0,2),algorithm=0,
          v=cbind(rep(1,m),rep(-2,m)),vmask=last,nthreads=1L)
stopifnot(sum(z$field)==m+1,sum(z$transportmasked$rho)==2,
          sum(z$transportmasked$J[,,2])== -4)
cat("Chunk boundary passed\n")
