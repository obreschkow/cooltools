mandatory <- expand.grid(algorithm=c("histogram","gaussian","local","regional"),
                         scenario=c("density10m","scalar10m","vector10m"),
                         stringsAsFactors=FALSE)
mandatory$N <- 1e7
mandatory$n <- ifelse(mandatory$scenario=="vector10m",256,512)
mandatory$distribution <- "uniform"
mandatory$weighted <- TRUE
mandatory$threads <- 1L
