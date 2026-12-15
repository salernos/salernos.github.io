# Quarto calls each phase separately; sourcing site.R only defines functions.
source("scripts/site.R")
tryCatch({
  args<-commandArgs(TRUE)
  if(length(args)!=1L||!args[[1]] %in% c("prepare","finalize"))
    stop("Usage: Rscript scripts/build-site.R prepare|finalize",call.=FALSE)
  site_build(args[[1]])
},error=function(e){message(conditionMessage(e));quit(status=1L)})
