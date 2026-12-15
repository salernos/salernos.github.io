source("scripts/records.R")
tryCatch({
  store<-cv_read_store()
  result<-cv_validate_store(store)
  if("--details" %in% commandArgs(TRUE)) {
    details<-cv_issue_details(store,result$metadata_issues)
    for(i in seq_along(details)) {
      entry<-details[[i]]
      cat("\n",i,". ",entry$id %or% "Catalog issue"," — ",entry$title %or% "","\n",entry$file %or% "","\n",entry$issue,"\n",sep="")
    }
  }
  invisible(cv_downloads())
},error=function(e){message(conditionMessage(e));quit(status=1L)})
