source("R/analysis.R")
args<-commandArgs(trailingOnly=TRUE)
results<-run_analysis(force="--force" %in% args)
print(results$comparison,digits=5,row.names=FALSE)
