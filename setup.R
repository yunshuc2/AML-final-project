# Run once in the project directory. Installs missing packages locally.
dir.create(".Rlib",showWarnings=FALSE)
.libPaths(c(normalizePath(".Rlib"),.libPaths()))
packages<-c("data.table","glmnet","rpart","ranger","gbm","ggplot2","knitr","rmarkdown","digest")
needed<-packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(needed)) install.packages(needed,lib=".Rlib",repos="https://cloud.r-project.org")
cat("Required packages are available.\n")
