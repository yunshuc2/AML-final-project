# Run from this project directory, or Knit wage_project.Rmd in RStudio.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
if(!requireNamespace("rmarkdown",quietly=TRUE)) stop("Run source('setup.R') first.")
if(!rmarkdown::pandoc_available()) {
  candidates<-c("/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64","/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64")
  candidate<-candidates[file.exists(file.path(candidates,"pandoc"))]
  if(length(candidate)) Sys.setenv(RSTUDIO_PANDOC=candidate[1])
}
rmarkdown::render("wage_project.Rmd",output_format="all",envir=new.env(parent=globalenv()))
