# Reproducible wage prediction analysis. All paths are relative to project root.
# The supplied train/test split and five folds are preserved.
project_packages <- c("data.table", "glmnet", "rpart", "ranger", "gbm", "ggplot2", "knitr", "rmarkdown", "digest")
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
missing_packages <- project_packages[!vapply(project_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("Run source('setup.R') first. Missing: ", paste(missing_packages, collapse = ", "))

predictors <- c("age", "sex", "race", "education", "weekly_hours", "occupation", "industry", "state", "month")
category_vars <- setdiff(predictors, c("age", "weekly_hours"))
model_names <- c("OLS", "Lasso", "Ridge", "Regression tree", "Random forest", "Boosting")
log_step <- function(...) {cat(format(Sys.time(), "%H:%M:%S"), paste(..., collapse = " "), "\n"); flush.console()}

# Codebook-defined occupation groups, not numeric predictors or estimated cutoffs.
occ_groups <- data.frame(
  lower = c(10,500,1005,1305,1600,2001,2100,2205,2600,3000,3601,3700,4000,4200,4330,4700,5000,6005,6200,7000,7700,9005),
  upper = c(440,960,1240,1560,1980,2060,2180,2555,2920,3550,3655,3960,4160,4255,4655,4965,5940,6130,6950,7640,8990,9760),
  label = c("Management", "Business and financial operations", "Computer and mathematical", "Architecture and engineering", "Life physical and social science", "Community and social service", "Legal", "Education and library", "Arts entertainment sports and media", "Healthcare practitioners and technical", "Healthcare support", "Protective service", "Food preparation and serving", "Building and grounds maintenance", "Personal care and service", "Sales", "Office and administrative support", "Farming fishing and forestry", "Construction and extraction", "Installation maintenance and repair", "Production", "Transportation and material moving"))
# Nineteen analyst-defined sectors following Census headings. Finance/insurance
# and real estate/rental/leasing are combined; management of companies is separate.
ind_groups <- data.frame(
  lower = c(170,370,570,770,1070,4070,4670,6070,6470,6870,7270,7570,7580,7860,7970,8561,8660,8770,9370),
  upper = c(290,490,690,770,3990,4590,5790,6390,6780,7190,7490,7570,7790,7890,8470,8590,8690,9290,9590),
  label = c("Agriculture forestry fishing and hunting", "Mining and extraction", "Utilities", "Construction", "Manufacturing", "Wholesale trade", "Retail trade", "Transportation and warehousing", "Information", "Finance insurance real estate and rental", "Professional scientific and technical services", "Management of companies", "Administrative support and waste services", "Educational services", "Healthcare and social assistance", "Arts entertainment and recreation", "Accommodation and food services", "Other services", "Public administration"))
map_ranges <- function(x, tab) {
  out <- rep(NA_character_, length(x))
  for (j in seq_len(nrow(tab))) out[x >= tab$lower[j] & x <= tab$upper[j]] <- tab$label[j]
  if (anyNA(out)) stop("Unmapped codes: ", paste(sort(unique(x[is.na(out)])), collapse = ", "))
  factor(out, levels = tab$label)
}

prepare_data <- function() {
  raw <- as.data.frame(data.table::fread("data/cps2024_hourly_wage_clean.csv", colClasses = c(record_id="character", CPSID="character", CPSIDP="character", CPSIDV="character", group_id="character")))
  d <- raw[raw$in_main_sample, ]
  stopifnot(nrow(raw)==64613L, nrow(d)==46217L, sum(d$split=="train")==36973L, sum(d$split=="test")==9244L,
            !anyDuplicated(d$record_id), !anyNA(d[, predictors]), all(d$hourly_wage>0), all(d$EARNWT>0),
            all(d$YEAR==2024), all(d$PAIDHOUR==2), all(d$age>=16 & d$age<=64),
            all(d$weekly_hours>=0 & d$weekly_hours<=99), all(d$hourly_wage==d$HOURWAGE2),
            all(d$ASECFLAG!=1 | is.na(d$ASECFLAG)))
  # Check every supplied person/group ID, not a floating-point representation.
  for (v in c("group_id", "CPSIDP", "CPSIDV")) {
    split_count <- tapply(d$split, d[[v]], function(x) length(unique(x)))
    stopifnot(all(split_count==1L))
    tr <- d[d$split=="train", ]
    stopifnot(all(tapply(tr$cv_fold, tr[[v]], function(x) length(unique(x)))==1L))
  }
  d$log_wage <- log(d$hourly_wage)
  d$sex <- factor(d$sex, levels=c(1,2), labels=c("Male","Female"))
  # Five mutually exclusive groups. Multiracial responses stay in Other/multiracial.
  race <- ifelse(d$race==100,"White",ifelse(d$race==200,"Black",ifelse(d$race==300,"American Indian or Alaska Native",ifelse(d$race %in% c(650,651,652),"Asian or Pacific Islander","Other or multiracial"))))
  d$race <- factor(race,levels=c("White","Black","American Indian or Alaska Native","Asian or Pacific Islander","Other or multiracial"))
  educ <- ifelse(d$education<73,"Less than high school",ifelse(d$education==73,"High school",ifelse(d$education==81,"Some college",ifelse(d$education %in% c(91,92),"Associate degree",ifelse(d$education==111,"Bachelor degree","Graduate degree")))))
  stopifnot(all(d$education %in% c(2,10,20,30,40,50,60,71,73,81,91,92,111,123,124,125)))
  d$education <- factor(educ,levels=c("Less than high school","High school","Some college","Associate degree","Bachelor degree","Graduate degree"))
  d$occupation <- map_ranges(d$occupation,occ_groups)
  d$industry <- map_ranges(d$industry,ind_groups)
  codes <- read.csv("data/category_codes.csv", colClasses="character")
  states <- codes[codes$variable=="STATEFIP" & as.integer(codes$code)>=1 & as.integer(codes$code)<=56, ]
  states <- states[order(as.integer(states$code)), ]
  d$state <- factor(d$state, levels=as.integer(states$code), labels=states$label)
  d$month <- factor(d$month, levels=1:12, labels=month.abb)
  stopifnot(!anyNA(d[,predictors]), nlevels(d$state)==51L)
  list(raw=raw,d=d)
}

# Fixed codebook levels imply a deterministic design; no outcome or test-fitted
# transformation. glmnet estimates centering/scaling inside each training fold.
design <- function(d) {
  x <- model.matrix(reformulate(predictors), d)[,-1,drop=FALSE]
  storage.mode(x) <- "double"
  x
}
fit_ols <- function(x,y) {
  z <- cbind(`(Intercept)`=1,x)
  keep <- c(TRUE, apply(x,2,function(v) length(unique(v))>1L))
  fit <- lm.fit(z[,keep,drop=FALSE],y)
  b <- rep(0,ncol(z)); b[keep] <- replace(fit$coefficients,is.na(fit$coefficients),0)
  list(coefficients=b)
}
ols_predict <- function(fit,x) as.numeric(cbind(1,x) %*% fit$coefficients)
pooled_mse <- function(p,y) colMeans((p-y)^2)
best_index <- function(p,y) which.min(pooled_mse(p,y))
score_rows <- function(model,parameters,p,y) data.frame(model=model,parameters=parameters,cv_mse=pooled_mse(p,y),stringsAsFactors=FALSE)

tune_linear <- function(tr) {
  log_step("Cross-validating OLS, lasso and ridge")
  n <- nrow(tr); y <- tr$log_wage; lam <- 10^seq(1,-5,length.out=80)
  pp <- list(OLS=matrix(NA_real_,n,1),Lasso=matrix(NA_real_,n,length(lam)),Ridge=matrix(NA_real_,n,length(lam)))
  for (k in 1:5) {
    a <- tr$cv_fold!=k; b <- !a; xa<-design(tr[a,]); xb<-design(tr[b,])
    pp$OLS[b,1]<-ols_predict(fit_ols(xa,y[a]),xb)
    for (nm in c("Lasso","Ridge")) {
      fit <- glmnet::glmnet(xa,y[a],alpha=if(nm=="Lasso")1 else 0,lambda=lam,standardize=TRUE)
      pp[[nm]][b,] <- predict(fit,newx=xb,s=lam)
    }
    log_step("Linear fold",k,"of 5 complete")
  }
  selected<-lapply(pp,best_index,y=y)
  params<-list(OLS=list(),Lasso=list(lambda=lam[selected$Lasso]),Ridge=list(lambda=lam[selected$Ridge]))
  scores<-rbind(score_rows("OLS","No tuning",pp$OLS,y),score_rows("Lasso",sprintf("lambda=%.7g",lam),pp$Lasso,y),score_rows("Ridge",sprintf("lambda=%.7g",lam),pp$Ridge,y))
  list(params=params,oof=lapply(names(pp),function(nm) pp[[nm]][,selected[[nm]]]),scores=scores,names=names(pp))
}

tune_tree <- function(tr) {
  log_step("Cross-validating regression tree")
  cps<-c(0,.0001,.0003,.001,.003,.01,.03); pp<-matrix(NA_real_,nrow(tr),length(cps))
  f<-reformulate(predictors,response="log_wage")
  for(k in 1:5) {
    a<-tr$cv_fold!=k
    fit<-rpart::rpart(f,data=tr[a,],method="anova",control=rpart::rpart.control(cp=0,xval=0,minbucket=20,minsplit=40,maxdepth=20))
    for(j in seq_along(cps)) pp[!a,j]<-predict(rpart::prune(fit,cp=cps[j]),newdata=tr[!a,])
    log_step("Tree fold",k,"of 5 complete")
  }
  j<-best_index(pp,tr$log_wage)
  list(params=list(cp=cps[j]),oof=pp[,j],scores=score_rows("Regression tree",paste0("cp=",cps),pp,tr$log_wage))
}

tune_forest <- function(tr) {
  grid<-expand.grid(mtry=c(3,5,9),min_node_size=c(10,40)); pp<-matrix(NA_real_,nrow(tr),nrow(grid))
  for(j in seq_len(nrow(grid))) for(k in 1:5) {
    a<-tr$cv_fold!=k
    fit<-ranger::ranger(x=tr[a,predictors],y=tr$log_wage[a],num.trees=400,mtry=grid$mtry[j],min.node.size=grid$min_node_size[j],respect.unordered.factors="order",num.threads=2,seed=20261203+k,oob.error=FALSE)
    pp[!a,j]<-predict(fit,data=tr[!a,predictors],num.threads=2)$predictions
    log_step("Forest configuration",j,"of",nrow(grid),"fold",k,"of 5 complete")
  }
  j<-best_index(pp,tr$log_wage)
  list(params=as.list(grid[j,]),oof=pp[,j],scores=score_rows("Random forest",sprintf("mtry=%d; min.node.size=%d; trees=400",grid$mtry,grid$min_node_size),pp,tr$log_wage))
}

tune_boosting <- function(tr) {
  depths<-c(1,2,3,5); trees<-c(100,300,600,1000,1500)
  grid<-expand.grid(n_trees=trees,depth=depths); pp<-matrix(NA_real_,nrow(tr),nrow(grid))
  f<-reformulate(predictors,response="log_wage")
  for(dep in depths) for(k in 1:5) {
    a<-tr$cv_fold!=k; set.seed(20261203+k)
    fit<-gbm::gbm(f,data=tr[a,c("log_wage",predictors)],distribution="gaussian",n.trees=max(trees),interaction.depth=dep,shrinkage=.05,n.minobsinnode=20,bag.fraction=.5,train.fraction=1,cv.folds=0,keep.data=FALSE,verbose=FALSE)
    js<-which(grid$depth==dep)
    pp[!a,js]<-predict(fit,newdata=tr[!a,predictors],n.trees=trees)
    log_step("Boosting depth",dep,"fold",k,"of 5 complete")
  }
  j<-best_index(pp,tr$log_wage)
  list(params=as.list(grid[j,]),oof=pp[,j],scores=score_rows("Boosting",sprintf("depth=%d; trees=%d; shrinkage=0.05",grid$depth,grid$n_trees),pp,tr$log_wage))
}

fit_final <- function(nm,tr,par) {
  if(nm=="OLS") return(fit_ols(design(tr),tr$log_wage))
  if(nm %in% c("Lasso","Ridge")) return(glmnet::glmnet(design(tr),tr$log_wage,alpha=if(nm=="Lasso")1 else 0,lambda=10^seq(1,-5,length.out=80),standardize=TRUE))
  if(nm=="Regression tree") {
    ft<-rpart::rpart(reformulate(predictors,response="log_wage"),tr,method="anova",control=rpart::rpart.control(cp=0,xval=0,minbucket=20,minsplit=40,maxdepth=20))
    return(rpart::prune(ft,cp=par$cp))
  }
  if(nm=="Random forest") return(ranger::ranger(x=tr[,predictors],y=tr$log_wage,num.trees=400,mtry=par$mtry,min.node.size=par$min_node_size,respect.unordered.factors="order",num.threads=2,seed=20261203,oob.error=FALSE))
  set.seed(20261203)
  gbm::gbm(reformulate(predictors,response="log_wage"),data=tr[,c("log_wage",predictors)],distribution="gaussian",n.trees=par$n_trees,interaction.depth=par$depth,shrinkage=.05,n.minobsinnode=20,bag.fraction=.5,train.fraction=1,cv.folds=0,keep.data=FALSE,verbose=FALSE)
}
predict_model <- function(nm,fit,new,par) {
  if(nm=="OLS") return(ols_predict(fit,design(new)))
  if(nm %in% c("Lasso","Ridge")) return(as.numeric(predict(fit,newx=design(new),s=par$lambda)))
  if(nm=="Regression tree") return(as.numeric(predict(fit,newdata=new)))
  if(nm=="Random forest") return(predict(fit,data=new[,predictors],num.threads=2)$predictions)
  as.numeric(predict(fit,newdata=new[,predictors],n.trees=par$n_trees))
}

wquantile <- function(x,w,p=.5) {o<-order(x); x[o][which(cumsum(w[o])>=p*sum(w))[1]]}
wstats <- function(x,w) {m<-weighted.mean(x,w); c(Mean=m,SD=sqrt(weighted.mean((x-m)^2,w)),Median=wquantile(x,w),Min=min(x),Max=max(x))}
metric <- function(y,p,w=rep(1,length(y))) c(MSE=weighted.mean((y-p)^2,w),RMSE=sqrt(weighted.mean((y-p)^2,w)),MAE=weighted.mean(abs(y-p),w),R2=1-sum(w*(y-p)^2)/sum(w*(y-weighted.mean(y,w))^2))

run_analysis <- function(force=FALSE) {
  dir.create("results",showWarnings=FALSE); dir.create("figures",showWarnings=FALSE)
  signature<-digest::digest(list(files=tools::md5sum(c("R/analysis.R","data/cps2024_hourly_wage_clean.csv","data/category_codes.csv")),versions=vapply(project_packages,function(p)as.character(utils::packageVersion(p)),character(1))))
  cache_path<-"results/analysis_results.rds"
  if(!force && file.exists(cache_path)) {old<-readRDS(cache_path); if(identical(old$signature,signature)) {log_step("Loading verified results for unchanged code, inputs and package versions"); return(old)}}
  dat<-prepare_data(); d<-dat$d; raw<-dat$raw; tr<-d[d$split=="train",]; te<-d[d$split=="test",]
  stopifnot(ncol(design(tr))==112L,all(table(tr$cv_fold)==c(7395,7395,7395,7394,7394)))
  checkpoint<-function(nm,fun) {
    path<-paste0("results/cv_",nm,".rds")
    if(!force && file.exists(path)) {r<-readRDS(path); if(identical(r$signature,signature)) return(r$value)}
    value<-fun(tr); saveRDS(list(signature=signature,value=value),path); value
  }
  lin<-checkpoint("linear",tune_linear)
  tree<-checkpoint("tree",tune_tree)
  rf<-checkpoint("forest",tune_forest)
  boost<-checkpoint("boosting",tune_boosting)
  parameters<-c(lin$params,list(`Regression tree`=tree$params,`Random forest`=rf$params,Boosting=boost$params))
  oof<-setNames(c(lin$oof,list(tree$oof,rf$oof,boost$oof)),model_names)
  cv_scores<-rbind(lin$scores,tree$scores,rf$scores,boost$scores)
  cv_mse<-vapply(oof,function(p)mean((tr$log_wage-p)^2),numeric(1))
  cv_winner<-names(which.min(cv_mse))
  # Written before test predictions are computed. No test-driven tuning follows.
  write.csv(data.frame(model=model_names,cv_mse=cv_mse,selected_by_cv=model_names==cv_winner),"results/training_selection.csv",row.names=FALSE)
  log_step("Model selected using training CV:",cv_winner,"; now evaluating the fixed test set")
  pred<-matrix(NA_real_,nrow(te),6,dimnames=list(NULL,model_names)); train_mse<-numeric(6)
  for(nm in model_names) {
    log_step("Fitting final",nm)
    fit<-fit_final(nm,tr,parameters[[nm]])
    pred[,nm]<-predict_model(nm,fit,te,parameters[[nm]])
    train_mse[match(nm,model_names)]<-mean((tr$log_wage-predict_model(nm,fit,tr,parameters[[nm]]))^2)
    if(nm==cv_winner) best_fit<-fit
  }
  stopifnot(all(is.finite(pred)),all(vapply(oof,function(p)all(is.finite(p)),logical(1))))
  unweighted<-t(apply(pred,2,function(p)metric(te$log_wage,p)))
  weighted<-t(apply(pred,2,function(p)metric(te$log_wage,p,te$EARNWT)))
  comparison<-data.frame(Model=model_names,Train_MSE=train_mse,CV_MSE=as.numeric(cv_mse),Test_MSE=unweighted[,"MSE"],Test_RMSE=unweighted[,"RMSE"],Test_MAE=unweighted[,"MAE"],Test_R2=unweighted[,"R2"],Weighted_test_MSE=weighted[,"MSE"],row.names=NULL)
  comparison$Improvement_vs_OLS_pct<-100*(1-comparison$Test_MSE/comparison$Test_MSE[1])
  baseline<-metric(te$log_wage,rep(mean(tr$log_wage),nrow(te)))
  log_step("Computing grouped permutation importance for CV-selected model")
  importance<-do.call(rbind,lapply(seq_along(predictors),function(j) {
    v<-predictors[j]; vals<-numeric(5)
    for(b in 1:5) {set.seed(5000+100*j+b); z<-te; z[[v]]<-z[[v]][sample.int(nrow(z))]; vals[b]<-mean((z$log_wage-predict_model(cv_winner,best_fit,z,parameters[[cv_winner]]))^2)-mean((te$log_wage-pred[,cv_winner])^2)}
    log_step("Importance:",v)
    data.frame(Variable=v,Increase_MSE=mean(vals),Permutation_SD=sd(vals))
  }))
  importance<-importance[order(-importance$Increase_MSE),]
  # Paired household-cluster bootstrap: conditions on fitted models and split;
  # does not estimate uncertainty from refitting or the full CPS survey design.
  hh<-paste(te$YEAR,te$MONTH,te$SERIAL,sep="-"); cl<-unique(hh); ci<-match(hh,cl)
  lossdiff<-(te$log_wage-pred[,cv_winner])^2-(te$log_wage-pred[,"OLS"])^2
  sums<-as.numeric(rowsum(lossdiff,ci,reorder=FALSE)); counts<-as.numeric(rowsum(rep(1,nrow(te)),ci,reorder=FALSE))
  set.seed(20261204)
  boots<-replicate(1000,{ii<-sample.int(length(cl),length(cl),replace=TRUE); sum(sums[ii])/sum(counts[ii])})
  difference_ci<-c(Difference=mean(lossdiff),Lower=unname(quantile(boots,.025)),Upper=unname(quantile(boots,.975)))
  summary_table<-as.data.frame(do.call(rbind,list("Hourly wage (USD)"=wstats(d$hourly_wage,d$EARNWT),"Log hourly wage"=wstats(d$log_wage,d$EARNWT),"Age (years)"=wstats(d$age,d$EARNWT),"Weekly hours"=wstats(d$weekly_hours,d$EARNWT))))
  audit<-data.frame(Check=c("Input rows","Main sample","Excluded: weekly hours NIU","Training rows","Test rows","Predictor columns: linear models","Unique main-sample person groups","Test households also represented in training"),Value=c(nrow(raw),nrow(d),sum(!raw$in_main_sample),nrow(tr),nrow(te),ncol(design(tr)),length(unique(d$group_id)),length(intersect(unique(paste(te$YEAR,te$MONTH,te$SERIAL)),unique(paste(tr$YEAR,tr$MONTH,tr$SERIAL))))))
  subgroup<-do.call(rbind,lapply(list(Sex=te$sex,Education=te$education),function(g)do.call(rbind,lapply(levels(g),function(l){ii<-g==l; data.frame(Group=l,N=sum(ii),OLS_MSE=mean((te$log_wage[ii]-pred[ii,"OLS"])^2),Selected_model_MSE=mean((te$log_wage[ii]-pred[ii,cv_winner])^2))}))))
  selected_prediction<-pred[,cv_winner]
  sens<-do.call(rbind,lapply(list("All test observations"=rep(TRUE,nrow(te)),"Observed hourly wage at least USD 1"=te$hourly_wage>=1,"No derived topcode flag"=te$wage_topcode_status=="not_flagged"),function(ii) data.frame(N=sum(ii),OLS_MSE=mean((te$log_wage[ii]-pred[ii,"OLS"])^2),Selected_model_MSE=mean((te$log_wage[ii]-selected_prediction[ii])^2))))
  result<-list(signature=signature,comparison=comparison,parameters=parameters,cv_scores=cv_scores,cv_winner=cv_winner,importance=importance,difference_ci=difference_ci,baseline=baseline,summary_table=summary_table,audit=audit,subgroup=subgroup,sensitivity=sens,train=tr,test=te,predictions=pred,oof=oof,female_share=weighted.mean(d$sex=="Female",d$EARNWT),data_md5=unname(tools::md5sum("data/cps2024_hourly_wage_clean.csv")),run_time=as.character(Sys.time()),lasso_nonzero=sum(as.numeric(coef(fit_final("Lasso",tr,parameters$Lasso),s=parameters$Lasso$lambda))[-1]!=0))
  write.csv(comparison,"results/model_comparison.csv",row.names=FALSE)
  write.csv(cv_scores,"results/cv_grid_results.csv",row.names=FALSE)
  write.csv(importance,"results/permutation_importance.csv",row.names=FALSE)
  write.csv(audit,"results/data_audit.csv",row.names=FALSE)
  write.csv(summary_table,"results/weighted_summary.csv",row.names=TRUE)
  write.csv(subgroup,"results/subgroup_errors.csv",row.names=FALSE)
  write.csv(sens,"results/sensitivity_checks.csv",row.names=TRUE)
  write.csv(data.frame(record_id=te$record_id,observed_log_wage=te$log_wage,pred),"results/test_predictions.csv",row.names=FALSE)
  write.csv(occ_groups,"data/occupation_groups.csv",row.names=FALSE)
  write.csv(ind_groups,"data/industry_groups.csv",row.names=FALSE)
  capture.output(sessionInfo(),file="results/sessionInfo.txt")
  saveRDS(result,cache_path)
  saveRDS(list(model=cv_winner,fit=best_fit,parameters=parameters[[cv_winner]],predictors=predictors),"results/selected_model.rds")
  log_step("Analysis complete. Results saved in results/.")
  result
}
