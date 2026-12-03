# Data 2 | Run OFFLINE, once, from the Data2_shiny directory.
# Rscript prepare_data2.R [input directory] [cache output path] [raw SAS directory]
# Input: teammate's 3 annual wide RDS files, 3yr RDS, lookup RDS files,
# optional eda_person.rds, and the three ALL/24RC SAS pairs for validation.
# Keep the original RDS inputs: water_review.R applies exclusions in memory.
# No row-level data or identifiers are written to the app cache.

library(dplyr)
library(tidyr)
library(purrr)
library(glmnet)
library(irlba)
library(haven)
args <- commandArgs(trailingOnly = TRUE)
in_dir <- if (length(args) >= 1) args[1] else "input"
out_file <- if (length(args) >= 2) args[2] else "data2_cache.rds"
raw_dir <- if (length(args) >= 3) args[3] else "."
source("water_review.R",encoding="UTF-8")
YEARS <- 2022:2024
K <- 10L
MAX_PC <- 50L
MIN_CELL <- 5L  # display suppression only, not a guarantee of anonymization
# The review flag is computed from raw-data checks below, never manually toggled.
rd <- function(f) {
  path <- file.path(in_dir, f)
  if (!file.exists(path)) stop("Missing input: ", path, call. = FALSE)
  readRDS(path)
}
need <- function(d, cols, label) {
  m <- setdiff(cols, names(d)); if (length(m)) stop(label, ": missing columns ", paste(m, collapse = ", "))
}
sex_label <- function(x) factor(x, levels = c(1,2), labels = c("남성", "여성"))
age_label <- function(x) cut(x, c(65,70,75,80,Inf), right=FALSE, labels=c("65–69", "70–74", "75–79", "80+"))
wm <- function(x,w) { ok <- is.finite(x) & is.finite(w) & w>0; if(any(ok)) weighted.mean(x[ok],w[ok]) else NA_real_ }

# 1. EDA: reported water cups * 200 + food water, excluding water-like records.
# Added cooking water is unavailable; this is a conservative intake estimate.
# Use the exact same sample restriction as EDA.R.
if (file.exists(file.path(in_dir,"eda_person.rds"))) {
  eda <- rd("eda_person.rds")
  need(eda,c("ID","year","sex","age","water","wt","food_water"),"eda_person.rds")
} else {
  base <- rd("knhanes_elderly_3yr.rds")
  need(base,c("ID","year","sex","age","water","wt"),"3yr RDS")
  fw <- map_dfr(YEARS, function(yr) {
    f <- file.path(raw_dir,sprintf("hn%02d_24rc.sas7bdat",yr %% 100))
    if (!file.exists(f)) stop("Need ", f, " or eda_person.rds from the team.")
    r <- haven::read_sas(f, encoding="CP949", col_select=c(ID,NF_WATER)) |> haven::zap_labels()
    r |> mutate(ID=as.character(ID)) |> group_by(ID) |>
      summarise(food_water=if(all(is.na(NF_WATER))) NA_real_ else sum(NF_WATER,na.rm=TRUE),.groups="drop") |>
      mutate(year=yr)
  })
  eda <- base |> mutate(ID=as.character(ID),year=as.integer(year)) |> inner_join(fw,by=c("ID","year"))
}
eda <- eda |> filter(year %in% YEARS,age>=65,sex %in% c(1,2),is.finite(water),water>=0,
                     !water %in% c(8888,9999),is.finite(food_water),food_water>=0)
water_data <- d2_review_water(eda,raw_dir,YEARS)
eda <- water_data$eda
eda <- eda |> mutate(ID=as.character(ID),year=as.integer(year),water=as.numeric(water),
                      sex_lab=sex_label(sex),age5=age_label(age),
                      age2=factor(if_else(age>=75,"75+","65–74"),levels=c("65–74","75+")),
                      total_ml=water*200+food_water,ai_ml=if_else(sex==1,2100,1800),low=total_ml<ai_ml) |>
  filter(year %in% YEARS,age>=65,!is.na(sex_lab),is.finite(water),water>=0,!water %in% c(8888,9999),
         is.finite(food_water),food_water>=0,is.finite(total_ml))
if (anyDuplicated(eda[c("ID","year")])) stop("EDA: duplicate person-year IDs")
if (!nrow(eda)) stop("EDA has no valid rows")
# Use only aggregate tables in the app; pool years by stacking observations.
eda_period <- bind_rows(eda |> mutate(period=as.character(year)),eda |> mutate(period="All"))
eda_stats <- eda_period |> group_by(period) |> summarise(n=n(),median_cup=median(water),
  median_total=median(total_ml),low_rate=wm(as.numeric(low),wt),high_cup=sum(water>=15),.groups="drop")
eda_age <- function(col) {
  eda_period |> mutate(age_band=as.character(.data[[col]])) |> group_by(period,sex_lab,age_band) |>
    summarise(n=n(),mean_total=wm(total_ml,wt),low_rate=wm(as.numeric(low),wt),.groups="drop") |>
    filter(n>=MIN_CELL)
}
# Histograms: fixed bins, aggregate only; suppress small cells rather than expose records.
hist_water <- eda_period |> mutate(bin=floor(water+0.5)) |> count(period,bin,name="n") |> filter(n>=MIN_CELL)
hist_total <- eda_period |> mutate(bin=floor(total_ml/200)*200+100) |>
  count(period,sex_lab,bin,name="n") |> filter(n>=MIN_CELL)
trend <- eda |> group_by(year,sex_lab) |> summarise(n=n(),low_rate=wm(as.numeric(low),wt),.groups="drop") |> filter(n>=MIN_CELL)

# 2. Shared lookup tables. Retain code if a Korean name is missing.
food <- rd("food_lookup.rds"); dish <- rd("dish_lookup.rds")
need(food,c("fcode","fname","fgrp"),"food lookup"); need(dish,c("dcode","dname"),"dish lookup")
lookup <- bind_rows(food |> transmute(var=paste0("f_",fcode),name=paste0("[재료] ",fname),fgrp=as.character(fgrp)),
                    dish |> transmute(var=paste0("d_",dcode),name=paste0("[음식] ",dname),fgrp=NA_character_)) |>
  distinct(var,.keep_all=TRUE)
grp_names <- c(g_01="곡류",g_02="감자·전분류",g_03="당류",g_04="두류",g_05="종실류",g_06="채소류",g_07="버섯류",g_08="과일류",g_09="해조류",g_11="양념류",g_12="유지류(식물)",g_13="기타(식물)",g_15="육류",g_16="난류",g_17="어패류",g_18="우유류",g_19="유지류(동물)",g_20="기타(동물)",g_21="음료류",g_22="주류")
add_names <- function(d) d |> left_join(lookup,by="var") |> mutate(name=if_else(is.na(name),var,name))
gname <- function(x) { a <- unname(grp_names[x]); ifelse(is.na(a),x,a) }
# Positive-variance columns only, without scaling on the full sample for fold PCA.
nonconstant <- function(x) apply(x,2,function(v) all(is.finite(v)) && stats::sd(v)>0)
fit_pca <- function(x,m) {
  # prcomp_irlba computes only leading components; full PCA fallback for small matrices.
  fit <- if (m >= min(dim(x))-1L) prcomp(x,center=TRUE,scale.=TRUE,rank.=m)
  else irlba::prcomp_irlba(x,n=m,center=TRUE,scale.=TRUE)
  # irlba may omit rotation row names. Preserve the input feature codes so
  # loading rows join to food names instead of becoming numeric row indices.
  stopifnot(nrow(fit$rotation)==ncol(x),!is.null(colnames(x)),!anyDuplicated(colnames(x)))
  rownames(fit$rotation) <- colnames(x)
  fit
}
get_coef <- function(fit,rule) {
  b <- as.matrix(coef(fit,s=rule))
  tibble(var=rownames(b)[-1],coef=as.numeric(b)[-1]) |> filter(coef!=0)
}
# One-year analysis: all outcome models use PLAIN water, not total water.
run_year <- function(yr) {
  message("Preparing ",yr," ...")
  set.seed(2026)
  d <- rd(sprintf("knhanes_elderly_%d_wide.rds",yr))
  need(d,c("ID","year","water","age","sex"),"wide RDS")
  d <- d |> filter(year==yr,age>=65,sex %in% c(1,2),is.finite(water),water>=0,!water %in% c(8888,9999))
  if (anyDuplicated(d[c("ID","year")])) stop("Wide: duplicate person-year IDs in ",yr)
  d <- d2_adjust_water_predictors(d,water_data$adjustments[[as.character(yr)]])
  cols <- grep("^(f|d)_",names(d),value=TRUE)
  X0 <- as.matrix(d[,cols,drop=FALSE]); storage.mode(X0) <- "double"
  if(any(!is.finite(X0))) stop("Non-finite wide predictor; check preprocessing in ",yr)
  if(any(X0<0)) stop("Negative wide predictor; expected log1p grams")
  X <- X0[,nonconstant(X0),drop=FALSE]; y <- d$water; n <- nrow(X); p <- ncol(X)
  if(n<=K || p<4 || sd(y)==0) stop("Insufficient valid observations/predictors in ",yr)
  if(p<=n) warning(yr,": p <= n; check assignment requirement")
  rm(X0)
  n_items <- rowSums(X>0) # ingredient + dish features, not unique dishes
  dims <- tibble(year=yr,n=n,p=p,ingredients=sum(startsWith(colnames(X),"f_")),
                 dishes=sum(startsWith(colnames(X),"d_")),sparsity=1-sum(n_items)/(n*p),p_gt_n=p>n)
  # 3. Descriptive PCA, scores and loading; no fixed sign or fixed pattern names.
  pc <- fit_pca(X,min(20L,n-1L,p-1L))
  s <- pc$x; load <- pc$rotation
  variance_values <- pc$sdev[seq_len(ncol(s))]^2 / p
  
  scree <- tibble(
    pc = seq_len(ncol(s)),
    variance = variance_values
  ) |>
    mutate(cumulative = cumsum(variance))
  loading <- as_tibble(load[,1:3,drop=FALSE],rownames="var") |> pivot_longer(-var,names_to="pc",values_to="loading") |>
    group_by(pc) |> slice_max(abs(loading),n=20,with_ties=FALSE) |> ungroup() |> add_names()
  cor_tbl <- tibble(pc=colnames(s),water=as.numeric(cor(s,y)),items=as.numeric(cor(s,n_items)))
  # Aggregated two-dimensional score plot (mean cups per cell; no raw points).
  score <- tibble(PC1=s[,1],PC2=s[,2],water=y,items=n_items)
  bin_score <- function(v) { b <- seq(min(v),max(v),length.out=36); i <- findInterval(v,b,all.inside=TRUE); (b[i]+b[i+1L])/2 }
  score_bins <- score |> mutate(x=bin_score(PC1),y=bin_score(PC2)) |> group_by(x,y) |>
    summarise(n=n(),mean_water=mean(water),mean_items=mean(items),.groups="drop") |> filter(n>=MIN_CELL)
  # Direct comparison of total-water below-AI group; descriptive, not predictive.
  membership <- tibble(ID=as.character(d$ID),year=yr,row=seq_len(n)) |>
    inner_join(eda |> select(ID,year,low),by=c("ID","year"))
  pc_sd <- setNames(pc$sdev[seq_len(ncol(s))],colnames(s))
  pc_groups <- as_tibble(s[,1:3,drop=FALSE]) |> mutate(row=seq_len(n)) |> inner_join(membership,by="row") |>
    pivot_longer(c(PC1,PC2,PC3),names_to="pc",values_to="score") |>
    mutate(score=score/unname(.env$pc_sd[pc]),group=if_else(low,"AI 미달","AI 이상")) |>
    group_by(pc,group) |> summarise(n=n(),mean_score=mean(score),.groups="drop") |> filter(n>=MIN_CELL)
  g_cols <- grep("^g_",names(d),value=TRUE)
  G <- as.matrix(d[,g_cols,drop=FALSE]); G <- G[,nonconstant(G),drop=FALSE]
  if(ncol(G)<3) stop("At least three nonconstant g_ columns required")
  gpc <- prcomp(G,center=TRUE,scale.=TRUE)
  group_load <- as_tibble(gpc$rotation[,1:3,drop=FALSE],rownames="var") |>
    pivot_longer(-var,names_to="pc",values_to="loading") |> mutate(name=gname(var))
  group_var <- tibble(pc=paste0("PC",1:3),variance=gpc$sdev[1:3]^2/sum(gpc$sdev^2))
  # 4. Same ten folds; PCA re-fit inside each training fold.
  foldid <- sample(rep(seq_len(K),length.out=n))
  keep_list <- lapply(seq_len(K),function(k) nonconstant(X[foldid!=k,,drop=FALSE]))
  max_m <- min(MAX_PC,min(vapply(keep_list,sum,numeric(1)))-1L,n-max(table(foldid))-1L)
  max_m <- as.integer(max_m)
  if(max_m<1) stop("PCR rank too small")
  pcr_err <- matrix(NA_real_,K,max_m); null_err <- demo_err <- numeric(K)
  D <- cbind(sex=as.numeric(d$sex),age=as.numeric(d$age))
  for(k in seq_len(K)) {
    tr <- foldid!=k; te <- !tr; keep <- keep_list[[k]]
    fit <- fit_pca(X[tr,keep,drop=FALSE],max_m)
    train <- fit$x; test <- predict(fit,X[te,keep,drop=FALSE])
    for(m in seq_len(max_m)) {
      b <- lm.fit(cbind(1,train[,seq_len(m),drop=FALSE]),y[tr])$coefficients
      pcr_err[k,m] <- mean((y[te]-drop(cbind(1,test[,seq_len(m),drop=FALSE])%*%b))^2)
    }
    null_err[k] <- mean((y[te]-mean(y[tr]))^2)
    dm <- lm(y~sex+age,data=data.frame(y=y[tr],sex=D[tr,1],age=D[tr,2]))
    demo_err[k] <- mean((y[te]-predict(dm,newdata=data.frame(sex=D[te,1],age=D[te,2])))^2)
  }
  fold_weights <- as.numeric(table(foldid))/n
  pcr_cv <- drop(crossprod(fold_weights,pcr_err)); best_m <- which.min(pcr_cv)
  pcr_path <- tibble(m=seq_len(max_m),mse=pcr_cv)
  cv_ridge <- cv.glmnet(X,y,alpha=0,foldid=foldid,type.measure="mse")
  cv_lasso <- cv.glmnet(X,y,alpha=1,foldid=foldid,type.measure="mse")
  cv_enet <- cv.glmnet(X,y,alpha=.5,foldid=foldid,type.measure="mse")
  null <- sum(fold_weights*null_err)
  cv <- tibble(model=c("Null","Demographics","PCR","Ridge","LASSO","Elastic net"),
    mse=c(null,sum(fold_weights*demo_err),min(pcr_cv),min(cv_ridge$cvm),min(cv_lasso$cvm),min(cv_enet$cvm)),
    n_vars=c(0,2,best_m,p,nrow(get_coef(cv_lasso,"lambda.min")),nrow(get_coef(cv_enet,"lambda.min")))) |>
    mutate(improve=1-mse/null)
  # 5. Variable selection: both lambda.min and conservative lambda.1se.
  fits <- list(LASSO=cv_lasso,`Elastic net`=cv_enet)
  selected <- imap_dfr(fits,function(f,nm) map_dfr(c("lambda.min","lambda.1se"),function(rule)
    get_coef(f,rule) |> add_names() |> mutate(model=nm,rule=rule)))
  selection_n <- imap_dfr(fits,function(f,nm) tibble(model=nm,rule=c("lambda.min","lambda.1se"),
                   n=c(nrow(get_coef(f,"lambda.min")),nrow(get_coef(f,"lambda.1se")))))
  paths <- imap_dfr(fits,function(f,nm) tibble(model=nm,lambda=f$lambda,mse=f$cvm,se=f$cvsd,
                      lambda_min=f$lambda.min,lambda_1se=f$lambda.1se))
  # 6. Age and sex unpenalized. Food-group regression as a separate low-dimensional check.
  adj <- cv.glmnet(cbind(D,X),y,alpha=1,foldid=foldid,penalty.factor=c(0,0,rep(1,p)),type.measure="mse")
  a <- get_coef(cv_lasso,"lambda.min") |> rename(before=coef)
  b <- get_coef(adj,"lambda.min") |> filter(!var %in% c("sex","age")) |> rename(after=coef)
  adjusted <- full_join(a,b,by="var") |> mutate(status=case_when(is.na(before)~"새로 선택",is.na(after)~"보정 후 제외",TRUE~"유지")) |> add_names()
  demo_coef <- as.matrix(coef(adj,s="lambda.min"))[c("sex","age"),1]
  grp_model <- lm(water~.,data=data.frame(water=y,sex=D[,1],age=D[,2],G,check.names=FALSE))
  ci <- suppressMessages(confint(grp_model)); sm <- summary(grp_model)$coefficients
  terms <- intersect(colnames(G),rownames(sm))
  group_fit <- tibble(var=terms,name=gname(terms),estimate=unname(sm[terms,1]),p_value=unname(sm[terms,4]),
                       lo=unname(ci[terms,1]),hi=unname(ci[terms,2]))
  list(dims=dims,scree=scree,loading=loading,cor=cor_tbl,score_bins=score_bins,pc_groups=pc_groups,
       item_water_cor=cor(n_items,y),group_load=group_load,group_var=group_var,pcr_path=pcr_path,cv=cv,
       selected=selected,selection_n=selection_n,paths=paths,adjusted=adjusted,demo_coef=demo_coef,
       group_fit=group_fit,eligible=colnames(X))
}
res <- set_names(map(YEARS,run_year),as.character(YEARS))
collect <- function(field) imap_dfr(res,function(x,yr) mutate(x[[field]],year=as.integer(yr)))
sel_all <- collect("selected") |> filter(model=="LASSO",rule=="lambda.min")
stability <- sel_all |> group_by(var,name) |> summarise(n_years=n_distinct(year),years=paste(sort(unique(year)),collapse=", "),
  same_sign=n_distinct(sign(coef))==1,mean_coef=mean(coef),.groups="drop") |>
  mutate(eligible_years=vapply(var,function(v) sum(vapply(res,function(r) v %in% r$eligible,logical(1))),integer(1))) |>
  arrange(desc(n_years),desc(abs(mean_coef)))
cache <- list(version=1L,water_reviewed=isTRUE(water_data$review$reviewed),water_review=water_data$review,min_cell=MIN_CELL,years=YEARS,
              eda=list(stats=eda_stats,age2=eda_age("age2"),age5=eda_age("age5"),water_hist=hist_water,total_hist=hist_total,trend=trend),
              annual=map(res,function(x) {x$eligible<-NULL;x}),dims=collect("dims"),cv_all=collect("cv"),
              selection_all=collect("selection_n"),stability=stability,group_fit=collect("group_fit"))
dir.create(dirname(out_file),recursive=TRUE,showWarnings=FALSE)
saveRDS(cache,out_file,compress="xz")
message("Saved aggregate cache: ",out_file)
