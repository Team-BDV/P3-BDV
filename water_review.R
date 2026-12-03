# Water accounting for the 2022-2024 KNHANES files used by this project.
# Guide, pp. 232-233: N_WATER excludes N_WAT_C and added cooking water;
# N_WAT_C is cups (200 mL), including barley/cassia/corn tea, not just plain water.
# KDCA guide (public mirror):
# https://www.scribd.com/document/1022406087/국민건강영양조사-제9기-2022-2024-원시자료-이용지침서
# In these files, food code 15070 (보리차) also represents several unsweetened
# infusions. Individual overlap with the cup response cannot be determined.
# Conservative project convention: exclude these records from food water AND
# ingredient/dish/group predictors. This is not proof that every record overlaps.
# Never drop the whole dish code 2081: it also contains unrelated beverages.

d2_water_name <- function(x) {
  !is.na(x) & grepl("^(물|맹물|생수|정수|정수물|음용수|수돗물|광천수|먹는샘물|증류수|보리차|결명자차|옥수수차)([, ()]|$)",trimws(x))
}

d2_water_equal <- function(x,y,label,tolerance=1e-6) {
  if(length(x)!=length(y) || any(!is.finite(x)) || any(!is.finite(y)) ||
     any(abs(x-y)>tolerance)) stop("Water review: ",label," mismatch; rebuild/check inputs.",call.=FALSE)
}

d2_review_water <- function(eda,raw_dir=".",years=2022:2024) {
  if(anyDuplicated(eda[c("ID","year")])) stop("Water review: duplicate EDA person-year")
  adjustments <- list(); reports <- list(); corrected <- eda
  for(yr in years) {
    message("Checking water accounting: ",yr)
    rc_file <- file.path(raw_dir,sprintf("hn%02d_24rc.sas7bdat",yr %% 100))
    all_file <- file.path(raw_dir,sprintf("hn%02d_all.sas7bdat",yr %% 100))
    if(!all(file.exists(c(rc_file,all_file))))
      stop("Water review requires ALL and 24RC SAS files for ",yr," in ",raw_dir,call.=FALSE)
    raw <- haven::read_sas(rc_file,encoding="CP949",
      col_select=c(ID,N_FCODE,N_FNAME,N_DCODE,N_DNAME,N_KINDG1,NF_INTK,NF_WATER)) |>
      haven::zap_labels() |>
      dplyr::mutate(ID=as.character(ID),fcode=as.character(N_FCODE),
                    dcode=substr(as.character(N_DCODE),2,5),gcode=as.character(N_KINDG1))
    official <- haven::read_sas(all_file,encoding="CP949",
      col_select=c(ID,N_WAT_C,N_WATER)) |> haven::zap_labels()
    official$ID <- as.character(official$ID)
    if(anyDuplicated(official$ID)) stop("Water review: duplicate ALL IDs")
    indices <- which(eda$year==yr)
    current <- eda[indices,]
    if(!nrow(current)) stop("Water review: empty year ",yr)
    totals <- raw |> dplyr::group_by(ID) |>
      dplyr::summarise(raw_food_water=if(all(is.na(NF_WATER))) NA_real_ else sum(NF_WATER,na.rm=TRUE),.groups="drop")
    raw_match <- match(as.character(current$ID),totals$ID)
    all_match <- match(as.character(current$ID),official$ID)
    if(anyNA(raw_match) || anyNA(all_match)) stop("Water review: unmatched EDA IDs in ",yr)
    food_water <- totals$raw_food_water[raw_match]
    d2_water_equal(food_water,official$N_WATER[all_match],paste(yr,"NF_WATER vs N_WATER"))
    d2_water_equal(current$food_water,food_water,paste(yr,"cached food water"))
    d2_water_equal(current$water,official$N_WAT_C[all_match],paste(yr,"cached cups"))

    raw <- raw |> dplyr::filter(ID %in% as.character(current$ID))
    excluded <- raw |> dplyr::filter(fcode=="15070" | d2_water_name(N_FNAME) | d2_water_name(N_DNAME))
    if(any(!is.finite(excluded$NF_WATER)) || any(!is.finite(excluded$NF_INTK)) ||
       any(excluded$NF_WATER<0) || any(excluded$NF_INTK<0)) stop("Water review: invalid excluded intake")
    removed <- excluded |> dplyr::group_by(ID) |>
      dplyr::summarise(removed_water=sum(NF_WATER),.groups="drop")
    removed_water <- removed$removed_water[match(as.character(current$ID),removed$ID)]
    removed_water[is.na(removed_water)] <- 0
    if(any(food_water-removed_water < -1e-6)) stop("Water review: negative adjusted food water")
    corrected$food_water[indices] <- pmax(0,food_water-removed_water)

    # Preserve other ingredients within a shared dish/group by subtracting only
    # excluded rows, in grams, before applying log1p again.
    changes <- lapply(c(f="fcode",d="dcode",g="gcode"),function(key) {
      codes <- unique(excluded[[key]])
      before <- raw |> dplyr::filter(.data[[key]] %in% codes) |>
        dplyr::group_by(ID,code=.data[[key]]) |>
        dplyr::summarise(before=sum(NF_INTK,na.rm=TRUE),.groups="drop")
      minus <- excluded |> dplyr::group_by(ID,code=.data[[key]]) |>
        dplyr::summarise(removed=sum(NF_INTK),.groups="drop")
      dplyr::left_join(before,minus,by=c("ID","code")) |>
        dplyr::mutate(removed=dplyr::coalesce(removed,0))
    })
    adjustments[[as.character(yr)]] <- list(changes=changes,ID=as.character(current$ID),water=current$water)
    reports[[as.character(yr)]] <- data.frame(year=yr,n=nrow(current),
      excluded_records=nrow(excluded),affected_people=nrow(removed),
      excluded_food_water_g=sum(removed_water),
      max_official_difference=max(abs(food_water-official$N_WATER[all_match])))
  }
  list(eda=corrected,adjustments=adjustments,
    review=list(reviewed=TRUE,method="exclude_water_like_records_v1",years=years,
      reviewed_at=format(Sys.time(),tz="UTC",usetz=TRUE),
      definition="N_WAT_C * 200 + sum(NF_WATER excluding water-like records); added cooking water unavailable",
      exclusion="Food 15070 (barley tea and surrogate unsweetened infusions), or explicitly named water/barley/cassia/corn tea",
      interpretation="Conservative exclusion for potential overlap; individual duplicate reporting is not identifiable",
      source="KNHANES 2022-2024 raw-data guide, pp. 232-233",
      by_year=dplyr::bind_rows(reports)))
}

d2_adjust_water_predictors <- function(d,adjustment) {
  if(anyDuplicated(d$ID)) stop("Water review: duplicate wide IDs")
  index <- match(as.character(d$ID),adjustment$ID)
  if(anyNA(index)) stop("Water review: wide sample does not match reviewed EDA")
  d2_water_equal(d$water,adjustment$water[index],"wide cups")
  for(prefix in names(adjustment$changes)) {
    change <- adjustment$changes[[prefix]]
    for(code in unique(change$code)) {
      variable <- paste0(prefix,"_",code)
      if(!variable %in% names(d)) next # Previously removed by the rare-food filter.
      values <- change[change$code==code,]
      rows <- match(as.character(d$ID),values$ID)
      before <- values$before[rows]; before[is.na(before)] <- 0
      removed <- values$removed[rows]; removed[is.na(removed)] <- 0
      d2_water_equal(expm1(d[[variable]]),before,paste("wide grams",variable))
      if(any(before-removed < -1e-6)) stop("Water review: negative adjusted predictor")
      d[[variable]] <- log1p(pmax(0,before-removed))
    }
  }
  # Reapply the original two-consumer threshold after removing water-like rows.
  features <- grep("^(f|d)_",names(d),value=TRUE)
  keep <- vapply(d[features],function(x) sum(x>0)>=2,logical(1))
  d[,setdiff(names(d),features[!keep]),drop=FALSE]
}
