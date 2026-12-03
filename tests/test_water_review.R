# Run from the project directory: Rscript tests/test_water_review.R
suppressPackageStartupMessages(library(dplyr))
source("water_review.R",encoding="UTF-8")

# Water names must not match unrelated foods containing the syllable '물'.
stopifnot(all(d2_water_name(c("물","보리차","결명자차","옥수수차"))))
stopifnot(!any(d2_water_name(c("물김치","물냉면","콩나물","광천김","새싹보리차"))))

d <- data.frame(ID=c("a","b"),water=c(5,4),f_15070=log1p(c(100,200)),
  f_12345=log1p(c(10,20)),d_2081=log1p(c(150,270)),g_21=log1p(c(180,300)))
adjustment <- list(ID=c("a","b"),water=c(5,4),changes=list(
  f=data.frame(ID=c("a","b"),code="15070",before=c(100,200),removed=c(100,200)),
  d=data.frame(ID=c("a","b"),code="2081",before=c(150,270),removed=c(100,200)),
  g=data.frame(ID=c("a","b"),code="21",before=c(180,300),removed=c(100,200))))
corrected <- d2_adjust_water_predictors(d,adjustment)
stopifnot(!"f_15070" %in% names(corrected),
  isTRUE(all.equal(expm1(corrected$d_2081),c(50,70))),
  isTRUE(all.equal(expm1(corrected$g_21),c(80,100))),
  identical(corrected$f_12345,d$f_12345),identical(corrected$water,d$water))

# Match by person ID, not row order.
reordered <- d2_adjust_water_predictors(d[2:1,],adjustment)
stopifnot(isTRUE(all.equal(expm1(reordered$d_2081),c(70,50))))

# Reject stale or already-adjusted inputs rather than silently subtracting twice.
bad <- d; bad$d_2081[1] <- log1p(151)
stopifnot(inherits(try(d2_adjust_water_predictors(bad,adjustment),silent=TRUE),"try-error"))
stopifnot(inherits(try(d2_adjust_water_predictors(corrected,adjustment),silent=TRUE),"try-error"))
stopifnot(inherits(try(d2_water_equal(c(1,NA),c(1,2),"missing"),silent=TRUE),"try-error"))
stopifnot(inherits(try(d2_water_equal(c(1,2),c(1,3),"mismatch"),silent=TRUE),"try-error"))
cat("Water accounting regression checks passed.\n")
