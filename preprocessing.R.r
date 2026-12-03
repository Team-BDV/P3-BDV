# ============================================================
# Project 3 · Data 2 (KNHANES) — 데이터 정제
# 목표: 행 = 65세 이상 개인, 열 = 식품 + 식품군, y = 음수량
# ============================================================

library(haven)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)

# ------------------------------------------------------------
# 0. 설정 — 이 블록만 실제 값으로 바꾸면 됨
# ------------------------------------------------------------
all_files <- c(`2022` = "hn22_all.sas7bdat",
               `2023` = "hn23_all.sas7bdat",
               `2024` = "hn24_all.sas7bdat")
rc_files  <- c(`2022` = "hn22_24rc.sas7bdat",
               `2023` = "hn23_24rc.sas7bdat",
               `2024` = "hn24_24rc.sas7bdat")

# ALL 파일 변수명 (이용지침서에서 확인해서 바꾸기)
V_ID     <- "ID"
V_SEX    <- "sex"
V_AGE    <- "age"
V_REGION <- "region"     # 시도
V_WATER  <- "N_WAT_C"    # 음수량  ← 확인 필수
V_WT     <- "wt_ntr"     # 영양조사 가중치 ← 확인 필수

# 24RC 파일 변수명
V_FCODE  <- "N_FCODE"   # 식품코드
V_FNAME  <- "N_FNAME"    # 식품명
V_FGRP   <- "N_KINDG1"     # 식품군 코드
V_INTK   <- "NF_INTK"    # 섭취량(g)

AGE_CUT    <- 65
YEARS_HD   <- c(2022, 2023, 2024)   # 연도별로 각각 고차원 행렬 만들기 (선택 안정성 비교용)
MIN_EATERS <- 2          # 이 인원 미만이 먹은 식품·음식은 제거 (p > n 유지되는 가장 센 기준)


# ------------------------------------------------------------
# 1. ALL 파일 3개년 → 65세 이상만
# ------------------------------------------------------------
read_all <- function(path, yr) {
  read_sas(path, encoding = "CP949") %>%   # 한글 인코딩
    zap_labels() %>%                       # SAS 라벨 제거 (합칠 때 타입 충돌 방지)
    select(ID     = all_of(V_ID),
           sex    = all_of(V_SEX),
           age    = all_of(V_AGE),
           region = all_of(V_REGION),
           water  = all_of(V_WATER),
           wt     = all_of(V_WT)) %>%
    mutate(year = as.integer(yr))
}

base <- imap_dfr(all_files, read_all)

# 비해당/모름 코드 처리 (예: 8888, 9999 — 실제 코드는 이용지침서 확인)
base <- base %>%
  mutate(water = if_else(water %in% c(8888, 9999), NA_real_, as.numeric(water)))

eld <- base %>% filter(age >= AGE_CUT)

count(eld, year)          # 연도별 인원
summary(eld$water)        # 음수량 분포, 결측


# ------------------------------------------------------------
# 2. 24RC 3개년 → 65세 이상 ID만 남기기
# ------------------------------------------------------------
read_rc <- function(path, yr) {
  read_sas(path, encoding = "CP949") %>%   # 한글 인코딩
    zap_labels() %>%
    select(ID    = all_of(V_ID),
           fcode = all_of(V_FCODE),
           fname = all_of(V_FNAME),
           fgrp  = all_of(V_FGRP),
           dcode = N_DCODE,                # 음식코드
           dname = N_DNAME,                # 음식명
           intk  = all_of(V_INTK)) %>%
    mutate(year  = as.integer(yr),
           fcode = as.character(fcode),    # 연도마다 타입 다를 수 있어서 통일
           fgrp  = as.character(fgrp),
           dcode = substr(as.character(dcode), 2, 5))   # 뒤 4자리 = 음식 고유 코드)
}

rc <- imap_dfr(rc_files, read_rc) %>%
  semi_join(eld, by = c("ID", "year"))   # 65세 이상만


# ------------------------------------------------------------
# 3. Leakage 제거 — 식품 목록에 '물' 자체가 있으면 빼기
# ------------------------------------------------------------
# (1) 후보 확인: '물'이 들어간 식품 (물김치, 물냉면도 걸리니까 눈으로 골라야 함)
rc %>%
  filter(str_detect(fname, "물|생수|정수")) %>%
  distinct(fcode, fname) %>%
  print(n = Inf)

# (2) 위 목록 보고 '마시는 맹물'에 해당하는 코드만 직접 채우기
water_codes <- c()        # 예: c("12345", "12346")

rc <- rc %>% filter(!fcode %in% water_codes)


# ------------------------------------------------------------
# 3.5 EDA용 3개년 데이터 저장 (장면 2: 현황)
# ------------------------------------------------------------
saveRDS(eld, "knhanes_elderly_3yr.rds")


# ------------------------------------------------------------
# 4. 연도별 고차원 행렬 만들기 (함수)
#    한 연도 → y 결측 제거 → wide → 희귀 제거 → log1p
# ------------------------------------------------------------
# long → wide: code별 섭취량(g) 합계, 안 먹은 건 0
to_wide <- function(df, code_col, prefix) {
  df %>%
    group_by(ID, year, code = .data[[code_col]]) %>%
    summarise(g = sum(intk, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from   = code,
                values_from  = g,
                values_fill  = 0,
                names_prefix = prefix)
}

# 희귀 식품·음식 제거 (MIN_EATERS명 미만)
drop_rare <- function(wide, prefix) {
  cols     <- grep(paste0("^", prefix), names(wide), value = TRUE)
  n_eaters <- colSums(wide[cols] > 0)
  keep     <- cols[n_eaters >= MIN_EATERS]
  wide %>% select(ID, year, all_of(keep))
}

build_year <- function(yr) {
  eld_y <- eld %>% filter(year == yr, !is.na(water))
  rc_y  <- rc  %>% semi_join(eld_y, by = c("ID", "year"))
  
  food_w <- drop_rare(to_wide(rc_y, "fcode", "f_"), "f_")   # 재료(식품)
  dish_w <- drop_rare(to_wide(rc_y, "dcode", "d_"), "d_")   # 음식 (= 재료 섭취량의 합)
  grp_w  <- to_wide(rc_y, "fgrp", "g_")                      # 식품군 (해석용)
  
  eld_y %>%
    filter(ID %in% rc_y$ID) %>%                              # 24RC 응답한 사람만
    left_join(food_w, by = c("ID", "year")) %>%
    left_join(dish_w, by = c("ID", "year")) %>%
    left_join(grp_w,  by = c("ID", "year")) %>%
    mutate(across(starts_with(c("f_", "d_", "g_")), ~ log1p(replace_na(.x, 0))))
  # standardize는 분석 단계에서 (prcomp(scale. = TRUE), glmnet 기본 옵션)
}


# ------------------------------------------------------------
# 5. 연도별로 실행 + 저장
# ------------------------------------------------------------
dat_list <- map(YEARS_HD, build_year) %>% set_names(YEARS_HD)

iwalk(dat_list, ~ saveRDS(.x, paste0("knhanes_elderly_", .y, "_wide.rds")))


# ------------------------------------------------------------
# 6. 연도별 var > obs 확인 (식품 + 음식 열만 셈, 식품군은 해석용이라 제외)
# ------------------------------------------------------------
imap_dfr(dat_list, ~ tibble(
  year   = .y,
  n      = nrow(.x),
  p_food = sum(startsWith(names(.x), "f_")),
  p_dish = sum(startsWith(names(.x), "d_")),
  p_grp  = sum(startsWith(names(.x), "g_"))
)) %>%
  mutate(p_total = p_food + p_dish,
         ok      = p_total > n)


# ------------------------------------------------------------
# 7. 코드 ↔ 이름 표 저장 (loading·선택 결과 해석용)
# ------------------------------------------------------------
food_lookup <- rc %>% distinct(fcode, fname, fgrp)
dish_lookup <- rc %>% distinct(dcode, dname)

saveRDS(food_lookup, "food_lookup.rds")
saveRDS(dish_lookup, "dish_lookup.rds")

eda <- readRDS("knhanes_elderly_3yr.rds")
dim(eda)

map_dfr(c(2022, 2023, 2024), function(yr) {
  d <- readRDS(paste0("knhanes_elderly_", yr, "_wide.rds"))
  tibble(year   = yr,
         행     = nrow(d),
         전체열 = ncol(d),
         기본   = sum(!grepl("^(f|d|g)_", names(d))),
         재료_f = sum(startsWith(names(d), "f_")),
         음식_d = sum(startsWith(names(d), "d_")),
         식품군_g = sum(startsWith(names(d), "g_")))
})

