# ============================================================
# Project 3 · Data 2 — 장면 2: 현황 EDA
# "한국 노인은 물을 얼마나 마시나?"
# 입력: knhanes_elderly_3yr.rds (01_data_cleaning.R 결과) + 24RC 원자료
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(haven)
library(purrr)

# Mac 한글 폰트: 모든 그래프에 이 폰트 사용
FONT <- "AppleGothic"

rc_files <- c(`2022` = "hn22_24rc.sas7bdat",
              `2023` = "hn23_24rc.sas7bdat",
              `2024` = "hn24_24rc.sas7bdat")


# ------------------------------------------------------------
# 0. 데이터 준비: 맹물 + 음식·음료 속 수분 = 총수분
# ------------------------------------------------------------
eda <- readRDS("knhanes_elderly_3yr.rds") %>%
  filter(!is.na(water)) %>%
  mutate(water_ml = water * 200,                                         # 1컵 = 200 mL
         sex_lab  = factor(sex, levels = c(1, 2), labels = c("남", "여")),
         age_grp  = if_else(age >= 75, "75+", "65-74"))

# 24RC에서 개인별 음식·음료 속 수분 합계 (g ≈ mL)
food_water <- imap_dfr(rc_files, ~ read_sas(.x, encoding = "CP949") %>%
                         zap_labels() %>%
                         group_by(ID) %>%
                         summarise(food_water = sum(NF_WATER, na.rm = TRUE)) %>%
                         mutate(year = as.integer(.y)))

# KDRIs 총수분 충분섭취량 (65세 이상: 남 2,100 / 여 1,800 mL)
ai_tbl <- tibble(sex_lab = factor(c("남", "여"), levels = c("남", "여")),
                 ai_ml   = c(2100, 1800))

eda <- eda %>%
  inner_join(food_water, by = c("ID", "year")) %>%       # 24RC 응답자만
  mutate(total_ml = water_ml + food_water) %>%
  left_join(ai_tbl, by = "sex_lab") %>%
  mutate(low = total_ml < ai_ml)                          # low drinker = 총수분 < 충분섭취량

# 분석 대상 n (발표: "총수분은 24RC 응답자 n명 기준")
nrow(eda)
count(eda, year)


# ------------------------------------------------------------
# 1-1. 맹물 섭취량 분포 (컵)
# ------------------------------------------------------------
med <- median(eda$water)

ggplot(eda, aes(water)) +
  geom_histogram(binwidth = 1, fill = "#4C78A8", color = "white") +
  geom_vline(xintercept = med, linetype = "dashed") +
  labs(title = "65세 이상 하루 맹물 섭취량 분포 (2022-2024)",
       subtitle = paste0("중앙값 ", med, "컵 (", med * 200, " mL)"),
       x = "하루 맹물 섭취량 (컵, 1컵 = 200 mL)", y = "사람 수") +
  theme_minimal(base_family = FONT)

# 극단값 확인 (15컵 = 3 L 이상)
eda %>% filter(water >= 15) %>% count(water)


# ------------------------------------------------------------
# 1-2. 총수분 분포 (mL), 성별로 나눠서 KDRIs 기준선 표시
# ------------------------------------------------------------
med_total <- median(eda$total_ml)

ggplot(eda, aes(total_ml)) +
  geom_histogram(binwidth = 200, fill = "#4C78A8", color = "white") +
  geom_vline(data = ai_tbl, aes(xintercept = ai_ml), color = "#E45756", linewidth = 1) +
  facet_wrap(~ sex_lab) +
  labs(title = "65세 이상 하루 총수분 섭취량 분포 (2022-2024)",
       subtitle = paste0("중앙값 ", round(med_total), " mL · 빨간 선 = KDRIs 충분섭취량"),
       x = "하루 총수분 섭취량 (mL)", y = "사람 수") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 2. 성별 × 연령대: 섭취량 + low drinker 비율 (가중치 적용)
# ------------------------------------------------------------
tab_sex_age <- eda %>%
  group_by(sex_lab, age_grp) %>%
  summarise(n             = n(),
            median_cup    = median(water),
            mean_total_ml = weighted.mean(total_ml, wt),
            low_rate      = weighted.mean(low, wt),
            .groups = "drop")
tab_sex_age

ggplot(tab_sex_age, aes(age_grp, low_rate, fill = sex_lab)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = scales::percent(low_rate, accuracy = 1)),
            position = position_dodge(0.9), vjust = -0.4, family = FONT) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "성별·연령대별 Low drinker 비율 (가중치 적용)",
       x = "연령대", y = "Low drinker 비율", fill = "성별") +
  theme_minimal(base_family = FONT)

# ------------------------------------------------------------
# 2-2. 연령대 세분화 (5세 단위)
# ------------------------------------------------------------
eda <- eda %>%
  mutate(age5 = cut(age, breaks = c(65, 70, 75, 80, Inf), right = FALSE,
                    labels = c("65-69", "70-74", "75-79", "80+")))

tab_age5 <- eda %>%
  group_by(sex_lab, age5) %>%
  summarise(n             = n(),
            mean_total_ml = weighted.mean(total_ml, wt),
            low_rate      = weighted.mean(low, wt),
            .groups = "drop")
tab_age5

ggplot(tab_age5, aes(age5, low_rate, fill = sex_lab)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = scales::percent(low_rate, accuracy = 1)),
            position = position_dodge(0.9), vjust = -0.4, family = FONT) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "성별·연령대별 Low drinker 비율 (5세 단위, 가중치 적용)",
       x = "연령대", y = "Low drinker 비율", fill = "성별") +
  theme_minimal(base_family = FONT)

write.csv(tab_age5, "eda_sex_age5.csv", row.names = FALSE, fileEncoding = "UTF-8")


# ------------------------------------------------------------
# 3. 연도별 추이
# ------------------------------------------------------------
tab_year <- eda %>%
  group_by(year, sex_lab) %>%
  summarise(mean_total_ml = weighted.mean(total_ml, wt),
            low_rate      = weighted.mean(low, wt),
            .groups = "drop")
tab_year

ggplot(tab_year, aes(factor(year), low_rate, color = sex_lab, group = sex_lab)) +
  geom_line() + geom_point(size = 2) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "연도별 Low drinker 비율", x = "연도", y = "Low drinker 비율", color = "성별") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 4. 시도 × 연도 (지도는 Shiny 팀원이 이 표로 그리면 됨)
#    region 코드 순서는 이용지침서에서 확인
# ------------------------------------------------------------
region_names <- c("서울", "부산", "대구", "인천", "광주", "대전", "울산", "세종", "경기",
                  "강원", "충북", "충남", "전북", "전남", "경북", "경남", "제주")

tab_region <- eda %>%
  mutate(region_lab = factor(region, levels = 1:17, labels = region_names)) %>%
  group_by(region_lab, year) %>%
  summarise(n        = n(),
            low_rate = weighted.mean(low, wt),
            .groups = "drop")

ggplot(tab_region, aes(factor(year), region_lab, fill = low_rate)) +
  geom_tile(color = "white") +
  geom_text(aes(label = scales::percent(low_rate, accuracy = 1)), size = 3, family = FONT) +
  scale_fill_gradient(low = "#DCEAF7", high = "#08306B", labels = scales::percent) +
  labs(title = "시도 × 연도 Low drinker 비율", x = "연도", y = NULL, fill = "비율") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 5. Shiny 팀원에게 넘길 요약표 저장
# ------------------------------------------------------------
write.csv(tab_sex_age, "eda_sex_age.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab_year,    "eda_year.csv",    row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab_region,  "eda_region.csv",  row.names = FALSE, fileEncoding = "UTF-8")

saveRDS(eda, "eda_person.rds")