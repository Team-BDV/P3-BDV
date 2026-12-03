# ============================================================
# Project 3 · Data 2 — 연도별 반복 검증 (선택 안정성)
# 2022 / 2023 / 2024 각각 같은 분석 → 결과가 매년 비슷한지 비교
# 입력: knhanes_elderly_{연도}_wide.rds, food_lookup.rds, dish_lookup.rds
# ============================================================

library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(glmnet)
library(irlba)           # install.packages("irlba") — 앞쪽 PC만 빠르게 계산

FONT  <- "AppleGothic"
YEARS <- c(2022, 2023, 2024)

food_lookup <- readRDS("food_lookup.rds")
dish_lookup <- readRDS("dish_lookup.rds")
name_tbl <- bind_rows(
  food_lookup %>% transmute(var = paste0("f_", fcode), name = paste0("[재료] ", fname)),
  dish_lookup %>% group_by(dcode) %>% slice(1) %>% ungroup() %>%
    transmute(var = paste0("d_", dcode), name = paste0("[음식] ", dname))
) %>% distinct(var, .keep_all = TRUE)


# ------------------------------------------------------------
# 한 연도 분석 함수: PCA 요약 + CV 비교 + Lasso 선택
# ------------------------------------------------------------
run_year <- function(yr, K = 10, max_m = 30) {
  set.seed(2026)
  dat <- readRDS(paste0("knhanes_elderly_", yr, "_wide.rds"))
  X <- as.matrix(dat[, grep("^(f|d)_", names(dat), value = TRUE)])
  y <- dat$water
  n <- nrow(X); p <- ncol(X)
  n_items <- rowSums(X > 0)
  
  # PCA (앞 3개 PC)
  pc_all <- prcomp_irlba(X, n = 3, center = TRUE, scale. = TRUE)
  pca_sum <- tibble(year = yr, PC = paste0("PC", 1:3),
                    cor_water = round(cor(pc_all$x, y)[, 1], 3),
                    cor_items = round(cor(pc_all$x, n_items)[, 1], 3))
  top_load <- as_tibble(pc_all$rotation, .name_repair = ~ paste0("PC", 1:3)) %>%
    mutate(var = colnames(X)) %>%
    pivot_longer(PC1:PC3, names_to = "PC", values_to = "loading") %>%
    group_by(PC) %>% slice_max(abs(loading), n = 5) %>% ungroup() %>%
    left_join(name_tbl, by = "var") %>% mutate(year = yr)
  
  # 같은 fold로 CV 비교
  foldid <- sample(rep(1:K, length.out = n))
  
  pcr_err <- matrix(NA, K, max_m)
  for (k in 1:K) {
    tr   <- foldid != k
    keep <- apply(X[tr, ], 2, sd) > 0
    pc   <- prcomp_irlba(X[tr, keep], n = max_m, center = TRUE, scale. = TRUE)
    S_te <- predict(pc, X[!tr, keep])
    for (m in 1:max_m) {
      fit  <- lm.fit(cbind(1, pc$x[, 1:m, drop = FALSE]), y[tr])
      pred <- cbind(1, S_te[, 1:m, drop = FALSE]) %*% fit$coefficients
      pcr_err[k, m] <- mean((y[!tr] - pred)^2)
    }
  }
  pcr_cv <- colMeans(pcr_err)
  
  cv_ridge <- cv.glmnet(X, y, alpha = 0,   foldid = foldid)
  cv_lasso <- cv.glmnet(X, y, alpha = 1,   foldid = foldid)
  cv_enet  <- cv.glmnet(X, y, alpha = 0.5, foldid = foldid)
  null_mse <- mean(sapply(1:K, function(k) mean((y[foldid == k] - mean(y[foldid != k]))^2)))
  
  cv_tbl <- tibble(
    year   = yr, n = n, p = p,
    model  = c("Null", "PCR", "Ridge", "Lasso", "Elastic net"),
    cv_mse = c(null_mse, min(pcr_cv), min(cv_ridge$cvm), min(cv_lasso$cvm), min(cv_enet$cvm)),
    note   = c("", paste0("m = ", which.min(pcr_cv)), "", "", "")
  ) %>% mutate(improve_vs_null = round(1 - cv_mse / null_mse, 3),
               cv_mse = round(cv_mse, 3))
  
  # Lasso 선택 (lambda.min), lambda.1se 개수
  b <- coef(cv_lasso, s = "lambda.min")
  sel <- tibble(var = rownames(b)[-1], coef = as.numeric(b)[-1]) %>%
    filter(coef != 0) %>% mutate(year = yr)
  n_1se <- sum(coef(cv_lasso, s = "lambda.1se")[-1] != 0)
  
  list(pca = pca_sum, load = top_load, cv = cv_tbl, sel = sel,
       n_sel = tibble(year = yr, lambda_min = nrow(sel), lambda_1se = n_1se))
}

res <- map(YEARS, run_year) %>% set_names(YEARS)   # 몇 분 걸림


# ------------------------------------------------------------
# 1. 모델 비교가 매년 같은 결론인가? (패턴 > 특정 식품?)
# ------------------------------------------------------------
cv_all <- map_dfr(res, "cv")
cv_all %>% select(year, model, cv_mse, improve_vs_null, note) %>% print(n = Inf)

ggplot(cv_all %>% filter(model != "Null"),
       aes(model, improve_vs_null, fill = factor(year))) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "연도별 모델 비교: 평균 예측 대비 CV MSE 개선율",
       x = NULL, y = "개선율", fill = "연도") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 2. 식이패턴이 매년 비슷한가? (PC와 음수량·가짓수 상관, loading 상위 5)
#    ※ PC 부호는 연도마다 뒤집힐 수 있음 → 부호보다 크기와 loading 내용으로 비교
# ------------------------------------------------------------
pca_all <- map_dfr(res, "pca")
pca_all %>% pivot_wider(names_from = year, values_from = c(cor_water, cor_items))

load_all <- map_dfr(res, "load")
load_all %>% arrange(PC, year, desc(abs(loading))) %>%
  select(PC, year, name, loading) %>% print(n = Inf)


# ------------------------------------------------------------
# 3. Lasso가 매년 같은 식품을 고르나? (선택 안정성)
# ------------------------------------------------------------
map_dfr(res, "n_sel")                                   # 연도별 선택 개수

sel_all <- map_dfr(res, "sel") %>% left_join(name_tbl, by = "var")

stability <- sel_all %>%
  group_by(var, name) %>%
  summarise(n_years   = n(),
            years     = paste(year, collapse = ", "),
            same_sign = n_distinct(sign(coef)) == 1,      # 매년 방향이 같은가
            mean_coef = round(mean(coef), 3),
            .groups = "drop") %>%
  arrange(desc(n_years), desc(abs(mean_coef)))
print(stability, n = 50)

count(stability, n_years)                               # 1·2·3개 연도에서 선택된 개수

stability %>% filter(n_years >= 2) %>%
  ggplot(aes(mean_coef, reorder(name, mean_coef), fill = factor(n_years))) +
  geom_col() +
  labs(title = "2개 연도 이상에서 선택된 식품·음식 (Lasso, lambda.min)",
       x = "평균 계수 (컵)", y = NULL, fill = "선택된 연도 수") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 4. 식품군 수준 검증 (보조 분석: p = 20 < n)
#    개별 식품 선택이 불안정 → 식품군 20개로 묶어 연도별 회귀 (성별·나이 보정)
#    매년 같은 방향 + 여러 해에서 유의한 식품군 = 일관된 신호
# ------------------------------------------------------------
library(broom)           # install.packages("broom")

grp_names <- c(g_01 = "곡류", g_02 = "감자·전분류", g_03 = "당류", g_04 = "두류",
               g_05 = "종실류", g_06 = "채소류", g_07 = "버섯류", g_08 = "과일류",
               g_09 = "해조류", g_11 = "양념류", g_12 = "유지류(식물)", g_13 = "기타(식물)",
               g_15 = "육류", g_16 = "난류", g_17 = "어패류", g_18 = "우유류",
               g_19 = "유지류(동물)", g_20 = "기타(동물)", g_21 = "음료류", g_22 = "주류")

grp_fit <- map_dfr(YEARS, function(yr) {
  d <- readRDS(paste0("knhanes_elderly_", yr, "_wide.rds"))
  g_cols <- grep("^g_", names(d), value = TRUE)
  f <- as.formula(paste("water ~ sex + age +", paste(g_cols, collapse = " + ")))
  tidy(lm(f, data = d), conf.int = TRUE) %>% mutate(year = yr)
})

grp_tbl <- grp_fit %>%
  filter(grepl("^g_", term)) %>%
  mutate(식품군 = grp_names[term]) %>%
  group_by(식품군) %>%
  summarise(coef_2022 = round(estimate[year == 2022], 3),
            coef_2023 = round(estimate[year == 2023], 3),
            coef_2024 = round(estimate[year == 2024], 3),
            유의한_해 = sum(p.value < 0.05),              # p < 0.05인 연도 수
            방향_일관 = n_distinct(sign(estimate)) == 1,   # 세 해 모두 같은 방향?
            .groups = "drop") %>%
  arrange(desc(유의한_해), desc(방향_일관))
print(grp_tbl, n = Inf)

grp_fit %>% filter(grepl("^g_", term)) %>%
  mutate(식품군 = grp_names[term]) %>%
  ggplot(aes(estimate, reorder(식품군, estimate), color = factor(year))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  position = position_dodge(width = 0.6)) +
  labs(title = "식품군별 음수량 관련 (성별·나이 보정, 95% 신뢰구간)",
       x = "계수 (log 섭취량 1단위당 컵)", y = NULL, color = "연도") +
  theme_minimal(base_family = FONT)


# ------------------------------------------------------------
# 저장
# ------------------------------------------------------------
write.csv(grp_tbl,   "stability_foodgroup.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cv_all,    "stability_cv.csv",    row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pca_all,   "stability_pca.csv",   row.names = FALSE, fileEncoding = "UTF-8")
write.csv(stability, "stability_lasso.csv", row.names = FALSE, fileEncoding = "UTF-8")