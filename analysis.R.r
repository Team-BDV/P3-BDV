# ============================================================
# Project 3 · Data 2 — 장면 3~6: 식이패턴 · 모델 비교 · 식품 · 검증
# 입력: knhanes_elderly_2024_wide.rds, food_lookup.rds, dish_lookup.rds
# y = 맹물 섭취량(컵)
#   ※ 총수분은 음식 수분(= X에서 계산된 값)을 포함하므로 y로 쓰면 leakage
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(glmnet)          # install.packages("glmnet") 필요하면

FONT <- "AppleGothic"
YEAR <- 2024             # 다른 연도로 바꾸면 그대로 반복 (선택 안정성용)
set.seed(2026)


# ------------------------------------------------------------
# 0. 데이터 준비
# ------------------------------------------------------------
dat <- readRDS(paste0("knhanes_elderly_", YEAR, "_wide.rds"))

x_cols <- grep("^(f|d)_", names(dat), value = TRUE)   # 재료 + 음식
X <- as.matrix(dat[, x_cols])
y <- dat$water
n <- nrow(X); p <- ncol(X)
cat("n =", n, "/ p =", p, "\n")

# 코드 → 이름 (해석용)
food_lookup <- readRDS("food_lookup.rds")
dish_lookup <- readRDS("dish_lookup.rds")
name_tbl <- bind_rows(
  food_lookup %>% transmute(var = paste0("f_", fcode), name = paste0("[재료] ", fname), fgrp),
  dish_lookup %>% group_by(dcode) %>% slice(1) %>% ungroup() %>%
    transmute(var = paste0("d_", dcode), name = paste0("[음식] ", dname), fgrp = NA_character_)
) %>% distinct(var, .keep_all = TRUE)


# ============================================================
# 장면 3. 식이패턴 — PCA
# ============================================================
pca <- prcomp(X, center = TRUE, scale. = TRUE)

# 3-1. Scree plot (앞 20개 PC)
ve <- tibble(PC = 1:20, var_exp = (pca$sdev^2 / sum(pca$sdev^2))[1:20])

ggplot(ve, aes(PC, var_exp)) +
  geom_line() + geom_point() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = paste0("Scree plot (", YEAR, ", p = ", p, ")"),
       x = "Principal component", y = "설명된 분산 비율") +
  theme_minimal(base_family = FONT)

# 3-2. Loading 상위 10개 (PC1~PC3) → 패턴 이름 붙이기
top_load <- as_tibble(pca$rotation[, 1:3], rownames = "var") %>%
  pivot_longer(-var, names_to = "PC", values_to = "loading") %>%
  group_by(PC) %>%
  slice_max(abs(loading), n = 10) %>%
  ungroup() %>%
  left_join(name_tbl, by = "var")
print(top_load, n = Inf)

ggplot(top_load, aes(loading, reorder(name, loading), fill = loading > 0)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ PC, scales = "free_y") +
  labs(title = "PC별 loading 상위 10개", x = "Loading", y = NULL) +
  theme_minimal(base_family = FONT)

# 3-3. Score plot (PC1 vs PC2), 음수량으로 색칠
scores <- tibble(PC1 = pca$x[, 1], PC2 = pca$x[, 2], water = y)

ggplot(scores, aes(PC1, PC2, color = water)) +
  geom_point(alpha = 0.6, size = 1) +
  scale_color_viridis_c(name = "물 (컵)") +
  labs(title = "식이패턴 score plot (음수량으로 색칠)") +
  theme_minimal(base_family = FONT) +
  coord_cartesian(xlim = c(-15, 5), ylim = c(-10, 15))

# PC score와 음수량의 상관 (어떤 패턴이 음수량과 관련 있나)
cor_pc <- tibble(PC = paste0("PC", 1:10),
                 cor_with_water = round(cor(pca$x[, 1:10], y)[, 1], 2))
cor_pc

# 3-4. (참고) 식품군 20개 PCA — 해석 보조용 (p < n이라 메인 분석 아님)
grp_names <- c(g_01 = "곡류", g_02 = "감자·전분류", g_03 = "당류", g_04 = "두류",
               g_05 = "종실류", g_06 = "채소류", g_07 = "버섯류", g_08 = "과일류",
               g_09 = "해조류", g_11 = "양념류", g_12 = "유지류(식물)", g_13 = "기타(식물)",
               g_15 = "육류", g_16 = "난류", g_17 = "어패류", g_18 = "우유류",
               g_19 = "유지류(동물)", g_20 = "기타(동물)", g_21 = "음료류", g_22 = "주류")

g_cols <- grep("^g_", names(dat), value = TRUE)
pca_g  <- prcomp(dat[, g_cols], center = TRUE, scale. = TRUE)

summary(pca_g)$importance[2, 1:5]                      # 앞 5개 PC 설명 비율

load_g <- as_tibble(round(pca_g$rotation[, 1:3], 2), rownames = "var") %>%
  mutate(식품군 = grp_names[var]) %>%
  select(식품군, PC1, PC2, PC3)
print(load_g, n = Inf)

load_long <- load_g %>%
  pivot_longer(PC1:PC3, names_to = "PC", values_to = "loading") %>%
  mutate(식품군 = factor(식품군, levels = load_g$식품군[order(load_g$PC2)]))   # PC2 순으로 정렬

ggplot(load_long, aes(PC, 식품군, fill = loading)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", loading)), size = 3.2, family = FONT) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-0.5, 0.5), name = "Loading") +
  scale_x_discrete(labels = c(PC1 = "PC1\n식사량 (15.1%)",
                              PC2 = "PC2\n한식 vs 서구식 (7.4%)",
                              PC3 = "PC3\n고기·술 vs 건강식 (6.4%)")) +
  labs(title = "(참고) 식품군 PCA loading", x = NULL, y = NULL) +
  theme_minimal(base_family = FONT) +
  theme(panel.grid = element_blank())

# ============================================================
# 장면 4. 패턴 vs 특정 식품 — PCR / Ridge / Lasso / Elastic net
#   모두 같은 10-fold로 CV MSE 비교
# ============================================================
K <- 10
foldid <- sample(rep(1:K, length.out = n))

# 4-1. PCR (fold마다 train에서 PCA → 앞 m개 PC로 회귀)
max_m <- 50
pcr_err <- matrix(NA, K, max_m)
for (k in 1:K) {
  tr   <- foldid != k
  keep <- apply(X[tr, ], 2, sd) > 0                    # train에서 상수인 열 제외
  pc   <- prcomp(X[tr, keep], center = TRUE, scale. = TRUE, rank. = max_m)
  S_tr <- pc$x
  S_te <- predict(pc, X[!tr, keep])
  for (m in 1:max_m) {
    fit  <- lm.fit(cbind(1, S_tr[, 1:m, drop = FALSE]), y[tr])
    pred <- cbind(1, S_te[, 1:m, drop = FALSE]) %*% fit$coefficients
    pcr_err[k, m] <- mean((y[!tr] - pred)^2)
  }
}
pcr_cv <- colMeans(pcr_err)
best_m <- which.min(pcr_cv)

ggplot(tibble(m = 1:max_m, mse = pcr_cv), aes(m, mse)) +
  geom_line() + geom_point(size = 1) +
  geom_vline(xintercept = best_m, linetype = "dashed") +
  labs(title = paste0("PCR: 사용한 PC 개수별 CV MSE (최적 = ", best_m, "개)"),
       x = "PC 개수 (m)", y = "CV MSE") +
  theme_minimal(base_family = FONT)

# 4-2. Ridge / Lasso / Elastic net
cv_ridge <- cv.glmnet(X, y, alpha = 0,   foldid = foldid)
cv_lasso <- cv.glmnet(X, y, alpha = 1,   foldid = foldid)
cv_enet  <- cv.glmnet(X, y, alpha = 0.5, foldid = foldid)

# 4-3. 비교표 (Null = 평균으로만 예측한 기준선)
null_mse <- mean(sapply(1:K, function(k) mean((y[foldid == k] - mean(y[foldid != k]))^2)))

cv_tbl <- tibble(
  model  = c("Null (평균)", paste0("PCR (m=", best_m, ")"), "Ridge", "Lasso", "Elastic net (α=0.5)"),
  cv_mse = c(null_mse, min(pcr_cv), min(cv_ridge$cvm), min(cv_lasso$cvm), min(cv_enet$cvm)),
  n_vars = c(0, best_m,
             p,
             sum(coef(cv_lasso, s = "lambda.min")[-1] != 0),
             sum(coef(cv_enet,  s = "lambda.min")[-1] != 0))
) %>%
  mutate(improve_vs_null = 1 - cv_mse / null_mse)
cv_tbl

ggplot(cv_tbl, aes(reorder(model, -cv_mse), cv_mse)) +
  geom_col(fill = "#4C78A8") +
  geom_text(aes(label = round(cv_mse, 2)), vjust = -0.4, family = FONT) +
  labs(title = "모델별 10-fold CV MSE (낮을수록 좋음)", x = NULL, y = "CV MSE") +
  theme_minimal(base_family = FONT)


# ============================================================
# 장면 5. 구체적으로 어떤 식품/음식? — Lasso 선택 결과 (탐색적)
#   lambda.1se는 0개 선택 (= 평균만으로 예측해도 오차 범위 안) → 확실한 개별 식품 없음
#   그래서 CV 오차가 최소인 lambda.min 기준으로 '탐색적으로' 확인
# ============================================================
lasso_coef <- coef(cv_lasso, s = "lambda.min")
cat("lambda.1se 선택 변수 수:", sum(coef(cv_lasso, s = "lambda.1se")[-1] != 0), "\n")
sel <- tibble(var = rownames(lasso_coef)[-1], coef = as.numeric(lasso_coef)[-1]) %>%
  filter(coef != 0) %>%
  left_join(name_tbl, by = "var") %>%
  arrange(desc(abs(coef)))
cat("Lasso (lambda.min) 선택 변수 수:", nrow(sel), "\n")
print(sel, n = 30)

ggplot(head(sel, 20), aes(coef, reorder(name, coef), fill = coef > 0)) +
  geom_col(show.legend = FALSE) +
  labs(title = "Lasso가 선택한 식품·음식 (lambda.min, 탐색적)",
       subtitle = "+ : 많이 먹을수록 물을 더 마심 / - : 덜 마심",
       x = "계수 (log 섭취량 1단위당 컵)", y = NULL) +
  theme_minimal(base_family = FONT)


# ============================================================
# 장면 6. 검증 — 성별·나이 보정 후에도 남나?
#   sex, age는 penalty.factor = 0 → 항상 모델에 포함
# ============================================================
X_adj <- cbind(sex = dat$sex, age = dat$age, X)
pf    <- c(0, 0, rep(1, p))

cv_adj <- cv.glmnet(X_adj, y, alpha = 1, foldid = foldid, penalty.factor = pf)

adj_coef <- coef(cv_adj, s = "lambda.min")
sel_adj <- tibble(var = rownames(adj_coef)[-1], coef_adj = as.numeric(adj_coef)[-1]) %>%
  filter(coef_adj != 0, !var %in% c("sex", "age")) %>%
  left_join(name_tbl, by = "var")

compare_sel <- full_join(sel %>% select(var, name, coef),
                         sel_adj %>% select(var, name, coef_adj),
                         by = c("var", "name")) %>%
  mutate(status = case_when(!is.na(coef) & !is.na(coef_adj) ~ "보정 후에도 유지",
                            !is.na(coef) &  is.na(coef_adj) ~ "보정 후 탈락",
                            TRUE                             ~ "보정 후 새로 선택"))
count(compare_sel, status)
print(compare_sel %>% arrange(status, desc(abs(coalesce(coef, coef_adj)))), n = 40)

# 보정 모델에서 sex, age 계수
adj_coef[c("sex", "age"), ]


# ------------------------------------------------------------
# 저장 (노션·팀원 공유용)
# ------------------------------------------------------------
write.csv(top_load,    paste0("pca_top_loadings_", YEAR, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cor_pc,      paste0("pca_cor_water_",    YEAR, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cv_tbl,      paste0("cv_compare_",       YEAR, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(sel,         paste0("lasso_selected_",   YEAR, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(compare_sel, paste0("lasso_adjusted_",   YEAR, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")