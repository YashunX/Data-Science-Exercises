#タスク1と2
# データの読み込み (区切り文字はタブ)####
bodyfat <- read.delim("bodyfat.txt", sep = "\t", header = TRUE)
# データの概要を表示
str(bodyfat)
summary(bodyfat)

# 5-2
cor_matrix <- cor(bodyfat)
print(cor_matrix["Pct.BF", ])

# Density列とAbdomen列を除外
bodyfat_reduced <- subset(bodyfat, select = -c(Density,Abdomen))
cor_matrix <- cor(bodyfat_reduced)
print(cor_matrix["Pct.BF", ])

#5-add
library(tidymodels)
library(tidyverse)

# 訓練データとテストデータの分割
set.seed(1) # 再現性のための乱数シード
bodyfat_split <- initial_split(bodyfat_reduced, prop = 0.75)
train_data <- training(bodyfat_split)
test_data <- testing(bodyfat_split)

# レシピの作成
rec <- recipe(Pct.BF ~ ., data = train_data)

#全説明変数を使用した重回帰モデル############
lm_model <- linear_reg() %>%
  set_engine("lm")

lm_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(lm_model)

lm_fit <- lm_wf %>%
  fit(data = train_data)

lm_pred <- predict(lm_fit, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(lm_pred, truth = Pct.BF, estimate = .pred)
metrics(lm_pred, truth = Pct.BF, estimate = .pred)

#残差プロット　重回帰モデル
lm_pred <- lm_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(lm_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("重回帰（全部を説明変数にする）seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#ラッソ回帰モデル###########################
lasso_model <- linear_reg(penalty = tune(), mixture = 1) %>%
  set_engine("glmnet")

grid <- grid_regular(penalty(), levels = 50)
cv_folds <- vfold_cv(train_data, v = 10)

lasso_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(lasso_model)

tuned_lasso <- tune_grid(
  lasso_wf,
  resamples = cv_folds,
  grid = grid,
  control = control_grid(save_pred = TRUE)
)

autoplot(tuned_lasso)#探索結果の確認

best_lambda_lasso <- select_best(tuned_lasso, metric = "rmse")

final_lasso <- finalize_workflow(lasso_wf, best_lambda_lasso) %>%
  fit(data = train_data)

lasso_pred <- predict(final_lasso, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(lasso_pred, truth = Pct.BF, estimate = .pred)
metrics(lasso_pred, truth = Pct.BF, estimate = .pred)

#残差プロット　ラッソ回帰モデル
lasso_pred <- lasso_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(lasso_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("ラッソ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#リッジ回帰モデル#####################
ridge_model <- linear_reg(penalty = tune(), mixture = 0) %>%
  set_engine("glmnet")

ridge_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(ridge_model)

tuned_ridge <- tune_grid(
  ridge_wf,
  resamples = cv_folds,
  grid = grid,
  control = control_grid(save_pred = TRUE)
)

autoplot(tuned_ridge)#探索結果の確認

best_lambda_ridge <- select_best(tuned_ridge, metric = "rmse")

final_ridge <- finalize_workflow(ridge_wf, best_lambda_ridge) %>%
  fit(data = train_data)

ridge_pred <- predict(final_ridge, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(ridge_pred, truth = Pct.BF, estimate = .pred)
metrics(ridge_pred, truth = Pct.BF, estimate = .pred)

#残差プロット リッジ回帰モデル
ridge_pred <- ridge_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(ridge_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("リッジ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#タスク3####
library(tidymodels)
library(tidyverse)

#BMI列の追加#1ポンドは約0.454kg、1インチは2.54cm、BMIは体重/身長の二乗 cmをmにして計算する
new_bodyfat <- bodyfat_reduced %>%
  mutate(BMI = Weight * 0.454 / (Height * 2.54 / 100)^2) %>%
  select(-Weight, -Height)

# 訓練データとテストデータの分割
seed <- 1
set.seed(seed) # 再現性のための乱数シード
bodyfat_split <- initial_split(new_bodyfat, prop = 0.75)
train_data <- training(bodyfat_split)
test_data <- testing(bodyfat_split)

rec <- recipe(Pct.BF ~ . , data = train_data) %>%
  # 正規化の対象として、すべての数値説明変数を指定
  step_normalize(all_numeric_predictors())
#View(rec)
#正規化重回帰####
lm_model <- linear_reg() %>%
  set_engine("lm")

lm_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(lm_model)

lm_fit <- lm_wf %>%
  fit(data = train_data)

lm_pred <- predict(lm_fit, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(lm_pred, truth = Pct.BF, estimate = .pred)
metrics(lm_pred, truth = Pct.BF, estimate = .pred)

#残差プロット　重回帰モデル
lm_pred <- lm_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(lm_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("重回帰（全部を説明変数にする）seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#正規化ラッソ回帰モデル####
lasso_model <- linear_reg(penalty = tune(), mixture = 1) %>%
  set_engine("glmnet")

grid <- grid_regular(penalty(), levels = 50)
cv_folds <- vfold_cv(train_data, v = 10)

lasso_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(lasso_model)

tuned_lasso <- tune_grid(
  lasso_wf,
  resamples = cv_folds,
  grid = grid,
  control = control_grid(save_pred = TRUE)
)

autoplot(tuned_lasso)#探索結果の確認

best_lambda_lasso <- select_best(tuned_lasso, metric = "rmse")

final_lasso <- finalize_workflow(lasso_wf, best_lambda_lasso) %>%
  fit(data = train_data)

lasso_pred <- predict(final_lasso, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(lasso_pred, truth = Pct.BF, estimate = .pred)
metrics(lasso_pred, truth = Pct.BF, estimate = .pred)

#残差プロット　ラッソ回帰モデル
lasso_pred <- lasso_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(lasso_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("ラッソ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#正規化リッジ回帰モデル#####################
ridge_model <- linear_reg(penalty = tune(), mixture = 0) %>%
  set_engine("glmnet")

ridge_wf <- workflow() %>%
  add_recipe(rec) %>%
  add_model(ridge_model)

tuned_ridge <- tune_grid(
  ridge_wf,
  resamples = cv_folds,
  grid = grid,
  control = control_grid(save_pred = TRUE)
)

autoplot(tuned_ridge)#探索結果の確認

best_lambda_ridge <- select_best(tuned_ridge, metric = "rmse")

final_ridge <- finalize_workflow(ridge_wf, best_lambda_ridge) %>%
  fit(data = train_data)

ridge_pred <- predict(final_ridge, new_data = test_data) %>%
  bind_cols(test_data)

#残差評価
rsq_trad(ridge_pred, truth = Pct.BF, estimate = .pred)
metrics(ridge_pred, truth = Pct.BF, estimate = .pred)

#残差プロット リッジ回帰モデル
ridge_pred <- ridge_pred %>%
  mutate(residuals = Pct.BF - .pred)

ggplot(ridge_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("リッジ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#タスク4####
library(tidymodels)
library(tidyverse)
library(rsample)

# データの読み込みと前処理
baseball <- read_csv("../week-02/CL.csv") %>%
  mutate(生年月日 = parse_date(生年月日, format = "%Y.%m.%d"))  # 生年月日をDate型に変換

# データ分割 (訓練データ 75%, テストデータ 25%)
seed <- 1
set.seed(seed)
data_split <- initial_split(baseball, prop = 0.75)
train_data <- training(data_split)
test_data <- testing(data_split)
grid <- grid_regular(penalty(), levels = 50)
# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10)

# レシピ定義 (質的変数をダミー変数に変換, No. と name 列を除外, 生年月日から年を抽出)
recipe <- recipe(体重 ~ ., data = train_data) %>%
  step_dummy(チーム, ポジション, 投, 打, one_hot = FALSE) %>%
  step_rm(No., 選手名) %>%
  step_date(生年月日, features = c("year"), keep_original_cols = FALSE)  # birthから年を抽出
# モデル定義
lm_mod <- linear_reg() %>%
  set_mode("regression") %>%
  set_engine("lm")

lasso_mod <- linear_reg(penalty = tune(), mixture = 1) %>%
  set_mode("regression") %>%
  set_engine("glmnet")

ridge_mod <- linear_reg(penalty = tune(), mixture = 0) %>%
  set_mode("regression") %>%
  set_engine("glmnet")

# ワークフロー定義
lm_wf <- workflow() %>%
  add_model(lm_mod) %>%
  add_recipe(recipe)

lasso_wf <- workflow() %>%
  add_model(lasso_mod) %>%
  add_recipe(recipe)

ridge_wf <- workflow() %>%
  add_model(ridge_mod) %>%
  add_recipe(recipe)

# ラッソ回帰とリッジ回帰のパラメータチューニング
tune_lasso <- tune_grid(lasso_wf, resamples = cv_splits, grid = grid)
tune_ridge <- tune_grid(ridge_wf, resamples = cv_splits, grid = grid)

# 最適パラメータの選択 (RMSE最小)
best_lasso <- select_best(tune_lasso, metric = "rmse")
best_ridge <- select_best(tune_ridge, metric = "rmse")

# 最終モデルの定義
lasso_final <- finalize_workflow(lasso_wf, best_lasso)
ridge_final <- finalize_workflow(ridge_wf, best_ridge)

# モデルの学習 (訓練データのみ)
lm_fit <- lm_wf %>% fit(data = train_data)
lasso_fit <- lasso_final %>% fit(data = train_data)
ridge_fit <- ridge_final %>% fit(data = train_data)

# テストデータでの予測
lm_pred <- predict(lm_fit, new_data = test_data) %>% bind_cols(test_data)
lasso_pred <- predict(lasso_fit, new_data = test_data) %>% bind_cols(test_data)
ridge_pred <- predict(ridge_fit, new_data = test_data) %>% bind_cols(test_data)

# モデルの評価
rsq_trad(lm_pred, truth = 体重, estimate = .pred)
metrics(lm_pred, truth = 体重, estimate = .pred)

rsq_trad(lasso_pred, truth = 体重, estimate = .pred)
metrics(lasso_pred, truth = 体重, estimate = .pred)

rsq_trad(ridge_pred, truth = 体重, estimate = .pred)
metrics(ridge_pred, truth = 体重, estimate = .pred)

#残差プロット
#重回帰モデル
lm_pred <- lm_pred %>%
  mutate(residuals = 体重 - .pred)

ggplot(lm_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("重回帰（全部を説明変数にする）seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#ラッソ回帰モデル
lasso_pred <- lasso_pred %>%
  mutate(residuals = 体重 - .pred)

ggplot(lasso_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("ラッソ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")

#リッジ回帰モデル
ridge_pred <- ridge_pred %>%
  mutate(residuals = 体重 - .pred)

ggplot(ridge_pred, aes(x = .pred, y = residuals)) +
  geom_line(aes(y = 0.0), lty = 2) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(title = sprintf("リッジ回帰seed=%d",seed), x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")
