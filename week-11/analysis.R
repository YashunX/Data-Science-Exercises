#####
#タスク1-1
# パッケージのインスト−ル
#install.packages("GGally", dependencies = T)
library(GGally)
# install.packages("alr4", dependencies = T)
library(alr4)

# データの読み込みと変数の確認(1.1.1)
data(BGSgirls)
df <- BGSgirls
# データの列の確認(1.1.2)
str(df)

# 変数の関係を調べる(1.1.3)
cor(df)
ggpairs(data = df)

#タスク1-2
# 分析に無関係な列の削除(1.2.2)
df <- subset(x=df, select=-c(WT18, LG18, ST18, BMI18, Soma))

#タスク1-3
# install.packages("MLmetrics", dependencies = T)
library(MLmetrics)
# HT18と最も相関係数が高いHT9を説明変数にする単回帰分析(3.1)
sreg <- lm(formula = HT18 ~ HT9, data=df)
# 回帰モデルの要約結果(1.3.2)
summary(sreg)
# 誤差評価指標の出力(1.3.3) 下線部はモデルによる理論値
sprintf("R2= %.4f", R2_Score(sreg$fitted.values, df$HT18))
sprintf("RMSE= %.4f", RMSE(sreg$fitted.values, df$HT18))
sprintf("MAE = %.4f", MAE(sreg$fitted.values, df$HT18))
# グラフによる確認(1.3.4)
par(family= "HiraKakuProN-W3")
# 残差分析（理論値と残差）
plot(sreg, which=1, sub=sreg$call)

#タスク1-4
# 目的変数以外のすべての変数を説明変数とする重回帰分析(1.4.1)
mreg_all <- lm(formula = HT18 ~ . , data=df)
# 回帰モデルの要約結果(1.4.2)
summary(mreg_all)
# 誤差評価指標の出力(1.4.3)
sprintf("R2= %.4f", R2_Score(mreg_all$fitted.values, df$HT18))
sprintf("RMSE= %.4f", RMSE(mreg_all$fitted.values, df$HT18))
sprintf("MAE = %.4f", MAE(mreg_all$fitted.values, df$HT18))
# グラフによる確認(1.4.4)
par(family= "HiraKakuProN-W3")
# 残差分析（理論値と残差）
plot(mreg_all, which=1, sub=mreg_all$call)

#タスク1-5
# 最小モデル（切片だけのモデル）の作成(1.5.1)
mreg_null <- lm(formula = HT18 ~ 1, data=df)
summary(mreg_null)
plot(mreg_null, which=1)

# AICに基づく変数選択（ 最大からスタート） (1.5.2)
mreg_from_upper <- step(object = mreg_all, scope = list(lower=mreg_null, upper=mreg_all))

#1.5.3
summary(mreg_from_upper)

#1.5.4
#library(MLmetrics)
sprintf("R2= %.4f", R2_Score(mreg_from_upper$fitted.values, df$HT18))
sprintf("RMSE= %.4f", RMSE(mreg_from_upper$fitted.values, df$HT18))
sprintf("MAE = %.4f", MAE(mreg_from_upper$fitted.values, df$HT18))

#1.5.5
plot(mreg_from_upper, which=1, sub=mreg_from_upper$call)

#タスク1-6
# AICに基づく変数選択（ 最小からスタート） (1.6.1)
mreg_from_lower <- step(object = mreg_null, scope = list(lower=mreg_null, upper=mreg_all))
# 回帰モデルの要約結果(1.6.2)
summary(mreg_from_lower)
#1.6.3
sprintf("R2= %.4f", R2_Score(mreg_from_lower$fitted.values, df$HT18))
sprintf("RMSE= %.4f", RMSE(mreg_from_lower$fitted.values, df$HT18))
sprintf("MAE = %.4f", MAE(mreg_from_lower$fitted.values, df$HT18))
#1.6.4
# グラフによる確認(1.6.4)
par(family= "HiraKakuProN-W3")
# 残差分析（理論値と残差）
plot(mreg_from_lower, which=1, sub=mreg_from_lower$call)

ggplot(data = mreg_from_lower) +
  geom_point(aes(x=mreg_from_lower$fitted.values, y=df$HT18))

#####
#タスク2-1
# パッケージのインスト−ル
# install.packages("glmnet")
library(glmnet)
library(dplyr)
# 目的変数をyに、説明変数を行列Xに入れる(2.1.1)
y <- df$HT18
X <- select(df, -HT18) %>% as.matrix()

#タスク2-2
# ラッソ回帰（α=1)(2.2.1)
alpha <- 1
lasso <- glmnet(x = X, y = y, family="gaussian", alpha=alpha)
summary(lasso)
# 解パスの出力 (2.2.2)
plot(lasso, xvar = "lambda", label = T)
# 「k-分割交差検証」による交差検証(k=10)(2.2.3)
lasso_cv <- cv.glmnet(x = X, y = y, family="gaussian", alpha=alpha, nfolds=10)
lasso_cv$lambda.1se
lasso_cv$lambda.min
plot(lasso_cv)
# lambda=lambda.minのときの係数
coef(lasso_cv, s = "lambda.min")

# lambda=lambda.minのときの理論値を求めて残差評価(2.2.4)
# lambda=lambda.minのときの理論値
yhat <- predict(lasso_cv, newx = X, s = "lambda.min")
# 残差評価
sprintf("R2= %.4f", R2_Score(yhat, y))
sprintf("RMSE= %.4f", RMSE(yhat, y))
sprintf("MAE= %.4f", MAE(yhat, y))
# 残差グラフ
par(family= "HiraKakuProN-W3")
plot(x = yhat, y = y - yhat, xlab = "理論値", ylab = "残差")
abline(h = 0.0, lty = 3)

#タスク2-3
# リッジ回帰（α=0)(2.3.1)
alpha <- 0
ridge <- glmnet(x = X, y = y, family="gaussian", alpha=alpha)
summary(ridge)

# 2-3-2 正則化パラメータ（λ）によって、推定する係数がどのように変化するのか、解パスのグラフを出力
plot(ridge, xvar = "lambda", label = TRUE)

# 2-3-3 cv.glmnet関数を用いて、k-分割交差検証(k=10)による交差検証を行う
ridge_cv <- cv.glmnet(x = X, y = y, family = "gaussian", alpha = alpha, nfolds = 10)
lambda_1se <- ridge_cv$lambda.1se
lambda_min <- ridge_cv$lambda.min
plot(ridge_cv)

# lambda.1seとlambda.minの値を取得し、グラフの点線と比較
lambda_1se
lambda_min

# 2-3-4 predict関数を用いて、すべてのデータに対する、lambda=lambda.minのときの理論値を求める
yhat <- predict(ridge_cv, newx = X, s = "lambda.min")

# 理論値と観測値との残差を求めて、残差評価
sprintf("R2= %.4f", R2_Score(yhat, y))
sprintf("RMSE= %.4f", RMSE(yhat, y))
sprintf("MAE= %.4f", MAE(yhat, y))

# 残差グラフ
par(family = "HiraKakuProN-W3")
plot(x = yhat, y = y - yhat, xlab = "理論値", ylab = "残差")
title(main = "NE23-1144A")
abline(h = 0.0, lty = 3)
#####

#タスク3
#3-1
# ライブラリのインストール
# install.packages("tidymodels",  dependencies = T)
library(tidymodels)
library(tidyverse)

data(BGSgirls)
df <- BGSgirls %>% as.tibble()
df <- subset(x=df, select=-c(WT18, LG18, ST18, BMI18))

# モデルの定義（線形回帰）
lm_mod <- linear_reg () %>%
  set_mode(mode = "regression") %>% # 回帰
  set_engine("lm") # lm : 線形回帰

# モデルフィッティング
lm_fit <-
  lm_mod %>% # 線形回帰モデル
  fit(HT18 ~ . , data = df)

# これまでのlmと同じ情報を出したい
lm_fit %>% pluck("fit") %>% summary()

# データ全体で結果を評価
lm_result <- predict(lm_fit, new_data = df) %>%
  bind_cols(df)
head(lm_result)

# 評価指標
rsq_trad(lm_result, truth = HT18, estimate = .pred)
metrics(lm_result, truth = HT18, estimate = .pred)

# 理論値と残差のグラフ
lm_result %>%
  ggplot() +
  geom_line(aes(x = HT18, y = 0.0), lty = 2) +
  geom_point(aes(x = .pred, y = HT18 - .pred), alpha = 0.5) +
  geom_smooth(aes(x = .pred, y = HT18 - .pred)) +
  labs(title = "重回帰分析（全部を説明変数にする）", x = "理論値", y = "残差") +
  theme_gray (base_family = "HiraKakuPro-W3")

#3-2 3-3
# ラッソ回帰(3.2.1)
alpha <- 1
lasso_mod <- linear_reg (penalty = lasso_cv$lambda.min, mixture = alpha) %>%
  set_mode(mode = "regression") %>% # 回帰
  set_engine("glmnet") # glmnet

lasso_fit <-
  lasso_mod %>% # ラッソ回帰モデル
  fit(HT18 ~ . , data = df)
# 結果の確認(3.2.2)
lasso_fit
tidy(lasso_fit)

# データ全体で結果を評価
lasso_result <- predict(lasso_fit, new_data = df) %>%
  bind_cols(df)
head(lasso_result)

# 評価指標
rsq_trad(lasso_result, truth = HT18, estimate = .pred)
metrics(lasso_result, truth = HT18, estimate = .pred)

# 理論値と残差のグラフ（省略）
lasso_result %>%
  ggplot() +
  geom_line(aes(x = HT18, y = 0.0), lty = 2) +
  geom_point(aes(x = .pred, y = HT18 - .pred), alpha = 0.5) +
  geom_smooth(aes(x = .pred, y = HT18 - .pred)) +
  labs(title = "ラッソ回帰（全部を説明変数にする）", x = "理論値", y = "残差") +
  theme_gray (base_family = "HiraKakuPro-W3")

# リッジ回帰(3.3.1)
ridge_mod <- linear_reg(penalty = lambda_min, mixture = 0) %>%
  set_mode(mode = "regression") %>%
  set_engine("glmnet")

ridge_fit <-
  ridge_mod %>% # ラッソ回帰モデル
  fit(HT18 ~ . , data = df)
# 結果の確認
ridge_fit
tidy(ridge_fit)

# データ全体で結果を評価
ridge_result <- predict(ridge_fit, new_data = df) %>%
  bind_cols(df)
head(ridge_result)

# 評価指標
rsq_trad(ridge_result, truth = HT18, estimate = .pred)
metrics(ridge_result, truth = HT18, estimate = .pred)

# 理論値と残差のグラフ
ridge_result %>%
  ggplot() +
  geom_line(aes(x = HT18, y = 0.0), lty = 2) +
  geom_point(aes(x = .pred, y = HT18 - .pred), alpha = 0.5) +
  geom_smooth(aes(x = .pred, y = HT18 - .pred)) +
  labs(title = "リッジ回帰（全部を説明変数にする）", x = "理論値", y = "残差") +
  theme_gray (base_family = "HiraKakuPro-W3")
#####

#タスク4
# install.packages("rsample")
library(rsample)
# 訓練データ75%、テストデータ25%に分ける
set.seed(1) # 乱数のシードを変えると結果が変わる
data_split <- initial_split(df, prop = 0.75)
train_data <- training(data_split)
test_data <- testing(data_split)
# クロスバリデーションのデータセット分割を定義（k-分割交差検証 (k=10))
cv_splits <- vfold_cv(train_data, v=10)
# パラメータpenaltyを探索するように指定
alpha = 1
lasso_mod <- linear_reg (penalty = tune(), mixture = alpha) %>%
  set_mode(mode = "regression") %>% # 回帰
  set_engine("glmnet") # glmnet
# パラメータの探索範囲の確認
lasso_mod %>%
  extract_parameter_set_dials()  %>%
  extract_parameter_dials("penalty")
# レシピの定義
recipe <- recipe(HT18 ~ . , data = train_data)
# ワークフローの定義
lasso_workflow <- workflow() %>%
  add_recipe(recipe) %>%
  add_model(lasso_mod)
# グリッドサーチによる探索
tune_result <- tune_grid(
  lasso_workflow,
  grid = 100,
  resamples = cv_splits
)
# 探索結果の確認
tune_result
autoplot(tune_result)
# RMSEによる最適結果
best_params <- select_best(tune_result, metric = "rmse")
best_params
# 最適パラメータでモデルを定義
lasso_final <- finalize_workflow(lasso_workflow, best_params)
lasso_final_fit <- fit(lasso_final, data = train_data)
tidy(lasso_final_fit)
# データ全体で結果を評価
lasso_result <- predict(lasso_final_fit, new_data = df) %>%
  bind_cols(df)
head(lasso_result)
# 評価指標
rsq_trad(lasso_result, truth = HT18, estimate = .pred)
metrics(lasso_result, truth = HT18, estimate = .pred)
# グラフによる残差確認（省略）
ぐ

#####

#タスク5
# データの読み込み (区切り文字はタブ)
bodyfat <- read.delim("bodyfat.txt", sep = "\t", header = TRUE)
bodyfat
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
  labs(title = "重回帰（全部を説明変数にする）", x = "理論値", y = "残差") +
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
  labs(title = "ラッソ回帰", x = "理論値", y = "残差") +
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
  labs(title = "リッジ回帰", x = "理論値", y = "残差") +
  theme_gray(base_family = "HiraKakuPro-W3")
