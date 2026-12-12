# パッケージの読み込み =========================================================
library(tidymodels)
library("kernlab")

# 前処理 =======================================================================
df <- read.arff("column_3C_weka.arff")

## サポートベクタマシン（RBFカーネル）について =================================
### seed値 = 1 -----------------------------------------------------------------
#### サポートベクタマシン（RBFカーネル）：パラメータ固定 =======================
# 訓練データとテストデータ（7:3）の作成
set.seed(1)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# サポートベクタマシン（RBFカーネル）の仕様定義（パラメータ固定）
rbfK_spec <- svm_rbf() %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec) %>%
  add_recipe(recipe)

# モデルを訓練
fit_model <- workflow %>%
  fit(data = trainData_spine)

# 訓練結果の概要
fit_model

fit_model %>%
  extract_fit_parsnip()

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#### サポートベクタマシン（RBFカーネル）：パラメータチューニング ===============
# 訓練データとテストデータ（7:3）の作成
set.seed(1)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# クロスバリデーションのデータセット分割を定義（k-分割交差検証)
cv_splits <- vfold_cv(trainData_spine,
                      v = 5, repeats = 4, # 5分割を4回
                      strata = class) # Speciesによる層別サンプリング

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# サポートベクタマシン（RBFカーネル）の仕様定義
rbfK_spec_tune <- svm_rbf(cost = tune(), rbf_sigma = tune()) %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# パラメータの探索範囲の設定
params <- rbfK_spec_tune %>%
  extract_parameter_set_dials() %>%
  update(cost = cost(c(-5, 15)),
         rbf_sigma = rbf_sigma(c(-15, 3)))

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec_tune) %>%
  add_recipe(recipe)

# ベイズサーチによる探索
tune_result <- tune_bayes(
  workflow,
  iter = 30,
  param_info = params, # 必要があれば指定
  resamples = cv_splits
)

# 探索結果の確認
tune_result
autoplot(tune_result)

# accuracy（正解率）による最適結果
best_params <- select_best(tune_result, metric = "accuracy")
best_params

# 最適パラメータでモデルを定義
fit_model <- workflow %>%
  finalize_workflow(best_params) %>%
  fit(data = trainData_spine)

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

### seed = 2004 ----------------------------------------------------------------
#### サポートベクタマシン（RBFカーネル）：パラメータ固定 =======================
# 訓練データとテストデータ（7:3）の作成
set.seed(2004)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# サポートベクタマシン（RBFカーネル）の仕様定義（パラメータ固定）
rbfK_spec <- svm_rbf() %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec) %>%
  add_recipe(recipe)

# モデルを訓練
fit_model <- workflow %>%
  fit(data = trainData_spine)

# 訓練結果の概要
fit_model

fit_model %>%
  extract_fit_parsnip()

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#### サポートベクタマシン（RBFカーネル）：パラメータチューニング ===============
# 訓練データとテストデータ（7:3）の作成
set.seed(2004)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# クロスバリデーションのデータセット分割を定義（k-分割交差検証)
cv_splits <- vfold_cv(trainData_spine,
                      v = 5, repeats = 4, # 5分割を4回
                      strata = class) # Speciesによる層別サンプリング

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# サポートベクタマシン（RBFカーネル）の仕様定義
rbfK_spec_tune <- svm_rbf(cost = tune(), rbf_sigma = tune()) %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# パラメータの探索範囲の設定
params <- rbfK_spec_tune %>%
  extract_parameter_set_dials() %>%
  update(cost = cost(c(-5, 15)),
         rbf_sigma = rbf_sigma(c(-15, 3)))

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec_tune) %>%
  add_recipe(recipe)

# ベイズサーチによる探索
tune_result <- tune_bayes(
  workflow,
  iter = 30,
  param_info = params, # 必要があれば指定
  resamples = cv_splits
)

# 探索結果の確認
tune_result
autoplot(tune_result)

# accuracy（正解率）による最適結果
best_params <- select_best(tune_result, metric = "accuracy")
best_params

# 最適パラメータでモデルを定義
fit_model <- workflow %>%
  finalize_workflow(best_params) %>%
  fit(data = trainData_spine)

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

### seed = 32912 ---------------------------------------------------------------
#### サポートベクタマシン（RBFカーネル）：パラメータ固定 =======================
# 訓練データとテストデータ（7:3）の作成
set.seed(32912)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# サポートベクタマシン（RBFカーネル）の仕様定義（パラメータ固定）
rbfK_spec <- svm_rbf() %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec) %>%
  add_recipe(recipe)

# モデルを訓練
fit_model <- workflow %>%
  fit(data = trainData_spine)

# 訓練結果の概要
fit_model

fit_model %>%
  extract_fit_parsnip()

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#### サポートベクタマシン（RBFカーネル）：パラメータチューニング ===============
# 訓練データとテストデータ（7:3）の作成
set.seed(32912)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# クロスバリデーションのデータセット分割を定義（k-分割交差検証)
cv_splits <- vfold_cv(trainData_spine,
                      v = 5, repeats = 4, # 5分割を4回
                      strata = class) # Speciesによる層別サンプリング

# レシピの定義
recipe <- recipe(class ~ . , data = trainData_spine, strata = class)

# サポートベクタマシン（RBFカーネル）の仕様定義
rbfK_spec_tune <- svm_rbf(cost = tune(), rbf_sigma = tune()) %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# パラメータの探索範囲の設定
params <- rbfK_spec_tune %>%
  extract_parameter_set_dials() %>%
  update(cost = cost(c(-5, 15)),
         rbf_sigma = rbf_sigma(c(-15, 3)))

# ワークフローの定義
workflow <- workflow() %>%
  add_model(rbfK_spec_tune) %>%
  add_recipe(recipe)

# ベイズサーチによる探索
tune_result <- tune_bayes(
  workflow,
  iter = 30,
  param_info = params, # 必要があれば指定
  resamples = cv_splits
)

# 探索結果の確認
tune_result
autoplot(tune_result)

# accuracy（正解率）による最適結果
best_params <- select_best(tune_result, metric = "accuracy")
best_params

# 最適パラメータでモデルを定義
fit_model <- workflow %>%
  finalize_workflow(best_params) %>%
  fit(data = trainData_spine)

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)
