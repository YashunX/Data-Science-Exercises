#タスク1####
# irisの数値データを主成分分析
iris_pca_res <- prcomp(iris[,1:4])
# 結果の出力
iris_pca_res
# 結果の要約の出力
summary(iris_pca_res)
# 主成分分析の結果の２次元表示(ggfortifyを使用）
#install.packages("ggfortify", dependencies = T)
library(ggfortify)
autoplot(iris_pca_res,
         data = iris,
         color = 'Species',
         loadings = T,
         loadings.label = T,
         loadings.colour = 'blue',
         loadings.label.size = 3)

#タスク2####
show_model_info("decision_tree")
#2-2,2-3####
#データの分割
library(dplyr)
library(parsnip)
library(workflows)
library(tidymodels)
library(tidyverse)
library(rsample)
library(rpart.plot)

set.seed(1)
data_split <- initial_split(iris, prop = 0.7, strata = Species)
train_data <- training(data_split)
test_data <- testing(data_split)

#決定木モデルの仕様を定義（パラメータ固定）
dtree_spec <- decision_tree(tree_depth = 5, min_n = 3) %>%
  set_mode("classification") %>%
  set_engine("rpart")

#レシピ作成
recipe <- recipe(Species ~ ., data = train_data)

#ワークフロー定義
workflow <- workflow() %>%
  add_model(dtree_spec) %>%
  add_recipe(recipe)

#モデル訓練
fit_model <- workflow %>%
  fit(data = train_data)

#訓練結果の概要
fit_model
train_pred <- augment(fit_model, new_data = train_data)

train_accuracy <- train_pred %>%
  metrics(truth = Species, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat <- train_pred %>%
  conf_mat(truth = Species, estimate = .pred_class)

train_accuracy
train_conf_mat

#テストデータをつかって分類予測
test_pred <- predict(fit_model, test_data) %>%
  bind_cols(test_data)

test_accuracy <- test_pred %>% #正解率
  metrics(truth = Species, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>% #混合行列
  conf_mat(truth = Species, estimate = .pred_class)

test_accuracy
test_conf_mat

# 決定木モデル構造のグラフ化
dtree_model <- extract_fit_parsnip(fit_model)
rpart.plot(dtree_model$fit, roundint = FALSE, cex = 0.7)

#2-4,2-5####
# タスク2-2, 2-3と共通するものは省略
# クロスバリデーションのデータセット分割を定義（k-分割交差検証)
cv_splits <- vfold_cv(train_data,
                      v = 5, repeats = 4, # 5分割を4回
                      strata = Species) # Speciesによる層別サンプリング

# 決定木モデルの仕様を定義（パラメータチューニング）
dtree_spec_tune <- decision_tree(tree_depth = tune(), min_n = tune()) %>%
  set_mode("classification") %>%
  set_engine("rpart")

# パラメータの探索範囲の設定
params <- dtree_spec_tune %>%
  extract_parameter_set_dials() %>%
  update(tree_depth = tree_depth(c(2, 10)),
         min_n = min_n(c(2, 10)))

# ワークフローの定義
workflow <- workflow() %>%
  add_model(dtree_spec_tune) %>%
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
  fit(data = train_data)

# 訓練データでの予測
fit_model

fit_model %>%
  extract_fit_parsnip()

train_pred <- augment(fit_model, new_data = train_data)

train_pred %>%
  accuracy(truth = Species, estimate = .pred_class)

#train_pred %>%
#  conf_mat(truth = Species, estimate = .pred_class) # %>%  autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, test_data) %>%
  bind_cols(test_data)
# 分類予測の性能評価
test_pred %>%
  accuracy(truth = Species, estimate = .pred_class)

test_accuracy <- test_pred %>% #正解率
  metrics(truth = Species, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>% #混合行列
  conf_mat(truth = Species, estimate = .pred_class)

test_accuracy#正解率
test_conf_mat#混合行列

# 決定木モデル構造のグラフ化
dtree_model <- extract_fit_parsnip(fit_model)
rpart.plot(dtree_model$fit, roundint = FALSE, cex = 0.7)

#タスク3####
show_model_info("mlp")
#タスク3-3FALSE####
#install.packages(c("NeuralNetTools"), dependencies = T)
library(NeuralNetTools)
library(tidymodels)

# 途中略#分割はタスク2でやった

# MLPの仕様を定義（パラメータ固定：デフォルト）
mlp_spec <-  mlp(
  hidden_units = 5,
  penalty = 0.1,
  epochs = 100
) %>%
  set_mode("classification") %>%
  set_engine("nnet", lineout = F) # 分類問題のときにはlineout=F

#ワークフロー定義
workflow<- workflow() %>%
  add_model(mlp_spec) %>%
  add_recipe(recipe)

# ベイズサーチによる探索
tune_result <- tune_bayes(
  workflow,
  iter = 30,
  #param_info = params, # 必要があれば指定
  resamples = cv_splits
)

#探索結果
autoplot(tune_result)#探索結果
best_params <- select_best(tune_result, metric = "accuracy")
best_params#最適な正解率

## 最適パラメータでモデルを定義
fit_model <- workflow %>%
  finalize_workflow(best_params) %>%
  fit(data = train_data)

# 訓練データで予測
train_pred <- predict(fit_model, train_data) %>%
  bind_cols(test_data)

train_accuracy <- train_pred %>%
  metrics(truth = Species, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat <- train_pred %>%
  conf_mat(truth = Species, estimate = .pred_class)

train_accuracy#正解率
train_conf_mat#混合行列

# テストデータで予測
test_pred <- predict(fit_model, test_data) %>%
  bind_cols(test_data)

test_accuracy <- test_pred %>%
  metrics(truth = Species, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>%
  conf_mat(truth = Species, estimate = .pred_class)

test_accuracy#正解率
test_conf_mat#混合行列

# MLPのグラフ化
mlp_model <- extract_fit_engine(fit_model)
plotnet(mlp_model)

#タスク3-3TRUE####
library(tidymodels)
library(NeuralNetTools)
library(tune)

# データの分割
seed <- 1
set.seed(seed) # 再現性のための乱数シード
iris_split <- initial_split(iris, prop = 0.70, strata = Species)
train_data <- training(iris_split)
test_data <- testing(iris_split)

# MLPモデルの仕様を定義（パラメータ固定：デフォルト）
mlp_spec <- mlp(
  hidden_units = 5,
  penalty = 0.1,
  epochs = 1000
) %>%
  set_mode("classification") %>%
  set_engine("nnet", linout = FALSE)

# ワークフローの設定
mlp_workflow <- workflow() %>%
  add_model(mlp_spec) %>%
  add_formula(Species ~ .)

# 訓練データでモデルを学習
mlp_fit <- mlp_workflow %>%
  fit(data = train_data)

# テストデータに対して分類を行う
mlp_predictions <- predict(mlp_fit, new_data = test_data) %>%
  bind_cols(test_data)

# 分類の正解率と混同行列を確認
mlp_metrics <- mlp_predictions %>%
  metrics(truth = Species, estimate = .pred_class)

mlp_conf_mat <- mlp_predictions %>%
  conf_mat(truth = Species, estimate = .pred_class)

print(mlp_metrics)
print(mlp_conf_mat)

# 交差検証のデータセット分割をk = 5、繰り返し = 4で定義
cv_splits <- vfold_cv(train_data, v = 5, repeats = 4)

prams <- parameters(mlp_model)
# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  mlp_workflow,
  iter = 30,
  param_info = params,
  resamples = cv_splits
)

# 最良モデルの確認
best_params <- select_best(tune_result, "accuracy")
final_mlp_spec <- finalize_model(mlp_spec, best_params)

# 最良モデルで再度学習
final_mlp_fit <- workflow() %>%
  add_model(final_mlp_spec) %>%
  add_formula(Species ~ .) %>%
  fit(data = train_data)

# テストデータに対する分類
final_mlp_predictions <- predict(final_mlp_fit, new_data = test_data) %>%
  bind_cols(test_data)

# 最良モデルの正解率と混同行列を確認
final_mlp_metrics <- final_mlp_predictions %>%
  metrics(truth = Species, estimate = .pred_class)

final_mlp_conf_mat <- final_mlp_predictions %>%
  conf_mat(truth = Species, estimate = .pred_class)

print(final_mlp_metrics)
print(final_mlp_conf_mat)

# MLPのグラフ化
mlp_model <- extract_fit_engine(final_mlp_fit)
plotnet(mlp_model)

#タスク4TRUE####
library(RWeka)
library(dplyr)
library(parsnip)
library(workflows)
library(tidymodels)
library(tidyverse)
library(rsample)
library(rpart.plot)
library(yardstick)

# データの読み込み
df <- read.arff("column_3C_weka.arff")

# 変数の確認
str(df)
summary(df)

# 数値型の列のみを抽出
df_numeric <- subset(df, select = -class)

# 相関行列の計算と表示
cor_matrix <- cor(df_numeric)
print(cor_matrix)
# データ分割 (訓練データ 70%, テストデータ 30%)
set.seed(1)
data_split <- initial_split(df, prop = 0.7)
train_data <- training(data_split)
test_data <- testing(data_split)
recipe <- recipe(class ~ ., data = train_data, strata = class)

# モデルの例として決定木を使用
model <- decision_tree() %>%
  set_engine("rpart") %>%
  set_mode("classification")

# ワークフローの作成
workflow <- workflow() %>%
  add_model(model) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10)

# モデルチューニング
best_params <- list(tree_depth = 5)

# 最適パラメータでモデルを定義
final_wf <- finalize_workflow(workflow, best_params)

# 最終モデルの学習
final_fit <- final_wf %>%
  fit(data = train_data)

# --- 訓練データの評価 ---

train_pred <- predict(final_fit, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy <- train_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat <- train_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(train_accuracy)
print(train_conf_mat)

# --- テストデータの評価 ---

test_pred <- predict(final_fit, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy <- test_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(test_accuracy)
print(test_conf_mat)

# 決定木モデル構造のグラフ化
rpart.plot(final_fit %>% extract_fit_engine(), roundint = FALSE, cex = 0.7)

# MLP-------
library(tidymodels)
library(NeuralNetTools)
library(tune)
library(dials)
library(RWeka)

# データの読み込み
df <- read.arff("column_3C_weka.arff")

# データの分割 (訓練データ 70%, テストデータ 30%)
set.seed(1)
data_split <- initial_split(df, prop = 0.70, strata = class)
train_data <- training(data_split)
test_data <- testing(data_split)

# レシピの作成 (前処理)
recipe <- recipe(class ~ ., data = train_data) %>%
  step_center(all_numeric_predictors()) %>%
  step_scale(all_numeric_predictors())

# MLPモデルの仕様を定義 (hidden_units と penalty をチューニング)
mlp_spec <- mlp(
  hidden_units = tune(),
  penalty = tune(),
  epochs = 1000
) %>%
  set_mode("classification") %>%
  set_engine("nnet", linout = FALSE)

# ワークフローの設定
mlp_workflow <- workflow() %>%
  add_model(mlp_spec) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割を定義 (k=5, 4回繰り返し)
cv_splits <- vfold_cv(train_data, v = 5, repeats = 4, strata = class)

# パラメータの範囲を定義
params <- parameters(
  hidden_units(c(2, 10)),
  penalty()
)

# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  mlp_workflow,
  resamples = cv_splits,
  iter = 30,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE),
  param_info = params
)

# 探索結果の確認
tune_result
autoplot(tune_result)

# 最適なハイパーパラメータの選択 (accuracy 最大)
best_params <- select_best(tune_result, metric = "accuracy")
best_params
final_mlp_spec <- finalize_model(mlp_spec, best_params)

# 最良モデルで再度学習
final_workflow <- workflow() %>%
  add_model(final_mlp_spec) %>%
  add_recipe(recipe)

final_mlp_fit <- final_workflow %>%
  fit(data = train_data)

# テストデータに対する分類
final_mlp_predictions <- predict(final_mlp_fit, new_data = test_data) %>%
  bind_cols(test_data)

# 最良モデルの正解率と混同行列を確認
final_mlp_metrics <- final_mlp_predictions %>%
  metrics(truth = class, estimate = .pred_class)

final_mlp_conf_mat <- final_mlp_predictions %>%
  conf_mat(truth = class, estimate = .pred_class)

print(final_mlp_metrics)
print(final_mlp_conf_mat)

# MLPのグラフ化
mlp_model <- extract_fit_engine(final_mlp_fit)
plotnet(mlp_model)

# 週次課題####
# 主成分分析-------
library(RWeka)
library(dplyr)
library(parsnip)
library(workflows)
library(tidymodels)
library(tidyverse)
library(rsample)
library(rpart.plot)
library(yardstick)

# データの読み込み
df <- read.arff("column_3C_weka.arff")

# データ分割 (訓練データ 70%, テストデータ 30%)
set.seed(1)
data_split <- initial_split(df, prop = 0.7)
train_data <- training(data_split)
test_data <- testing(data_split)

# 決定木モデルの仕様を定義 (tree_depth と min_n をチューニング)
dtree_spec <- decision_tree(
  cost_complexity = tune(),
  tree_depth = tune(),
  min_n = tune()
) %>%
  set_mode("classification") %>%
  set_engine("rpart")

# レシピ作成 (主成分分析を追加)
recipe <- recipe(class ~ ., data = train_data, strata = class) %>%
  step_pca(all_numeric_predictors(), num_comp = 4)

# ワークフロー定義
workflow <- workflow() %>%
  add_model(dtree_spec) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10)

# ベイズサーチによる探索
tune_result <- tune_bayes(
  workflow,
  resamples = cv_splits,
  initial = 10,
  iter = 20,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE)
)

# 探索結果の確認#ベイズサーチの結果確認
print(tune_result)
autoplot(tune_result)

# accuracy（正解率）による最適結果
best_params <- select_best(tune_result, metric = "accuracy")
print(best_params)

# 最適パラメータでモデルを定義
final_wf <- finalize_workflow(workflow, best_params)

# 最終モデルの学習
final_fit <- final_wf %>%
  fit(data = train_data)

# --- 訓練データの評価 ---

train_pred <- predict(final_fit, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy <- train_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat <- train_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(train_accuracy)
print(train_conf_mat)

# --- テストデータの評価 ---

test_pred <- predict(final_fit, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy <- test_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(test_accuracy)
print(test_conf_mat)

# 決定木モデル構造のグラフ化
rpart.plot(final_fit %>% extract_fit_engine(), roundint = FALSE, cex = 0.7)

# MLP-------
library(tidymodels)
library(NeuralNetTools)
library(tune)
library(dials)
library(RWeka)

# データの読み込み
df <- read.arff("column_3C_weka.arff")

# データの分割 (訓練データ 70%, テストデータ 30%)
set.seed(1)
data_split <- initial_split(df, prop = 0.70, strata = class)
train_data <- training(data_split)
test_data <- testing(data_split)

# レシピ作成 (主成分分析を追加)
recipe <- recipe(class ~ ., data = train_data, strata = class) %>%
  step_pca(all_numeric_predictors(), num_comp = 4)

# MLPモデルの仕様を定義 (hidden_units と penalty をチューニング)
mlp_spec <- mlp(
  hidden_units = tune(),
  penalty = tune(),
  epochs = 1000
) %>%
  set_mode("classification") %>%
  set_engine("nnet", linout = FALSE)

# ワークフローの設定
mlp_workflow <- workflow() %>%
  add_model(mlp_spec) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割を定義 (k=5, 4回繰り返し)
cv_splits <- vfold_cv(train_data, v = 5, repeats = 4, strata = class)

# パラメータの範囲を定義
params <- parameters(
  hidden_units(c(2, 10)),
  penalty()
)

# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  mlp_workflow,
  resamples = cv_splits,
  iter = 30,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE),
  param_info = params
)

# 探索結果の確認
tune_result
autoplot(tune_result)

# 最適なハイパーパラメータの選択 (accuracy 最大)
best_params <- select_best(tune_result, metric = "accuracy")
best_params
final_mlp_spec <- finalize_model(mlp_spec, best_params)

# 最良モデルで再度学習
final_workflow <- workflow() %>%
  add_model(final_mlp_spec) %>%
  add_recipe(recipe)

final_mlp_fit <- final_workflow %>%
  fit(data = train_data)

# テストデータに対する分類
final_mlp_predictions <- predict(final_mlp_fit, new_data = test_data) %>%
  bind_cols(test_data)

# 最良モデルの正解率と混同行列を確認
final_mlp_metrics <- final_mlp_predictions %>%
  metrics(truth = class, estimate = .pred_class)

final_mlp_conf_mat <- final_mlp_predictions %>%
  conf_mat(truth = class, estimate = .pred_class)

print(final_mlp_metrics)
print(final_mlp_conf_mat)

# MLPのグラフ化
mlp_model <- extract_fit_engine(final_mlp_fit)
plotnet(mlp_model)

#タスク5####
#ランダムフォレスト####
library(ranger)
df <- read.arff("column_3C_weka.arff")

# 訓練データとテストデータ（7:3）の作成
set.seed(1)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# ランダムフォレストの仕様定義（パラメータ固定）
randfor_spec <- rand_forest(trees = 1000, min_n = 3) %>%
  set_mode("classification") %>%
  set_engine("ranger")

# 前処理
recipe = recipe(class ~ ., data = trainData_spine, strata = class)

# ワークフローの定義
workflow <- workflow() %>%
  add_model(randfor_spec) %>%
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
  conf_mat(truth = class, estimate = .pred_class) # %>% autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#### ランダムフォレスト：パラメータチューニング ================================
# 訓練データとテストデータ（7:3）の作成
set.seed(1)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# クロスバリデーションのデータセット分割を定義（k-分割交差検証)
cv_splits <- vfold_cv(trainData_spine,
                      v = 5, repeats = 4, # 5分割を4回
                      strata = class) # Speciesによる層別サンプリング

# ランダムフォレストの仕様定義
randfor_spec_tune <- rand_forest(trees = 1000, min_n = tune()) %>%
  set_mode("classification") %>%
  set_engine("ranger")

# 前処理
recipe = recipe(class ~ ., data = trainData_spine, strata = class)

# パラメータの探索範囲の設定
params <- randfor_spec_tune %>%
  extract_parameter_set_dials()

# ワークフローの定義
workflow <- workflow() %>%
  add_model(randfor_spec_tune) %>%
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

# モデルを訓練
fit_model <- finalize_workflow(workflow, best_params) %>%
  fit(data = trainData_spine)

# 訓練結果の概要
fit_model %>%
  extract_fit_parsnip()

train_pred <- augment(fit_model, new_data = trainData_spine)

train_pred %>%
  accuracy(truth = class, estimate = .pred_class)

train_pred %>%
  conf_mat(truth = class, estimate = .pred_class) # %>% autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#サポートベクタマシン（RBFカーネル）####
library(kernlab)
# データの読み込み
df <- read.arff("column_3C_weka.arff")

# データ分割 (訓練データ 70%, テストデータ 30%)
set.seed(1)
data_split <- initial_split(df, prop = 0.7)
train_data <- training(data_split)
test_data <- testing(data_split)

# レシピの作成
recipe <- recipe(class ~ ., data = train_data) %>%
  step_center(all_numeric_predictors()) %>%
  step_scale(all_numeric_predictors())

# SVMモデルの仕様を定義
svm_spec <- svm_rbf(
  cost = tune(),
  rbf_sigma = tune()
) %>%
  set_mode("classification") %>%
  set_engine("kernlab")

# ワークフローの設定
svm_workflow <- workflow() %>%
  add_model(svm_spec) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10)

# ハイパーパラメータのチューニング範囲
params <- parameters(
  cost(),
  rbf_sigma()
)

# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  svm_workflow,
  resamples = cv_splits,
  iter = 30,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE),
  param_info = params
)

# 探索結果の確認
autoplot(tune_result)

# 最適なハイパーパラメータの選択
best_params <- select_best(tune_result, metric = "accuracy")
print(best_params)

# 最適パラメータでモデルを定義
final_svm_spec <- finalize_model(svm_spec, best_params)

# 最良モデルで再度学習
final_workflow <- workflow() %>%
  add_model(final_svm_spec) %>%
  add_recipe(recipe)

final_svm_fit <- final_workflow %>%
  fit(data = train_data)

# --- 訓練データの評価 ---
train_pred <- predict(final_svm_fit, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy <- train_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat <- train_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(train_accuracy)
print(train_conf_mat)

# --- テストデータの評価 ---
test_pred <- predict(final_svm_fit, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy <- test_pred %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat <- test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

print(test_accuracy)
print(test_conf_mat)

#勾配ブースティング####
library(lightgbm)

# データの読み込みと前処理
df <- read.arff("column_3C_weka.arff")

set.seed(1)
data_split <- initial_split(df, prop = 0.7, strata = class)
train_data <- training(data_split)
test_data <- testing(data_split)

recipe <- recipe(class ~ ., data = train_data)

# ハイパーパラメータ固定での勾配ブースティングモデルの定義
boost_spec_fixed <- boost_tree(
  trees = 1000,
  min_n = 3,
  tree_depth = 5
) %>%
  set_mode("classification") %>%
  set_engine("lightgbm")

# ワークフローの設定
boost_workflow_fixed <- workflow() %>%
  add_model(boost_spec_fixed) %>%
  add_recipe(recipe)

# 最終モデルの学習
final_fit_fixed <- boost_workflow_fixed %>%
  fit(data = train_data)

# 訓練データの評価
train_pred_fixed <- predict(final_fit_fixed, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy_fixed <- train_pred_fixed %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat_fixed <- train_pred_fixed %>%
  conf_mat(truth = class, estimate = .pred_class)

train_accuracy_fixed
train_conf_mat_fixed
# テストデータの評価
test_pred_fixed <- predict(final_fit_fixed, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy_fixed <- test_pred_fixed %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat_fixed <- test_pred_fixed %>%
  conf_mat(truth = class, estimate = .pred_class)

test_accuracy_fixed
test_conf_mat_fixed

# ハイパーパラメータチューニング
boost_spec_tune <- boost_tree(
  trees = 1000,
  min_n = tune(),
  tree_depth = tune()
) %>%
  set_mode("classification") %>%
  set_engine("lightgbm")

# ワークフローの設定
boost_workflow_tune <- workflow() %>%
  add_model(boost_spec_tune) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10, strata = class)

# ハイパーパラメータの範囲を定義
params <- parameters(
  min_n(),
  tree_depth()
)

# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  boost_workflow_tune,
  resamples = cv_splits,
  iter = 30,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE),
  param_info = params
)

tune_result
# 探索結果の確認と最適なハイパーパラメータの選択
autoplot(tune_result)
best_params <- select_best(tune_result, metric = "accuracy")
best_params

# 最適パラメータでモデルを定義し、最終モデルを学習
final_boost_spec <- finalize_model(boost_spec_tune, best_params)

final_workflow <- workflow() %>%
  add_model(final_boost_spec) %>%
  add_recipe(recipe)

final_fit_tune <- final_workflow %>%
  fit(data = train_data)

# 訓練データの評価
train_pred_tune <- predict(final_fit_tune, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy_tune <- train_pred_tune %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat_tune <- train_pred_tune %>%
  conf_mat(truth = class, estimate = .pred_class)

train_accuracy_tune
train_conf_mat_tune
# テストデータの評価
test_pred_tune <- predict(final_fit_tune, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy_tune <- test_pred_tune %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat_tune <- test_pred_tune %>%
  conf_mat(truth = class, estimate = .pred_class)

test_accuracy_tune
test_conf_mat_tune

#週次課題ランダムフォレスト####
library(ranger)
df <- read.arff("column_3C_weka.arff")

# 訓練データとテストデータ（7:3）の作成
seed <- 4 #ここを変える
set.seed(seed)
dataSplit_spine <- initial_split(df, prop = 0.70, strata = class)
trainData_spine <- training(dataSplit_spine)
testData_spine <- testing(dataSplit_spine)

# ランダムフォレストの仕様定義（パラメータ固定）
randfor_spec <- rand_forest(trees = 1000, min_n = 3) %>%
  set_mode("classification") %>%
  set_engine("ranger")

# 前処理
recipe = recipe(class ~ ., data = trainData_spine, strata = class)

# ワークフローの定義
workflow <- workflow() %>%
  add_model(randfor_spec) %>%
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
  conf_mat(truth = class, estimate = .pred_class) # %>% autoplot("heatmap")

# テストデータを使って分類予測
test_pred <- predict(fit_model, testData_spine) %>%
  bind_cols(testData_spine)

# 分類予測の性能評価
test_pred %>%
  accuracy(truth = class, estimate = .pred_class)

test_pred %>%
  conf_mat(truth = class, estimate = .pred_class)

#週次課題勾配ブースティング####
library(lightgbm)

# データの読み込みと前処理
df <- read.arff("column_3C_weka.arff")

seed <- 4 #シード値ここを変更する。
set.seed(seed)
data_split <- initial_split(df, prop = 0.7, strata = class)
train_data <- training(data_split)
test_data <- testing(data_split)

recipe <- recipe(class ~ ., data = train_data)

# ハイパーパラメータ固定での勾配ブースティングモデルの定義
boost_spec_fixed <- boost_tree(
  trees = 1000,
  min_n = 3,
  tree_depth = 5
) %>%
  set_mode("classification") %>%
  set_engine("lightgbm")

# ワークフローの設定
boost_workflow_fixed <- workflow() %>%
  add_model(boost_spec_fixed) %>%
  add_recipe(recipe)

# 最終モデルの学習
final_fit_fixed <- boost_workflow_fixed %>%
  fit(data = train_data)

# 訓練データの評価
train_pred_fixed <- predict(final_fit_fixed, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy_fixed <- train_pred_fixed %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat_fixed <- train_pred_fixed %>%
  conf_mat(truth = class, estimate = .pred_class)

train_accuracy_fixed
train_conf_mat_fixed
# テストデータの評価
test_pred_fixed <- predict(final_fit_fixed, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy_fixed <- test_pred_fixed %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat_fixed <- test_pred_fixed %>%
  conf_mat(truth = class, estimate = .pred_class)

test_accuracy_fixed
test_conf_mat_fixed

# ハイパーパラメータチューニング
boost_spec_tune <- boost_tree(
  trees = 1000,
  min_n = tune(),
  tree_depth = tune()
) %>%
  set_mode("classification") %>%
  set_engine("lightgbm")

# ワークフローの設定
boost_workflow_tune <- workflow() %>%
  add_model(boost_spec_tune) %>%
  add_recipe(recipe)

# クロスバリデーションのデータセット分割 (k=10)
cv_splits <- vfold_cv(train_data, v = 10, strata = class)

# ハイパーパラメータの範囲を定義
params <- parameters(
  min_n(),
  tree_depth()
)

# ベイズサーチによるハイパーパラメータの探索
tune_result <- tune_bayes(
  boost_workflow_tune,
  resamples = cv_splits,
  iter = 30,
  metrics = metric_set(accuracy),
  control = control_bayes(verbose = TRUE),
  param_info = params
)

tune_result
# 探索結果の確認と最適なハイパーパラメータの選択
autoplot(tune_result)
best_params <- select_best(tune_result, metric = "accuracy")
best_params

# 最適パラメータでモデルを定義し、最終モデルを学習
final_boost_spec <- finalize_model(boost_spec_tune, best_params)

final_workflow <- workflow() %>%
  add_model(final_boost_spec) %>%
  add_recipe(recipe)

final_fit_tune <- final_workflow %>%
  fit(data = train_data)

# 訓練データの評価
train_pred_tune <- predict(final_fit_tune, new_data = train_data) %>%
  bind_cols(train_data)

train_accuracy_tune <- train_pred_tune %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

train_conf_mat_tune <- train_pred_tune %>%
  conf_mat(truth = class, estimate = .pred_class)

train_accuracy_tune
train_conf_mat_tune
# テストデータの評価
test_pred_tune <- predict(final_fit_tune, new_data = test_data) %>%
  bind_cols(test_data)

test_accuracy_tune <- test_pred_tune %>%
  metrics(truth = class, estimate = .pred_class) %>%
  filter(.metric == "accuracy")

test_conf_mat_tune <- test_pred_tune %>%
  conf_mat(truth = class, estimate = .pred_class)

test_accuracy_tune
test_conf_mat_tune
