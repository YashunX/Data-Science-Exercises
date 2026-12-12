# 第13回　分類モデルの精度とデータ分割

[週次レポート本文](report.txt) · [Rコード](analysis.R) · [目次に戻る](../README.md)

脊柱データの3クラス分類で決定木、MLP、ランダムフォレスト、SVM、勾配ブースティングを比較した。訓練精度を重視した当初の評価を、テスト精度と分割ごとのばらつきから見直した。

## データ分割でどこまで変わったか

[ランダムフォレスト](random-forest.R) の正解率は、レポートに記録した試行で80.6〜89.2%だった。[SVM](svm.R) を含め、モデル間の比較には同じ分割を使い、最高値に加えてばらつきも見る必要がある。

### 整理時の注記

タスク4の本文には、決定木の訓練精度88%、テスト精度81.7%、MLPのテスト精度87.1%とある。「1%低い」という記述はテスト値同士の比較と一致しない。記載値で計算するとMLPの方が5.4ポイント高い。原文は保持した。

## 入力と環境

iris と column_3C_weka.arff。モデルごとに別途エンジンが必要。

コード内で読み込むパッケージは `NeuralNetTools`、`RWeka`、`dials`、`dplyr`、`foreign`、`ggfortify`、`kernlab`、`lightgbm`、`parsnip`、`ranger`、`rpart.plot`、`rsample`、`tidymodels`、`tidyverse`、`tune`、`vip`、`workflows`、`yardstick`。
