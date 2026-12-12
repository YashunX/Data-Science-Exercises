# 第11回　身長予測と変数選択

[週次レポート本文](report.txt) · [Rコード](analysis.R) · [目次に戻る](../README.md)

9歳時点の身長を使った18歳の身長予測から始め、説明変数を増やした場合と正則化した場合を比較した。後半は体脂肪率のデータから Density と Abdomen を除いて残差を調べた。


## 入力と環境

alr4 の BGSgirls と bodyfat.txt。

コード内で読み込むパッケージは `GGally`、`MLmetrics`、`alr4`、`dplyr`、`glmnet`、`rsample`、`tidymodels`、`tidyverse`。
