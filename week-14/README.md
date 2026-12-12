# 第14回　レンタサイクル日毎データ分析

[個人課題の本文](report.txt) · [Rコード](analysis.R) · [目次に戻る](../README.md)

7月18日の授業内提出課題。日別利用数と季節・天候・休日などの関係を調べ、回帰モデルの予測値と実測値を散布図で比較する。


## 入力と環境

day.csv。DMwR など当時のパッケージを使用。

コード内で読み込むパッケージは `DMwR`、`caret`、`corrgram`、`ggplot2`、`purrr`、`tidymodels`。
