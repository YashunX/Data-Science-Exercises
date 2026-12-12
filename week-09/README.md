# 第9回　単語の組み合わせと科目一覧

[週次レポート本文](report.txt) · [Rコード](analysis.R) · [目次に戻る](../README.md)

単語の頻度、TF-IDF、N-gram、共起語を比較した。科目一覧からURL・科目名・教員名を抽出し、各列の長さと見出しを確認して354科目を表にまとめた。


## 入力と環境

syl ディレクトリ、subject1.html、subject2.html。後半にCSVの書き出しあり。

コード内で読み込むパッケージは `RMeCab`、`igraph`。
