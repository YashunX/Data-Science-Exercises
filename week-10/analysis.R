#タスク0
library(readr)
df_subtable <- read_csv("sub_table1&2.csv")
df_subtable
#タスク1
# (1)
old_subj <- read.csv(file="2018_Curriculum_name.csv", header=F)
old_subj

# (2a)
old_subj_rows <- which(df_subtable$subj_names %in% old_subj$V1)
 #確認用
print(df_subtable$subj_names[old_subj_rows])

# (2b)
# 古い科目名の行だけを取り出せるか確認
tmp <- df_subtable[old_subj_rows,]
# 古い科目名の行を消去
tmp <- df_subtable[- old_subj_rows,]
# 古い科目名がないか確認
print(which(tmp$subj_names %in% old_subj$V1))

# (3a) 講義内容をsha1でハッシュ化
# install.packages("openssl", dependencies = T)
library(openssl)
hash_content <- sha1(tmp$講義内容)
hash_content

# (3b) 同じ内容のものをリスト化
same_subj_row = c()
for(i in 2:length(hash_content)) {
  for(j in 1:(i-1)) {
    if(hash_content[i] == hash_content[j]) {
      print (paste0(i , ":" , tmp$subj_names[i],  " ", j, ":", tmp$subj_names[j]))
      same_subj_row[length(same_subj_row)+1] = i
      break
    }
  }
}
# 重複した番号を除く
same_subj_row <- unique(same_subj_row)

# (3c) 講義内容が重複している科目名の行を消去
result1013 <- tmp[- same_subj_row,]
print(result1013,n=400)

#1-4
write.csv(result1013, file="new_syllabus_data.csv", row.names=F)

#タスク2
library(RMeCab)
# (1)
result1021 <- docDF(result1013, column=4, minFreq = 3, type=1, pos=c("名詞", "動詞", "形容詞"))
result1021

# (2)
tmp3 <- result1021
# 除く形態素を選ぶ
# パンクチュエーションを含む形態素を選ぶ
sw1 <- grep("[[:punct:]]", tmp3$TERM, perl=T)  #  [:punct:] でパンクチュエーションを指定
print(tmp3$TERM[sw1])
# アルファベット一文字を選ぶ
sw2 <- grep("^[[:alpha:]]$", tmp3$TERM, perl=T)  #  [:alpha:] でアルファベットを指定
print(tmp3$TERM[sw2])
# POS2に「数」「接尾」「非自立」とあるものを選ぶ
sw3 <- which(tmp3$POS2 %in% c("数","接尾","非自立"))
print(tmp3$TERM[sw3])

sw <- unique(c(sw1, sw2, sw3)) # 不要だが念のため
print(tmp3$TERM[sw])

result1022 <- tmp3[-sw, ]
View(result1022)
# (3)
freq <- apply(result1022[, 4:ncol(result1022)], 1, sum)
freq
View(freq)
# (4)
result1023 <- cbind(result1022[,1:3], freq)
result1023
View(result1023)
# (5)
library(tidyverse)
#棒グラフ
n <- 15
result1024 <- result1023 %>%
  arrange(desc(freq)) %>%
  head(n)  # 上位15行を抽出
result1024a <- result1024[order(result1024$freq,decreasing = F), ]

# barplotを使って棒グラフを作成
barplot(result1024a$freq,
        names.arg = result1024a$TERM,
        cex.names = 0.42,  # ラベルの文字サイズを縮小
        horiz = TRUE,  # 横向き棒グラフを指定
        las = 1,       # 軸ラベルを水平表示
        main = sprintf("NE23-1144A freq値 (n=%d)",n),
        xlab = "freq値",
        ylab = "単語",
        family = "HiraKakuProN-W3")

#ワードクラウド
# install.packages(c("wordcloud"), dependencies=TRUE)
library("wordcloud")
par(family= "HiraKakuProN-W3") # 日本語フォント
wordcloud(words = result1023$TERM, freq = result1023$freq)
title(main  = "NE23-1144A")

#2-add
stop_word <- c("する","できる","行う")
stop_word

tmp3 <- result1021
sw4 <- which(tmp3$TERM %in% stop_word)
print(tmp3$TERM[sw4])

sw <- unique(c(sw1, sw2, sw3, sw4))

result1022a <- tmp3[-sw, ]
View(result1022a)

#出現頻度を求める
freq <- apply(result1022a[, 4:ncol(result1022a)], 1, sum)

#タームごとの総和からなるデータフレーム
result1023a <- cbind(result1022a[,1:3], freq)

#棒グラフ
library(dplyr)
n <- 15
result1024 <- result1023a %>%
  arrange(desc(freq)) %>%
  head(n)  # 上位15行を抽出
result1024a <- result1024[order(result1024$freq,decreasing = F), ]

# barplotを使って棒グラフを作成
barplot(result1024a$freq,
        names.arg = result1024a$TERM,
        cex.names = 0.42,  # ラベルの文字サイズを縮小
        horiz = TRUE,  # 横向き棒グラフを指定
        las = 1,       # 軸ラベルを水平表示
        main = sprintf("NE23-1144A freq値 (n=%d)",n),
        xlab = "freq値",
        ylab = "単語",
        family = "HiraKakuProN-W3")

#ワードクラウド
# install.packages(c("wordcloud"), dependencies=TRUE)
library("wordcloud")
par(family= "HiraKakuProN-W3") # 日本語フォント
wordcloud(words = result1023a$TERM, freq = result1023a$freq)
title(main  = "NE23-1144A")

#タスク3
# install.packages('lsa', dependencies = TRUE)
library(lsa)
library(RMeCab)

text <- c("今朝は早く起きた。", "昨夜は遅く寝た。", "今朝の食事は遅かった．")
df <- data.frame(text = text)

dtm1 <- docDF(df, column=1, type=1); dtm1
dtm2 <- docDF(df, column=1, type=1, minFreq = 2); dtm2
dtm3 <- docDF(df, column=1, type=1, pos=c("名詞", "動詞")); dtm3

# コサイン類似度
cosine(as.matrix(dtm1[,-c(1:3)]))
cosine(as.matrix(dtm2[,-c(1:3)]))
cosine(as.matrix(dtm3[,-c(1:3)]))

#docDF

#タスク4
result1051 <- result1022[,-c(1:3)] %>% as.matrix() %>% cosine()
View(result1051)

#4-2
#################
library(readr)
library(lsa)
library(dplyr)
print(result1013,n=300)
kisoS_row <- which(result1013$subj_names == "基礎演習Ｓ")#34

# 基礎演習Sは34行2列目のデータであることがわかった
# 科目名と担当教員名のデータフレームを作成
df <- result1013[, c("subj_names", "teacher_names")]
df$cosine <- result1051[, kisoS_row]#34
print(df,n=300)
# コサイン類似度が大きい順に並び替える
df_sorted <- df %>%
  arrange(desc(cosine))
df_sorted
top_10 <- head(df_sorted, 10)
par(family= "HiraKakuProN-W3") # 日本語フォント
par(mar = c(4, 8, 4, 2))
barplot(top_10$cosine, horiz = TRUE, las = 1,names.arg = top_10$subj_names, cex.names = 0.5,main = "NE23-1144A")

#タスク4-add
cosine_subj_function <- function(subj_name){
  row <- which(result1013$subj_names == subj_name)

  # 科目名と担当教員名のデータフレームを作成
  df <- result1013[, c("subj_names", "teacher_names")]
  df$cosine <- result1051[, row]
  #print(df,n=300)
  # コサイン類似度が大きい順に並び替える
  df_sorted <- df %>%
    arrange(desc(cosine))
  df_sorted
  top_10 <- head(df_sorted, 10)
  par(family= "HiraKakuProN-W3") # 日本語フォント
  par(mar = c(4, 8, 4, 2))
  barplot(top_10$cosine, horiz = TRUE, las = 1,names.arg = top_10$subj_names, cex.names = 0.5,main = sprintf("NE23-1144A %s",df[row,1]))
}

subj_name <- "応用演習（データサイエンス）"
cosine_subj_function(subj_name)

#三つの科目を選択
subj_name <- "基礎演習Ｄ"
cosine_subj_function(subj_name)

subj_name <- "オブジェクト指向技術"
cosine_subj_function(subj_name)

subj_name <- "コンピュータとネットワーク"
cosine_subj_function(subj_name)
