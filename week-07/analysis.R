#タスク4-1
# install.packages("dplyr")
library(dplyr)
library(readr)
cl <- read_csv("../week-02/CL.csv")#read_csvでtibble型データフレームに
cl$生年月日 <- cl$生年月日  %>%  as.Date(format = "%Y.%m.%d")#日付データをDate型に変換
cl
year <- format(cl$生年月日, "%Y")#誕生年を抽出し、誕生年列をつくる
cl$誕生年 <- year
cl

#タスク4-2
dummy_cl <- cl %>%
  mutate(
    投手 = ifelse(ポジション == "投手", 1, 0),
    捕手 = ifelse(ポジション == "捕手", 1, 0),
    内野手 = ifelse(ポジション == "内野手", 1, 0),
    外野手 = ifelse(ポジション == "外野手", 1, 0)
  )
dummy_cl
print(dummy_cl,n=388)

#task1-1
# install.packages("readr")
# install.packages("tidyverse")
# install.packages("dplyr")
library(readr)
library(dplyr)
select_cl <- cl %>% select(身長, 体重, ポジション, 誕生年)　# 重回帰モデル
select_cl
# 誕生年列を数値型に変換
select_cl$誕生年 <- as.numeric(as.character(select_cl$誕生年))# 誕生年列を数値型に変換
cor(select_cl$身長, select_cl$誕生年)

#task1-2
# 重回帰分析
results_all <- lm(select_cl$体重 ~ select_cl$身長 + select_cl$誕生年)
results_all
summary(results_all)

#task1-2-c
par(family = "HiraKakuProN-W3")
plot(results_all, which = 1)

#task2-1
results_all_2 <- lm(dummy_cl$体重 ~ (dummy_cl$身長 + dummy_cl$誕生年 + dummy_cl$投手 + dummy_cl$捕手 + dummy_cl$内野手 + dummy_cl$外野手))
results_all_2
summary(results_all_2)

#taask2-2
