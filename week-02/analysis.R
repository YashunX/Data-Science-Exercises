#task2-2
hansin <- read.csv(file = "阪神選手データ.csv")
class(hansin)
hansin
sapply(hansin,class)
#task2-3a
summary(hansin[,-c(1, 2, 3,6,7,8)])
sapply(hansin[,-c(1, 2, 3,6,7,8)],table)#最頻値
##
#task2-3bヒストグラム
library(readr)
library(dplyr)
library(ggplot2)
#身長
ggplot(data = hansin) +
  geom_histogram(mapping = aes(x = 身長),
                 bins = 6, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "hansin height Histgram") +
  xlab("height") +
  ylab("count")
#体重
ggplot(data = hansin) +
  geom_histogram(mapping = aes(x = 体重),
                 bins = 6, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "hansin weight Histgram") +
  xlab("weight") +
  ylab("count")

#task2-4
#相対度数
#投
freq1 <- table(hansin$投)
prop.table(freq1)
#打
freq2 <- table(hansin$打)
prop.table(freq2)

#task3-1
#a
tapply(hansin$身長,hansin$ポジション,summary)
tapply(hansin$体重,hansin$ポジション,summary)
#最頻値
#身長
freq_table <- tapply(hansin$身長, hansin$ポジション, table)
modes <- sapply(freq_table, function(x) names(x[x == max(x)]))
modes
#体重
freq_table <- tapply(hansin$体重, hansin$ポジション, table)
modes <- sapply(freq_table, function(x) names(x[x == max(x)]))
modes

#b
#箱ひげ図
ggplot(data = hansin) +
  geom_boxplot(aes(x = ポジション, fill = ポジション, y = 身長)) +
  labs(title = "NE23-1144A") +
  theme_bw(base_family = "HiraKakuProN-W3")
ggplot(data = hansin) +
  geom_boxplot(aes(x = ポジション, fill = ポジション, y = 体重)) +
  labs(title = "NE23-1144A") +
  theme_bw(base_family = "HiraKakuProN-W3")

#task5-1

cl <- read.csv(file = "CL.csv")
table(cl$チーム,cl$ポジション)
table(cl$投,cl$打)
freq <- table(cl$投,cl$打)
prop.table(freq)

#task5-2
#平均身長
tapply(cl$身長,
       list(cl$チーム,cl$ポジション),mean)
#平均体重
tapply(cl$体重,
       list(cl$チーム,cl$ポジション),mean)
#身長の中央値
tapply(cl$身長,
       list(cl$チーム,cl$ポジション),median)
#体重の中央値
tapply(cl$体重,
       list(cl$チーム,cl$ポジション),median)

#task6
#散布図
ggplot(data = cl) +
  geom_point(aes(x = 身長, y = 体重)) +
  theme_classic()
#身長と体重の相関係数
# ケンドールの順位相関係数の検定
cor.test(x = cl$身長,
         y = cl$体重,
         method = "kendall")
