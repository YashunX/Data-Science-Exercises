#task1
class(iris)#irisのデータ構造を調べる
sapply(iris,class)#各列ごとのデータの型を調べる
nrow(iris)#行数を調べる
ncol(iris)#列数を調べる

##tasiris##task2-1
summary(iris[, -5])#要約統計量
sapply(iris[, -5], table)#最頻値
sapply(iris[, -5], sd)#標準偏差
sapply(iris[, -5], var)#分散

#task2-2
par(family="HiraKakuProN-W3")
hist(x=iris$Sepal.Length,
     main="NE23-1144A",
     xlab = "がくの長さ(Sepal.Length)",
     ylab = "度数"
     )
hist(x=iris$Sepal.Width,
     main="NE23-1144A",
     xlab = "がくの幅(Sepal.Width)",
     ylab = "度数"
)
hist(x=iris$Petal.Length,
     main="NE23-1144A",
     xlab = "花びらの長さ(Petal.Length)",
     ylab = "度数"
)
hist(x=iris$Petal.Width,
     main="NE23-1144A",
     xlab = "花びらの幅(Petal.Width)",
     ylab = "度数"
)

#task3-1
#setosa
setosa_data <- subset(iris, Species == "setosa")
summary(setosa_data$Petal.Width)
table(setosa_data$Petal.Width)#最頻値
#versicolor
versicolor_data <- subset(iris, Species == "versicolor")
summary(versicolor_data$Petal.Width)
table(versicolor_data$Petal.Width)#最頻値
#virginica
virginica_data <- subset(iris, Species == "virginica")
summary(virginica_data$Petal.Width)
table(virginica_data$Petal.Width)#最頻値

#task3-2
setosa_data <- subset(iris, Species == "setosa")
versicolor_data <- subset(iris, Species == "versicolor")
virginica_data <- subset(iris, Species == "virginica")
boxplot(setosa_data$Petal.Width,
        versicolor_data$Petal.Width,
        virginica_data$Petal.Width,
        main = "NE23-1144A",
        names=c("setosa","versicolor","virginica")
        )

#task4
#学習
# install.packages("maglittr")
library(magrittr)
temperature <- c(20,19,23)
temperature %>% mean()

#4-2-2-1
target_data <- iris$Species
target_data %>% table() %>% prop.table() %>% cumsum()

#task5
# install.packages("readr")
# install.packages("dplyr")
# install.packages("ggplot2")
library(readr)
library(dplyr)
library(ggplot2)
# ヒストグラム
par(family="HiraKakuProN-W3")
ggplot(data = iris) +
  geom_histogram(mapping = aes(x = Sepal.Length),
                 bins = 36, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "Speal.Length Histgram") +
  xlab("Speal.Length") +
  ylab("count")

#install.packages("tidyverse")
#installed.packages()

#task2-2ggplot
#
ggplot(data = iris) +
  geom_histogram(mapping = aes(x = Sepal.Length),
                 bins = 8, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "Speal.Length Histgram") +
  xlab("Speal.Length") +
  ylab("count")
#
ggplot(data = iris) +
  geom_histogram(mapping = aes(x = Sepal.Width),
                 bins = 8, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "Speal.Width Histgram") +
  xlab("Speal.Width") +
  ylab("count")
#
ggplot(data = iris) +
  geom_histogram(mapping = aes(x = Petal.Length),
                 bins = 8, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "Petal.Length Histgram") +
  xlab("Petal.Length") +
  ylab("count")
#
ggplot(data = iris) +
  geom_histogram(mapping = aes(x = Petal.Width),
                 bins = 8, alpha = 0.7, colour = "black") +
  labs(title = "NE23-1144A",
       subtitle = "Petal.Width Histgram") +
  xlab("Petal.Width") +
  ylab("count")

#task3-1
#setosa
setosa_data <- subset(iris, Species == "setosa")
summary(setosa_data$Petal.Width)
table(setosa_data$Petal.Width)#最頻値
sd(setosa_data$Petal.Width)#標準偏差
var(setosa_data$Petal.Width)#分散
#versicolor
versicolor_data <- subset(iris, Species == "versicolor")
summary(versicolor_data$Petal.Width)
table(versicolor_data$Petal.Width)#最頻値
sd(versicolor_data$Petal.Width)#標準偏差
var(versicolor_data$Petal.Width)#分散
#virginica
virginica_data <- subset(iris, Species == "virginica")
summary(virginica_data$Petal.Width)
table(virginica_data$Petal.Width)#最頻値
sd(virginica_data$Petal.Width)#標準偏差
var(virginica_data$Petal.Width)#分散

#task3-2
library(readr)
library(dplyr)
library(ggplot2)
#箱ひげ図
ggplot(data = iris) +
  geom_boxplot(aes(x = Species,fill = Species, y = Petal.Width)) +
  ylim(0, 2.5)+
  labs(title = "NE23-1144A",
       subtitle = "Petal.Width Boxplot") +
  xlab("Species") +
  ylab("Petal.Width")

#バイオリンプロット
ggplot(data = iris) +
  geom_violin(aes(x = Species,fill = Species, y = Petal.Width)) +
  ylim(0, 2.5)+
  scale_fill_grey()+
  labs(title = "NE23-1144A",
       subtitle = "Petal.Width Violinplot") +
  xlab("Species") +
  ylab("Petal.Width")

#散布図行列
# install.packages("GGally")
library(GGally)
ggpairs(data = iris, mapping = aes(colour = Species))
