#タスク1-1
eng_df <- data.frame(  hour <- c(2, 4, 7, 8, 9),  score <- c(30, 50, 70, 40, 80))
eng_df
colnames(eng_df)[1] <- "hour"
colnames(eng_df)[2] <- "score"
eng_df
class(eng_df)

#タスク1-2
eng_df
summary(eng_df$hour)
summary(eng_df$score)
#タスク1-3
plot(x=eng_df[,1],y=eng_df[,2], main = "NE23-1144A",xlim = c(0,10), ylim = c(0,100))
#タスク1-4
x_mean <- mean(eng_df$hour)#xの平均
x_deviation <- (eng_df$hour - x_mean)#xの偏差
x_deviation
mean(x_deviation)
sum(x_deviation)

y_mean <- mean(eng_df$score)#yの平均
y_deviation <- (eng_df$score - y_mean)#yの偏差
y_deviation
mean(y_deviation)
sum(y_deviation)

x_squared_deviation <- (eng_df$hour - x_mean)^2#xの偏差平方
x_squared_deviation
mean(x_squared_deviation)
sum(x_squared_deviation)

x_y_deviation_product <- x_deviation * y_deviation#xとyの偏差積
x_y_deviation_product
mean(x_y_deviation_product)
sum(x_y_deviation_product)

a <- sum(x_y_deviation_product) / sum(x_squared_deviation)#aの値
a
b <- y_mean - (sum(x_y_deviation_product) / sum(x_squared_deviation))*x_mean#bの値
b
#タスク1-5
plot(x=eng_df[,1],y=eng_df[,2], main = "NE23-1144A",xlim = c(0,10), ylim = c(0,100))
abline(b, a)

#タスク1-6-a
#yの偏差平方
y_squared_deviation <- (eng_df$score - y_mean)^2#xの偏差平方
y_squared_deviation
y_squared_deviation_mean <- mean(y_squared_deviation)#xの偏差平方の平均
y_squared_deviation_mean
y_squared_deviation_sum <- sum(y_squared_deviation)#xの偏差平方の合計
y_squared_deviation_sum

#b理論値の偏差の（平方）二乗和
Theoretical_value <- a * eng_df$hour + b #理論値
Theoretical_value
Theoretical_value - y_mean #理論値の偏差
Theoretical_value_squared <- (Theoretical_value - y_mean)^2 #理論値の偏差の二乗
Theoretical_value_squared
Theoretical_value_squared_mean <- mean(Theoretical_value_squared)#理論値の偏差の二乗の平均
Theoretical_value_squared_mean
Theoretical_value_squared_sum <- sum(Theoretical_value_squared)#理論値の偏差の二乗の合計
Theoretical_value_squared_sum
#タスク1-6-c
Theoretical_value_squared_sum / y_squared_deviation_sum

#タスク2-2
library(ggplot2)
ggplot(eng_df) +
  geom_point(aes(x = hour....c.2..4..7..8..9., y = score....c.30..50..70..40..80.)) +
  labs(title = "勉強時間と英語得点との関係") +
  xlab("勉強時間") +
  ylab("英語得点") +
  theme_bw(base_family = "HiraKakuProN-W3")

#タスク2-3
x <- eng_df$hour....c.2..4..7..8..9.
y <- eng_df$score....c.30..50..70..40..80.
result <- lm(y~x)
result

#タスク2-4
summary(result)

#タスク2-5
coef(result)

fitted(result)

resid(result)

#タスク2-6
ggplot(data = eng_df, aes(x = hour....c.2..4..7..8..9., y = score....c.30..50..70..40..80.)) +
  geom_smooth(method = "lm") +
  geom_point() +
  labs(title = "勉強時間と英語得点との関係") +
  xlab("勉強時間") +
  ylab("英語得点") +
  theme_bw(base_family = "HiraKakuProN-W3")

#タスク2-7
plot(result, which = 1)

#タスク3-1
cl <- read.csv("../week-02/CL.csv")
plot(cl$身長, cl$体重, main = "NE23-1144A(ポジション全て)", xlab = "身長 (cm)", ylab = "体重 (kg)")
model <- lm(cl$体重 ~ cl$身長)
abline(model, col = "red")

plot(model, which = 1, main = "NE23-1144A(ポジション全て)")

#タスク4-1
library(dplyr)
library(readr)
cl <- read_csv("../week-02/CL.csv")#read_csvでtibble型データフレームに
cl
cl$生年月日 <- cl$生年月日  %>%  as.Date(format = "%Y.%m.%d")#日付データをDate型に変換
cl
year <- format(cl$生年月日, "%Y")
cl$誕生年 <- year
cl

#タスク4-2
cl <- cl %>%
  mutate(
    投手 = ifelse(ポジション == "投手", 1, 0),
    捕手 = ifelse(ポジション == "捕手", 1, 0),
    内野手 = ifelse(ポジション == "内野手", 1, 0),
    外野手 = ifelse(ポジション == "外野手", 1, 0)
  )
print(cl)
print(cl,n=388)
