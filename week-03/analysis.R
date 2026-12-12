#タスク1
#library(tidyverse)
library(magrittr)
library(tibble)
library(readr)
cl <- read.csv(file = "../week-02/CL.csv")

tcl <- tibble(read_csv("../week-02/CL.csv"))
tcl
class(tcl$No.)

#タスク2-2
# install.packages("dplyr")
library(magrittr)
library(readr)
library(dplyr)
tcl <- select(tcl,-No.,-生年月日)

#タスク2-3
tcl <- select(tcl,-選手名)
showtext::showtext_auto()
showtext_auto()
library(GGally)
ggpairs(data = tcl,
        mapping = aes(color = チーム))+
  labs(title = "NE23-1144A",
       subtitle = "セリーグ散布図行列") +
  theme_bw(base_family = "HiraKakuProN-W3")

#タスク3-2
tcl
cl
print(n=398,tcl %>% filter(身長 >= 180 & 体重 >= 90)) #n=は　4-3-3-1
print(n=398,tcl %>% filter(投 == "左" & 体重 <= 85))
print(n=398,tcl %>% filter(身長 < 180 & 打 == "左" & チーム == "横浜DeNAベイスターズ"))
print(n=398,tcl %>% filter(投 == "右" & 打 == "右" & チーム == "阪神"))
print(n=398,tcl %>% filter(身長 <= 175 & ポジション >= "外野手"))
print(n=398,tcl %>% filter(打 == "右" & 身長 >= 180))

#タスク4-2
cl%>%
  group_by(ポジション) %>%
  summarise(height_mean = mean(身長),
            height_max = max(身長),
            height_sd = sd(身長),
            height_length = length(身長),
            height_min = min(身長),
            weight_mean = mean(体重),
            weight_max = max(体重),
            weight_sd = sd(体重),
            weight_length = length(体重),
            weight_min = min(体重))

#タスク5
#5-1
dbinom(x = 5:0, size = 5, prob = 0.5)#5回表が出る回数、5回試行して、成功率は0.5
#5-2
#5-3
binom_probs <- dbinom(x = 0:5, size = 5, prob = 0.5)
plot(x = x, y = binom_probs, type = "l")

#5-4
# 累積確率
pbinom(q = 0:5, size = 5, prob = 0.5)#0から5まで

#5-5
p_values <- seq(from = 0, to = 1, by = 0.1)
qbinom(p = p_values, size = 5, prob = 0.5)#0.0から1.0まで

#タスク6
# タスク6-1
x_values <- seq(from = 25, to = 75, by = 0.5)
y_values <- dnorm(x = x_values, mean = 50, sd = 10)
plot(x = x_values, y = y_values, type = "l",main = "NE23-1144A")

# タスク6-2
1 - pnorm(q = 75, mean = 50, sd = 10)
q_values <- seq(from = 70, to = 25, by = -5)
1 - pnorm(q = q_values, mean = 50, sd = 10)

# タスク6-3
qnorm(p =  0.95, mean = 50, sd = 10)
p_values <- seq(from = 0.9, to = 0.05, by = -0.05)
qnorm(p =  p_values, mean = 50, sd = 10)

tcl <- select(tcl,-選手名)
library(GGally)
ggpairs(data = tcl,
        mapping = aes(colour = チーム))+
  labs(title = "学籍番号",
       subtitle = "セリーグ散布図行列") +
  theme_bw(base_family = "HiraKakuProN-W3")
