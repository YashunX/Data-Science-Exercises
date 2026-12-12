#タスク1-1
n <- 1000
x <- 0:n
binom_probs <- dbinom(x, size=n, prob = 0.3)
plot(x,y=binom_probs, type = "l", main = sprintf("NE23-1144A,n=%d",n))

#タスク1-2
n <- 1000
x <- 0:n
binom_probs <- pbinom(x, size=n, prob = 0.3)
plot(x,y=binom_probs, type = "l", main = sprintf("NE23-1144A,n=%d",n))

#タスク1-3
n <- 1000
p <- c(0.2,0.5,0.8)
binom_probs <- qbinom(p, size=n, prob = 0.3)
binom_probs

#タスク1-4
n <- 100
p <- c(0.025,0.05,0.95,0.975)
binom_probs <- qbinom(p, size=n, prob = 0.3)
binom_probs/n
#タスク2-1
n <- 100
p <- c(0.025,0.05,0.1,0.2,0.25,0.3,0.35,0.4,0.45,0.5,0.55,0.6,0.65,0.7,0.75,0.8,0.85,0.9,0.95,0.975)
binom_probs <- qbinom(p, size=n, prob = 0.3)
sprintf("%dは%d",p,binom_probs/n)

#binom.test(x = 8, n = 10, alternative = "two.sided")
n <- 100
x <- 0:n
binom.test(x = 8, n = 100, p = 0.3, alternative = "greater")

x <- c(30)
#0.025
binom.test(21, 100, p = 0.3, alternative = "two.sided")
binom.test(23, 100, p = 0.3, alternative = "two.sided")
binom.test(38, 100, p = 0.3, alternative = "two.sided")
binom.test(39, 100, p = 0.3, alternative = "two.sided")

binom.test(19, 100, p = 0.3, alternative = "two.sided")#p-value0.01606
#境界
binom.test(20, 100, p = 0.3, alternative = "two.sided")#p-value0.02896
binom.test(21, 100, p = 0.3, alternative = "two.sided")#p-value0.04982
binom.test(22, 100, p = 0.3, alternative = "two.sided")#p-value0.08184
binom.test(23, 100, p = 0.3, alternative = "two.sided")#p-value0.1554

binom.test(37, 100, p = 0.3, alternative = "two.sided")#p-value0.1277
binom.test(38, 100, p = 0.3, alternative = "two.sided")#p-value0.1009
binom.test(39, 100, p = 0.3, alternative = "two.sided")#p-value0.06281
binom.test(40, 100, p = 0.3, alternative = "two.sided")#p-value0.03745
#境界
binom.test(41, 100, p = 0.3, alternative = "two.sided")#p-value0.02139

#タスク2-3
binom.test(20, 100, p = 0.3, alternative = "less")
binom.test(21, 100, p = 0.3, alternative = "less")
binom.test(22, 100, p = 0.3, alternative = "less")
#境界
binom.test(23, 100, p = 0.3, alternative = "less")
binom.test(30, 100, p = 0.3, alternative = "less")

#タスク2-4
binom.test(38, 100, p = 0.3, alternative = "greater")
#境界
binom.test(39, 100, p = 0.3, alternative = "greater")
binom.test(40, 100, p = 0.3, alternative = "greater")
binom.test(41, 100, p = 0.3, alternative = "greater")

#タスク3-1
#タスク3-2
library(dplyr)
cl <- read.csv("../week-02/CL.csv")
PB_data <- cl %>%
  select(-c(1,2,3,4,5,7,9))
t_PB_data <- table(PB_data)
t_PB_data
#chisq.test(t_PB_data,correct = FALSE)

#タスク3-3
mosaicplot(t_PB_data, color = TRUE)

#タスク3-4
chisq.test(t_PB_data,correct = FALSE)

#タスク4-1
team_weight <- cl %>%
  select(-c(1,2,3,4,6,7,8))
team_weight_mean <- cl %>% group_by(チーム) %>% summarise(height_mean = mean(体重))
team_weight_mean
#カープと阪神が平均体重の差が最も大きい

#ベクトル作成
carp_weight <- cl[cl$チーム == "カープ", "体重"]
hansin_weight <- cl[cl$チーム == "阪神", "体重"]

#t検定
t.test(carp_weight, hansin_weight)

#Wilcoxon検定
wilcox.test(carp_weight, hansin_weight)

#タスク4-3
carp_weight_sample <- data.frame(carp_weight) %>% dplyr::sample_n(size = 10)
hansin_weight_sample <- data.frame(hansin_weight) %>% dplyr::sample_n(size = 10)

#t検定
t.test(carp_weight_sample, hansin_weight_sample)

#Wilcoxon検定
wilcox.test(carp_weight_sample$carp_weight, hansin_weight_sample$hansin_weight,exact = FALSE)
