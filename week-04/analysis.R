#task1
#a
set.seed(1)
random_seiki <- rnorm(n=10000, mean=50.0, sd=10.0)

#b
mean(random_seiki)#平均
var(random_seiki)#分散
sd(random_seiki)#標準偏差

#c
hist(random_seiki,xlim=c(20.0, 80.0),probability = TRUE, main = "NE23-1144A")

#d
curve(dnorm(x, mean=50.0, sd = 10.0), add = TRUE)

#e
#確認作業

#タスク1-2
set.seed(231144)
random_seiki <- rnorm(n=10, mean=50.0, sd=10.0)
mean(random_seiki)#平均
var(random_seiki)#分散
sd(random_seiki)#標準偏差
hist(random_seiki,xlim=c(20.0, 80.0),probability = TRUE, main = "set.seed(231144),n=10")
curve(dnorm(x, mean=50.0, sd = 10.0), add = TRUE)

#タスク1-3
set.seed(231144)
# n=100
n <- 100
random_seiki <- rnorm(n=n, mean=50.0, sd=10.0)
hist(random_seiki, xlim=c(20.0, 80.0), probability=TRUE, main=sprintf("set.seed(231144), n=%d", n))
curve(dnorm(x, mean=50.0, sd=10.0), add=TRUE)

# n=1000
n <- 1000
random_seiki <- rnorm(n=n, mean=50.0, sd=10.0)
hist(random_seiki, xlim=c(20.0, 80.0), probability=TRUE, main=sprintf("set.seed(231144), n=%d", n))
curve(dnorm(x, mean=50.0, sd=10.0), add=TRUE)

# n=10000
n <- 10000
random_seiki <- rnorm(n=n, mean=50.0, sd=10.0)
hist(random_seiki, xlim=c(20.0, 80.0), probability=TRUE, main=sprintf("set.seed(231144), n=%d", n))
curve(dnorm(x, mean=50.0, sd=10.0), add=TRUE)

# n=100000
n <- 100000
random_seiki <- rnorm(n=n, mean=50.0, sd=10.0)
hist(random_seiki, xlim=c(20.0, 80.0), probability=TRUE, main=sprintf("set.seed(231144), n=%d", n))
curve(dnorm(x, mean=50.0, sd=10.0), add=TRUE)

#タスク2
sample_mean <- numeric(length = 10000) # 数値型の長さ1万のベクトルを作成
sample_median <- numeric(length = 10000) # 同上
sample_var <- numeric(length = 10000) # 同上
seed <- 1      # 乱数の種####週次レポートで変更
  n <- 10         # 標本数#
  mu <- 50.0        # 母平均#
  sigma <- 10.0     # 母標準偏差#
  set.seed(seed)  # 乱数の種の設定#
  # aの処理
  for(i in 1:10000) {
    extraction <- rnorm(n=n,mean=mu,sd=10.0)# rnorm関数を用いてn個の標本を抽出しベクトルに格納
    sample_mean[i] <- mean(extraction)                 # 抽出した標本の標本平均をsample_mean[i]に代入
    sample_median[i] <- median(extraction)               # 抽出した標本の中央値をsample_median[i]に代入
    sample_var[i] <- var(extraction)                  # 抽出した標本の不偏分散をsample_var[i]に代入
    #print(sample_mean)#デバッグ用
    #print(sample_median)#デバッグ用
    #print(sample_var)#デバッグ用
  }
# bの処理 # それぞれ一行でなくて良い
mean(sample_mean)
var(sample_mean)
sd(sample_mean)# sample_meanの平均、不偏分散、不偏標準偏差表示
hist(sample_mean,probability = TRUE, main = "NE23-1144A")# sample_meanをヒストグラムで表示
curve(dnorm(x, mean=mu, sd = sigma), add = TRUE)# sample_meanの平均と不偏標準偏差によるdnorm関数を付加
mean(sample_median)
var(sample_median)
sd(sample_median)# sample_medianの平均、不偏分散、不偏標準偏差表示
hist(sample_median,probability = TRUE, main = "NE23-1144A")# sample_medianをヒストグラムで表示
curve(dnorm(x, mean=mu, sd = sigma), add = TRUE)# sample_medianの平均と不偏標準偏差によるdnorm関数を付加
mean(sample_var)
var(sample_var)
sd(sample_var)# sample_varの平均、不偏分散、不偏標準偏差表示
hist(sample_var,probability = TRUE, main = "NE23-1144A")# sample_varをヒストグラムで表示
curve(dnorm(x, mean=mu, sd = sigma), add = TRUE)# sample_varの平均と不偏標準偏差によるdnorm関数を付加

#タスク2-2
#タスク2-3

#タスク3
#タスク3-1
lambda <- 1.0
plot(x = seq(from = 0.0, to = 10.0 ,by = 0.1),
     y = dexp(x = seq(from = 0.0, to = 10.0 ,by = 0.1), rate = lambda, log = FALSE) ,
     type = "l",
     ylim = c(0.0, 1.0))

#タスク3-2
sample_mean <- numeric(length = 10000)
seed <- 1
n <- 10
# 乱数の種の設定
set.seed(seed)
# 指数分布を用いてサンプリングして処理
for (i in 1:10000) {
  vec <- rexp(n, rate = 1.0)  # 指数分布からn個のサンプルを抽出
  sample_mean[i] <- mean(vec)    # 抽出した標本の標本平均を計算し代入
}

m <- 231233
set.seed(m)
n <- 100
n <- 1000
n <- 10000
n <- 100000
random_seiki <- rnorm(n, mean = 50.0, sd = 10.0)
hist(random_seiki, xlim=c(20.0, 80.0), probability=TRUE, main=sprintf("set.seed(%d), n=%d", m,n),xlab = "乱数値")
curve(dnorm(x, mean=50.0, sd=10.0), add=TRUE)

sample_mean <- numeric(length = 10000)
sample_median <- numeric(length = 10000)
sample_var <- numeric(length = 10000)
seed <- 1
n <- 10

# 乱数の種の設定
set.seed(seed)

# 指数分布を用いてサンプリングして処理
for (i in 1:10000) {
  vec <- rexp(n, rate = 1.0)  # 指数分布からn個のサンプルを抽出
  sample_mean[i] <- mean(vec)    # 抽出した標本の標本平均を計算し代入
}
mean(sample_mean)
var(sample_mean)
sd(sample_mean)
