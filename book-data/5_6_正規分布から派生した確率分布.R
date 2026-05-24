
# 改訂版　平均・分散から始める一般化線形モデル


# 中心極限定理 ------------------------------------------------------------------

# さいころを投げるシミュレーションの実施
saikoro <- c(1,2,3,4,5,6)
set.seed(1)
sample(saikoro, size = 4, replace = TRUE)
sample(saikoro, size = 4, replace = TRUE)
sample(saikoro, size = 4, replace = TRUE)


# 平均値を10000回計算する
sim_size <- 10000
saikoro_mean <- numeric(sim_size)
for (i in 1:sim_size) {
  saikoro_sim <- sample(saikoro, size = 1000, replace = TRUE)
  saikoro_mean[i] <- mean(saikoro_sim)
}
hist(saikoro_mean)



# t分布と信頼区間 ----------------------------------------------------------------

# データの読み込み
x <- c(-1, -1, 0, 0, 1, 3, 5, 6, 7, 7)

# 標本平均
x_bar <- mean(x)
x_bar

# 標準偏差
sigma <- sd(x)
sigma

# サンプルサイズ
n <- length(x)
n

# 標準誤差
standard_error <- sigma / sqrt(n)
standard_error

# 信頼区間
qnorm(p = 0.025, mean = x_bar, sd = standard_error)
qnorm(p = 0.975, mean = x_bar, sd = standard_error)

# 以下の二つは同じもの
qnorm(p = 0.025, mean = x_bar, sd = standard_error)
x_bar + qnorm(p = 0.025, mean = 0, sd = 1) * standard_error


# 信頼区間
x_bar + qt(p = 0.025, df = 9) * standard_error
x_bar + qt(p = 0.975, df = 9) * standard_error

# t検定
t.test(x)


# F分布 ---------------------------------------------------------------------

# F検定
1 - pf(16, 2, 3)

