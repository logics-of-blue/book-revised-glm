
# 改訂版　平均・分散から始める一般化線形モデル


# Rによる正規分布1：確率密度の計算dnorm --------------------------------------------------

pi
exp(1)

x <- 1     # 確率変数
mu <- 0    # 期待値
sd <- 1    # 標準偏差(Standard Deviationの略でsd)

# 正規分布の確率密度の計算
1 / ( sqrt(2*pi*sd^2) ) * exp( (-(x-mu)^2) / (2*sd^2) ) 

dnorm(x, mean = 0, sd = 1)

# 確率密度関数のグラフ
x <- seq(-7, 7, 0.1)
x

# 確率密度の計算
pdf_1 <- dnorm(x, mean = 0, sd = 1)

# プロット
plot(
  pdf_1 ~ x,
  type = "l", lwd = 2, ylab = "確率密度", main = "標準正規分布"
)


# 期待値と分散の値を変える
pdf_2 <- dnorm(x, mean = 2, sd = 1)
pdf_3 <- dnorm(x, mean = 0, sd = 2)

# プロット
plot(pdf_1 ~ x, type = "l", lwd = 2, ylab = "確率密度",
     main = "さまざまな正規分布")
lines(pdf_2 ~ x, type = "l", lwd = 2, lty = 2)
lines(pdf_3 ~ x, type = "l", lwd = 2, lty = 3)

# 凡例
legend(
  "topleft",
  legend = c("N(0,1)", "N(2,1)", "N(0,4)"),
  lwd = 2,
  lty = c(1,2,3)
)


# Rによる正規分布2：ある値以下になる確率pnorm -----------------------------------------------

# 面積の計算
pnorm(-1, mean = 0, sd = 1)
pnorm(0, mean = 0, sd = 1)

# －1から0に入る確率
pnorm(0, mean = 0, sd = 1) - pnorm(-1, mean = 0, sd = 1)


# Rによる正規分布3：ある確率になる基準値qnorm -----------------------------------------------

# 確率変数が以下の値を下回る確率は0.1
qnorm(0.1, mean = 0, sd = 1)

# 確率変数が期待値0を下回る確率はちょうど0.5となる
qnorm(0.5, mean = 0, sd = 1)


# Rによる正規分布4：乱数の発生rnorm ----------------------------------------------------

# 乱数の発生
rnorm(n = 1, mean = 0, sd = 1)
rnorm(n = 1, mean = 0, sd = 1)
rnorm(n = 1, mean = 0, sd = 1)

# 乱数の固定
set.seed(1)
rnorm(n = 1, mean = 0, sd = 1)

set.seed(1)
rnorm(n = 1, mean = 0, sd = 1)

set.seed(1)
rnorm(n = 1, mean = 0, sd = 1)

# 2つセットの乱数の固定
set.seed(1)
rnorm(n = 2, mean = 0, sd = 1)

set.seed(1)
rnorm(n = 2, mean = 0, sd = 1)

set.seed(1)
rnorm(n = 2, mean = 0, sd = 1)


# 乱数を1万個発生させる
set.seed(1)
sim_size <- 10000
ransuu <- rnorm(n = sim_size, mean = 0, sd = 1)

# 乱数から求めた確率とpnormの比較
sum(ransuu <= -0.5) / sim_size

pnorm(-0.5, mean = 0, sd = 1)

# 乱数と確率密度関数のパラメタの比較
sum(ransuu <= 0) / sim_size

mean(ransuu)   # 大体0
sd(ransuu)     # 大体1

# 乱数のヒストグラムと確率密度関数との比較
par(mfrow = c(1, 2))
hist(ransuu, main = "頻度のヒストグラム")
hist(ransuu, probability = TRUE, main = "確率密度関数と比較")
x <- seq(-3, 3, 0.1)
pdf <- dnorm(x, mean = 0, sd = 1)
lines(pdf ~ x, lwd = 2)
par(mfrow = c(1, 1))



