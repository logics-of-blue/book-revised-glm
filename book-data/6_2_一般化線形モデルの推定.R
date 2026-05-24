
# 改訂版　平均・分散から始める一般化線形モデル


# Rでみるポアソン分布 --------------------------------------------------------------

# ポアソン分布
#　ポアソン分布の定義通り計算
factorial(3)

# λが5のポアソン分布で7が出る確率
lambda <- 5
lambda^7 * exp(-lambda) / factorial(7)

# dpoisで代用
dpois(lambda = 5, 7)

# ポアソン分布のグラフ
x <- 0:10
dpois_plot <- dpois(lambda = 2, x)
plot(
  dpois_plot ~ x, type = "b", pch = 16, lwd = 2,
  main = "λ＝2のポアソン分布", ylab = "確率"
)



# Rによるポアソン回帰2：データの準備 ------------------------------------------------------

# データ
d6 <- data.frame(
  esa = c(1, 2, 3, 4),
  neko = c(4, 10, 7, 14)
)

d6


# Rによるポアソン回帰3：対数尤度の計算 -----------------------------------------------------

# λ＝5のポアソン分布で4,10,7,14という値が出る確率
dpois(lambda = 5, d6$neko)

# λ＝5の時の尤度
p_prob <- dpois(lambda = 5, d6$neko)
likelihood <- p_prob[1] * p_prob[2] * p_prob[3] * p_prob[4]
likelihood

# λ＝5の時の対数尤度
log(likelihood)
sum(log(dpois(lambda = 5, d6$neko)))


# λを変化させる
a <- 0.3
b <- 1
lambda_hat <- exp(a * d6$esa + b)
lambda_hat 

# データが得られる確率
dpois(lambda = lambda_hat, d6$neko)

# 対数尤度
sum(log(dpois(lambda = lambda_hat, d6$neko)))


# Rによるポアソン回帰4：関数の作成 -------------------------------------------------------

# 対数尤度の－1倍を計算する関数
calc_loglik_poisson <- function(par){
  a <- par[1]
  b <- par[2]
  lambda_hat <- exp(a * d6$esa + b)
  log_lik <- sum(log(dpois(lambda = lambda_hat, d6$neko)))
  -1 * log_lik
}

# 参考：動作確認
calc_loglik_poisson(par = c(0.3, 1))


# Rによるポアソン回帰5：パラメータ推定 -----------------------------------------------------

# 尤度を最大にする係数を推定する
optim(c(0.3, 1), calc_loglik_poisson)


# Rのglm関数によるポアソン回帰 --------------------------------------------------------

# Rのglm関数による一般化線形モデルの推定
glm_pois <- glm(neko ~ esa, family = "poisson", data = d6)
glm_pois


# 線形予測子から直接求められた予測結果 ------------------------------------------------------

# 係数の取得
seppen <- as.numeric(glm_pois$coef[1])
katamuki <- as.numeric(glm_pois$coef[2])

# 2つの予測値
# 線形予測子の出力
seppen + katamuki * 4

pred_data_1 <- data.frame(esa = 4)
predict(glm_pois, pred_data_1, type = "link")


# 応答変数の予測値 ----------------------------------------------------------------

# 応答変数の予測結果
exp(seppen + katamuki * 4)

predict(glm_pois, pred_data_1, type = "response")


# 線形予測子の係数の解釈 -------------------------------------------------------------

# 係数の意味
pred_1 <- predict(
  glm_pois, data.frame(esa = 1), type = "response"
)
pred_2 <- predict(
  glm_pois, data.frame(esa = 2), type = "response"
)

pred_2 / pred_1
exp(katamuki)


# GLMによりグラフにひかれた線の意味 ------------------------------------------------------

# 図示
pred_data_2 <- data.frame(esa = seq(0, 5, 0.1))
pred_plot <- predict(
  glm_pois, pred_data_2, type = "response"
)

plot(
  neko ~ esa, pch = 16, cex = 2, 
  data = d6, main = "ポアソン回帰"
)
lines(
  pred_plot ~ pred_data_2$esa, lwd = 2
)


# 予測値の意味
pred_1 <- predict(
  glm_pois, data.frame(esa = 1), type = "response"
)
pred_1

# 餌の量が1の時に、猫の個体数が7になる確率
dpois(lambda = pred_1, 7)

# 餌の量が1の時に、猫の個体数が10になる確率
dpois(lambda = pred_1, 10)

