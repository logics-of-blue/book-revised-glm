
# 改訂版　平均・分散から始める一般化線形モデル


# ゼロ切断分布 ------------------------------------------------------------------

# 普通のポアソン分布
dpois(3, lambda = 1)

# 0切断のポアソン分布
pois_zero <- 1 - dpois(0, lambda = 1)	# 0以上になる確率
pois_zero

# 0より大きいという条件で、3が出る確率
dpois(3, lambda = 1) / pois_zero

# install.packages("VGAM")　を実行した後で、以下を実行してください。
library(VGAM)
dzapois(3, lambda = 1, pobs0 = 0)


# Rによるゼロ切断モデル1：データの作成 -----------------------------------------------------

# 乱数の種
set.seed(1)

# シミュレーションデータの作成
sim_size <- 200
x <- rnorm(n = sim_size)
log_lambda <- x * 1.3 - 0.5
y <- numeric(sim_size)
for(i in 1:sim_size) {
  y[i] <- rpois(lambda = exp(log_lambda[i]), n = 1)
}


#　サンプルデータをデータフレームに入れる
data_sim <- data.frame(y = y, x = x)
head(data_sim, n = 3)

# ゼロを切った
data_sim_cut <- subset(data_sim, data_sim$y > 0)

# データがかなり減った
nrow(data_sim_cut)


# Rによるゼロ切断モデル2：モデルの推定 -----------------------------------------------------

# 正しいデータでポアソン回帰
glm_pois <- glm(y ~ x, data = data_sim, family = "poisson")

#　ゼロ切断データへ普通のポアソン回帰を実行
glm_pois_dame <- glm(
  y ~ x, data = data_sim_cut, family = "poisson"
)

#　ゼロ切断モデル
glm_pos_pois <- vglm(
  y ~ x, data = data_sim_cut, family = "pospoisson"
)

# 係数の比較
glm_pois
glm_pois_dame
glm_pos_pois


# Rによるゼロ切断モデル3：検定 ---------------------------------------------------------

# 尤度比検定
lrtest(glm_pos_pois)


# Rによるゼロ切断モデル4：図示 ---------------------------------------------------------

# 予測用データセットの作成
pred_data <- data.frame(x=seq(-2, 3, by=0.1))

# 予測値の計算
pred_pois <- predict(glm_pois, pred_data, type="response")

pred_pois_dame <- predict(
  glm_pois_dame, pred_data, type="response"
)

pred_pos_pois <- predict(
  glm_pos_pois, pred_data, type="response"
)

# 図示
x_plot <- seq(-2, 3, by=0.1)
plot(
  y ~ x, data = data_sim_cut, ylim = c(0, 25),
  main = "ゼロ切断データへのモデリング"
)
lines(pred_pois ~ x_plot, lwd = 3)
lines(pred_pos_pois ~ x_plot, lwd = 3, lty = 2)
lines(pred_pois_dame ~ x_plot, lwd = 3, lty = 3)
legend(
  "topleft", lty = c(1, 2, 3), lwd = 2,
  legend=c("正しい結果", "ゼロ切断", "ダメなポアソン回帰")
)

