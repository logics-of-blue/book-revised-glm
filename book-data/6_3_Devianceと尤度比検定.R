
# 改訂版　平均・分散から始める一般化線形モデル


# 誤差の計算：正規分布を仮定できないとき -----------------------------------------------------

# 正規分布は期待値に対して左右対称
dnorm(mean = 3, sd = 2, 2)
dnorm(mean = 3, sd = 2, 4)

# ポアソン分布は期待値に対して左右非対称
# 期待値が3の時に2個体現れる確率
dpois(lambda = 3, 2)

# 期待値が3の時に4個体現れる確率
dpois(lambda = 3, 4)


# RによるDeviance 1：データの準備 ---------------------------------------------------

# データの作成
d6 <- data.frame(
  esa = c(1, 2, 3, 4),
  neko = c(4, 10, 7, 14)
)


# RによるDeviance 2：カンペキ対数尤度の計算 ----------------------------------------------

# 「猫の個体数の期待値は4だ」と予測して、本当に4個体いた時の確率
dpois(lambda = 4, 4)


# カンペキ対数尤度の計算
pred_kanpeki <- c(4, 10, 7, 14)
pred_kanpeki

kanpeki_loglik <- sum(
  log(dpois(lambda = pred_kanpeki, d6$neko))
)

kanpeki_loglik


# RによるDeviance 3：GLMの対数尤度の計算 ----------------------------------------------

# ポアソン回帰対数尤度の計算
# モデルの推定
glm_pois <- glm(neko ~ esa, family = "poisson", data = d6)

# 予測
pred_data_1 <- data.frame(esa = c(1, 2, 3, 4))
pred_glm <- predict(
  glm_pois, data = pred_data_1, type = "response"
)

pred_glm 

# 対数夕dの計算
glm_loglik <- sum(
  log(dpois(lambda = pred_glm, d6$neko))
)

glm_loglik

# Rの関数を用いる
logLik(glm_pois)


# RによるDeviance 4：Devianceの計算 ----------------------------------------------

# Deviance
2 * (kanpeki_loglik - glm_loglik)

# Rの関数を用いる
deviance(glm_pois)


# Deviance残差 --------------------------------------------------------------

# Deviance残差
sa <- log(dpois(lambda = pred_kanpeki, d6$neko)) - 
  log(dpois(lambda = pred_glm, d6$neko))
sqrt(sa * 2)

# Rの関数を用いる
resid(glm_pois, type="deviance")

# Deviance残差の2乗和はDevianceと一致する
sum(resid(glm_pois, type="deviance")^2)


# Devianceの差の検定 -----------------------------------------------------------

# モデルの推定
glm_pois_null <- glm(neko ~ 1, family = "poisson", data = d6)
glm_pois <- glm(neko ~ esa, family = "poisson", data = d6)

# Devianceの計算
deviance(glm_pois_null)
deviance(glm_pois)

# p値の計算
dev <- deviance(glm_pois_null) - deviance(glm_pois)
1 - pchisq(dev, df = 1)

anova(glm_pois, test = "Chisq")


# Devianceの差の検定におけるType II ANOVA ------------------------------------------

# Type II ANOVA
library(car)
Anova(glm_pois)


# 一般化線形モデルに対するsummary関数の利用 ------------------------------------------------

# summary関数
summary(glm_pois)

# 擬似尤度
glm_quasi_pois <- glm(
  neko ~ esa, family = "quasipoisson", data = d6
)
summary(glm_quasi_pois)


# 一般化線形モデルによる解析手順の復習 ------------------------------------------------------

# 解析手順復習
# 推定
glm_pois <- glm(neko ~ esa, family = "poisson", data = d6)

# 結果の表示
glm_pois

# 検定
library(car)
Anova(glm_pois)

