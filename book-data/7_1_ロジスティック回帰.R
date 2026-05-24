
# 改訂版　平均・分散から始める一般化線形モデル


# Rでみる二項分布 ----------------------------------------------------------------

# 二項分布

# 組み合わせ
choose(5, 3)

# 二項分布
p <- 0.2
n <- 5
x <- 3
choose(n, x) * p^x * (1 - p)^(n - x)

# Rの関数を使う
dbinom(3, size = 5, prob = 0.2)


# 二項分布のグラフ
x <- 1:20
dbinom_plot <- dbinom(x, size = 20, prob = 0.2)

plot(
  dbinom_plot ~ x, type = "b", pch = 16,
  main = "p=0.2, n=20の二項分布"
)


# Rによるロジスティック回帰1：データの図示 ---------------------------------------------------

# データの読み込み
d7 <- read.csv("data2_logistic.csv")

# データの変換
d7$price <- as.factor(d7$price)

# 先頭行
head(d7, n = 3)

# データの要約
summary(d7)


# 参考
# 単純なグラフだと中身がわからない
plot(d7)

# データの図示
# 金額に合わせてデータを分ける
d7_200yen <- subset(d7, d7$price == "200yen")
d7_500yen <- subset(d7, d7$price == "500yen")

action200yen <- tapply(
  d7_200yen$action, d7_200yen$amount, mean
)
action500yen <- tapply(
  d7_500yen$action, d7_500yen$amount, mean
)

action200yen
action500yen


amount_plot <- seq(100, 300, 20)
plot(
  jitter(action, 0.2) ~ jitter(amount), 
  data = d7, main = "焼きそばの売れ行き",
  xlab = "焼きそばの量", ylab = "買わない = 0、買う = 1",
  pch = c(1, 3)[d7$price]
)

lines(action200yen ~ amount_plot, type = "b", pch = 1)
lines(action500yen ~ amount_plot, type = "b", pch = 3)

legend(
  "left", pch = c(1, 3),
  legend = c("200円", "500円")
)


# Rによるロジスティック回帰2：推定と検定 ----------------------------------------------------

# 一般化線形モデルの推定
glm_binom <- glm(
  action ~ amount + price,
  data = d7,
  family = "binomial"
)

glm_binom

# 検定
library(car)
Anova(glm_binom)


# 成功確率の予測値 ----------------------------------------------------------------

# 予測
pred_data_1 <- data.frame(amount = 200, price = "200yen")
pred_data_2 <- data.frame(amount = 201, price = "200yen")
pred_data_3 <- data.frame(amount = 200, price = "500yen")

pred_1 <- predict(glm_binom, pred_data_1, type = "response")
pred_2 <- predict(glm_binom, pred_data_2, type = "response")
pred_3 <- predict(glm_binom, pred_data_3, type = "response")

pred_1
pred_2
pred_3

# 参考 線形予測子との関係
1 / (1 + exp(-predict(glm_binom, pred_data_1)))
pred_1


# オッズと係数の関係 ---------------------------------------------------------------

# オッズと係数の関係
odds_1 <- pred_1 / (1 - pred_1)
odds_2 <- pred_2 / (1 - pred_2)
odds_3 <- pred_3 / (1 - pred_3)

odds_1
odds_2
odds_3

# オッズの比とモデルの係数の関係
exp(glm_binom$coef)
odds_2 / odds_1
odds_3 / odds_1



# ロジスティック回帰の図示 ------------------------------------------------------------

# 成功確率の図示
# 予測用データセット
pred_data200yen <- data.frame(amount = 100:300, price="200yen")
pred_data500yen <- data.frame(amount = 100:300, price="500yen")

# 予測値
pred200yen <- predict(
  glm_binom, pred_data200yen, type="response"
)
pred500yen <- predict(
  glm_binom, pred_data500yen, type="response"
)

# 図示

# グラフの横軸
amount_plot <- 100:300

# 横軸に焼きそばの量
# 縦軸に「買う・買わない」の違いを示した散布図
plot(
  jitter(action, 0.2) ~ jitter(amount), 
  data = d7, main = "焼きそばの売れ行き",
  xlab = "焼きそばの量", ylab = "買わない=0、買う=1",
  pch = c(1,3)[d7$price]
)

# 200円で販売した時の予測購入率の折れ線グラフ
lines(pred200yen ~ amount_plot, lwd =2)

# 500円で販売した時の予測購入率の折れ線グラフ
lines(pred500yen ~ amount_plot, lwd = 2, lty = 2)

# 凡例
legend(
  "left", lty = c(1, 2),
  legend = c("200円", "500円")
)


# モデルの予測結果を意思決定に使用する ------------------------------------------------------

# 何グラム入れて何円で売るのがよい？
cost <- 30 + (100:300) * 0.5

rieki200 <- pred200yen * 200 - cost
rieki500 <- pred500yen * 500 - cost

# グラフの横軸
amount_plot <- 100:300

# 横軸に焼きそばの量、縦軸に200円で販売した時の
# 利益の期待値を置いた折れ線グラフ
plot(
  rieki200 ~ amount_plot, ylim = c(-150, 150), 
  ylab = "利益の期待値", xlab = "焼きそばの量",
  main = "焼きそばの利益プロット", type = "l", lwd = 2
)

# 縦軸に500円で販売した時の利益の期待値を置いた折れ線グラフ
lines(rieki500 ~ amount_plot, lwd = 2, lty = 2)

# 高さ0に横線を引く
abline(h = 0)

# 凡例
legend(
  "topleft", lty=c(1, 2),
  legend = c("200円", "500円")
)

# 儲けの最大値と、その時の焼きそばの量
data_rieki200 <- data.frame(rieki = rieki200, amount = 100:300)
data_rieki500 <- data.frame(rieki = rieki500, amount = 100:300)

subset(
  data_rieki200,
  data_rieki200$rieki == max(data_rieki200$rieki)
)

subset(
  data_rieki500,
  data_rieki500$rieki == max(data_rieki500$rieki)
)


