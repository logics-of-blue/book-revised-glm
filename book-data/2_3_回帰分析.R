
# 改訂版　平均・分散から始める一般化線形モデル


# Rによる最小二乗法2：データの準備とプロット --------------------------------------------------

# サンプルデータの作成
d3 <- data.frame(
  beer = c(4, 3, 5, 5, 8),
  temperature = c(1, 2, 3, 4, 5)
)

# データの確認
d3


# データのプロット
plot(beer ~ temperature, 
     xlim = c(0, 6), ylim = c(2, 8), data = d3)


# Rによる最小二乗法3：予測関数の作成 ------------------------------------------------------

# 予測するための関数
yosoku <- function(a, b, temperature) {
  beerhat <- a * temperature + b
  beerhat
}

yosoku(a = 2, b = 1, temperature = 3)


#　残差平方和計算
a <- 2	# 傾き
b <- 2	# 切片

# 予測値の計算
beerhat <- yosoku(a, b, d3$temperature)
beerhat

# 予測残差の計算
zansa <- d3$beer - beerhat
zansa

# 残差平方和
sum(zansa^2)

# 傾きと切片が2であるときの予測結果
plot(
  beer ~ temperature, 
  ylim = c(2, 13),
  main = "a=2,b=2の時の予測結果",
  data = d3
)
abline(a = 2, b = 2)


# Rによる最小二乗法5：残差平方和計算関数の作成 -------------------------------------------------

# 残差平方和を一発で計算する関数
calc_rss <- function(par){
  beerhat <- yosoku(par[1], par[2], d3$temperature)
  zansa <- d3$beer - beerhat
  rss <- sum(zansa^2)
  rss
}

calc_rss(c(2, 2))


# Rによる最小二乗法6：最適化関数optim ---------------------------------------------------

# 最適化
optim(c(2,2), calc_rss)


# Rのlm関数による回帰分析 -----------------------------------------------------------

# Rの関数を使う
lm(beer ~ temperature, data = d3)


# 正しい予測結果
plot(
  beer ~ temperature, 
  ylim = c(2,13),
  main = "最小二乗法による予測結果", 
  data = d3
)
abline(lm(beer ~ temperature, data = d3))


# 回帰分析の検定2：誤差と効果に分ける方法 ----------------------------------------------------

# 検定
1 - pf(7.5, 1, 3)


# 回帰分析の検定3：モデル選択による方法 -----------------------------------------------------

# 回帰分析でモデル選択
model_null <- lm(beer ~ 1, data = d3)
model_null


# 回帰分析の検定4：Rで実行 -----------------------------------------------------------

# モデルを組む
model_kaiki <- lm(beer ~ temperature, data = d3)

# 普通の分散分析
anova(model_kaiki)

# モデル選択的な考えで分散分析
anova(model_kaiki, model_null)


# summary関数 ---------------------------------------------------------------

# summary関数の使用
summary(model_kaiki)

