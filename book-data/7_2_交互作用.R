
# 改訂版　平均・分散から始める一般化線形モデル


# データの例 -------------------------------------------------------------------

# サンプルデータの作成
d8 <- data.frame(
  beer = c(4, 3, 5, 5, 8, 7, 4, 4, 2, 3),
  temperature = c(1, 2, 3, 4, 5, 1, 2, 3, 4, 5),
  weather = c(rep("fine", 5), rep("rain", 5))
)
d8$weather <- as.factor(d8$weather)

d8

# データを晴れと雨に分ける
data_fine <- subset(d8, d8$weather == "fine")
data_rain <- subset(d8, d8$weather == "rain")

# 全データをまとめたものと、晴れ・雨別のデータでモデリングする
model_single <- lm(beer ~ temperature, data = d8)
model_fine <- lm(beer ~ temperature, data = data_fine)
model_rain <- lm(beer ~ temperature, data = data_rain)

# 各モデルの係数
model_single$coef
model_fine$coef
model_rain$coef


# 交互作用をRで表す ---------------------------------------------------------------

# 交互作用を入れたモデル
model_interaction <- lm(beer ~ temperature * weather, data = d8)

# どのやり方でも同じ
lm(beer ~ temperature + weather + temperature:weather, data = d8)
lm(beer ~ (temperature + weather)^2, data = d8)
lm(beer ~ (.)^2, data = d8)


# 交互作用を入れたモデルの係数 ----------------------------------------------------------

model_interaction$coef


# Type III ANOVAによる検定 ------------------------------------------------

# 通常の分散分析(Type I ANOVA)
anova(model_interaction)

# Type II ANOVA
library(car)
Anova(model_interaction)

# Type III ANOVA
Anova(model_interaction, type="III")



# 交互作用を入れたモデルの図示 ----------------------------------------------------------

# 予測のためのデータセット
pred_data_fine <- data.frame(temperature = 1:5, weather = "fine")
pred_data_rain <- data.frame(temperature = 1:5, weather = "rain")

# 予測値
pred_fine <- predict(model_interaction, pred_data_fine)
pred_rain <- predict(model_interaction, pred_data_rain)


# 図示

# グラフの横軸
temperature_plot <- 1:5

# 天気別に色分けした散布図
plot(
  beer ~ temperature, data = d8,
  pch = c(1, 16)[d8$weather],
  main = "お天気別ビールの売り上げグラフ"
)

# 晴れの日の回帰直線
lines(pred_fine ~ temperature_plot, lwd = 2)

# 雨の日の回帰直線
lines(pred_rain ~ temperature_plot, lwd = 2, lty = 2)

# 凡例
legend(
  "top", pch = c(1, 16), lty = c(1, 2),
  legend = c("晴れ", "雨")
)

