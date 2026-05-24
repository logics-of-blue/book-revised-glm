
# 改訂版　平均・分散から始める一般化線形モデル


# χ2検定：Rによる計算 -------------------------------------------------------------

# 予測マシーンを使った
yosoku_machine <- data.frame(
  prediction = rep(c("happen", "no"), 2),
  earthquake = rep(c("happen", "no"), each = 2),
  freq = c(30, 10, 180, 180)
)

yosoku_machine

# 分割表形式に変換
yosoku_machine_table <- xtabs(freq ~., yosoku_machine)
yosoku_machine_table

# 検定
chisq.test(yosoku_machine_table, correct = FALSE)


# Rによる対数線形モデル1：データの読み込み ---------------------------------------------------

# すごい予測マシーン
sugoi_machine <- data.frame(
  prediction = rep(c("happen", "no"), 2),
  earthquake = rep(c("happen", "no"), each = 2),
  freq = c(30, 10, 15, 385)
)

sugoi_machine

# 分割表形式に変換
sugoi_machine_table <- xtabs(freq ~., sugoi_machine)
sugoi_machine_table


# Rによる対数線形モデル2：モデルの推定 -----------------------------------------------------

# 対数線形モデルの作成。データはdata.frame形式のものを使うことに注意
model_sugoi_machine <- glm(
  freq ~ (.)^2, data = sugoi_machine, family="poisson"
)

# 係数
exp(model_sugoi_machine$coef)


# Rによる対数線形モデル3：検定 ----------------------------------------------------

# 検定
library(car)
Anova(model_sugoi_machine, type="III")


# 複雑な分割表への対数線形モデルの適用 ------------------------------------------------------

# すごい予測マシーンは、予測を改善したか？

# データの結合
compare_machine <- rbind(yosoku_machine, sugoi_machine)
compare_machine$machine <- rep(c("normal", "sugoi"), each = 4)

compare_machine

# 分割表形式にする
compare_machine_table <- xtabs(
  freq ~ ., data = compare_machine)
compare_machine_table

# モデルを作る
model_compare <- glm(
  freq ~ (.)^3, data = compare_machine, family = "poisson"
)

# 検定
Anova(model_compare, type="III")

