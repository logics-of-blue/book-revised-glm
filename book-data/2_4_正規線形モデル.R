
# 改訂版　平均・分散から始める一般化線形モデル


# Rによる解析2：データの読み込み --------------------------------------------------------

# データの読み込み
d4 <- read.delim("clipboard")

# データの読み込みその2
d4 <- read.csv("data0_linearModel.csv")

# データの最初の3行
head(d4, 3)

# データの要約
summary(d4)

# データの変換
d4$medicine <- as.factor(d4$medicine)

# 変換をした後で要約を行う
summary(d4)


# Rによる解析3：データの図示 ----------------------------------------------------------

# データの図示
plot(d4)


# Rによる解析4：lm関数によるモデリング ----------------------------------------------------

# 正規線形モデルの作成
lm_model <- lm(length ~ food + medicine, data = d4)


# Rによる解析5：検定 --------------------------------------------------------------

# 検定
anova(lm_model)


# Rによる解析6：summary関数によるモデルの要約 ----------------------------------------------

# summary関数の使用
summary(lm_model)

# モデル選択に基づく分散分析
lm_model_null <- lm(length ~ 1, data = d4)
anova(lm_model, lm_model_null)


# Rによる解析7：係数の抽出 -----------------------------------------------------------

# ドルマークの復習
d4$length

# 係数の抽出
lm_model
lm_model$coef
lm_model$coef[1]
lm_model$coef[2]
lm_model$coef[3]

seppen <- as.numeric(lm_model$coef[1])
keisu_food <- as.numeric(lm_model$coef[2])
keisu_medicine <- as.numeric(lm_model$coef[3])


# Rによる解析8：モデルの係数を用いた予測 ----------------------------------------------------

# 予測値
# food=0,  medicine=no
seppen

# food=20, medicine=no
seppen + keisu_food * 20

# food=20, medicine=yes
seppen + keisu_food * 20 + keisu_medicine


# Rによる解析9：predict関数による予測 --------------------------------------------------

# predict関数を用いた予測
pred_data_1 <- data.frame(food = 0, medicine = "no") 
pred_data_1

predict(lm_model, pred_data_1)

pred_data_2 <- data.frame(food = 20, medicine = "no") 
predict(lm_model, pred_data_2)

pred_data_3 <- data.frame(food = 20, medicine = "yes") 
predict(lm_model, pred_data_3)


# Rによる解析10：予測用データセットの作成 ---------------------------------------------------

# 予測データの作成
10:100

# 10から100まで変化させたえさの量
newfood <- 10:100

# 予測用データフレーム
pred_data_4 <- data.frame(food = newfood, medicine = "yes")
pred_data_5 <- data.frame(food = newfood, medicine = "no")

# 予測値
pred_medicine_yes <- predict(lm_model, pred_data_4)
pred_medicine_no <- predict(lm_model, pred_data_5)


# Rによる解析11：モデルの図示 ---------------------------------------------------------

# ちょっと複雑なプロット
plot(
  length ~ food,
  data = d4,
  pch = c(1, 16)[d4$medicine],
  ylab = "length",
  xlab = "food",
  main = "薬の有無別、体長と餌の量の関係",
  cex.main = 1.5,
  font.lab = 2
)

# 予測値の図示
lines(pred_medicine_yes ~ newfood, lwd = 2, lty = 1)
lines(pred_medicine_no ~ newfood, lwd = 2, lty = 2)

# 凡例
legend(
  "topleft",
  legend = c("薬あり", "薬なし"), 
  pch = c(16, 1),
  lty = c(1, 2),
)

