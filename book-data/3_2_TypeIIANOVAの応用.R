
# 改訂版　平均・分散から始める一般化線形モデル


# 解析手順2：データの読み込みと図示 -------------------------------------------------------

# データの読み込み
d5 <- read.csv("data1_typeII_anova.csv")
d5$time <- as.factor(d5$time)
d5$sex <- as.factor(d5$sex)

# データの先頭行の確認
head(d5, 3)

# データの要約
summary(d5)

# データの図示
plot(d5)

# ボックスプロット
par(mfrow = c(1, 2))
boxplot(sell ~ sex, data = d5)
boxplot(sell ~ time, data = d5)
par(mfrow = c(1, 1))



# よくない解析の例 ----------------------------------------------------------------

#　チラシを配った人の性別によって売り上げは有意に変化するか？
t.test(sell ~ sex, data = d5)

# 配った時間帯によって売り上げは有意に変化するか？
t.test(sell ~ time, data = d5)


# 店員さんの経験年数によって、売り上げは有意に変化するか？
anova(lm(sell ~ experience, data = d5))

# 配ったチラシの枚数によって、売り上げは有意に変化するか？
anova(lm(sell ~ n.sheets, data = d5))



# 変数を1つずつ検定すべきでない理由 -------------------------------------------------------

# 説明変数の関係性のグラフ
par(mfrow = c(1, 2))
plot(n.sheets ~ experience, data = d5)
plot(sex ~ time, data = d5)
par(mfrow=c(1, 1))



# 解析手順3：統計モデルの作成 ----------------------------------------------------------

#　4つの変数を一つにまとめて統計モデリングする
sell_model_1 <- lm(sell ~., data = d5)

# これと同じ結果
# lm(sell ~ experience + n.sheets + time + sex, data = d5)


# 解析手順4：検定（Type II ANOVA） -------------------------------------------------

#　install.packages("car")　を実行したあとに実行
library(car)

#　Type II ANOVA
Anova(sell_model_1)



# 解析手順5：モデル選択 -------------------------------------------------------------

#　性別はいらなさそうだったので切る
sell_model_2 <- update(sell_model_1, ~.-sex)

# 再度検定
Anova(sell_model_2)

#　さらに経験もいらなさそうだったので切る
sell_model_3 <- update(sell_model_2, ~.-experience)
Anova(sell_model_3)


# 解析手順6：モデルの解釈 ------------------------------------------------------------

# モデル選択後の係数
coef(sell_model_3)

# モデル選択前の変数
coef(sell_model_1)


