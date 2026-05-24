
# 改訂版　平均・分散から始める一般化線形モデル


# RによるAIC 1：AICの計算 --------------------------------------------------------

# データの読み込み
d5 <- read.csv("data1_typeII_anova.csv")
d5$time <- as.factor(d5$time)
d5$sex <- as.factor(d5$sex)

# データの先頭行
head(d5, n = 3)

#　4つの変数を一つにまとめて統計モデリングする
model_all <- lm(sell ~., data = d5)

# 説明変数が何もないモデル
model_null <- lm(sell ~ 1, data = d5)

# AICの計算
AIC(model_all, model_null)


# RによるAIC 2：step関数による自動モデル選択 ----------------------------------------------

# step関数による自動変数選択の実行
model_step <- step(model_all)

# 変数選択の結果
model_step

# AICの差分の確認
model_2 <- update(model_all, ~.-experience)
AIC(model_all) - AIC(model_2)

# ステップワイズ法による変数選択
model_stepwise <- step(model_all, direction = "both")


# RによるAIC 3：MuMInによる総当たり法の実行 ----------------------------------------------

# 総当たり法による変数選択
# install.packages("MuMIn")としてから実行
library(MuMIn)
options(na.action = "na.fail")
result_dredge <- dredge(model_all, rank = "AIC")

# 総当たり法による変数選択の結果
result_dredge

# AIC最小からの差が2未満のAICを持つものだけを取得する
subset(result_dredge, delta < 2)


# 「ぜひ入れたい変数」があるときの変数選択の仕方 -------------------------------------------------

# step関数を用いて「どうしても入れたい変数」を指定する
step_experience <- step(
  model_all, scope = list(lower = ~ 1 + experience)
)

# dredge関数を用いて「どうしても入れたい変数」を指定する
result_dredge_experience <- dredge(
  model_all, rank = "AIC", subset = ~ experience
)

