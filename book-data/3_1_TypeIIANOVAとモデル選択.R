
# 改訂版　平均・分散から始める一般化線形モデル


# 解析の準備 -------------------------------------------------------------------

# データの読み込み
d4 <- read.csv("data0_linearModel.csv")
d4$medicine <- as.factor(d4$medicine)

# 正規線形モデルの作成
lm_model_1 <- lm(length ~ food + medicine, data = d4)

# 検定
anova(lm_model_1)


# モデル選択と「フツーの」分散分析の違い -----------------------------------------------------

# モデル選択
lm_model_2 <- lm(length ~ medicine, data = d4)
lm_model_3 <- lm(length ~ food, data = d4)

# 薬の有無が体長にもたらす影響を検定
anova(lm_model_1, lm_model_3)

# 餌の多少が体長にもたらす影響を検定
anova(lm_model_1, lm_model_2)

# 通常の検定とモデル選択との比較
# Sum of Sq に注目してください
lm_model_null <- lm(length ~ 1, data = d4)
anova(lm_model_3, lm_model_null)

anova(lm_model_1)


# Rによる解析1：パッケージのダウンロード ----------------------------------------------------

# パッケージのダウンロード
# 最初の一回だけ実行します
# Rを「管理者として実行」しなければ使えません
# install.packages("car")          # (コメントにしています)


# Rによる解析2：ライブラリの読み込み ------------------------------------------------------

# ライブラリの読み込み
library(car)


# Rによる解析3：Anova関数の実行 ------------------------------------------------------

# データの読み込み
d4 <- read.csv("data0_linearModel.csv")
d4$medicine <- as.factor(d4$medicine)

# 正規線形モデルの作成
lm_model_1 <- lm(length ~ food + medicine, data = d4)

# Type II ANOVAの実行
Anova(lm_model_1)

