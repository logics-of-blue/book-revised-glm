
# 改訂版　平均・分散から始める一般化線形モデル


# Rでみる分散分析モデル -------------------------------------------------------------

# データの作成
d2 <- data.frame(
  length = c(2, 4, 10, 12, 6, 8),
  medicine = c("A","A","B","B","C","C")
)

#　分散分析モデルの作成
model_anova <- lm(length ~ medicine, data = d2)

# 係数
coef(model_anova)


# モデル① 複雑なモデル
model_1 <- lm(length ~ medicine, data = d2)

# モデル② 簡単なモデル
model_2 <- lm(length ~ 1, data = d2)

# 1章と同じやり方
anova(model_1)

# モデル選択ならこっち
anova(model_1, model_2)

