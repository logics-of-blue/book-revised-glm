
# 改訂版　平均・分散から始める一般化線形モデル


# Rの文法：条件を満たす値の数え方 --------------------------------------------------------

# 論理演算
2 < 3
2 > 3

# たくさんの値に対して論理演算を行う
1:10 > 6

# 論理演算を応用して数をかぞえる
sum(1:10 > 6)

# subset関数を用いるやり方
data <- 1:10
subset(data, data > 6)
length(subset(data, data > 6))


# RによるPB検定1：統計モデルの作成 ------------------------------------------------------

# データの作成
d2 <- data.frame(
  length = c(2, 4, 10, 12, 6, 8),
  medicine = c("A","A","B","B","C","C")
)
d2$medicine <- as.factor(d2$medicine)

# データの表示
d2

summary(d2)

# medicine によってlengthが変化するモデル
model_anova <- lm(length  ~ medicine, data = d2)

# medicine　によってlengthが変化しないモデル
model_null <- lm(length  ~ 1, data = d2)


# RによるPB検定2：標本からF比を計算 -----------------------------------------------------

# F比の計算
anova(model_anova)

# anova関数で返される値
names(anova(model_anova))

# F比の抽出
anova(model_anova)$"F value"
anova(model_anova)$"F value"[1]


# RによるPB検定3：シミュレーションデータ作成 -------------------------------------------------

# シミュレーション
simulate(model_null, 1)

# medicine をシミュレーション結果に付け加える
sim_data <- cbind(
  simulate(model_null, 1),
  as.factor(c("A","A","B","B","C","C"))
)
colnames(sim_data) <- c("length ","medicine")

sim_data


# RによるPB検定4：F比を多数計算する -----------------------------------------------------

# シミュレーション回数
sim_size <- 10000

# シミュレーションデータを Nsim の回数分発生させる
set.seed(2)
sim <- simulate(model_null, sim_size)

# F比を 10000回計算
sim_fvalue <- numeric(sim_size)
for (i in 1:sim_size) {
  sim_data <- cbind(
    sim[i],
    as.factor(c("A","A","B","B","C","C"))
  )
  colnames(sim_data) <- c("length", "medicine")
  model <- lm(length ~ medicine, data = sim_data)
  sim_fvalue[i] <- anova(model)$"F value"[1]
}

# ヒストグラムの作成
hist(
  subset(sim_fvalue, sim_fvalue < 20),
  main = "F比のヒストグラム"
)


# RによるPB検定5：p値の算出 ---------------------------------------------------------

# F比が16以上だったものを数える
sum(sim_fvalue >= 16)

# p値
sum(sim_fvalue >= 16) / sim_size

# 参考
# Rの分散分析で計算されたp値
anova(model_anova)

