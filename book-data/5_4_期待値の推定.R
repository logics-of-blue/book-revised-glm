
# 改訂版　平均・分散から始める一般化線形モデル


# Rの文法：forループ(繰り返し処理) -----------------------------------------------------

# 「こんにちは」と表示させる
print("こんにちは")

# 「こんにちは」と10回表示させる
for (i in 1:10) {
  print("こんにちは")
}

# iの値は変化する
for (i in 1:5) {
  print(i)
}


# Rの文法：forループによる計算結果の格納処理 -------------------------------------------------

# 特定の値だけを抽出する
array <- c("A", "B", "C")
array
array[2]

# 特定の値だけを変化させる
array[2] <- "New"
array

# 複数の計算を行い、その結果を格納する方法
# 計算結果の入れ物
result <- numeric(10)
result

# 1~10までの値を2倍したものをresultに格納する
x <- 1:10
x

result[1] <- x[1] * 2
result

result[2] <- x[2] * 2
result

# xの長さの取得
length(x)

# resultの初期化
result <- numeric(10)

# forループで一気に計算
for(i in 1:length(x)) {
  result[i] <- x[i]*2
}
result

# 先ほどの例は、forループ無しでもOK
x * 2


# シミュレーションの実行 -------------------------------------------------------------

# シミュレーションの回数
sim_size <- 10000

# 標本平均を格納する入れ物
mean_vec <- numeric(sim_size)

# 標本平均に5を足した結果を格納する入れ物
mean_add5_vec <- numeric(sim_size)

# 最初の1つを除き、データを捨てた結果を格納する入れ物
only1_data_vec <- numeric(sim_size)

# 乱数の種
set.seed(1)

# シミュレーションの実行
for (i in 1:sim_size) {
  data_loop <- rnorm(n = 10, mean = 10, sd = sqrt(2))
  mean_vec[i] <- mean(data_loop)
  mean_add5_vec[i] <- mean(data_loop) + 5
  only1_data_vec[i] <- data_loop[1]
}


# 推定量の期待値と不偏性 -------------------------------------------------------------

# シミュレーション結果
head(mean_vec, 5)

# 推定結果の平均値の比較
mean(mean_vec)
mean(mean_add5_vec)
mean(only1_data_vec)


# 推定量の分散 ------------------------------------------------------------------

# 推定結果の分散の比較
var(mean_vec)
var(mean_add5_vec)
var(only1_data_vec)


# 推定量の標準偏差としての標準誤差 --------------------------------------------------------

sim_n = 10    # シミュレーションのサンプルサイズ
sim_sigma = 2 # シミュレーションにおける分散

# 理論上の、標本平均の分散
sim_sigma / sim_n

# シミュレーションで得られた標本平均の分散
var(mean_vec)


# 理論上の、標本平均の標準偏差
sqrt(sim_sigma / sim_n)

# シミュレーションで得られた標本平均の標準偏差
sd(mean_vec)



# 参考

par(mfrow = c(1, 2),
    mar = c(5, 2, 4, 2))
hist(
  mean_vec, breaks = seq(0, 20, 0.1), 
  xlim = c(5, 17), ylim = c(0, 1000)
)
hist(
  only1_data_vec, breaks = seq(0, 20, 0.1),
  xlim = c(5, 17), ylim = c(0, 1000)
)
par(mfrow = c(1, 1))

