rm(list = ls())
library(conflicted)
library(tidyverse)
conflicts_prefer(dplyr::filter)

# パラメータ設定
n_games <- 500
# target_n <- n_games
n_wins <- 415
p <- n_wins / n_games # 勝率0.830
q <- 1 - p # 負ける確率0.170

# 状態の定義
states <- c("0", "1", "2", "3")  # 状態0: 0連敗中, 1:1連敗中, 2:2連敗中, 3:3連敗経験 (吸収)

# 初期状態確率ベクトル
vec_pi_0 <- c(1, 0, 0, 0)
# 初期分布を明示的に 1×4 の行列（colnames付き）にする
pi_0 <- matrix(vec_pi_0, nrow = 1, 
                   dimnames = list(NULL, states))  


# 遷移行列の定義
transMatrix <- matrix(c(
  p, q, 0, 0,
  p, 0, q, 0,
  p, 0, 0, q,
  0, 0, 0, 1
), nrow = 4, byrow = TRUE)
rownames(transMatrix) <- states
colnames(transMatrix) <- states

df <- matrix(0, nrow = n_games + 1, ncol = 4) # 0戦目～500戦目 = 501行
colnames(df) <- paste0("state", 0:3)       # 後で使う列名に統一

# 1行目（0戦目）に初期分布を入れる
df[1, ] <- pi_0
# 現在値
current <- pi_0

# 1戦目～500戦目を順に計算
for(i in seq_len(n_games)) {
  current <- current %*% transMatrix      # 1×4 行列積 → 次の分布（colnamesも引き継ぐ）
  df[i + 1, ] <- current
}

# tibbleに変換して仕上げ
df <- as_tibble(df) |> 
  mutate(n = 0:n_games, .before = 1) |>
  mutate(prob_no_3_losses = 1 - state3)

g <- ggplot(data = df,
  mapping = aes(x = n,
                 y = prob_no_3_losses)) +
  geom_line(color = "blue", linewidth = 1) +
  labs(title = "勝率.0830の棋士が3連敗を避ける確率の推移",
       x = "試行回数",
       y = "3連敗回避確率") +
  theme_minimal() +
  ylim(0, 1)
plot(g)
# ggsave("P_avoid_3losses_row.png", plot = g,
#        width = 2039,
#        height = 1447,
#        units = c("px"))
