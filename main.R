# ============================================================
# penguin.csv を使った高校レベル統計学習スクリプト (main.R)
# ============================================================

# ------------------------------------------------------------
# 1. データの読み込みと確認
# ------------------------------------------------------------
penguins <- read.csv("penguins.csv")

# 最初の6行を表示
head(penguins)

# データの構造を確認（文字型・数値型などの確認）
str(penguins)

# 欠損値（NA：空欄）が各列にいくつあるか確認
colSums(is.na(penguins))

# 体重（body_mass_g）の基本的な要約（最小値・四分位数・中央値・平均・最大値）
summary(penguins$body_mass_g)


# ------------------------------------------------------------
# 2. 記述統計と箱ひげ図（分布・ばらつきの確認）
# ------------------------------------------------------------
# 種類（species）ごとの平均体重（na.rm = TRUE で空欄を除外）
tapply(penguins$body_mass_g, penguins$species, mean, na.rm = TRUE)

# 種類ごとの中央値
tapply(penguins$body_mass_g, penguins$species, median, na.rm = TRUE)

# 種類ごとの標準偏差（ばらつきの大きさ）
tapply(penguins$body_mass_g, penguins$species, sd, na.rm = TRUE)

# 種ごとの体重の箱ひげ図
boxplot(
  body_mass_g ~ species,
  data = penguins,
  xlab = "種類 (species)",
  ylab = "体重 (g)",
  main = "ペンギンの種類別 体重の箱ひげ図"
)


# ------------------------------------------------------------
# 3. 散布図と相関係数（2つの数値の関係）
# ------------------------------------------------------------
# くちばしの長さ（bill_length_mm）と厚さ（bill_depth_mm）の散布図
plot(
  penguins$bill_length_mm,
  penguins$bill_depth_mm,
  xlab = "くちばしの長さ (mm)",
  ylab = "くちばしの厚さ (mm)",
  main = "くちばしの長さと厚さの関係（全体）"
)

# 全体の相関係数（-1 から 1 の間。空欄は除外）
r_all <- cor(penguins$bill_length_mm, penguins$bill_depth_mm, use = "complete.obs")
cat("全体の相関係数:", round(r_all, 3), "\n")

# 参考：種類ごとの相関係数も確認（全体と向きが変わるか見てみよう）
by(penguins, penguins$species, function(df) {
  cor(df$bill_length_mm, df$bill_depth_mm, use = "complete.obs")
})


# ------------------------------------------------------------
# 4. 2群の平均値差の検定（t検定）
# ------------------------------------------------------------
# Adelie と Chinstrap の2種類だけに絞る
two_species <- subset(penguins, species %in% c("Adelie", "Chinstrap"))

# 平均体重に差があるか検定
# p-value が 0.05 未満なら「偶然とは考えにくい差がある」と判断する目安になる
t_res <- t.test(body_mass_g ~ species, data = two_species)
print(t_res)


# ------------------------------------------------------------
# 5. 回帰直線（最小二乗法で関係式を作る）
# ------------------------------------------------------------
# フリッパーの長さ（flipper_length_mm）から体重（body_mass_g）を予測する直線
# y = a + bx の形（Estimate の Intercept が切片、flipper_length_mm が傾き）
lm_res <- lm(body_mass_g ~ flipper_length_mm, data = penguins)
summary(lm_res)

# 散布図に回帰直線（赤い線）を重ねて描画
plot(
  penguins$flipper_length_mm,
  penguins$body_mass_g,
  xlab = "フリッパーの長さ (mm)",
  ylab = "体重 (g)",
  main = "フリッパーの長さと体重の回帰直線"
)
abline(lm_res, col = "red", lwd = 2)