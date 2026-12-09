# ② 固定効果回帰：イベント後の1週間に、日別のレビュー投稿数が何件多いかを調べる。
library(readr)
library(dplyr)
library(fixest)

panel <- read_csv("output/panel.csv", show_col_types = FALSE)
panel <- select(panel, game_id, date, reviews_new, sale_week, update_week, media_week, other_week)

# 各 week はイベント当日～6日後を1とする。複数のイベントが重なる日も使う。
# other_week はパッチ・DLC・続編などを調整するための変数。
# | の右側で作品ごとの違いと、その日に全作品に共通する変動を調整する。
model <- feols(reviews_new ~ sale_week + update_week + media_week + other_week | game_id + date,
               data = panel, vcov = ~game_id)
print(summary(model))

# 推定値の単位は「件／日」。95％信頼区間とp値には、作品単位のクラスタ標準誤差を使う。
estimates <- coeftable(model)
intervals <- confint(model)
results <- tibble(term = rownames(estimates), estimate = estimates[, 1],
                  low95 = intervals[, 1], high95 = intervals[, 2], p_value = estimates[, 4])
write_excel_csv(results, "output/fixed_effects.csv")
