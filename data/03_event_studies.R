# ③ イベントスタディ。data を作業フォルダにして、01_merge.R の後に実行する。
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. 統合データから、値引き開始・更新・外部メディア掲載の当日を取り出す。
panel <- read_csv("output/panel.csv", show_col_types = FALSE)
starts <- select(panel, game_id, start = date, sale_start, update_day, media_day)
starts <- starts |>
  pivot_longer(c(sale_start, update_day, media_day), names_to = "event", values_to = "flag") |>
  filter(flag == 1)

# 2. 同じ作品の14日前～6日後を並べる。0日目はイベント当日。
days <- expand_grid(starts, day = -14:6) |>
  mutate(date = start + day) |>
  left_join(panel, by = c("game_id", "date")) |>
  group_by(game_id, start, event)

# 21日分の記録がそろい、別のイベントが重ならない事例を使う。
# 値引き開始前は通常価格、更新・掲載では21日間すべて通常価格とする。
days <- days |>
  filter(!anyNA(reviews_new), !anyNA(cut), !anyNA(sale_start),
         sum(sale_start + update_day + media_day + other_day) == 1,
         all(cut[day < 0] == 0), first(event) == "sale_start" | all(cut == 0)) |>
  mutate(before = mean(reviews_new[day %in% -14:-2]),
         change = reviews_new - before) |>
  ungroup()

# 3. 各イベントを同じ重みで平均する。表は当日～6日後の1日あたりの平均増減。
daily <- days |>
  summarise(mean_change = mean(change), events = n(), .by = c(event, day))
week_summary <- daily |> filter(day >= 0) |>
  summarise(events = first(events), change_per_day = mean(mean_change), .by = event)
print(week_summary)

# 4. 同じ描き方で、イベントの種類ごとに1枚ずつ表示・保存する。
plot_event <- function(event_code, title, filename) {
  points <- filter(daily, event == event_code)
  n_events <- sum(points$events[points$day == 0])
  fig <- ggplot(points, aes(day, mean_change)) +
    geom_hline(yintercept = 0, colour = "grey65") +
    geom_vline(xintercept = 0, colour = "grey55", linetype = "dashed") +
    geom_line(colour = "#176780") + geom_point(colour = "#176780") +
    scale_x_continuous(breaks = c(-14, -7, 0, 3, 6), limits = c(-14, 6)) +
    coord_cartesian(ylim = range(c(0, daily$mean_change))) +
    labs(title = title, subtitle = paste0("採用 ", n_events, " 件。基準はイベント前14～2日の平均"),
         x = "イベントからの日数（0は当日）", y = "レビュー投稿数の増減（件／日）") +
    theme_minimal(base_size = 13)
  if (interactive()) print(fig)
  ggsave(filename, fig, width = 7, height = 4, dpi = 150)
}
plot_event("sale_start", "値引き開始前後のレビュー投稿数", "output/sale.png")
plot_event("update_day", "アップデート前後のレビュー投稿数", "output/update.png")
plot_event("media_day", "外部メディア掲載前後のレビュー投稿数", "output/media.png")
