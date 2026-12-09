# ① データ統合：ゲームごとに、1日1行の分析用データを作る。
library(readr)
library(dplyr)
library(tidyr)

# 5つのCSVを読み、使う列を選ぶ。
games <- read_csv("games.csv", show_col_types = FALSE)
games <- select(games, game_id, game_name)
reviews <- read_csv("reviews_daily.csv", show_col_types = FALSE)
reviews <- select(reviews, game_id, date, reviews_new)
prices <- read_csv("price_changes.csv", col_types = cols(timestamp = col_character()))
prices <- select(prices, game_id, timestamp, cut)
events <- read_csv("events_curated.csv", show_col_types = FALSE)
events <- select(events, game_id, date, event_type)
news <- read_csv("news.csv", show_col_types = FALSE)
news <- select(news, game_id, date, feedname)

# 同じゲーム・同じ日を二重に数えないよう、元のレビュー表を確認する。
stopifnot(!anyNA(reviews[c("game_id", "date")]), !anyDuplicated(reviews[c("game_id", "date")]),
          !anyDuplicated(games$game_id), all(reviews$game_id %in% games$game_id))

# 更新日は1。パッチ・DLC・続編などは「その他」の列で区別する。
event_days <- events |> group_by(game_id, date) |>
  summarise(update_day = as.integer(any(event_type == "update", na.rm = TRUE)),
            other_day = as.integer(any(event_type != "update", na.rm = TRUE)), .groups = "drop")

# 外部メディアの記事が1本でも載った日は1。公式発表とSteamDBは除く。
media_days <- news |>
  filter(!is.na(feedname), feedname != "", !feedname %in% c("Community Announcements", "SteamDB")) |>
  distinct(game_id, date) |> mutate(media_day = 1L)

# 価格変更日時をレビューと同じUTCにそろえ、1日の最後の割引率を使う。
prices$time <- parse_datetime(chartr("/", "-", prices$timestamp), locale = locale(tz = "UTC"))
stopifnot(!anyNA(prices$time))
price_days <- prices |> mutate(price_date = as.Date(time, tz = "UTC")) |>
  arrange(game_id, time) |> group_by(game_id, price_date) |>
  slice_tail(n = 1) |> ungroup()

# 値引き開始は、割引率が0％から正の値に変わった日。観測期間より前の価格履歴も使う。
price_days <- price_days |> arrange(game_id, price_date) |> group_by(game_id) |>
  mutate(starts_here = as.integer(lag(cut) == 0 & cut > 0)) |> ungroup() |>
  select(game_id, price_date, cut, starts_here)

# 全作品に毎日1行分の場所を作り、レビューの記録がない日は欠損（NA）のまま残す。
calendar <- seq(min(reviews$date), max(reviews$date), by = "day")
panel <- expand_grid(games, date = calendar) |>
  left_join(reviews, by = c("game_id", "date")) |>
  left_join(event_days, by = c("game_id", "date")) |>
  left_join(media_days, by = c("game_id", "date")) |>
  # 価格を変更しなかった日は、その日までで一番新しい価格を使う。
  left_join(price_days, by = join_by(game_id, closest(date >= price_date))) |>
  mutate(sale_start = if_else(date == price_date, starts_here, 0L),
         update_day = coalesce(update_day, 0L), media_day = coalesce(media_day, 0L),
         other_day = coalesce(other_day, 0L)) |>
  select(game_id, game_name, date, reviews_new, cut, sale_start, update_day, media_day, other_day) |>
  arrange(game_id, date)

# 固定効果回帰用：当日を含む過去7日間に、そのイベントが1回でもあれば1。
# 最初の6日間は、7日分の履歴がそろうまでNAになる。
in_first_week <- function(flag) {
  total <- stats::filter(flag, rep(1, 7), sides = 1)
  as.integer(total > 0)
}
panel <- panel |> group_by(game_id) |>
  mutate(sale_week = in_first_week(sale_start), update_week = in_first_week(update_day),
         media_week = in_first_week(media_day), other_week = in_first_week(other_day)) |> ungroup()

dir.create("output", showWarnings = FALSE)
write_excel_csv(panel, "output/panel.csv", na = "")
cat(n_distinct(panel$game_id), "作品、", nrow(panel), "行を output/panel.csv に保存しました。\n")
