# Same data preparation as index.qmd
library(DBI)
library(RPostgres)
library(dplyr)
library(ggplot2)
library(jsonlite)
library(lubridate)
library(tidyr)
library(wordcloud2)

# ------------------------------------------------------------
# Database connection helper
# ------------------------------------------------------------
con <- dbConnect(
  Postgres(),
  host = Sys.getenv("PGHOST"), port = as.integer(Sys.getenv("PGPORT")),
  dbname = Sys.getenv("PGDATABASE"), user = Sys.getenv("PGUSER"),
  password = Sys.getenv("PGPASSWORD"), sslmode = "require"
)

raw <- dbGetQuery(con, "
  SELECT stream_id, captured_at, user_name, game_name, viewer_count, language, tags
  FROM twitch_streams")
dbDisconnect(con)
raw$stream_date <- as.Date(raw$captured_at, tz = "UTC")

non_gaming <- c(
  "Just Chatting", "IRL", "Talk Shows & Podcasts", "Politics", "Music", "Art",
  "ASMR", "Makers & Crafting", "Sports", "Fitness & Health", "Travel & Outdoors",
  "Food & Drink", "Pools, Hot Tubs, and Beaches", "Animals, Aquariums, and Zoos",
  "Software and Game Development", "Science & Technology", "Special Events")

get_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

prepare <- function(data) {
  # One row per stream per day, so repeated checks are not double counted
  streams <- data %>%
    group_by(stream_date, stream_id) %>%
    summarise(user_name = last(user_name), Peak = max(viewer_count),
              Average = mean(viewer_count), .groups = "drop")

  per_day <- streams %>%
    pivot_longer(c(Peak, Average), names_to = "measure", values_to = "viewers") %>%
    group_by(stream_date, measure) %>%
    summarise(streamers = n_distinct(user_name), mean = mean(viewers),
              median = median(viewers), mode = get_mode(round(viewers)),
              sd = sd(viewers), iqr = IQR(viewers), sum = sum(viewers),
              .groups = "drop") %>%
    mutate(day_name = wday(stream_date, label = TRUE))

  tags <- data %>%
    filter(!is.na(tags), tags != "[]") %>%
    distinct(stream_date, stream_id, tags) %>%
    mutate(word = lapply(tags, fromJSON)) %>%
    unnest(word) %>%
    distinct(stream_date, stream_id, word) %>%
    count(word, name = "freq", sort = TRUE)

  latest <- data %>%
    filter(captured_at == max(captured_at)) %>%
    arrange(desc(viewer_count)) %>%
    select(user_name, game_name, viewer_count, language)

  list(streams = streams, per_day = per_day, tags = tags, latest = latest)
}

all_top <- prepare(raw)
gaming  <- prepare(filter(raw, !is.na(game_name), game_name != "",
                          !game_name %in% non_gaming))

fmt <- function(x) format(round(x), big.mark = ",", trim = TRUE)
latest_value <- function(d, m, column) {
  x <- filter(d$per_day, measure == m, stream_date == max(stream_date))
  fmt(x[[column]])
}

streamers_chart <- function(d) {
  ggplot(filter(d$per_day, measure == "Peak"), aes(stream_date, streamers)) +
    geom_line(color = "#829FC1", linewidth = 1) +
    geom_point(size = 2, color = "#829FC1") +
    labs(x = "Date (UTC)", y = "Unique streamers") + theme_minimal()
}

viewers_chart <- function(d) {
  ggplot(d$per_day, aes(stream_date, sum, color = measure)) +
    geom_line(linewidth = 1) + geom_point(size = 2) +
    scale_color_manual(values = c(Peak = "#050E1C", Average = "#829FC1")) +
    scale_y_continuous(labels = fmt) +
    labs(x = "Date (UTC)", y = "Viewers, summed over streams", color = NULL) +
    theme_minimal() + theme(legend.position = "top")
}

cloud <- function(d) {
  wordcloud2(d$tags, size = 0.7, shape = "circle", rotateRatio = 0.25,
             color = rep_len(c("#050E1C", "#829FC1", "#2596be", "#294468"),
                             nrow(d$tags)))
}

# Statistics across days
basic_stats <- function(d) {
  series <- list(
    "Unique streamers" = filter(d$per_day, measure == "Peak")$streamers,
    "Peak viewers"     = filter(d$per_day, measure == "Peak")$sum,
    "Average viewers"  = filter(d$per_day, measure == "Average")$sum)
  bind_rows(lapply(names(series), function(n) {
    x <- series[[n]]
    data.frame(Series = n, Mean = mean(x), Median = median(x),
               Mode = get_mode(round(x)), Range = max(x) - min(x),
               Variance = var(x), SD = sd(x))
  }))
}

# Same weekday compared with same weekday
weekday_sd <- function(d) {
  d$per_day %>%
    filter(measure == "Peak") %>%
    group_by(Weekday = day_name) %>%
    summarise(Days = n(), `Streamers SD` = sd(streamers), .groups = "drop")
}

daily_table <- function(d) {
  d$per_day %>%
    arrange(desc(stream_date), measure) %>%
    select(Date = stream_date, Day = day_name, Measure = measure,
           Streamers = streamers, Mean = mean, Median = median, Mode = mode,
           SD = sd, IQR = iqr, Sum = sum) %>%
    mutate(across(c(Mean, Median, SD, IQR, Sum), round))
}
