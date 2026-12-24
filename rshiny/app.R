# app.R - Twitch Stream Analytics Dashboard
library(DBI)
library(RPostgres)
library(dplyr)
library(ggplot2)
library(shiny)
library(jsonlite)
library(knitr)
library(lubridate)
library(tidyr)
library(wordcloud2)

# ------------------------------------------------------------
# Database connection helper
# ------------------------------------------------------------
db_connect <- function() {
  dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("PGHOST"),
    port     = as.integer(Sys.getenv("PGPORT")),
    dbname   = Sys.getenv("PGDATABASE"),
    user     = Sys.getenv("PGUSER"),
    password = Sys.getenv("PGPASSWORD"),
    sslmode  = "require"   # encrypts the connection
  )
}

# ------------------------------------------------------------
# Small helper – mode (returns NA if no data)
# ------------------------------------------------------------
get_mode <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ui <- fluidPage(
  titlePanel("GIRL, Your Twitch Stream Management Butler"),

  # Connection status
  h5("Connection Status:"),
  verbatimTextOutput("connection_status"),
  hr(),

  # ---- Key metrics cards -------------------------------------------------
  h3("Key Metrics"),
  fluidRow(
    column(4,
           h4("Total Stream Events"),
           verbatimTextOutput("total_visits_display")
    ),
    column(4,
           h4("Latest Day Visitors"),
           verbatimTextOutput("latest_visitors_display")
    ),
    column(4,
           h4("Latest Day Supporters"),
           verbatimTextOutput("latest_supporters_display")
    )
  ),
  hr(),

  # ---- Chart 1 : Total unique visitors per day ---------------------------
  h3("Total Unique Visitors Per Day"),
  h6("People who visited David's Twitch Channel"),
  plotOutput("visitors_per_day_chart"),
  hr(),

  # ---- Chart 2 : Daily engagement dual‑axis -------------------------------
  h3("Daily Engagement: Visitors & Visitor's Community"),
  h6("user_name = visitor to David's channel; viewer_count = visitor's own viewer count"),
  plotOutput("engagement_dual_chart"),
  hr(),

  # ---- Recent streams table ---------------------------------------------
  h3("Recent Streams"),
  tableOutput("stream_table"),
  hr(),

  # ---- Tag word‑cloud ----------------------------------------------------
  h3("Most Frequent Tags (All Time)"),
  wordcloud2Output("tag_cloud"),
  hr(),
  verbatimTextOutput("total_visitors_stats"),
  verbatimTextOutput("visitors_supporters_stats"),
  tableOutput("total_users_daily_stats"),
  tableOutput("viewer_count_daily_stats"),
  hr(),
  # ---- Tip box -----------------------------------------------------------
  h4("Growth Strategy Tip"),
  h6("Watch visitors with BIG viewer_count! Their tags tell you WHO has fans you can reach!"),
  h6("Use their tags → find more like them → GROW!"),

  # ---- Footer ------------------------------------------------------------
  tags$hr(),
  tags$p(
    style = "text-align:center; color:#888; font-size:12px;",
    "Built on PostgreSQL 18 + Shiny + Docker Architecture"
  ),
  tags$hr()
)

# ------------------------------------------------------------
# SERVER
# ------------------------------------------------------------
server <- function(input, output, session) {

  # ---- Connection status -------------------------------------------------
  output$connection_status <- renderText({
    tryCatch({
      con <- db_connect()
      dbDisconnect(con)
      "Connected to PostgreSQL successfully"
    }, error = function(e) {
      message(conditionMessage(e))   # details stay in terminal
      "Connection failed"
    })
  })

  # ---- Reactive data cache (runs once per session) ----------------------
  data_cache <- reactive({
    tryCatch({
      con <- db_connect()

      # Daily visitor / supporter aggregates
      visitor_data <- dbGetQuery(con, "
        SELECT
          DATE(started_at) AS stream_date,
          COUNT(DISTINCT user_name) AS total_visitors,
          SUM(viewer_count)       AS visitors_supporters
        FROM twitch_streams
        GROUP BY DATE(started_at)
        ORDER BY stream_date DESC
      ")

      # Total stream events
      total_visits <- dbGetQuery(con, "SELECT COUNT(*) AS total_visits FROM twitch_streams")

      # Recent streams (for the table)
      streams <- dbGetQuery(con,
        "SELECT user_name, game_name, viewer_count, started_at, language
         FROM twitch_streams ORDER BY started_at DESC LIMIT 800"
      )

      # Date range
      date_range <- dbGetQuery(con, "
        SELECT
          MIN(DATE(started_at)) AS earliest,
          MAX(DATE(started_at)) AS latest
        FROM twitch_streams
      ")

      # Raw rows for per‑day statistics & tag work
      daily_raw <- dbGetQuery(con, "
        SELECT
          DATE(started_at) AS stream_date,
          user_name,
          viewer_count,
          tags
        FROM twitch_streams
      ")

      # Keep only rows with non‑empty tags
      tags_raw <- daily_raw %>%
        filter(!is.na(tags), tags != "[]") %>%
        pull(tags)

      # Parse JSON arrays safely
      parse_tags <- function(txt) {
        suppressWarnings(tryCatch(fromJSON(txt), error = function(e) NULL))
      }
      tag_list   <- lapply(tags_raw, parse_tags)
      tag_list   <- tag_list[!vapply(tag_list, is.null, logical(1))]
      all_tags   <- unlist(tag_list)

      # Create frequency table for wordcloud
      wc_data <- as.data.frame(table(all_tags))
      names(wc_data) <- c("word", "freq")

      # Global frequency table (for word‑cloud)
      tag_table_df <- dbGetQuery(con, "
      SELECT
        DATE(started_at) AS stream_date,
        user_name,
        viewer_count,
        tags::text AS tags
      FROM twitch_streams
    ")

      dbDisconnect(con)

      # ------------------------------------------------------------
      # Per‑day statistics (intra‑day spread + inter‑day weekday SD)
      # ------------------------------------------------------------
      daily_stats <- daily_raw %>%
        group_by(stream_date) %>%
        summarise(
          total_users          = n_distinct(user_name, na.rm = TRUE),
          viewer_count_mean    = mean(viewer_count, na.rm = TRUE),
          viewer_count_median  = median(viewer_count, na.rm = TRUE),
          viewer_count_mode    = get_mode(viewer_count),
          viewer_count_sd      = sd(viewer_count, na.rm = TRUE),
          viewer_count_sum     = sum(viewer_count, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(
          day_name      = wday(stream_date, label = TRUE),
          formatted_date = paste(format(stream_date, "%A"), format(stream_date, "%Y-%m-%d"))
        )

      # Weekday‑level SD of total_users (Sunday vs Sunday, etc.)
      weekday_sd <- daily_stats %>%
        group_by(day_name) %>%
        summarise(total_users_sd = sd(total_users, na.rm = TRUE), .groups = "drop")

      stats_per_day <- daily_stats %>%
        left_join(weekday_sd, by = "day_name") %>%
        arrange(desc(stream_date))

      # ------------------------------------------------------------
      # Tag handling – global frequency table + per‑day mode tag
      # ------------------------------------------------------------
      # Most frequent tag per day
      tag_mode_per_day <- daily_raw %>%
        filter(!is.na(tags), tags != "[]") %>%
        mutate(tag_list = lapply(tags, parse_tags)) %>%
        filter(!vapply(tag_list, is.null, logical(1))) %>%
        unnest(tag_list) %>%
        rename(Tag = tag_list) %>%
        group_by(stream_date, Tag) %>%
        tally(sort = TRUE) %>%
        group_by(stream_date) %>%
        slice_max(n, n = 1, with_ties = FALSE) %>%
        ungroup() %>%
        select(stream_date, Mode_Tag = Tag, Count = n)

      # ------------------------------------------------------------
      # Return everything the render functions will need
      # ------------------------------------------------------------
      list(
        total_visits        = total_visits,
        visitor_data        = visitor_data,
        date_range          = date_range,
        streams             = streams,
        stats_per_day       = stats_per_day,
        tag_mode_per_day    = tag_mode_per_day,
        wc_data             = wc_data
      )
    }, error = function(e) {
      cat("Error fetching data:", conditionMessage(e), "\n")
      list(
        total_visits      = data.frame(total_visits = 0),
        visitor_data      = data.frame(stream_date = as.Date(character(0)),
                                       total_visitors = numeric(0),
                                       visitors_supporters = numeric(0)),
        date_range        = data.frame(earliest = as.Date(character(0)),
                                       latest = as.Date(character(0))),
        streams           = data.frame(),
        stats_per_day     = data.frame(),
        tag_mode_per_day  = data.frame(),
        wc_data           = data.frame(word = character(0), freq = numeric(0))
      )
    })
  })

  # ---- Render: total stream events --------------------------------------
  output$total_visits_display <- renderText({
    dat <- data_cache()
    if (length(dat$total_visits) && nrow(dat$total_visits) > 0) {
      sprintf("Total Stream Events: %s", dat$total_visits$total_visits)
    } else "No data available"
  })

  # ---- Render: latest day visitors ---------------------------------------
  output$latest_visitors_display <- renderText({
    dat <- data_cache()
    if (length(dat$visitor_data) && nrow(dat$visitor_data) > 0) {
      sprintf("Latest Day Visitors: %s people", dat$visitor_data$total_visitors[1])
    } else "No data available"
  })

  # ---- Render: latest day supporters -------------------------------------
  output$latest_supporters_display <- renderText({
    dat <- data_cache()
    if (length(dat$visitor_data) && nrow(dat$visitor_data) > 0) {
      sprintf("Latest Day Supporters: %s fans", dat$visitor_data$visitors_supporters[1])
    } else "No data available"
  })

  # ---- Chart 1 : visitors per day ----------------------------------------
  output$visitors_per_day_chart <- renderPlot({
    dat <- data_cache()
    if (is.null(dat$visitor_data) || nrow(dat$visitor_data) == 0) {
      plot.new(); text(0.5, 0.5, "No data available"); return()
    }
    ggplot(dat$visitor_data, aes(x = stream_date, y = total_visitors)) +
      geom_line(color = "#829FC1", linewidth = 1) +
      geom_point(size = 2, color = "#829FC1") +
      labs(
        title    = "Total Unique Visitors Per Day",
        subtitle = "People who visited David's Twitch Channel",
        x = "Date", y = "Unique Visitors (user_name)"
      ) +
      theme_minimal() +
      theme(
        plot.title    = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10),
        axis.text.x   = element_text(angle = 45, hjust = 1)
      )
  })

  # ---- Chart 2 : dual‑axis engagement ------------------------------------
  output$engagement_dual_chart <- renderPlot({
    dat <- data_cache()
    if (is.null(dat$visitor_data) || nrow(dat$visitor_data) == 0) {
      plot.new(); text(0.5, 0.5, "No data available"); return()
    }
    df <- dat$visitor_data
    # Scale the two series so they share a visible range
    df$visitors_scaled      <- df$total_visitors * 1000          # community size
    df$supporters_scaled    <- df$visitors_supporters / 1000    # raw supporters

    ggplot(df, aes(x = stream_date)) +
      geom_line(aes(y = visitors_scaled,   color = "Visitors_Community"), linewidth = 1) +
      geom_line(aes(y = supporters_scaled, color = "Visitors"), linewidth = 1) +
      scale_color_manual(
        name   = "Metric",
        values = c("Visitors" = "#050E1C", "Visitors_Community" = "#829FC1")
      ) +
      scale_y_continuous(
        name = "Total Visitors",
        sec.axis = sec_axis(~ . * 1000, name = "Visitors_Community (scaled)")
      ) +
      labs(
        title    = "Daily Engagement: Visitors & Visitor's Community",
        subtitle = "user_name = visitor to David's channel; viewer_count = visitor's own viewer count",
        x = "Date"
      ) +
      theme_minimal() +
      theme(
        legend.position = "top",
        plot.title      = element_text(face = "bold", size = 14),
        plot.subtitle   = element_text(size = 10),
        axis.text.x     = element_text(angle = 45, hjust = 1)
      )
  })

  # ---- Recent streams table ---------------------------------------------
  output$stream_table <- renderTable({
    dat <- data_cache()
    if (is.null(dat$streams) || nrow(dat$streams) == 0) {
      return(data.frame(error = "No stream data available"))
    }
    dat$streams
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  # ---- Tag word‑cloud ----------------------------------------------------
  output$tag_cloud <- renderWordcloud2({
    dat <- data_cache()
    if (is.null(dat$wc_data) || nrow(dat$wc_data) == 0) {
      # Return an empty widget so the UI stays stable
      return(wordcloud2(data.frame(word = "", freq = 0), size = 0))
    }
    wordcloud2(
      data           = dat$wc_data,
      size           = 1.4,
      minSize        = 0,
      gridSize       = 0.5,
      color          = c("#050E1C","#829FC1","#2596be","#08141f",
                         "#8bacd1","#294468","#6c82a0","#4676b0"),
      backgroundColor = "#f8f9fa",
      rotateRatio    = 0.25,
      shape          = "circle",
      fontFamily     = "sans"
    )
  })
  # ---- Basic Stats: TOTAL_VISITORS -------------------------------------
  output$total_visitors_stats <- renderPrint({
    dat <- data_cache()
    if (is.null(dat$visitor_data) || nrow(dat$visitor_data) == 0) {
      cat("No data available for TOTAL_VISITORS\n")
      return()
    }

    df <- dat$visitor_data

    # Basic Stats for TOTAL_VISITORS
    mean_visit    <- as.numeric(mean(df$total_visitors, na.rm = TRUE))
    median_visit  <- as.numeric(median(df$total_visitors, na.rm = TRUE))
    mode_visit    <- as.numeric(names(sort(table(df$total_visitors), decreasing = TRUE))[1])
    range_visit   <- as.numeric(max(df$total_visitors, na.rm = TRUE) - min(df$total_visitors, na.rm = TRUE))
    var_visit     <- as.numeric(var(df$total_visitors, na.rm = TRUE))
    sd_visit      <- as.numeric(sd(df$total_visitors, na.rm = TRUE))

    cat("TOTAL_VISITORS Basic Statistics\n")
    cat("================================\n")
    cat(sprintf("Mean: %.2f\n", mean_visit))
    cat(sprintf("Median: %.0f\n", median_visit))
    cat(sprintf("Mode: %.0f\n", mode_visit))
    cat(sprintf("Range: %.0f\n", range_visit))
    cat(sprintf("Variance: %.2f\n", var_visit))
    cat(sprintf("Standard Deviation: %.2f\n", sd_visit))
  })

  # ---- Basic Stats: VISITORS_SUPPORTERS --------------------------------
  output$visitors_supporters_stats <- renderPrint({
    dat <- data_cache()
    if (is.null(dat$visitor_data) || nrow(dat$visitor_data) == 0) {
      cat("No data available for VISITORS_SUPPORTERS\n")
      return()
    }

    df <- dat$visitor_data

    # Basic Stats for VISITORS_SUPPORTERS
    mean_supp     <- as.numeric(mean(df$visitors_supporters, na.rm = TRUE))
    median_supp   <- as.numeric(median(df$visitors_supporters, na.rm = TRUE))
    mode_supp     <- as.numeric(names(sort(table(df$visitors_supporters), decreasing = TRUE))[1])
    range_supp    <- as.numeric(max(df$visitors_supporters, na.rm = TRUE) - min(df$visitors_supporters, na.rm = TRUE))
    var_supp      <- as.numeric(var(df$visitors_supporters, na.rm = TRUE))
    sd_supp       <- as.numeric(sd(df$visitors_supporters, na.rm = TRUE))

    cat("VISITORS_SUPPORTERS Basic Statistics\n")
    cat("====================================\n")
    cat(sprintf("Mean: %.2f\n", mean_supp))
    cat(sprintf("Median: %.0f\n", median_supp))
    cat(sprintf("Mode: %.0f\n", mode_supp))
    cat(sprintf("Range: %.0f\n", range_supp))
    cat(sprintf("Variance: %.2f\n", var_supp))
    cat(sprintf("Standard Deviation: %.2f\n", sd_supp))
  })

  # ---- Daily Stats: TOTAL USERS STATS ----------------------------------
  output$total_users_daily_stats <- renderTable({
    dat <- data_cache()
    if (is.null(dat$stats_per_day) || nrow(dat$stats_per_day) == 0) {
      return(data.frame(Message = "No daily data available"))
    }

    # Select only TOTAL USERS STATS columns
    dat$stats_per_day %>%
      select(
        `Date` = formatted_date,
        `Day of Week` = day_name,
        `Total Users` = total_users,
        `Weekday SD` = total_users_sd
      ) %>%
      mutate(
        `Weekday SD` = ifelse(is.na(`Weekday SD`), "N/A", sprintf("%.2f", `Weekday SD`))
      )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  # ---- Daily Stats: VIEWER COUNT STATS ---------------------------------
  output$viewer_count_daily_stats <- renderTable({
    dat <- data_cache()
    if (is.null(dat$stats_per_day) || nrow(dat$stats_per_day) == 0) {
      return(data.frame(Message = "No daily data available"))
    }

    # Select only VIEWER COUNT STATS columns
    dat$stats_per_day %>%
      select(
        `Date` = formatted_date,
        `Day of Week` = day_name,
        `Viewer Count Mean` = viewer_count_mean,
        `Viewer Count Median` = viewer_count_median,
        `Viewer Count Mode` = viewer_count_mode,
        `Viewer Count SD` = viewer_count_sd,
        `Viewer Count Sum` = viewer_count_sum
      ) %>%
      mutate(
        `Viewer Count Mean` = round(`Viewer Count Mean`, 2),
        `Viewer Count Median` = round(`Viewer Count Median`, 2),
        `Viewer Count Mode` = round(`Viewer Count Mode`, 2),
        `Viewer Count SD` = ifelse(is.na(`Viewer Count SD`), "N/A", sprintf("%.2f", `Viewer Count SD`)),
        `Viewer Count Sum` = round(`Viewer Count Sum`, 2)
      )
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
} # <-- end of server function

# ------------------------------------------------------------
# Launch the app
# ------------------------------------------------------------
shinyApp(ui = ui, server = server)
