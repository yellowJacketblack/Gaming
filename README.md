# Twitch Analytics Dashboard

An automated analytics website that tracks the top 100 live Twitch streams, with a
separate gaming-only view.

**Live dashboard:** https://yellowjacketblack.github.io/Gaming/

## Background

This project began in Summer 2026 in Bangkok, after I met gaming streamers who were
reconciling performance data by hand in disconnected spreadsheets. It started as an
R Shiny app and is now a multi-page Quarto website on GitHub Pages.

## Pages

| Page | What it shows |
|---|---|
| Overview | Headline numbers, trends, latest streams, tags and basic statistics |
| Unique streams | New streams per day with a 7-day average |
| Latest day streamers | Streamers per day, 7-day average and daily change |
| Latest day peak viewers | Median, spread and the share held by the top 10 streams |
| Latest day average viewers | Median per stream and daily change |

Each analysis page also has a top 10 table and a plain-language summary generated
from the data by fixed rules.

## How it works

1. GitHub Actions runs on an hourly schedule.
2. A Python script collects the top 100 live streams from the Twitch Helix API.
3. The results are saved to Supabase (PostgreSQL).
4. SQL views and R calculate the statistics.
5. Quarto builds the site, and GitHub Pages publishes it.

## Built with

Python, R, SQL, Quarto, ggplot2, dplyr, CSS, Supabase, GitHub Actions and GitHub Pages.

## Project structure

| Path | Purpose |
|---|---|
| `ansible/dags/twitch_stream_processor.py` | Collects stream data |
| `index.qmd` | Overview page |
| `unique-streams.qmd`, `latest-day-*.qmd` | Analysis pages |
| `R/data.R` | Shared data preparation for the analysis pages |
| `styles/` | Stylesheets for the menu and analysis pages |
| `_quarto.yml`, `menu.html` | Site settings and side menu |
| `.github/workflows/dashboard.yml` | Scheduled build and deployment |

## Setup

1. Create a Supabase project with a `twitch_streams` table and Row Level Security enabled.
2. Create the SQL views used by the analysis pages. Their definitions are not yet
   included in this repository.
3. Register an application in the Twitch developer console.
4. Add these GitHub repository secrets: `TWITCH_CLIENT_ID`, `TWITCH_CLIENT_SECRET`,
   `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`, `PGPASSWORD`.
5. Under **Settings → Pages**, set the source to **GitHub Actions**.
6. Run the **Update dashboard** workflow from the **Actions** tab.

## About the data

- The site refreshes when it is rebuilt, not in real time. Scheduled runs can be delayed.
- Dates are in UTC, and the current day's figures are partial.
- Results describe streams seen in the top 100 at each check, not all of Twitch.
- The gaming-only view excludes categories such as Just Chatting, Music and Sports.
- Daily viewer totals add figures across streams. They are not a count of people
  watching at one moment.
