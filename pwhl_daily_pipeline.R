# This script runs a daily pipeline on GitHub for PWHL games

#setwd("~/18_skaters/r_studio/pwhl/2027 Project")

# Libraries

library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(workflows)
library(parsnip)
library(recipes)
library(xgboost)
library(bundle)
library(readr)
library(lubridate)
library(stringr)
library(jsonlite)
library(httr)
library(httr2)

# PBP functions and xG model

get_pbp_data <- read_rds("R/get_pbp_data.rds")
simulate_strength_state <- read_rds("R/simulate_strength_state.rds")

pwhl_xg_model_26_27 <- read_rds("R/pwhl_xg_model_26_27.rds") |>
        unbundle()

# Target season and refresh settings

full_refresh <- FALSE
lookback_days <- 14
target_season <- 11

# File paths

schedule_path <- "Data/schedule.rds"
pbp_path <- "Data/full_season_pbp.rds"
gamelogs_path <- "Data/full_season_gamelogs.rds"

# Get full season schedule (completed games)

HOCKEYTECH_URL <- "https://lscluster.hockeytech.com/feed/index.php"
PWHL_API_KEY <- "446521baf8c38984"

get_season_completed_games <- function(season_id) {
        
        resp <- request(HOCKEYTECH_URL) |>
                req_url_query(feed = "modulekit",
                              view = "schedule",
                              client_code = "pwhl",
                              key = PWHL_API_KEY,
                              season_id = season_id,
                              fmt = "json") |>
                req_timeout(15) |>
                req_perform()
        
        data <- resp_body_json(resp, simplifyVector = TRUE)
        games <- data$SiteKit$Schedule
        
        if (is.null(games) || length(games) == 0 || !is.data.frame(games)) {
                
                return(tibble(game_id = integer(),
                              season_id = integer(),
                              date = as_date(character()),
                              home_team_id = integer(),
                              home_team = character(),
                              away_team_id = integer(),
                              away_team = character(),
                              home_goals = integer(),
                              away_goals = integer(),
                              status = character()))
                
        }
        
        games |>
                as_tibble() |>
                filter(startsWith(game_status, "Final")) |>
                transmute(game_id = as.integer(game_id),
                          season_id = as.integer(season_id),
                          date = as_date(date_played),
                          home_team_id = as.integer(home_team),
                          home_team = home_team_code,
                          away_team_id = as.integer(visiting_team),
                          away_team = visiting_team_code,
                          home_goals = as.integer(home_goal_count),
                          away_goals = as.integer(visiting_goal_count),
                          status = game_status) |>
                arrange(desc(date), game_id)
        
}

schedule <- get_season_completed_games(season_id = target_season)

write_rds(schedule, schedule_path)

# Determine which games need data fetched

if (full_refresh || !file.exists(pbp_path) || !file.exists(gamelogs_path)) {
        
        recent_games <- schedule
        
} else {
        
        recent_games <- schedule |>
                filter(date >= Sys.Date() - days(lookback_days))
        
}

# Helper functions to extract skater game logs

safe_col <- function(df, col_name, default = NA) {
        
        if (col_name %in% names(df)) df[[col_name]] else rep(default, nrow(df))
        
}

parse_toi_minutes <- function(toi_vec) {
        
        sapply(toi_vec, function(x) {
                if (is.na(x) || !nzchar(x) || !grepl(":", x)) return(NA_real_)
                parts <- as.numeric(strsplit(x, ":", fixed = TRUE)[[1]])
                round(parts[1] + parts[2] / 60, 2)
        }, USE.NAMES = FALSE)
        
}

get_game_logs <- function(game_id) {
        resp <- request(HOCKEYTECH_URL) |>
                req_url_query(
                        feed = "statviewfeed",
                        view = "gameSummary",
                        game_id = game_id,
                        client_code = "pwhl",
                        key = PWHL_API_KEY,
                        site_id = 0,
                        lang = "en"
                ) |>
                req_timeout(15) |>
                req_perform()
        
        raw_txt <- resp_body_string(resp)
        clean_json <- sub("^[^(]*\\(", "", raw_txt)
        clean_json <- sub("\\);?\\s*$", "", clean_json)
        
        gs <- fromJSON(clean_json, simplifyVector = TRUE)
        if (is.null(gs) || is.null(gs$homeTeam)) return(NULL)
        
        game_date <- as_date(substr(gs$details$GameDateISO8601, 1, 10))
        season_id <- as.integer(gs$details$seasonId)
        
        parse_skaters <- function(team_node, opp_node, is_home) {
                skaters <- team_node$skaters
                if (is.null(skaters) || !is.data.frame(skaters) || nrow(skaters) == 0) {
                        return(tibble())
                }
                
                info <- skaters$info
                stats <- skaters$stats
                
                toi_raw <- as.character(safe_col(stats, "toi", NA_character_))
                
                tibble(
                        season_id = season_id,
                        game_id = as.integer(game_id),
                        date = game_date,
                        team_id = as.integer(team_node$info$id),
                        team = as.character(team_node$info$abbreviation),
                        opponent_id = as.integer(opp_node$info$id),
                        opponent = as.character(opp_node$info$abbreviation),
                        is_home = is_home,
                        player_id = as.integer(safe_col(info, "id", NA_integer_)),
                        player = str_squish(paste(
                                safe_col(info, "firstName", ""),
                                safe_col(info, "lastName", "")
                        )),
                        position = as.character(safe_col(info, "position", NA_character_)),
                        goals = as.integer(safe_col(stats, "goals", 0L)),
                        assists = as.integer(safe_col(stats, "assists", 0L)),
                        points = as.integer(safe_col(stats, "points", 0L)),
                        shots = as.integer(safe_col(stats, "shots", 0L)),
                        pim = as.integer(safe_col(stats, "penaltyMinutes", 0L)),
                        plus_minus = as.integer(safe_col(stats, "plusMinus", 0L)),
                        hits = as.integer(safe_col(stats, "hits", 0L)),
                        blocks = as.integer(safe_col(stats, "blockedShots", 0L)),
                        toi_str = toi_raw,
                        toi_min = parse_toi_minutes(toi_raw)
                )
        }
        
        home_df <- parse_skaters(gs$homeTeam, gs$visitingTeam, is_home = TRUE)
        away_df <- parse_skaters(gs$visitingTeam, gs$homeTeam, is_home = FALSE)
        
        bind_rows(home_df, away_df)
}

# Get recent data

recent_pbp <- list()
recent_gamelogs <- list()
recent_game_ids <- recent_games$game_id

for (i in seq_along(recent_game_ids)) {
        
        message("Getting data for game_id: ", recent_game_ids[i])
        
        loop_data <- try(get_pbp_data(recent_game_ids[i]))
        loop_logs <- try(get_game_logs(recent_game_ids[i]))
        
        if (is.data.frame(loop_data)) {
                recent_pbp[[i]] <- loop_data
        }
        
        if (is.data.frame(loop_logs) && nrow(loop_logs) > 0) {
                recent_gamelogs[[i]] <- loop_logs
                
        }
        
        Sys.sleep(2)
        
}

recent_pbp <- recent_pbp |>
        bind_rows() |>
        mutate(xg = predict(pwhl_xg_model_26_27,
                            new_data = pick(everything()),
                            type = "prob")$.pred_goal)

recent_gamelogs <- bind_rows(recent_gamelogs)

# Update and save full_season_pbp

if (full_refresh || !file.exists(pbp_path)) {
        
        full_season_pbp <- recent_pbp
        
} else {
        
        full_season_pbp <- read_rds(pbp_path) |>
                filter(!game_id %in% unique(recent_pbp$game_id)) |>
                bind_rows(recent_pbp)
        
}

write_rds(full_season_pbp, pbp_path)

# Update and save full_season_gamelogs

if (full_refresh || !file.exists(gamelogs_path)) {
        
        full_season_gamelogs <- recent_gamelogs
        
} else {
        
        full_season_gamelogs <- read_rds(gamelogs_path) |>
                filter(!game_id %in% unique(recent_gamelogs$game_id)) |>
                bind_rows(recent_gamelogs)
        
}

write_rds(full_season_gamelogs, gamelogs_path)

# Export JSON files

write_json(schedule,
           path = "Export/schedule.json",
           auto_unbox = TRUE,
           na = "null")

pbp_export <- full_season_pbp |>
        mutate(xg = round(xg, 4))

write_json(pbp_export,
           path = "Export/pbp.json",
           auto_unbox = TRUE,
           na = "null")

write_json(list(season_id = target_season,
                last_updated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                total_games = nrow(schedule)),
           path = "Export/metadata.json",
           auto_unbox = TRUE)

write_json(full_season_gamelogs,
           path = "Export/gamelogs.json",
           auto_unbox = TRUE,
           na = "null")
