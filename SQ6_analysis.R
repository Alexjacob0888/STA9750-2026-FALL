# SQ6: Expected goals before and after substitutions
# Alex Jacob

# 1. Load the team's existing shared data
source("xg_shared_data.R")

# 2. Load archived FBref substitution events
# Use the same provider as shots_fb to avoid mixing timestamp conventions.
sq6_dir <- file.path("data", "sq6")
dir.create(sq6_dir, recursive = TRUE, showWarnings = FALSE)

events_url <- paste0(
  "https://github.com/JaseZiv/worldfootballR_data/",
  "releases/download/fb_match_summary/",
  "ENG_M_1st_match_summary.csv"
)

events_file <- file.path(sq6_dir, "ENG_M_1st_match_summary.csv")

if (!file.exists(events_file)) {
  download.file(events_url, events_file, mode = "wb")
}

sq6_match_events <- read_csv(events_file, show_col_types = FALSE)

stopifnot(all(c(
  "Competition_Name", "Season_End_Year", "Match_Date", "Home_Team",
  "Away_Team", "Team", "Event_Type", "Event_Time", "Event_Players"
) %in% names(sq6_match_events)))

# 3. Standardize team names for joining to the shared match results
sq6_team_names <- function(x) {
  fix_team(x) |>
    recode(
      "Brighton & Hove Albion" = "Brighton",
      "Tottenham Hotspur" = "Tottenham",
      "West Ham United" = "West Ham"
    )
}

# Use completed matches in the shared results to exclude abandoned fixtures.
sq6_official_matches <- results |>
  filter(season_end_year %in% 2022:2024) |>
  transmute(season_end_year, date = as.Date(date), home_team, away_team) |>
  distinct()

# 4. Keep substitution records for all teams across the three study seasons
sq6_substitutions <- sq6_match_events |>
  filter(
    Competition_Name == "Premier League",
    Season_End_Year %in% 2022:2024,
    Event_Type == "Substitute"
  ) |>
  transmute(
    season_end_year = as.integer(Season_End_Year),
    date = as.Date(Match_Date),
    home_team = sq6_team_names(Home_Team),
    away_team = sq6_team_names(Away_Team),
    team = sq6_team_names(Team),
    substitution_minute = as.numeric(Event_Time),
    half = as.integer(Event_Half),
    players = stringi::stri_unescape_unicode(Event_Players)
  ) |>
  semi_join(
    sq6_official_matches,
    by = c("season_end_year", "date", "home_team", "away_team")
  ) |>
  distinct()

# Treat simultaneous substitutions by the same team as one analysis window.
sq6_sub_windows <- sq6_substitutions |>
  distinct(
    season_end_year, date, home_team, away_team, team,
    substitution_minute, half
  )

# 5. Check coverage before calculating before/after xG
sq6_coverage <- sq6_sub_windows |>
  group_by(season_end_year) |>
  summarise(
    matches = n_distinct(date, home_team, away_team),
    teams = n_distinct(team),
    substitution_windows = n(),
    missing_minutes = sum(is.na(substitution_minute)),
    .groups = "drop"
  )

stopifnot(
  nrow(sq6_coverage) == 3L,
  all(sq6_coverage$matches == 380L),
  all(sq6_coverage$teams == 20L),
  all(sq6_coverage$missing_minutes == 0L),
  !anyNA(sq6_sub_windows$half),
  all(sq6_sub_windows$team == sq6_sub_windows$home_team |
        sq6_sub_windows$team == sq6_sub_windows$away_team)
)

print(sq6_coverage)
# 6. Match FBref shots to the official fixtures
sq6_team_matches <- bind_rows(
  sq6_official_matches |>
    mutate(team = home_team, home_away = "Home"),
  sq6_official_matches |>
    mutate(team = away_team, home_away = "Away")
)

sq6_shots_matched <- shots_fb |>
  filter(season_end_year %in% 2022:2024) |>
  mutate(
    date = as.Date(date),
    team = sq6_team_names(team)
  ) |>
  inner_join(
    sq6_team_matches,
    by = c("season_end_year", "date", "team", "home_away"),
    relationship = "many-to-one"
  )

# Keep one shot table per team-match where duplicate URLs exist
sq6_shot_sources <- sq6_shots_matched |>
  count(
    season_end_year, date, home_team, away_team, team, match_url,
    name = "shot_rows"
  ) |>
  arrange(desc(shot_rows), match_url) |>
  group_by(season_end_year, date, home_team, away_team, team) |>
  slice_head(n = 1) |>
  ungroup()

sq6_shots <- sq6_shots_matched |>
  semi_join(
    sq6_shot_sources,
    by = c(
      "season_end_year", "date", "home_team", "away_team",
      "team", "match_url"
    )
  )

# Verify shot coverage and missing xG values
sq6_shot_coverage <- sq6_shots |>
  group_by(season_end_year) |>
  summarise(
    matches = n_distinct(date, home_team, away_team),
    teams = n_distinct(team),
    shots = n(),
    missing_xg = sum(is.na(xg)),
    .groups = "drop"
  )

print(sq6_shot_coverage)
# 7. Compare xG in 15-minute windows within the same half
sq6_timed_shots <- sq6_shots |>
  mutate(
    shot_minute = as.numeric(str_extract(minute, "^\\d+")) +
      replace_na(
        as.numeric(str_extract(minute, "(?<=\\+)\\d+")),
        0
      )
  )

stopifnot(!anyNA(sq6_timed_shots$shot_minute))

# Keep substitutions with room for both comparison windows
sq6_eligible_subs <- sq6_sub_windows |>
  filter(
    (half == 1 & between(substitution_minute, 15, 30)) |
      (half == 2 & between(substitution_minute, 60, 75))
  )

sq6_window_results <- sq6_eligible_subs |>
  left_join(
    sq6_timed_shots |>
      select(
        season_end_year, date, home_team, away_team,
        team, half, shot_minute, xg
      ),
    by = c(
      "season_end_year", "date", "home_team",
      "away_team", "team", "half"
    ),
    relationship = "many-to-many"
  ) |>
  group_by(
    season_end_year, date, home_team, away_team,
    team, half, substitution_minute
  ) |>
  summarise(
    xg_before = sum(
      if_else(
        shot_minute >= substitution_minute - 15 &
          shot_minute < substitution_minute,
        xg, 0
      ),
      na.rm = TRUE
    ),
    xg_after = sum(
      if_else(
        shot_minute > substitution_minute &
          shot_minute <= substitution_minute + 15,
        xg, 0
      ),
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  mutate(xg_change = xg_after - xg_before)

sq6_before_after_summary <- sq6_window_results |>
  group_by(season_end_year) |>
  summarise(
    windows = n(),
    mean_xg_before = mean(xg_before),
    mean_xg_after = mean(xg_after),
    mean_xg_change = mean(xg_change),
    .groups = "drop"
  )

print(sq6_before_after_summary)
# 8. Summarize each team's average change for the group handoff
sq6_team_summary <- sq6_window_results |>
  group_by(season_end_year, team) |>
  summarise(
    windows = n(),
    mean_xg_before = mean(xg_before),
    mean_xg_after = mean(xg_after),
    sq6_post_sub_change = mean(xg_change),
    .groups = "drop"
  ) |>
  arrange(season_end_year, team)

sq6_features <- sq6_team_summary |>
  select(season_end_year, team, sq6_post_sub_change)

# Verify 60 unique team-season rows with valid values
stopifnot(
  nrow(sq6_features) == 60L,
  nrow(distinct(sq6_features, season_end_year, team)) == 60L,
  !anyNA(sq6_features),
  all(is.finite(sq6_features$sq6_post_sub_change))
)

dir.create("features", showWarnings = FALSE)
write_csv(sq6_features, "features/sq6_features.csv")

print(sq6_team_summary, n = 10)
cat("Saved", nrow(sq6_features),
    "rows to features/sq6_features.csv\n")
# 9. Check sensitivity to nearby substitutions by the same team
sq6_other_sub_times <- sq6_sub_windows |>
  transmute(
    season_end_year, date, home_team, away_team, team, half,
    other_sub_minute = substitution_minute
  )

sq6_isolation_flags <- sq6_window_results |>
  select(
    season_end_year, date, home_team, away_team,
    team, half, substitution_minute
  ) |>
  left_join(
    sq6_other_sub_times,
    by = c(
      "season_end_year", "date", "home_team",
      "away_team", "team", "half"
    ),
    relationship = "many-to-many"
  ) |>
  group_by(
    season_end_year, date, home_team, away_team,
    team, half, substitution_minute
  ) |>
  summarise(
    nearby_sub = any(
      other_sub_minute != substitution_minute &
        abs(other_sub_minute - substitution_minute) <= 15
    ),
    .groups = "drop"
  )

sq6_checked_windows <- sq6_window_results |>
  left_join(
    sq6_isolation_flags,
    by = c(
      "season_end_year", "date", "home_team", "away_team",
      "team", "half", "substitution_minute"
    ),
    relationship = "one-to-one"
  )

sq6_sensitivity <- bind_rows(
  sq6_checked_windows |>
    mutate(sample = "All eligible windows"),
  sq6_checked_windows |>
    filter(!nearby_sub) |>
    mutate(sample = "No nearby same-team substitution")
) |>
  group_by(season_end_year, sample) |>
  summarise(
    windows = n(),
    mean_xg_change = mean(xg_change),
    .groups = "drop"
  )

print(sq6_sensitivity, n = Inf, width = Inf)