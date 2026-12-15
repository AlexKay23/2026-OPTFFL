

library(tidyverse)
library(nflreadr)
library(nflfastR)

pbp_2026 <- load_pbp(seasons = 2026) %>%
  filter(season_type == "REG", !is.na(defteam))

# 1. Calculate Return Yards, Return TDs, Blocked Kicks, 2pt Returns, & 1pt Safeties per team
st_and_ret_2026 <- bind_rows(
  # Kickoff & Punt Return Yards + TDs (credited to the returning team)
  pbp_2026 %>%
    filter(!is.na(return_team)) %>%
    group_by(team = return_team) %>%
    summarise(
      kr_yds = sum(return_yards[kickoff_attempt == 1], na.rm = TRUE),
      pr_yds = sum(return_yards[punt_attempt == 1], na.rm = TRUE),
      kr_td  = sum(touchdown == 1 & kickoff_attempt == 1 & td_team == return_team, na.rm = TRUE),
      pr_td  = sum(touchdown == 1 & punt_attempt == 1 & td_team == return_team, na.rm = TRUE),
      .groups = "drop"
    ),
  
  # Defensive TDs, Blocked Kicks, 2pt Returns, & 1pt Safeties (credited to defteam)
  pbp_2026 %>%
    group_by(team = defteam) %>%
    summarise(
      int_td     = sum(touchdown == 1 & interception == 1 & td_team == defteam, na.rm = TRUE),
      fr_td      = sum(touchdown == 1 & fumble_lost == 1 & td_team == defteam & 
                         kickoff_attempt == 0 & punt_attempt == 0 & field_goal_attempt == 0, na.rm = TRUE),
      blk_td     = sum(touchdown == 1 & (punt_blocked == 1 | field_goal_result == "blocked") & td_team == defteam, na.rm = TRUE),
      blk_kick   = sum(punt_blocked == 1 | field_goal_result == "blocked" | extra_point_result == "blocked", na.rm = TRUE),
      ret_2pt    = sum(defensive_two_point_conv == 1, na.rm = TRUE),
      safety_1pt = sum(defensive_extra_point_conv == 1, na.rm = TRUE),
      .groups = "drop"
    )
) %>%
  group_by(team) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop")






base_def_2026 <- load_team_stats(seasons = 2026, summary_level = "reg") %>%
  select(
    team,
    sk  = def_sacks,
    int = def_interceptions,
    fr  = fumble_recovery_opp,
    sf  = def_safeties
  )

# Points Allowed per week (if your league uses ESPN's standard PA tiers)
schedules_2026 <- load_schedules(seasons = 2026) %>%
  filter(game_type == "REG", !is.na(result))

pa_2026 <- bind_rows(
  schedules_2026 %>% select(team = home_team, pa = away_score),
  schedules_2026 %>% select(team = away_team, pa = home_score)
) %>%
  mutate(
    pa_pts = case_when(
      pa == 0 ~ 5,
      pa <= 6 ~ 4,
      pa <= 13 ~ 3,
      pa <= 17 ~ 1,
      pa <= 27 ~ 0,
      pa <= 34 ~ -1,
      pa <= 45 ~ -3,
      TRUE ~ -5
    )
  ) %>%
  group_by(team) %>%
  summarise(total_pa_pts = sum(pa_pts, na.rm = TRUE), .groups = "drop")


dst_2026_totals <- base_def_2026 %>%
  left_join(st_and_ret_2026, by = "team") %>%
  left_join(pa_2026, by = "team") %>%
  mutate(
    dst_total_points =
      total_pa_pts +
      (kr_yds * 0.04) +
      (pr_yds * 0.04) +
      (kr_td * 6) +
      (pr_td * 6) +
      (int_td * 6) +
      (fr_td * 6) +
      (blk_td * 6) +
      (ret_2pt * 2) +
      (safety_1pt * 1) +
      (sk * 1) +
      (blk_kick * 2) +
      (int * 2) +
      (fr * 2) +
      (sf * 2)
  ) %>%
  select(team, dst_total_points)


# 1. Create a clean team abbreviation -> full name bridge
team_lookup <- teams_colors_logos %>%
  select(team_abbr, team_name)

# 2. Map full names onto dst_2026_totals
dst_mapped <- dst_2026_totals %>%
  left_join(team_lookup, by = c("team" = "team_abbr")) %>% 
  mutate(cityName = case_when(team == "ARI" ~ "Arizona",
                              team == "ATL" ~ "Atlanta",
                              team == "BAL" ~ "Baltimore",
                              team == "BUF" ~ "Buffalo",
                              team == "CAR" ~ "Carolina",
                              team == "CHI" ~ "Chicago",
                              team == "CIN" ~ "Cincinnati",
                              team == "CLE" ~ "Cleveland",
                              team == "DAL" ~ "Dallas",
                              team == "DEN" ~ "Denver",
                              team == "DET" ~ "Detroit",
                              team == "GB" ~ "Green Bay",
                              team == "HOU" ~ "Houston",
                              team == "IND" ~ "Indianapolis",
                              team == "JAX" ~ "Jacksonville",
                              team == "KC" ~ "Kansas City",
                              team == "LA" ~ "L.A Rams",
                              team == "LAC" ~ "L.A Chargers",
                              team == "LV" ~ "Las Vegas",
                              team == "MIA" ~ "Miami",
                              team == "MIN" ~ "Minnesota",
                              team == "NE" ~ "New England",
                              team == "NO" ~ "New Orelans",
                              team == "NYG" ~ "New York Giants",
                              team == "NYJ" ~ "New York Jets",
                              team == "PHI" ~ "Philadelphia",
                              team == "PIT" ~ "Pittsburgh",
                              team == "SEA" ~ "Seattle",
                              team == "SF" ~ "San Francisco",
                              team == "TB" ~ "Tampa Bay",
                              team == "TEN" ~ "Tennessee",
                              team == "WAS" ~ "Washington",
                              )) %>% 
  arrange(desc(dst_total_points)) %>% 
  mutate(rank = rank(-dst_total_points))


write_csv(dst_mapped,"Draft Recap/dst_mapped.csv")
