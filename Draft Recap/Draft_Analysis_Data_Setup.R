library(tidyverse)
library(purrr)
library(ggimage)
library(showtext)
library(gganimate)
library(magick)
library(rsvg)
library(httr)

##### Notes ####
# nfl_player_stats was stats to get player draft_with_stats.
# nfl_player_ids contains ID data that allows player data to be merged with leauge data in the fflr package.
# The leauge is an espn leauage, so that is the reason espn_id was used.
# 
# After that I used player stats to caluculate kicker points and put that into the half_ppr_score column so that
# I could have thier data in the column with the "traditional" players.
# 
# Used the fflr package draft_recap() function to get the draft information.
# 
# draft_with_stats takes the draft data and the stats data and joins them.
# I had to hard code a lot of the D/ST info, for that see DST_Point_Calculation
# 
# draftPosVfinishPos was used to calculate to shows how far off the position ranking is from the draft pick was for that position.

##### Player Stats and ID tables + Kicker Point Calculations ####

# https://github.com/k5cents/fflr
# install.packages("remotes")
# remotes::install_github("k5cents/fflr")

library(fflr)
library(nflverse)
library(tidyverse)
library(gt)
library(gtExtras)
library(ggimage)

nfl_player_stats <- nflreadr::load_player_stats(seasons = most_recent_season(),summary_level = "reg")
nfl_player_ids <- load_ff_playerids() %>%
  select(gsis_id, espn_id, name, position, team) %>%
  filter(!is.na(gsis_id), !is.na(espn_id))

#in nfl_players_stats player_id = gsis_id in nfl_player_ids
# gsis_id to match the nflreadr data together
# then need espn_id from player_id to match to fflr data

nfl_player_stats %>% 
  mutate(kicker_scores1 = (fg_made_0_19+fg_made_20_29+fg_made_30_39)*3,
         kicker_scores2 = fg_made_40_49 * 4,
         kicker_scores3 = fg_made_50_59 * 5,
         kicker_scores4 = fg_made_60_ * 6,
         kicker_score = kicker_scores1 + kicker_scores2 + kicker_scores3 + kicker_scores4 + pat_made - fg_missed - pat_missed)

player_data_with_ids <- nfl_player_ids %>%
  inner_join(nfl_player_stats, by = join_by(gsis_id == player_id)) %>%
  mutate(
    espn_id = as.integer(espn_id),
    kicker_scores1 = (replace_na(fg_made_0_19, 0) + replace_na(fg_made_20_29, 0) + replace_na(fg_made_30_39, 0)) * 3,
    kicker_scores2 = replace_na(fg_made_40_49, 0) * 4,
    kicker_scores3 = replace_na(fg_made_50_59, 0) * 5,
    kicker_scores4 = replace_na(fg_made_60_, 0) * 6,
    kicker_score = kicker_scores1 + kicker_scores2 + kicker_scores3 + kicker_scores4 + 
      replace_na(pat_made, 0) - replace_na(fg_missed, 0) - replace_na(pat_missed, 0),
    #Combine into half_ppr_score
    half_ppr_score = if_else(
      position.x %in% c("PK", "K"),
      kicker_score,
      (receptions * 0.5) + fantasy_points
    )) %>% 
  select(gsis_id, espn_id, name, headshot_url,receptions, fantasy_points, half_ppr_score,position.x) %>% 
  group_by(position.x) %>% 
  mutate(pos_rank = rank(-half_ppr_score)) %>% 
  ungroup() %>% 
  mutate(total_pts_rank = rank(-half_ppr_score))

##### Leauge Draft data ####

fflr::ffl_id(leagueId = 710908445)
ffl_id(leagueId = "710908445")
logo <- league_teams(seasonId = 2026) %>% 
  select(2:4)

ffl_id(leagueId = 710908445)
draft_results_2026 <- draft_recap(seasonId = 2026)

##### Combining draft and stats data ####

draft_with_stats <- draft_results_2026 %>%
  mutate(player_id = as.integer(playerId)) %>%
  left_join(player_data_with_ids, by = join_by(playerId == espn_id)) %>% 
  select(-c(3,5,8,11,16)) %>% 
  left_join(logo, by="abbrev") %>% 
  mutate(position = case_when(position.x == "PK" ~ "K",
                              TRUE ~ position.x)) %>% 
  mutate(name.x = case_when(row_number() == 59 ~ "Denver",
                            row_number() == 115 ~ "Houston",
                            row_number() == 122 ~ "L.A Rams",
                            row_number() == 128 ~ "Seattle",
                            row_number() == 140 ~ "Baltimore",
                            row_number() == 145 ~ "Pittsburgh",
                            row_number() == 146 ~ "Philadelphia",
                            row_number() == 152 ~ "Washington",
                            row_number() == 153 ~ "Cleveland",
                            row_number() == 157 ~ "Kansas City",
                            row_number() == 162 ~ "New England",
                            row_number() == 163 ~ "Detroit",
                            row_number() == 165 ~ "L.A Chargers",
                            row_number() == 166 ~ "Minnesota",
                            row_number() == 170 ~ "Green Bay",
                            row_number() == 180 ~ "Tampa Bay",
                            row_number() == 182 ~ "Chicago",
                            .default = name.x)) %>% 
  mutate(headshot_url = case_when(row_number() == 59 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/den.png",
                                  row_number() == 115 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/hou.png",
                                  row_number() == 122 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/lar.png",
                                  row_number() == 128 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/sea.png",
                                  row_number() == 140 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/bal.png",
                                  row_number() == 145 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/pit.png",
                                  row_number() == 146 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/phi.png",
                                  row_number() == 152 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/wsh.png",
                                  row_number() == 153 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/cle.png",
                                  row_number() == 157 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/kc.png",
                                  row_number() == 162 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/ne.png",
                                  row_number() == 163 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/det.png",
                                  row_number() == 165 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/lac.png",
                                  row_number() == 166 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/min.png",
                                  row_number() == 170 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/gb.png",
                                  row_number() == 180 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/tb.png",
                                  row_number() == 182 ~ "https://a.espncdn.com/i/teamlogos/nfl/500/chi.png",
                                  .default = headshot_url)) %>% 
  mutate(position = case_when(is.na(position) ~ "D/ST",
                              TRUE ~ position))


##### Data for draft vs final placement by position ####

draftPosVfinishPos <- draft_with_stats %>% 
  mutate(half_ppr_score = case_when(row_number() == 59 ~ 145.55,  # These numbers are hard coded from dst_mapped.csv
                                  row_number() == 115 ~ 146.44,
                                  row_number() == 122 ~ 123.32,
                                  row_number() == 128 ~ 154.36,
                                  row_number() == 140 ~ 133.80,
                                  row_number() == 145 ~ 153.80,
                                  row_number() == 146 ~ 122.52,
                                  row_number() == 152 ~ 128.2,
                                  row_number() == 153 ~ 139.84,
                                  row_number() == 157 ~ 134.32,
                                  row_number() == 162 ~ 137.12,
                                  row_number() == 163 ~ 127.56,
                                  row_number() == 165 ~ 114.88,
                                  row_number() == 166 ~ 184.56,
                                  row_number() == 170 ~ 148.24,
                                  row_number() == 180 ~ 166.00,
                                  row_number() == 182 ~ 148.00,
                                  .default = half_ppr_score)) %>% 
  mutate(position = case_when(row_number() == 98 ~ "WR",
                              .default = position)) %>% 
  mutate(pos_rank = case_when(row_number() == 59 ~ 10,
                              row_number() == 115 ~ 9,
                              row_number() == 122 ~ 25,
                              row_number() == 128 ~ 4,
                              row_number() == 140 ~ 17,
                              row_number() == 145 ~ 5,
                              row_number() == 146 ~ 26,
                              row_number() == 152 ~ 21,
                              row_number() == 153 ~ 13,
                              row_number() == 157 ~ 16,
                              row_number() == 162 ~ 14,
                              row_number() == 163 ~ 22,
                              row_number() == 165 ~ 30,
                              row_number() == 166 ~ 1,
                              row_number() == 170 ~ 8,
                              row_number() == 180 ~ 2,
                              row_number() == 182 ~ 7,
                              .default = pos_rank)) %>% 
  group_by(position) %>% 
  mutate(pos_draft_rank = rank(pickId)) %>% 
  mutate(pick_diff = pos_draft_rank - pos_rank) %>% 
  ungroup() %>% 
  mutate(pos_rank = case_when(row_number() == 59 ~ 10, # These numbers are hard coded from dst_mapped.csv
                              row_number() == 115 ~ 9,
                              row_number() == 122 ~ 25,
                              row_number() == 128 ~ 4,
                              row_number() == 140 ~ 17,
                              row_number() == 145 ~ 5,
                              row_number() == 146 ~ 26,
                              row_number() == 152 ~ 21,
                              row_number() == 153 ~ 13,
                              row_number() == 157 ~ 16,
                              row_number() == 162 ~ 14,
                              row_number() == 163 ~ 22,
                              row_number() == 165 ~ 30,
                              row_number() == 166 ~ 1,
                              row_number() == 170 ~ 8,
                              row_number() == 180 ~ 2,
                              row_number() == 182 ~ 7,
                              .default = pos_rank)) %>% 
  mutate(total_pts_rank = rank(-half_ppr_score)) %>% 
  mutate(total_draft_diff = pickId - total_pts_rank)
  