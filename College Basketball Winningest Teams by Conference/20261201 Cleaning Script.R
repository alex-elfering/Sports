# data cleaning college basketball data into win-loss differentials visualizations

library(tidyverse)
library(janitor)
library(glue)
library(lubridate)

source('~/20261105 School Slug Cleaning.R')

# data loading  -----

init_cbb <- read.csv(('~/schedules_2012_2026.csv')) |>
  clean_names()

cleaned_cbb <- init_cbb |>
  unite(curr_record,c('w','l'),sep='-',na.rm = T) |>
  mutate(
    date = mdy(date),
    game_won = ifelse(tm>opp,1,0),
    game_lost = ifelse(tm<opp,1,0),
    margin = tm-opp
    ) |>
  inner_join(
    mcbb_slugnames, 
    by = c('slug' = 'school_slug')
  ) |>
  select(
    season,
    school_name = school_short,
    slug,
    g,
    date,
    type,
    opponent,
    loc = x,
    opp_conference = conf,
    result = x_1,
    tm,
    opp,
    ot,
    margin,
    curr_record,
    game_won,
    game_lost
  ) |>
  mutate(opponent = str_squish(opponent)) |>   # <- trims ends and collapses internal runs of whitespace
  extract(
    opponent,
    into = c("opponent_name", "opponent_rank"),
    regex = "^(.*?)\\s*(?:\\((\\d+)\\))?$",
    remove = TRUE,    # drop the original so no untrimmed copy sticks around
    convert = TRUE
  ) |>
  mutate(opponent_name = trimws(opponent_name)) 

school_conferences <- cleaned_cbb |>
  distinct(
    season, opponent_name, opp_conference
  ) |>
  rename(school = opponent_name, conference = opp_conference)  

cleaned_cbb <- cleaned_cbb |>
  left_join(school_conferences,
            by = c('school_name' = 'school',
                   'season' = 'season'))

# post-season tournament appearances
post_season_tournaments <- cleaned_cbb |>
  group_by(
    school_name,
    season
  ) |>
  summarise(
    ncaa_appearance = max(ifelse(grepl('NCAA',type),1,0)),
    cit_appearance = max(ifelse(grepl('CIT',type),1,0)),
    cbi_appearance = max(ifelse(grepl('CBI',type),1,0)),
    nit_appearance = max(ifelse(grepl('NIT',type),1,0)),
    cbc_appearance = max(ifelse(grepl('CBC',type),1,0)),
    .groups = 'drop'
  )
  
# running a specific data frame for 2020 because conference tournaments were incomplete that year
c_tourn_no_2020 <- cleaned_cbb |>
  filter(
    type == 'CTOURN',
    season != 2020
  ) |>
  filter(result == 'W') |>
  group_by(
    season,
    conference
  ) |>
  slice_max(date) |>
  ungroup() |>
  select(
    season,
    school_name,
    conference
  ) |>
  distinct() |>
  mutate(tourney_winner = 1)  
  
tournament_winner_list <- cleaned_cbb |>
  filter(
    type == 'CTOURN',
    season == 2020,
    conference %in% c('A-Sun','Big South','CAA','Horizon','MVC','MWC','NEC','OVC','Patriot','Southern','Summit', 'WCC')
  ) |>
  filter(result == 'W') |>
  group_by(
    season,
    conference
  ) |>
  slice_max(date) |>
  ungroup() |>
  select(
    season,
    school_name,
    conference
  ) |>
  distinct() |>
  mutate(tourney_winner = 1) |>
  bind_rows(c_tourn_no_2020)
  
regular_conf_champions <- cleaned_cbb |>
  filter(
    type == 'REG',
    conference != 'Ind',
    conference == opp_conference
  ) |>
  group_by(
    season,
    school_name,
    conference
  ) |>
  summarise(conf_w = sum(game_won,na.rm = T),
            conf_l = sum(game_lost,na.rm = T),
            .groups = 'drop') |>
  group_by(
    season,
    conference
  ) |>
  mutate(pct_conf = conf_w/(conf_w+conf_l)) |>
  filter(pct_conf == max(pct_conf)) |>
  ungroup() |>
  select(
    -conf_w,
    -conf_l,
    -pct_conf
  ) |>
  mutate(
    reg_season_champ = 1
  )

# one-possesion game record
one_poss_record <- cleaned_cbb |>
  filter(margin <= 3 & margin >= -3)|>
  group_by(school_name,
           season,
           conference) |>
  summarise(
    one_poss_w = sum(game_won),
    one_poss_l = sum(game_lost),
    .groups = 'drop'
  )

final_cbb <- cleaned_cbb |>
  arrange(season,
          school_name) |>
  group_by(school_name,
           season,
           conference) |>
  summarise(total_wins = sum(game_won,na.rm = T),
            total_losses = sum(game_lost,na.rm = T),
            average_points = mean(tm,na.rm = T),
            average_points_a = mean(opp,na.rm = T),
            total_points = sum(tm,na.rm = T),
            total_points_a = sum(opp,na.rm = T),
            .groups = 'drop') |>
  mutate(win_loss_diff = total_wins -total_losses,
         score_diff = total_points-total_points_a) |>
  left_join(one_poss_record,
            by = c('season' = 'season',
                   'conference' = 'conference',
                   'school_name' = 'school_name')) |>
  left_join(tournament_winner_list,
            by = c('season' = 'season',
                   'conference' = 'conference',
                   'school_name' = 'school_name')) |>
  left_join(regular_conf_champions,
            by = c('season' = 'season',
                   'conference' = 'conference',
                   'school_name' = 'school_name')) |>
  left_join(post_season_tournaments,
            by = c('school_name' = 'school_name',
                   'season' = 'season')) |>
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) |>
  mutate(
    conference_titles = 
      case_when(tourney_winner == 1 & reg_season_champ == 0 ~ 'Tournament',
                tourney_winner == 0 & reg_season_champ == 1 ~ 'Reg. Season',
                tourney_winner == 1 & reg_season_champ == 1 ~ 'Both'),
    conference_titles = factor(conference_titles, levels = c('Reg. Season','Tournament','Both')),
    conference = gsub('AAC', 'American', conference)
  ) |>
  select(-tourney_winner,-reg_season_champ) |>
  filter(
    season >= 1997,
    season < 2027
  )

saveRDS(final_cbb, "~/cleaned_cbb.rds")