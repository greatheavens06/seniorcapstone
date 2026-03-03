# Load necessary libraries
library(tidyverse)
library(tidymodels)
library(nflreadr)

# dataload ----------------------------------------------------------------

args <- commandArgs(trailingOnly=T)
players <- nflreadr::load_players() %>% dplyr::filter(position %in% c("RB", "TE", "FB", "HB", "WR")) %>% 
  select(display_name, position, gsis_id)

cur_week = 18

# Load data for past weeks
data_weeks_old <- load_pbp(2024) %>% 
  filter(week <= cur_week-1) %>% 
  filter(!is.na(receiving_yards) | !is.na(rushing_yards))
data_week <- load_pbp(2024) %>% filter(week == cur_week)

# past weeks stats
stats <- data_weeks_old %>%
  dplyr::filter(!is.na(receiving_yards)) %>%
  group_by(week, receiver_player_id) %>%
  summarize(
    receiving_yards = sum(receiving_yards, na.rm=T),
    receiving_tds = sum(touchdown, na.rm=T),
    receiving_attempts = sum(pass_attempt, na.rm=T)
  ) %>%
  ungroup() %>% rename("player"="receiver_player_id") %>%
  full_join(
    data_weeks_old %>%
      dplyr::filter(!is.na(rushing_yards)) %>%
      group_by(week, rusher_player_id) %>%
      summarize(
        rushing_yards = sum(rushing_yards, na.rm=T),
        rushing_tds = sum(touchdown, na.rm=T),
        rushing_attempts = sum(rush_attempt, na.rm=T)
      ) %>%
      ungroup() %>% rename("player"="rusher_player_id"),
    by=c("week", "player")
  ) %>%
  left_join(players, by=c("player"="gsis_id")) %>%
  select(display_name, player, position, everything()) %>%
  group_by(display_name, player, position) %>%
  summarize(
    receiving_yards = sum(receiving_yards, na.rm=T),
    receiving_tds = sum(receiving_tds, na.rm=T),
    receiving_attempts = sum(receiving_attempts, na.rm=T),
    rushing_yards = sum(rushing_yards, na.rm=T),
    rushing_tds = sum(rushing_tds, na.rm=T),
    rushing_attempts = sum(rushing_attempts, na.rm=T)
  ) %>%
  ungroup()

# most recent week stats
stats_cur <- data_week %>%
  dplyr::filter(!is.na(receiving_yards)) %>%
  group_by(receiver_player_id) %>%
  summarize(
    receiving_yards = sum(receiving_yards, na.rm=T),
    receiving_tds = sum(touchdown, na.rm=T),
    receiving_attempts = sum(pass_attempt, na.rm=T)
  ) %>%
  ungroup() %>% rename("player"="receiver_player_id") %>%
  full_join(
    data_week %>%
      dplyr::filter(!is.na(rushing_yards)) %>%
      group_by(rusher_player_id) %>%
      summarize(
        rushing_yards = sum(rushing_yards, na.rm=T),
        rushing_tds = sum(touchdown, na.rm=T),
        rushing_attempts = sum(rush_attempt, na.rm=T)
      ) %>%
      ungroup() %>% rename("player"="rusher_player_id"),
    by=c("player")
  ) %>%
  left_join(players, by=c("player"="gsis_id")) %>%
  select(display_name, player, position, everything())

# combine these stats
training_data <- stats %>%
  group_by(display_name, player, position) %>%
  summarize(
    receiving_yards = sum(receiving_yards, na.rm=T),
    receiving_tds = sum(receiving_tds, na.rm=T),
    receiving_attempts = sum(receiving_attempts, na.rm=T),
    rushing_yards = sum(rushing_yards, na.rm=T),
    rushing_tds = sum(rushing_tds, na.rm=T),
    rushing_attempts = sum(rushing_attempts, na.rm=T)
  ) %>%
  ungroup() %>%
  left_join(stats_cur, by = c("player", "display_name", "position")) %>%
  rename(receiving_yards_old=receiving_yards.x,
         rushing_yards_old=rushing_yards.x,
         receiving_tds_old=receiving_tds.x,
         rushing_tds_old=rushing_tds.x,
         receiving_attempts_old=receiving_attempts.x,
         rushing_attempts_old=rushing_attempts.x,
         receiving_yards_cur=receiving_yards.y,
         rushing_yards_cur=rushing_yards.y,
         receiving_tds_cur=receiving_tds.y,
         rushing_tds_cur=rushing_tds.y,
         receiving_attempts_cur=receiving_attempts.y,
         rushing_attempts_cur=rushing_attempts.y) %>%
  dplyr::filter(!is.na(display_name)) %>%
  mutate(
    across(everything(), ~replace_na(.x, 0))
  )

# model -------------------------------------------------------------------

recipe <- recipe(
  receiving_yards_cur + rushing_yards_cur + receiving_tds_cur + rushing_tds_cur + 
    receiving_attempts_cur + rushing_attempts_cur ~ ., 
  data = training_data
) %>%
  update_role(player, display_name, new_role = "ID") %>%
  step_normalize(all_numeric_predictors()) %>%
  step_pca(all_numeric_predictors(), num_comp = 6)  # Using 5 components

model <- linear_reg() %>%
  set_engine("lm") %>%
  set_mode("regression")

workflow <- workflow() %>%
  add_recipe(recipe) %>%
  add_model(model)

fit <- workflow %>%
  fit(data = training_data)

predict_performance <- function(player_name, fit, stats) {
  # Filter the combined data for the specific player
  data <- training_data %>%
    filter(display_name == player_name)
  
  # Generate predictions
  predictions <- predict(fit, data) %>%
    bind_cols(data) %>%
    mutate(fantasy_points=.pred_receiving_yards_cur*.1+
             .pred_rushing_yards_cur*.1+.pred_receiving_tds_cur*6+
             .pred_rushing_tds_cur*6)
  
  return(predictions)
}

sample <- training_data %>% distinct(display_name)


model_out <- tibble()

for (i in 1:nrow(sample)) {
  player <- sample %>% slice(i) %>% pull("display_name")
  out <- predict_performance(player, fit, stats)
  model_out <- model_out %>% bind_rows(out) %>% 
    select(display_name, player, position, everything())
}

model_out %>% write_csv(paste0("model_out/week_", cur_week, "_rec_rush-only.csv"))
