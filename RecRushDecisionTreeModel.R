library(tidyverse)
library(tidymodels)
library(nflreadr)

cur_week = 18

players <- nflreadr::load_players() %>% dplyr::filter(position %in% c("RB", "TE", "FB", "HB", "WR")) %>% 
  select(display_name, position, gsis_id)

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

# ---

# function
train_decision_tree <- function(training_data, target_vars) {
  results <- list()
  
  for (target in target_vars) {
    # recipe
    rec <- recipe(as.formula(paste(target, "~ .")), data = training_data) %>%
      update_role(player, display_name, new_role = "ID") %>%
      step_normalize(all_numeric_predictors())
    
    # model
    model <- decision_tree() %>%
      set_engine("rpart") %>%
      set_mode("regression")
    
    # workflow
    workflow <- workflow() %>%
      add_recipe(rec) %>%
      add_model(model)
    
    # fit model
    fit <- workflow %>%
      fit(data = training_data)
    
    results[[target]] <- fit
  }
  
  return(results)
}

# predict performance
predict_performance <- function(models, training_data) {
  predictions <- training_data %>% select(player, display_name, position)
  
  for (target in names(models)) {
    preds <- predict(models[[target]], training_data) %>%
      rename(!!paste0(".pred_", target) := .pred)
    predictions <- bind_cols(predictions, preds)
  }
  
  predictions <- predictions %>%
    mutate(fantasy_points = .pred_receiving_yards_cur * 0.1 +
             .pred_rushing_yards_cur * 0.1 +
             .pred_receiving_tds_cur * 6 +
             .pred_rushing_tds_cur * 6)
  
  return(predictions)
}

# model metrics
evaluate_models <- function(models, training_data) {
  results <- list()
  
  for (target in names(models)) {
    predictions <- predict(models[[target]], training_data) %>%
      bind_cols(training_data %>% select(!!target)) %>%
      rename(.truth = !!target, .pred = .pred)
    
    metrics_result <- metrics(predictions, truth = .truth, estimate = .pred)
    results[[target]] <- metrics_result
  }
  
  return(results)
}

# variables
target_vars <- c("receiving_yards_cur", "rushing_yards_cur", "receiving_tds_cur", "rushing_tds_cur", "receiving_attempts_cur", "rushing_attempts_cur")

# train model
models <- train_decision_tree(training_data, target_vars)

# predictions
model_out <- predict_performance(models, training_data)

# eval models
metrics_out <- evaluate_models(models, training_data)

print("Predictions:")
print(model_out)

print("Metrics:")
print(metrics_out)
