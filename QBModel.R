# Load necessary libraries
library(tidyverse)
library(tidymodels)
library(nflreadr)

# TODO:
# split data, training and testing
#lml model <- lm(data ~ predict + predictor)
# r squared, rmse

# input a week (start at week 2), retrieve weeks before that, create model
# report average r-squared for each of the metrics

# dataload ----------------------------------------------------------------

players <- nflreadr::load_players() %>% select(display_name, gsis_id)

# Load data for weeks 1-3
data_weeks_1_3 <- load_pbp(2024) %>% 
  filter(week <= 16) %>% 
  filter(pass_attempt == 1 | rush_attempt == 1)  # QB-specific plays
data_week_4 <- load_pbp(2024) %>% filter(week == 17) # Data for week 4

# week 1-3 stats
qb_stats <- data_weeks_1_3 %>%
  group_by(passer_id) %>%
  summarize(
    passing_yards = sum(passing_yards, na.rm = TRUE),
    rushing_yards = sum(rushing_yards, na.rm = TRUE),
    passing_tds = sum(pass_touchdown, na.rm = TRUE),
    rushing_tds = sum(rush_touchdown, na.rm = TRUE),
    attempts = sum(pass_attempt + rush_attempt, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  left_join(
    data_weeks_1_3 %>%
      group_by(rusher_id) %>%
      summarize(
        passing_yards = sum(passing_yards, na.rm = TRUE),
        rushing_yards = sum(rushing_yards, na.rm = TRUE),
        passing_tds = sum(pass_touchdown, na.rm = TRUE),
        rushing_tds = sum(rush_touchdown, na.rm = TRUE),
        attempts = sum(pass_attempt + rush_attempt, na.rm = TRUE)
      ) %>%
      ungroup(), by=c("passer_id"="rusher_id")
  ) %>% 
  rowwise() %>% 
  mutate(passing_yards = sum(passing_yards.x, passing_yards.y, na.rm=T),
         rushing_yards = sum(rushing_yards.x, rushing_yards.y, na.rm=T),
         passing_tds = sum(passing_tds.x, passing_tds.y, na.rm=T),
         rushing_tds = sum(rushing_tds.x, rushing_tds.y, na.rm=T),
         attempts = sum(attempts.x, attempts.y, na.rm=T)) %>%
  ungroup() %>%
  left_join(players, by=c("passer_id"="gsis_id")) %>% 
  select(display_name, passer_id, passing_yards:attempts)

# week 4 stats
week_4_stats <- data_week_4 %>%
  group_by(passer_id) %>%
  summarize(
    passing_yards = sum(passing_yards, na.rm = TRUE),
    rushing_yards = sum(rushing_yards, na.rm = TRUE),
    passing_tds = sum(pass_touchdown, na.rm = TRUE),
    rushing_tds = sum(rush_touchdown, na.rm = TRUE),
    attempts = sum(pass_attempt + rush_attempt, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  left_join(
    data_week_4 %>%
      group_by(rusher_id) %>%
      summarize(
        passing_yards = sum(passing_yards, na.rm = TRUE),
        rushing_yards = sum(rushing_yards, na.rm = TRUE),
        passing_tds = sum(pass_touchdown, na.rm = TRUE),
        rushing_tds = sum(rush_touchdown, na.rm = TRUE),
        attempts = sum(pass_attempt + rush_attempt, na.rm = TRUE)
      ) %>%
      ungroup(), by=c("passer_id"="rusher_id")
  ) %>% 
  rowwise() %>% 
  mutate(passing_yards = sum(passing_yards.x, passing_yards.y, na.rm=T),
         rushing_yards = sum(rushing_yards.x, rushing_yards.y, na.rm=T),
         passing_tds = sum(passing_tds.x, passing_tds.y, na.rm=T),
         rushing_tds = sum(rushing_tds.x, rushing_tds.y, na.rm=T),
         attempts = sum(attempts.x, attempts.y, na.rm=T)) %>%
  ungroup() %>%
  left_join(players, by=c("passer_id"="gsis_id")) %>% 
  select(display_name, passer_id, passing_yards:attempts)

# combine these stats
qb_training_data <- qb_stats %>%
  left_join(week_4_stats, by = c("passer_id", "display_name")) %>%
  rename(passing_yards_1_3=passing_yards.x,
         rushing_yards_1_3=rushing_yards.x,
         passing_tds_1_3=passing_tds.x,
         rushing_tds_1_3=rushing_tds.x,
         attempts_1_3=attempts.x,
         passing_yards_4=passing_yards.y,
         rushing_yards_4=rushing_yards.y,
         passing_tds_4=passing_tds.y,
         rushing_tds_4=rushing_tds.y,
         attempts_4=attempts.y) %>%
  drop_na()


# model -------------------------------------------------------------------

qb_recipe <- recipe(
  passing_yards_4 + rushing_yards_4 + passing_tds_4 + rushing_tds_4 + attempts_4 ~ ., 
  data = qb_training_data
) %>%
  update_role(passer_id, display_name, new_role = "ID") %>%
  step_normalize(all_numeric_predictors()) %>%
  step_pca(all_numeric_predictors(), num_comp = 5)  # Using 5 components

qb_model <- linear_reg() %>%
  set_engine("lm") %>%
  set_mode("regression")

qb_workflow <- workflow() %>%
  add_recipe(qb_recipe) %>%
  add_model(qb_model)

qb_fit <- qb_workflow %>%
  fit(data = qb_training_data)

predict_qb_performance <- function(player_name, qb_fit, qb_stats) {
  qb_data <- qb_training_data %>%
    # TODO: filter by week, so no byes
    filter(display_name == player_name) %>%
    select(-passing_yards_4, -rushing_yards_4, -passing_tds_4, -rushing_tds_4, -attempts_4) # Exclude outcome columns

  qb_predictions <- predict(qb_fit, qb_data) %>%
    bind_cols(qb_data) %>%
    rowwise() %>%
    mutate(.pred_passing_tds_4=ifelse(.pred_passing_tds_4<0, 0, .pred_passing_tds_4),
           .pred_rushing_tds_4=ifelse(.pred_rushing_tds_4<0, 0, .pred_rushing_tds_4)) %>%
    ungroup() %>%
    mutate(fantasy_points=.pred_passing_yards_4*.04+
             .pred_rushing_yards_4*.1+.pred_passing_tds_4*4+
             .pred_rushing_tds_4*6)
  
  return(qb_predictions)
}

qb_sample <- qb_training_data %>% distinct(display_name)

model_out <- tibble()

for (i in 1:nrow(qb_sample)) {
  player <- qb_sample %>% slice(i) %>% pull("display_name")
  out <- predict_qb_performance(player, qb_fit, qb_stats)
  model_out <- model_out %>% bind_rows(out) %>% 
    select(display_name, everything()) 
}

#model_out %>% write_csv(paste0("model_out/week_18_qb-only.csv"))
