library(tidyverse)
library(tidymodels)
library(nflreadr)
library(ranger)

# dataload ----------------------------------------------------------------

weekly_qb_stats <- load_pbp(2024) %>%
  filter(!is.na(passer_id)) %>%
  group_by(passer_id, week) %>%
  summarize(
    passing_yards = sum(passing_yards, na.rm = TRUE),
    rushing_yards = sum(rushing_yards, na.rm = TRUE),
    passing_tds = sum(pass_touchdown, na.rm = TRUE),
    rushing_tds = sum(rush_touchdown, na.rm = TRUE),
    attempts = sum(pass_attempt + rush_attempt, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = week,
    values_from = c(passing_yards, rushing_yards, passing_tds, rushing_tds, attempts),
    names_glue = "{.value}_wk{week}"
  ) %>%
  mutate(across(where(is.numeric), ~replace_na(., 0))) %>% 
  rowwise() %>% 
  mutate(total = sum(c_across(where(is.numeric)), na.rm=TRUE)) %>% 
  ungroup() %>% 
  arrange(desc(total)) %>% 
  head(50)
  

# -----

train_random_forest <- function(train_data, target_vars, target_week = 16, predictor_weeks = 1:15) {
  results <- list()
  
  for (target in target_vars) {
    target_col <- paste0(target, "_wk", target_week)
    predictor_cols <- expand.grid(stat = target_vars, week = predictor_weeks) %>%
      mutate(col = paste0(stat, "_wk", week)) %>%
      pull(col)
    
    model_data <- train_data %>% 
      select(passer_id, all_of(target_col), all_of(predictor_cols)) %>%
      filter(!is.na(.data[[target_col]]))  # ensure no NA targets
    
    # recipe
    qb_recipe <- recipe(as.formula(paste0(target_col, " ~ .")), data = model_data) %>%
      update_role(passer_id, new_role = "ID") %>%
      step_normalize(all_numeric_predictors())
    
    # model
    qb_model <- rand_forest(
      trees = 500,
      mtry = floor(sqrt(length(predictor_cols))),
      min_n = 5
    ) %>%
      set_engine("ranger") %>%
      set_mode("regression")
    
    # workflow
    qb_workflow <- workflow() %>%
      add_recipe(qb_recipe) %>%
      add_model(qb_model)
    
    # fit
    qb_fit <- qb_workflow %>% fit(data = model_data)
    
    # predict
    preds <- predict(qb_fit, model_data) %>%
      rename(!!paste0(".pred_", target) := .pred) %>%
      bind_cols(model_data %>% select(passer_id))
    
    results[[target]] <- preds
  }
  
  final_predictions <- reduce(results, left_join, by = "passer_id")
  
  return(final_predictions)
}



target_vars <- c("passing_yards", "rushing_yards", "passing_tds", "rushing_tds", "attempts")

qb_rf_predictions <- train_random_forest(weekly_qb_stats, target_vars, target_week=16)
qb_rf_predictions
