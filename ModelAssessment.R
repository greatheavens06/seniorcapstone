setwd("~/Documents/SRT IV Capstone/project_models")
source("QBRandomForestModel.R")
source("QBDecisionTreeModel.R")

library(yardstick)

o_means <- tibble(iteration=numeric(), mean=numeric())
means_dt <- tibble(wk=numeric(), avg_delta_f=numeric())
means_rf <- tibble(wk=numeric(), avg_delta_f=numeric())

 for (x in c(1:50)) {
   
 
   for (week in c(4:20)) {
    qbs <- load_players() %>% filter(position=="QB") %>% pull(gsis_id)
    
    actual_fantasy <- weekly_qb_stats %>% select(passer_id, contains(paste0("wk", week))) %>%
      mutate(fantasy=!!rlang::sym(paste0("passing_yards_wk", week)) *.04 +
               !!rlang::sym(paste0("rushing_yards_wk", week)) * .1 +
               !!rlang::sym(paste0("passing_tds_wk", week)) * 4 +
               !!rlang::sym(paste0("rushing_tds_wk", week)) * 6)
    
    qb_rf_predictions <- train_random_forest(weekly_qb_stats, target_vars, target_week = week, predictor_weeks = setdiff(1:20,week:20)) %>%
      mutate(fantasy=.pred_passing_yards *.04 +
               .pred_rushing_yards * .1 +
               .pred_passing_tds * 4 +
               .pred_rushing_tds * 6) %>% select(passer_id, everything())
    
    qb_dt_predictions <- train_decision_tree(weekly_qb_stats, target_vars, target_week = week, predictor_weeks = setdiff(1:20,week:20)) %>%
      mutate(fantasy=.pred_passing_yards *.04 +
               .pred_rushing_yards * .1 +
               .pred_passing_tds * 4 +
               .pred_rushing_tds * 6) %>% select(passer_id, everything())
    
    #actual_fantasy %>% left_join(qb_rf_predictions, by="passer_id") %>% mutate(delta_fantasy=abs(fantasy.x-fantasy.y)) %>% select(passer_id, delta_fantasy) %>%
    #summarize(mean(delta_fantasy))
    
    comparison_dt <- actual_fantasy %>%
      rename(actual_f=fantasy) %>%
      left_join(qb_dt_predictions %>% rename(pred_f=fantasy), by="passer_id") %>%
      mutate(delta_f=abs(actual_f-pred_f)) %>%
      select(passer_id, delta_f) %>%
      filter(passer_id %in% qbs) %>%
      summarize(mean_delta=mean(delta_f))
    
    metrics <- metric_set(rmse, rsq)
    metrics(comparison_dt, truth=actual_f, estimate=pred_f)
    
    comparison_rf <- actual_fantasy %>% 
      rename(actual_f=fantasy) %>%
      left_join(qb_rf_predictions %>% rename(pred_f=fantasy), by="passer_id") %>%
      mutate(delta_f=abs(actual_f-pred_f)) %>%
      select(passer_id, delta_f) %>%
      filter(passer_id %in% qbs) %>%
      summarize(mean_delta=mean(delta_f))
    
    #metrics(comparison_rf, truth=actual_f, estimate=pred_f)
    
    means_dt <- means_dt %>% add_row(wk=week, avg_delta_f=(comparison_dt %>% pull(mean_delta)))
    means_rf <- means_rf %>% add_row(wk=week, avg_delta_f=(comparison_rf %>% pull(mean_delta)))
   }
   
 o_means <- o_means %>% add_row(iteration=x, mean=(means_rf %>% summarize(avg=mean(avg_delta_f)) %>% pull(avg)))
 }
