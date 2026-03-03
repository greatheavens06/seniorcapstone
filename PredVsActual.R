library(tidyverse)
library(nflreadr)

players <- nflreadr::load_players() %>% select(display_name, gsis_id)
cur_week <- 18
data_week <- load_pbp(2024) %>% filter(week == cur_week)

week_stats <- data_week %>%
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
    data_week %>%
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
  select(display_name, passer_id, passing_yards:attempts) %>%
  mutate(fantasy_points=passing_yards*.04+
           rushing_yards*.1+passing_tds*4+
           rushing_tds*6)

pred_data <- read_csv(paste0("model_out/week_", cur_week, "_qb-only.csv"), show_col_types=F)

fantasy_diff <- left_join(pred_data, week_stats, by="display_name") %>%
  select(display_name, fantasy_points.x, fantasy_points.y) %>%
  rename(pred_fantasy=fantasy_points.x, actual_fantasy=fantasy_points.y) %>%
  mutate(diff=pred_fantasy-actual_fantasy, abs_diff=abs(pred_fantasy-actual_fantasy))
  
  

fantasy_diff %>% write_csv(paste0("model_out/week_", cur_week, "__qb-only-RESULTS.csv"))


# actual vs predicted -----------------------------------------------------
pred_files = list.files(path="model_out/",pattern="only.csv")
results_files = list.files(path="model_out/",pattern="only-RESULTS.csv")

dfs_pred = tibble()
for(i in 1:length(pred_files)){
  tmp = read_csv(paste0("model_out/",pred_files[i])) %>% 
    mutate(file=pred_files[i])
  dfs_pred = bind_rows(tmp,dfs_pred) # some NAs here for column 'fantasy_points'
}
dfs_results = tibble()
for(i in 1:length(results_files)){
  tmp = read_csv(paste0("model_out/",results_files[i])) %>% 
    mutate(file=results_files[i])
  dfs_results = bind_rows(tmp,dfs_results) # some NAs here for column 'fantasy_points'
}
dfs_results = dfs_results %>% select(display_name:file)

dfs_pred = dfs_pred %>% mutate(week=str_extract(file,"^week\\_[0-9]{2}"))
dfs_results = dfs_results %>% mutate(week=str_extract(file,"^week\\_[0-9]{2}"))

combined = dfs_pred %>%
  left_join(dfs_results,by=c("display_name","week"))

combined %>%
  group_by(display_name) %>%
  summarise(diffs=mean(abs_diff,na.rm=TRUE)) %>% ungroup()

