library(tidyverse)
library(tidymodels)
library(nflreadr)

players <- nflreadr::load_players() %>% select(display_name, gsis_id, position)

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
  left_join(players, by = c("passer_id" = "gsis_id")) %>%
  filter(position == "QB") %>%
  select(-position)
