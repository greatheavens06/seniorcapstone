# Load required libraries
library(shiny)
library(shinythemes)
library(DT)
library(nflreadr)
library(tidyverse)
library(rlang)
library(stringr)
library(purrr)

# TODO:
# add rank compared to other position players
# v. DEN <img> (rank X)
# try other models: nonlinear, decision tree, random forest

cur_week = 18
season_data <- load_pbp(2024)
players <- nflreadr::load_players()

# Data from file
qb_pred_data <- read_csv(paste0("model_out/week_", cur_week, "_qb-only.csv"), 
  show_col_types=F)
qb_pred_names <- qb_pred_data %>% mutate(name=paste0(display_name, " (", passer_id, ")")) %>% pull(name)

rr_pred_data <- read_csv(paste0("model_out/week_", cur_week, "_rec_rush-only.csv"),
  show_col_types=F)


new_stat_compare <- function(player_id, stat_type, stat) {
  position <- players %>% filter(gsis_id==player_id) %>% pull(position)
  player_stat <- data.frame()
  if (position == "QB") {
    stat_type <- case_when(
      stat_type == "Rushing Yards" ~ "rushing_yards",
      stat_type == "Rushing TDs" ~ "rushing_tds",
      stat_type == "Passing Yards" ~ "passing_yards",
      stat_type == "Passing TDs" ~ "passing_tds",
      stat_type == "Attempts" ~ "attempts",
      stat_type == "Predicted Rush Yds." ~ "rushing_yards",
      stat_type == "Predicted Rush TDs" ~ "rushing_tds",
      stat_type == "Predicted Pass Yds." ~ "passing_yards",
      stat_type == "Predicted Pass TDs" ~ "passing_tds",
      stat_type == "Predicted Attempts" ~ "attempts"
    )
    player_stat <- stat %>% filter(passer_id==player_id) %>% pull(stat_type)
  } else {
    stat_type <- case_when(
      stat_type == "Predicted Rec Yds." ~ "receiving_yards",
      stat_type == "Predicted Rec TDs" ~ "receiving_tds",
      stat_type == "Predicted Rush Yds." ~ "rushing_yards",
      stat_type == "Predicted Rush TDs" ~ "rushing_tds",
      stat_type == "Predicted Rec Tgts." ~ "receiving_attempts",
      stat_type == "Predicted Rush Atts." ~ "rushing_attempts",
      stat_type == "Receiving Yards" ~ "receiving_yards",
      stat_type == "Receiving TDs" ~ "receiving_tds",
      stat_type == "Receiving Targets" ~ "receiving_attempts",
      stat_type == "Rushing Yards" ~ "rushing_yards",
      stat_type == "Rushing TDs" ~ "rushing_tds",
      stat_type == "Rushing Attempts" ~ "rushing_attempts"
    )
    player_stat <- stat %>% filter(player==player_id) %>% pull(stat_type)
  }
  position_stat <- stat %>% summarize(avg=mean(!!sym(stat_type)), sd=stats::sd(!!sym(stat_type))) %>% ungroup()
  df <- tibble(player_stat, position_stat) %>% 
    mutate(stat_type_color=case_when(
      player_stat > avg + sd*2 ~ "darkgreen",
      player_stat >= avg ~ "lightgreen",
      player_stat > avg - sd*0.75 ~ "yellow",
      TRUE ~ "red"
    ))
  
  return (df)
}

# gt function to change color
# lapply or sapply

# UI
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("NFL Player Statistics Comparison"),
  
  fluidRow(
    column(4,
      selectInput("position", "Position:", choices = c("QB", "WR", "RB", "TE"))
    ),
    column(4,
      selectInput("player1", "Player 1 Name:", choices=c())
    ),
    column(4,
      selectInput("player2", "Player 2 Name:", choices=c())
    )
  ),
  
  fluidRow(
    column(12,
      actionButton("go_button", "Go", class = "btn-primary btn-lg btn-block")
    )
  ),
  
  hr(),
  
  selectInput("range", "", choices=c("Predictions", "Last 3 weeks", "All year"), 
    selectize=FALSE),

  fluidRow(
    column(12,
      DTOutput("comparison_table")
    )
  )
)

# Server
server <- function(input, output, session) {

  observeEvent(input$position, {
    if (input$position == "QB") {
      updateSelectInput(session, "player1", "Player 1:", choices=qb_pred_names)
      updateSelectInput(session, "player2", "Player 2:", choices=qb_pred_names)
    } else if (input$position == "WR") {
      updateSelectInput(session, "player1", "Player 1:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="WR") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
      updateSelectInput(session, "player2", "Player 2:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="WR") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
    } else if (input$position == "RB") {
      updateSelectInput(session, "player1", "Player 1:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="RB") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
      updateSelectInput(session, "player2", "Player 2:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="RB") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
    } else {
      updateSelectInput(session, "player1", "Player 1:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="TE") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
      updateSelectInput(session, "player2", "Player 2:", 
                        choices=(rr_pred_data %>% 
                                   filter(position=="TE") %>% 
                                   mutate(name=paste0(display_name, " (", player, ")")) %>% 
                                   pull(name)))
    }
  })
  
  
  observeEvent(input$go_button, displayStats(input, output, session))
  observeEvent(input$range, displayStats(input, output, session))
}

displayStats <- function(input, output, session) {
  tryCatch({
    #public values in global scope
    filtered_data <- data.frame()
    qb_comp_lookup <- list()
    qb_stats <- data.frame()
    rec_rush_stats <- data.frame()
    
    if (input$position == "QB") {
      if (input$range == "Predictions") {
        player1_data <- qb_pred_data %>% filter(passer_id==(input$player1 %>% 
                                                              str_extract("[0-9]{2}\\-[0-9]{7}")))
        player2_data <- qb_pred_data %>% filter(passer_id==input$player2 %>% 
                                                  str_extract("[0-9]{2}\\-[0-9]{7}")) 
        
        filtered_data <- rbind(player1_data, player2_data) %>%
          select(.pred_rushing_yards_4, .pred_rushing_tds_4, .pred_passing_yards_4, 
                 .pred_passing_tds_4)%>%#, .pred_attempts_4) %>%
          rename(`Predicted Rush Yds.`=.pred_rushing_yards_4, 
                 `Predicted Rush TDs`=.pred_rushing_tds_4,
                 `Predicted Pass Yds.`=.pred_passing_yards_4, 
                 `Predicted Pass TDs`=.pred_passing_tds_4)%>%#,
                 #`Predicted Attempts`=.pred_attempts_4) %>%
          mutate(across(where(is.numeric), round, 2))
        qb_stats <- getQBStats(0)
      } else {
        if (input$range == "Last 3 weeks") {
          qb_stats <- getQBStats(3)
        } else {
          qb_stats <- getQBStats(0)
        }

        
        player1_data <- qb_stats %>% filter(passer_id==(input$player1 %>% 
                                                            str_extract("[0-9]{2}\\-[0-9]{7}")))
        player2_data <- qb_stats %>% filter(passer_id==(input$player2 %>% 
                                                          str_extract("[0-9]{2}\\-[0-9]{7}")))
        
        if (nrow(player1_data)==0) {
          player1_data <- tribble(~display_name, ~passer_id, ~passing_yards, ~rushing_yards,
                                  ~passing_tds, ~rushing_tds, ~attempts,
                                  players %>% filter(gsis_id==input$player1) %>% pull(display_name), 
                                  input$player1, 0, 0, 0, 0, 0)
        }
        
        if (nrow(player2_data)==0) {
          player2_data <- tribble(~display_name, ~passer_id, ~passing_yards, ~rushing_yards,
                                  ~passing_tds, ~rushing_tds, ~attempts,
                                  players %>% filter(gsis_id==input$player2) %>% pull(display_name), 
                                  input$player2, 0, 0, 0, 0, 0)
        }
        
        filtered_data <- rbind(player1_data, player2_data) %>%
          select(passing_yards, passing_tds, rushing_yards, 
                 rushing_tds, attempts) %>%
          rename(`Rushing Yards`=rushing_yards, 
                 `Rushing TDs`=rushing_tds,
                 `Passing Yards`=passing_yards, 
                 `Passing TDs`=passing_tds,
                 `Attempts`=attempts) %>%
          mutate(across(where(is.numeric), round, 2))
      }
      
      output_data <- data.frame(
        Statistic=names(filtered_data),
        Player1 = as.character(filtered_data[1,]),
        Player2 = as.character(filtered_data[2,])
      ) %>% rename(!!input$player1:=Player1, !!input$player2:=Player2) #%>%
        # mutate(
        #   player1_color=map_chr(Statistic, ~ new_stat_compare(input$player1 %>% str_extract("[0-9]{2}\\-[0-9]{7}"),
        #                                                      .x, qb_stats)$stat_type_color),
        #   player2_color=map_chr(Statistic, ~ new_stat_compare(input$player2 %>% str_extract("[0-9]{2}\\-[0-9]{7}"),
        #                                                       .x, qb_stats)$stat_type_color)
        # )
      
      output_data <- rbind(
          data.frame(Statistic="",
                     Player1id=getPlayerHeadshot(input$player1 %>% str_extract("[0-9]{2}\\-[0-9]{7}")),
                     Player2id=getPlayerHeadshot(input$player2 %>% str_extract("[0-9]{2}\\-[0-9]{7}"))#,
                     #player1_color="", player2_color=""
          ) %>% rename(!!input$player1:=Player1id, !!input$player2:=Player2id),
          output_data
      )
      
      output_data ->> tmp
      
      # Render table
      output$comparison_table <- renderDT({
        datatable(
          output_data,
          escape = FALSE,
          options = list(dom = "t", paging = FALSE, searching = FALSE),
          rownames = FALSE
        ) #%>% formatStyle(input$player1, backgroundColor="red")
      })
    } else if (input$position %in% c("WR", "TE", "RB")) {
      if (input$range == "Predictions") {
        player1_data <- rr_pred_data %>% filter(player==(input$player1 %>% 
                                                              str_extract("[0-9]{2}\\-[0-9]{7}")))
        player2_data <- rr_pred_data %>% filter(player==(input$player1 %>% 
                                                              str_extract("[0-9]{2}\\-[0-9]{7}")))
        
        filtered_data <- rbind(player1_data, player2_data) %>%
          select(.pred_receiving_yards_cur, .pred_receiving_tds_cur, .pred_receiving_attempts_cur, .pred_rushing_yards_cur, 
                 .pred_rushing_tds_cur, .pred_rushing_attempts_cur) %>%
          rename(`Predicted Rec Yds.`=.pred_receiving_yards_cur,
                 `Predicted Rec TDs`=.pred_receiving_tds_cur,
                 `Predicted Rush Yds.`=.pred_rushing_yards_cur,
                 `Predicted Rush TDs`=.pred_rushing_tds_cur,
                 `Predicted Rec Tgts.`=.pred_receiving_attempts_cur,
                 `Predicted Rush Atts.`=.pred_rushing_attempts_cur) %>%
          mutate(across(where(is.numeric), round, 2))
        rec_rush_stats <- getRecRushStats(0)
      } else {
        if (input$range == "Last 3 weeks") {
          rec_rush_stats <- getRecRushStats(3)
        } else {
          rec_rush_stats <- getRecRushStats(0)
        }
        player1_data <- rec_rush_stats %>% filter(player==(input$player1 %>% 
                                                             str_extract("[0-9]{2}\\-[0-9]{7}")))
        player2_data <- rec_rush_stats %>% filter(player==(input$player2 %>% 
                                                             str_extract("[0-9]{2}\\-[0-9]{7}")))
        
        filtered_data <- rbind(player1_data, player2_data) %>%
          select(receiving_yards, receiving_tds, receiving_attempts, rushing_yards, 
                 rushing_tds, rushing_attempts) %>%
          rename(`Receiving Yards`=receiving_yards, 
                 `Receiving TDs`=receiving_tds,
                 `Receiving Targets`=receiving_attempts, 
                 `Rushing Yards`=rushing_yards, 
                 `Rushing TDs`=rushing_tds,
                 `Rushing Attempts`=rushing_attempts) %>%
          mutate(across(where(is.numeric), round, 2))
      }
      
      output_data <- data.frame(
        Statistic=names(filtered_data),
        Player1 = as.character(filtered_data[1,]),
        Player2 = as.character(filtered_data[2,])
      ) %>% rename(!!input$player1:=Player1, !!input$player2:=Player2) %>%
        mutate(
          player1_color=map_chr(Statistic, ~ new_stat_compare(input$player1 %>% str_extract("[0-9]{2}\\-[0-9]{7}"),
                                                              .x, rec_rush_stats)$stat_type_color),
          player2_color=map_chr(Statistic, ~ new_stat_compare(input$player2 %>% str_extract("[0-9]{2}\\-[0-9]{7}"),
                                                              .x, rec_rush_stats)$stat_type_color)
        )
      
      output_data <- rbind(
        data.frame(Statistic="",
                   Player1id=getPlayerHeadshot(input$player1 %>% str_extract("[0-9]{2}\\-[0-9]{7}")),
                   Player2id=getPlayerHeadshot(input$player2 %>% str_extract("[0-9]{2}\\-[0-9]{7}")),
                   player1_color="", player2_color=""
        ) %>% rename(!!input$player1:=Player1id, !!input$player2:=Player2id),
        output_data
      )
      
      # Render table
      output$comparison_table <- renderDT({
        datatable(
          output_data,
          escape=FALSE,
          options = list(dom = "t", paging = FALSE, searching = FALSE),
          rownames = FALSE
        )
      })
    }
  }, error = function(e) {
    print(e)
  })
}

getQBStats <- function(weeks) {
  if (weeks == 3) {
    qb_real_stats <- season_data %>% filter(week %in% (cur_week-2):cur_week)
  } else {
    qb_real_stats <- season_data
  }
  
  # function for qb compare
  qb_stats <- qb_real_stats %>%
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
      qb_real_stats %>%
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
    filter(!is.na(passer_id))
  
  return(qb_stats)
}

getRecRushStats <- function(weeks) {
  if (weeks == 3) {
    rec_rush_real_stats <- season_data %>% filter(week %in% (cur_week-2):cur_week)
  } else {
    rec_rush_real_stats <- season_data
  }
  
  rec_rush_stats <- rec_rush_real_stats %>%
    dplyr::filter(!is.na(receiving_yards)) %>%
    group_by(week, receiver_player_id) %>%
    summarize(
      receiving_yards = sum(receiving_yards, na.rm=T),
      receiving_tds = sum(touchdown, na.rm=T),
      receiving_attempts = sum(pass_attempt, na.rm=T)
    ) %>%
    ungroup() %>% rename("player"="receiver_player_id") %>%
    full_join(
      rec_rush_real_stats %>%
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
  
  return(rec_rush_stats)
}

getPlayerHeadshot <- function(id) {
  url <- players %>% filter(gsis_id==id) %>% pull(headshot)
  return(
    paste0('<img src="', url, '" height="125">')
  )
}

# App
shinyApp(ui, server)

