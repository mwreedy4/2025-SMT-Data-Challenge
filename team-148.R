#' Welcome to the 2024 SMT Data Challenge! Here are some functions to help you get
#' started. After you unzip the dataset, copy the name of the directory you saved 
#' it to into the 'data_directory` field below. After making sure you have the 
#' `arrow` package installed, you may call this file at the top of your work file(s)
#' by calling `source("SMT_Data_starter.R"). Then, you may apply functions and 
#' operations to the table names below as you would any other table and load them 
#' into your working environment by calling `collect()`. For an example of this 
#' process, un-comment and run the lines below the starter code. 
#'  
#' WARNING: The data subsets are large, especially `player_pos`. Reading the 
#'   entire subset at once without filtering may incur performance issues on your 
#'   machine or even crash your R session. It is recommended that you filter 
#'   data subsets wisely before calling `collect()`.

# Include the full file path to the folder that holds the data here!
setwd("~/R/SMT Data Challenge 2025/SMT-Data-Challenge-2025-Updated")

data_directory <- "SMT-Data-Challenge-2025-Updated"

throws_home <- read_csv("throws_home_FINAL.csv")

###############################################################################
################## STARTER CODE: DO NOT MODIFY ################################
###############################################################################
library(tidyverse)
library(dplyr)
library(ggplot2)
library(purrr)
library(rpart)
library(rpart.plot)
library(tidyr)
library(Rtsne)
library(cluster)


game_info <- arrow::open_csv_dataset(paste0(data_directory,"/game_info"), 
                                     partitioning = c("HomeTeam", "AwayTeam", "Season", "Day"), 
                                     hive_style = F, 
                                     unify_schemas = T, 
                                     na = c("", "NA", "NULL", NA, "\\N"))

ball_pos <- arrow::open_csv_dataset(paste0(data_directory,"/ball_pos"), 
                                    partitioning = c("HomeTeam", "AwayTeam", "Season", "Day"), 
                                    col_names = c("game_str", "play_id", "timestamp",
                                                  "ball_position_x", "ball_position_y", "ball_position_z"),
                                    hive_style = F, 
                                    unify_schemas = T, 
                                    na = c("", "NA", "NULL", NA, "\\N"))

game_events <- arrow::open_csv_dataset(paste0(data_directory,"/game_events"), 
                                       partitioning = c("HomeTeam", "AwayTeam", "Season", "Day"),  
                                       hive_style = F, 
                                       unify_schemas = T, 
                                       na = c("", "NA", "NULL", NA, "\\N"))

player_pos <- arrow::open_csv_dataset(paste0(data_directory,"/player_pos"), 
                                      partitioning = c("HomeTeam", "AwayTeam", "Season", "Day"), 
                                      col_names = c("game_str", "play_id", "timestamp",
                                                    "player_position", "field_x", "field_y"),
                                      hive_style = F, 
                                      unify_schemas = T, 
                                      na = c("", "NA", "NULL", NA, "\\N"))

rosters <- arrow::open_csv_dataset(paste0(data_directory,"/rosters.csv"), 
                                     hive_style = F, 
                                     unify_schemas = T, 
                                     na = c("", "NA", "NULL", NA, "\\N"))

###############################################################################
########################## END STARTER CODE ###################################
###############################################################################


#y2_d001_BEJ_RZQ --> DONT INCLUDE

#YJD-0273 --> y1_d058_WZR_YJD

#####EVENT CODE
#1 = Pitch
#2 = Ball Acquired
#3 = Throw (Ball-In-Play)
#4 = Hit Into Play
#5 = End of Play
#6 = Pickoff
#7 = Ball Acquired -> Unknown Position
#8 = Ball Thrown -> Unknown Position
#9 = Deflection
#10 = Deflection off Wall
#11 = Home Run
#16 = Ball Bounce



#####PLAYER POSITION
#2 = Catcher
#7 = LF
#8 = CF
#9 = RF
#10 = Batter
#11 = Runner on First
#12 = Runner on Second
#13 = Runner on Third
#255 = Event w/ no Player (ball bounce)

#Exclude 1, 3-6, 14-19

game_info <- game_info %>% 
  collect()

rosters <- rosters %>%
  collect()






game_events_demo <- game_events %>% 
  collect() %>%
  filter(HomeTeam == "QEA" & Day == "day_001")


ball_pos_demo <- ball_pos %>% 
  collect() %>%
  filter(HomeTeam == "QEA" & Day == "day_001") %>%  
  mutate(play_id = as.integer(play_id),
        timestamp = as.integer(timestamp))

player_pos_demo <- player_pos %>%
  filter(HomeTeam == "QEA" & Day == "day_001") %>%
  collect()

player_pos_demo <- player_pos_demo %>%
  pivot_wider(
    id_cols = setdiff(names(player_pos_demo), c("player_position", "field_x", "field_y")),
    names_from = player_position,
    values_from = c(field_x, field_y),
    names_glue = "position_{player_position}_{.value}"
  )

merged_data <- game_events_demo %>%
  left_join(player_pos_demo, by = c("game_str", "play_id", "timestamp")) %>%
  left_join(ball_pos_demo, by = c("game_str", "play_id", "timestamp"))

rows_to_keep <- c()
i <- 1
n <- nrow(merged_data)

while (i <= n) {
  if (isTRUE(merged_data$player_position[i] %in% c(7,8,9) && merged_data$event_code[i] == 3)) {
    temp_rows <- i
    j <- i + 1
    
    while (j <= n && isTRUE(merged_data$player_position[j] == 255)) {
      temp_rows <- c(temp_rows, j)
      j <- j + 1
    }
    
    if (j <= n && isTRUE(merged_data$player_position[j] == 2)) {
      temp_rows <- c(temp_rows, j)
      k <- j + 1
      
      while (k <= n && !isTRUE(merged_data$player_position[k] == 0)) {
        k <- k + 1
      }
      
      if (k <= n && isTRUE(merged_data$player_position[k] == 0)) {
        temp_rows <- c(temp_rows, k)
      }
      
      rows_to_keep <- c(rows_to_keep, temp_rows)
      i <- k
      next
    }
  }
  i <- i + 1
}

rows_to_keep <- sort(unique(rows_to_keep))
filtered_merged_data <- merged_data[rows_to_keep, ]



#Assume Plate is at (0,0)

#GEOMETRY TO TILT A SQUARE INTO A RHOMBUS
tilt_base <- function(center_x, center_y, width, height, angle) {
  angle_rad <- angle * pi / 180
  half_width <- width / 2
  half_height <- height / 2
  
  corners <- data.frame(
    x = c(center_x + half_width * cos(angle_rad) - half_height * sin(angle_rad),
          center_x - half_width * cos(angle_rad) - half_height * sin(angle_rad),
          center_x - half_width * cos(angle_rad) + half_height * sin(angle_rad),
          center_x + half_width * cos(angle_rad) + half_height * sin(angle_rad)),
    y = c(center_y + half_width * sin(angle_rad) + half_height * cos(angle_rad),
          center_y - half_width * sin(angle_rad) + half_height * cos(angle_rad),
          center_y - half_width * sin(angle_rad) - half_height * cos(angle_rad),
          center_y + half_width * sin(angle_rad) - half_height * cos(angle_rad))
  )
  
  return(corners)
}

#DEFINE THE BASES
first_base <- tilt_base(74, 80, #(x, y)
                        10, 10, #w, h
                        45 #Adjusts Tilt (Please don't mess with this)
)  

second_base <- tilt_base(0, 145, #(x, y)
                         10, 10, #w, h
                         45 #Adjusts Tilt (Please don't mess with this)
)  

third_base <- tilt_base(-74, 80, #(x, y)
                        10, 10, #w, h
                        45 #Adjusts Tilt (Please don't mess with this)
)  



#####Distance Formula to Find Distance From Home Plate
#####NOT Including Players Right of Second Base, UNLESS Within 20 Feet of Catcher

throws_home <- throws_home %>%
  mutate(
    dist_11_home = ifelse(
      position_11_field_x <= 0 |
        sqrt((position_11_field_x - position_2_field_x)^2 + 
               (position_11_field_y - position_2_field_y)^2) <= 20,
      sqrt((position_11_field_x)^2 + (position_11_field_y)^2),
      NA_real_
    ),
    
    dist_12_home = ifelse(
      position_12_field_x <= 0 |
        sqrt((position_12_field_x - position_2_field_x)^2 + 
               (position_12_field_y - position_2_field_y)^2) <= 20,
      sqrt((position_12_field_x)^2 + (position_12_field_y)^2),
      NA_real_
    ),
    
    dist_13_home = ifelse(
      position_13_field_x <= 0 |
        sqrt((position_13_field_x - position_2_field_x)^2 + 
               (position_13_field_y - position_2_field_y)^2) <= 20,
      sqrt((position_13_field_x)^2 + (position_13_field_y)^2),
      NA_real_
    )
  )

#####Seeing if Runners Advanced


###Field Dimensions:
#Home Plate = (0,0)
#First Base = (63.64, 63.64)
#Second Base = (0, 127.28)
#Third Base = (-63.64, 63.64)


base_coords <- list(
  runner_10 = c(0, 127.28),
  runner_11 = c(-63.64, 63.64),
  runner_12 = c(0, 127.28),
  runner_13 = c(63.64, 63.64)
)

end_of_play <- throws_home %>%
  filter(player_position == 0)

end_of_play <- end_of_play %>%
  mutate(
    runner_11_left = ifelse(
      is.na(position_11_field_x) | is.na(position_11_field_y),
      NA,
      sqrt((position_11_field_x - base_coords$runner_11[1])^2 + 
             (position_11_field_y - base_coords$runner_11[2])^2) > 45
    ),
    runner_12_left = ifelse(
      is.na(position_12_field_x) | is.na(position_12_field_y),
      NA,
      sqrt((position_12_field_x - base_coords$runner_12[1])^2 + 
             (position_12_field_y - base_coords$runner_12[2])^2) > 45
    ),
    runner_13_left = ifelse(
      is.na(position_13_field_x) | is.na(position_13_field_y),
      NA,
      sqrt((position_13_field_x - base_coords$runner_13[1])^2 + 
             (position_13_field_y - base_coords$runner_13[2])^2) > 45
    ),
    batter_near_2b = ifelse(
      is.na(position_10_field_x) | is.na(position_10_field_y),
      NA,
      sqrt((position_10_field_x - base_coords$runner_10[1])^2 +
             (position_10_field_y - base_coords$runner_10[2])^2) <= 45
    )
  )


throws_home_with_distance <- throws_home %>%
  inner_join(end_of_play)


########CALCULATE SPRINT SPEED

runner_positions <- c(10, 11, 12, 13)

get_runner_speed <- function(df, pos_id) {
  x_col <- paste0("position_", pos_id, "_field_x")
  y_col <- paste0("position_", pos_id, "_field_y")
  speed_col <- paste0("speed_", pos_id)
  
  df %>%
    arrange(game_str, play_id, timestamp) %>%
    group_by(game_str, play_id) %>%
    mutate(
      dx = .data[[x_col]] - lag(.data[[x_col]]),
      dy = .data[[y_col]] - lag(.data[[y_col]]),
      dt = timestamp - lag(timestamp),
      dist = sqrt(dx^2 + dy^2),
      !!speed_col := ifelse(!is.na(dist) & !is.na(dt) & dt > 0, (dist / dt) * 1000, NA_real_)
    ) %>%
    ungroup() %>%
    select(game_str, play_id, timestamp, !!speed_col)
}

runner_speed_data <- map(runner_positions, ~ get_runner_speed(throws_home, .x))

speed_joined <- reduce(runner_speed_data, full_join, by = c("game_str", "play_id", "timestamp"))

throws_home <- left_join(throws_home, speed_joined, by = c("game_str", "play_id", "timestamp"))


#####Distance of Catcher to Home Plate

throws_home <- throws_home %>%
  mutate(
    catcher_dist_from_home = sqrt((position_2_field_x)^2 + (position_2_field_y)^2)
  )


#####Distance of Catcher to Runners

throws_home <- throws_home %>%
  mutate(
    dist_catcher_to_batter = ifelse(
      !is.na(position_10_field_x) & !is.na(position_10_field_y) &
        !is.na(position_2_field_x) & !is.na(position_2_field_y),
      sqrt((position_10_field_x - position_2_field_x)^2 +
             (position_10_field_y - position_2_field_y)^2),
      NA_real_
    ),
    dist_catcher_to_11 = ifelse(
      !is.na(position_11_field_x) & !is.na(position_11_field_y) &
        !is.na(position_2_field_x) & !is.na(position_2_field_y),
      sqrt((position_11_field_x - position_2_field_x)^2 +
             (position_11_field_y - position_2_field_y)^2),
      NA_real_
    ),
    dist_catcher_to_12 = ifelse(
      !is.na(position_12_field_x) & !is.na(position_12_field_y) &
        !is.na(position_2_field_x) & !is.na(position_2_field_y),
      sqrt((position_12_field_x - position_2_field_x)^2 +
             (position_12_field_y - position_2_field_y)^2),
      NA_real_
    ),
    dist_catcher_to_13 = ifelse(
      !is.na(position_13_field_x) & !is.na(position_13_field_y) &
        !is.na(position_2_field_x) & !is.na(position_2_field_y),
      sqrt((position_13_field_x - position_2_field_x)^2 +
             (position_13_field_y - position_2_field_y)^2),
      NA_real_
    )
  )


#####Distance of Ball to Runners

throws_home <- throws_home %>%
  mutate(
    dist_ball_to_batter = ifelse(
      !is.na(position_10_field_x) & !is.na(position_10_field_y) &
        !is.na(ball_position_x) & !is.na(ball_position_y),
      sqrt((position_10_field_x - ball_position_x)^2 +
             (position_10_field_y - ball_position_y)^2),
      NA_real_
    ),
    dist_ball_to_11 = ifelse(
      !is.na(position_11_field_x) & !is.na(position_11_field_y) &
        !is.na(ball_position_x) & !is.na(ball_position_y),
      sqrt((position_11_field_x - ball_position_x)^2 +
             (position_11_field_y - ball_position_y)^2),
      NA_real_
    ),
    dist_ball_to_12 = ifelse(
      !is.na(position_12_field_x) & !is.na(position_12_field_y) &
        !is.na(ball_position_x) & !is.na(ball_position_y),
      sqrt((position_12_field_x - ball_position_x)^2 +
             (position_12_field_y - ball_position_y)^2),
      NA_real_
    ),
    dist_ball_to_13 = ifelse(
      !is.na(position_13_field_x) & !is.na(position_13_field_y) &
        !is.na(ball_position_x) & !is.na(ball_position_y),
      sqrt((position_13_field_x - ball_position_x)^2 +
             (position_13_field_y - ball_position_y)^2),
      NA_real_
    )
  )


#####Calculate Throw Velocity

throws_home <- throws_home %>%
  arrange(game_str, play_id, timestamp) %>%
  group_by(game_str, play_id) %>%
  mutate(
    dx = ball_position_x - lag(ball_position_x),
    dy = ball_position_y - lag(ball_position_y),
    dt = timestamp - lag(timestamp),
    dist = sqrt(dx^2 + dy^2),
    throw_speed = ifelse(!is.na(dist) & !is.na(dt) & dt > 0, (dist / dt) * 1000, NA_real_)
  ) %>%
  ungroup()

throws_home$throw_speed_mph <- throws_home$throw_speed * 0.681818

#####Distance of Fielder to Home Plate

throws_home <- throws_home %>%
  mutate(
    throw_distance_to_home = ifelse(
      event_code == 3 & player_position %in% c(7, 8, 9),
      sqrt((ball_position_x)^2 + (ball_position_y)^2),
      NA_real_
    )
  )

#####Is Runner >90 Feet To Home

throws_home <- throws_home %>%
  mutate(
    less_90_home_11 = ifelse(!is.na(dist_11_home) & dist_11_home < 90, dist_11_home, NA_real_),
    less_90_home_12 = ifelse(!is.na(dist_12_home) & dist_12_home < 90, dist_12_home, NA_real_),
    less_90_home_13 = ifelse(!is.na(dist_13_home) & dist_13_home < 90, dist_13_home, NA_real_)
  )

#####Speed of Runner >90 Feet

throws_home <- throws_home %>%
  mutate(
    less_90_speed_11 = ifelse(!is.na(dist_11_home) & dist_11_home < 45, speed_11, NA_real_),
    less_90_speed_12 = ifelse(!is.na(dist_12_home) & dist_12_home < 90, speed_12, NA_real_),
    less_90_speed_13 = ifelse(!is.na(dist_13_home) & dist_13_home < 90, speed_13, NA_real_)
  )





#####Runner Distance From Home/Setup

throws_home <- throws_home %>%
  mutate(
    dist_11_from_home = sqrt(position_11_field_x^2 + position_11_field_y^2),
    dist_12_from_home = sqrt(position_12_field_x^2 + position_12_field_y^2),
    dist_13_from_home = sqrt(position_13_field_x^2 + position_13_field_y^2)
  )


throws_home <- throws_home %>%
  group_by(game_str, play_id) %>%
  mutate(
    runner_dists = list(c(dist_catcher_to_11, dist_catcher_to_12, dist_catcher_to_13)),
    runner_from_home = list(c(dist_11_from_home, dist_12_from_home, dist_13_from_home)),
    runner_ids = list(c(11, 12, 13)),
    
    filtered_dists = map2_dbl(runner_dists, runner_from_home, ~ {
      dists <- .x
      home_dists <- .y
      dists[home_dists > 5] <- Inf  
      min(dists, na.rm = TRUE)
    }),
    
    catcher_flag = if_any(everything(), ~ player_position == 2),
    catcher_dist = if_else(player_position == 2, filtered_dists, NA_real_)
  ) %>%
  fill(catcher_dist, .direction = "downup") %>%
  mutate(
    throw_beat_runner = case_when(
      !is.na(catcher_dist) & catcher_dist > 5 & catcher_dist_from_home < 5 ~ 1,
      !is.na(catcher_dist) & (catcher_dist <= 5 | catcher_dist_from_home >= 5) ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup() %>%
  select(-catcher_flag, -catcher_dist, -runner_dists, -runner_from_home, -runner_ids, -filtered_dists)



#####Remove Throws w/ No Data
throws_home <- throws_home %>% 
  filter(game_str != "y1_d009_DYE_RZQ",
         game_str != "y1_d086_CRQ_QEA",
         game_str != "y1_d094_XAX_QEA",
         game_str != "y2_d071_DYE_YJD")

unique_plays <- throws_home %>%
  distinct(game_str, play_id)


#####Split Data (70/30 Train-Test)
set.seed(321)
train_plays <- unique_plays %>%
  sample_frac(.70)

test_plays <- anti_join(unique_plays, train_plays, by = c("game_str", "play_id"))

throws_train <- throws_home %>%
  semi_join(train_plays, by = c("game_str", "play_id"))

throws_test <- throws_home %>%
  semi_join(test_plays, by = c("game_str", "play_id"))





#####Add Throw ID/Remove NA Throws
throws_train <- throws_train %>%
  arrange(game_str, play_id, timestamp) %>%
  group_by(game_str, play_id) %>%
  mutate(
    row_id = row_number(),
    throw_start = if_else(event_code == 3, row_id, NA_integer_),
    throw_end = if_else(player_position == 0, row_id, NA_integer_)
  ) %>%
  fill(throw_start, .direction = "down") %>%
  fill(throw_end, .direction = "up") %>%
  ungroup() %>%
  filter(!is.na(throw_start), !is.na(throw_end), row_id >= throw_start, row_id <= throw_end) %>%
  group_by(game_str, play_id, throw_start) %>%
  mutate(throw_id = cur_group_id()) %>%
  ungroup()

throws_train <- throws_train %>% 
  distinct()

#####Summary Functions
safe_max <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
safe_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
safe_sum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
safe_mean <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
safe_any <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)

#####Combine Throws In One Row For PAM
throw_start_rows <- throws_train %>%
  filter(!is.na(throw_start)) %>%
  group_by(game_str, play_id, throw_id) %>%
  filter(timestamp == min(timestamp)) %>%
  slice(1) %>%
  ungroup()

throw_end_rows <- throws_train %>%
  filter(!is.na(throw_end)) %>%
  group_by(game_str, play_id, throw_id) %>%
  filter(timestamp == max(timestamp)) %>%
  slice(1) %>%
  ungroup()

#####Catcher Fielded Clean/Bobbled
catcher_fielding <- throws_train %>%
  filter(player_position == 2) %>%
  group_by(throw_id) %>%
  filter(row_id == max(row_id)) %>%
  summarise(catcher_event_code = first(event_code), .groups = "drop") %>%
  mutate(catcher_fielded_cleanly = case_when(
    catcher_event_code == 2 ~ 1,
    catcher_event_code == 9 ~ 0,
    TRUE ~ NA_real_
  ))

#####Features for Clustering
throw_features <- throws_train %>%
  group_by(throw_id) %>%
  summarise(
    game_str = first(game_str),
    play_id = first(play_id),
    throw_speed_mph = safe_max(throw_speed_mph),
    throw_distance_to_home = safe_min(throw_distance_to_home),
    speed_10 = safe_max(speed_10),
    speed_11 = safe_max(speed_11),
    speed_12 = safe_max(speed_12),
    speed_13 = safe_max(speed_13),
    less_90_speed_11 = safe_max(less_90_speed_11),
    less_90_speed_12 = safe_max(less_90_speed_12),
    less_90_speed_13 = safe_max(less_90_speed_13),
    runner_11_left = safe_any(runner_11_left),
    runner_12_left = safe_any(runner_12_left),
    runner_13_left = safe_any(runner_13_left),
    batter_near_2b = safe_any(batter_near_2b),
    throw_beat_runner = safe_max(throw_beat_runner),
    .groups = "drop"
  ) %>%
  mutate(across(c(runner_11_left, runner_12_left, 
                  runner_13_left, batter_near_2b, throw_beat_runner), as.numeric))

#####Merge Start/End Distances
distance_cols <- c("dist_11_home", 
                   "dist_12_home", "dist_13_home", "catcher_dist_from_home")

start_distances <- throw_start_rows %>%
  select(throw_id, all_of(distance_cols)) %>%
  rename_with(~ paste0(.x, "_start"), all_of(distance_cols))

end_distances <- throw_end_rows %>%
  select(throw_id, all_of(distance_cols)) %>%
  rename_with(~ paste0(.x, "_end"), all_of(distance_cols))

#####Combine All into Modeling Data
throw_modeling_data <- throw_features %>%
  left_join(start_distances, by = "throw_id") %>%
  left_join(end_distances, by = "throw_id") %>%
  left_join(catcher_fielding %>% select(throw_id, catcher_fielded_cleanly), by = "throw_id") %>%
  mutate(
    catcher_dist_from_home_change = abs(catcher_dist_from_home_end - catcher_dist_from_home_start),
    dist_11_from_home_change = abs(dist_11_home_end - dist_11_home_start),
    dist_12_from_home_change = abs(dist_12_home_end - dist_12_home_start),
    dist_13_from_home_change = abs(dist_13_home_end - dist_13_home_start)
  ) %>%
  select(-ends_with("_start"), -ends_with("_end"))

throw_modeling_for_cluster <- throw_modeling_data %>%
  select(
    throw_id, game_str, play_id,
    throw_speed_mph,
    throw_distance_to_home,
    speed_10, speed_11, 
    speed_12, speed_13,
    less_90_speed_11, 
    less_90_speed_12, less_90_speed_13, runner_11_left, 
    runner_12_left, runner_13_left, batter_near_2b,
    catcher_fielded_cleanly,
    catcher_dist_from_home_change,
    dist_11_from_home_change, 
    dist_12_from_home_change, dist_13_from_home_change,
    throw_beat_runner
  )

#############################################PAM MODEL (GOWER DISTANCE)
gower_input <- throw_modeling_for_cluster %>%
  select(-throw_id, -game_str, -play_id)

gower_input_fixed <- gower_input %>%
  mutate(
    across(
      c(catcher_fielded_cleanly, runner_11_left, 
        runner_12_left, runner_13_left, batter_near_2b, throw_beat_runner),
      as.factor
    )
  )

gower_dist <- daisy(gower_input_fixed, metric = "gower")

set.seed(321)
pam_model <- pam(gower_dist, k = 4, diss = TRUE)

throw_modeling_clustered <- throw_modeling_for_cluster %>%
  mutate(cluster = pam_model$clustering)

#####Silhouette Width Plot
k_vals <- 2:10
avg_sil <- map_dbl(k_vals, function(k) {
  pam_fit <- pam(gower_dist, k = k, diss = TRUE)
  pam_fit$silinfo$avg.width
})

plot(k_vals, avg_sil, type = "b", pch = 19,
     xlab = "Number of Clusters", ylab = "Silhouette Width",
     main = "PAM Clustering: Silhouette Width vs. Cluster #")

#####t-SNE Plot
tsne_out <- Rtsne(as.matrix(gower_dist), is_distance = TRUE, perplexity = 10, verbose = TRUE)

tsne_df <- data.frame(
  Dim1 = tsne_out$Y[, 1],
  Dim2 = tsne_out$Y[, 2],
  cluster = factor(pam_model$clustering),
  throw_id = throw_modeling_for_cluster$throw_id,
  throw_speed_mph = throw_modeling_for_cluster$throw_speed_mph,
  throw_distance_to_home = throw_modeling_for_cluster$throw_distance_to_home,
  speed_10 = throw_modeling_for_cluster$speed_10,
  speed_11 = throw_modeling_for_cluster$speed_11,
  speed_12 = throw_modeling_for_cluster$speed_12,
  speed_13 = throw_modeling_for_cluster$speed_13,
  less_90_speed_11 = throw_modeling_for_cluster$less_90_speed_11,
  less_90_speed_12 = throw_modeling_for_cluster$less_90_speed_12,
  less_90_speed_13 = throw_modeling_for_cluster$less_90_speed_13,
  runner_11_left = throw_modeling_for_cluster$runner_11_left,
  runner_12_left = throw_modeling_for_cluster$runner_12_left,
  runner_13_left = throw_modeling_for_cluster$runner_13_left,
  batter_near_2b = throw_modeling_for_cluster$batter_near_2b,
  catcher_fielded_cleanly = throw_modeling_for_cluster$catcher_fielded_cleanly,
  catcher_dist_from_home_change = throw_modeling_for_cluster$catcher_dist_from_home_change,
  dist_11_from_home_change = throw_modeling_for_cluster$dist_11_from_home_change,
  dist_12_from_home_change = throw_modeling_for_cluster$dist_12_from_home_change,
  dist_13_from_home_change = throw_modeling_for_cluster$dist_13_from_home_change,
  throw_beat_runner = throw_modeling_for_cluster$throw_beat_runner
)


tsne_merged <- tsne_df %>%
  left_join(throw_modeling_for_cluster, by = "throw_id")

medoid_ids <- throw_modeling_for_cluster$throw_id[pam_model$medoids]

tsne_df <- tsne_df %>%
  mutate(medoid = throw_id %in% medoid_ids)

ggplot(tsne_df, aes(x = Dim1, y = Dim2)) +
  geom_point(aes(color = cluster, size = ifelse(medoid, 4, 2), shape = medoid), alpha = 0.85) +
  scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 16)) +
  scale_size_identity() +
  labs(
    title = "Figure 1: Cluster Plot with Medoids Highlighted - Train Data",
    x = "t-SNE Dimension 1", y = "t-SNE Dimension 2",
    color = "Cluster", shape = "Medoid"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))




#####Correlation with t-SNE Dimensions
cor_table <- tsne_merged %>%
  select(Dim1, Dim2, where(is.numeric)) %>%
  select(-throw_id, -play_id, -runner_13_left.x) %>%
  select(!ends_with(".y")) %>%  
  select(-starts_with("inv_")) %>%  
  cor(use = "pairwise.complete.obs") %>%
  as.data.frame() %>%
  rownames_to_column("variable") %>%
  filter(variable != "Dim1", variable != "Dim2") %>%
  distinct(variable, .keep_all = TRUE)

rename_vec <- c(
  "throw_speed_mph.x" = "Throw Speed",
  "speed_10.x" = "Max Speed of Batter",
  "speed_11.x" = "Max Speed of Runner From First",
  "speed_12.x" = "Max Speed of Runner From Second",
  "speed_13.x" = "Max Speed of Runner From Third",
  "runner_11_left.x" = "Runner on First Tried Advancing",
  "runner_12_left.x" = "Runner on Second Tried Advancing",
  "runner_13_left.x" = "Runner on Third Tried Advancing",
  "batter_near_2b.x" = "Batter Attempted Towards Second",
  "dist_11_from_home_change.x" = "Distance Change From Runner on First",
  "dist_12_from_home_change.x" = "Distance Change From Runner on Second",
  "dist_13_from_home_change.x" = "Distance Change From Runner on Third",
  "catcher_fielded_cleanly.x" = "Catcher Fielded Throw Cleanly",
  "catcher_dist_from_home_change.x" = "Catcher Distance From Home Change",
  "throw_distance_to_home.x" = "Throw Distance",
  "less_90_speed_11.x" = "Max Speed of Runner From First (Past 3rd Base)",
  "less_90_speed_12.x" = "Max Speed of Runner From Second (Past 3rd Base)",
  "less_90_speed_13.x" = "Max Speed of Runner From Third (Last 45 Feet)",
  "throw_beat_runner.x" = "Throw Beat Runner"
)

cor_table <- cor_table %>%
  mutate(variable = recode(variable, !!!rename_vec))


ggplot(cor_table, aes(x = reorder(variable, Dim2), y = Dim2, fill = Dim2)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Correlation with t-SNE Dimension 2",
    x = "Variable",
    y = "Correlation"
  ) +
  scale_fill_gradient2(
    low = "green",
    mid = "black",
    high = "red",
    midpoint = 0
  ) +
  theme_bw() +
  theme(legend.position = "right")


#####Cluster Profile Plot
variable_renames <- c(
  "throw_speed_mph.x" = "Throw Speed",
  "speed_10.x" = "Max Speed of Batter",
  "speed_11.x" = "Max Speed of Runner From First",
  "speed_12.x" = "Max Speed of Runner From Second",
  "speed_13.x" = "Max Speed of Runner From Third",
  "runner_11_left.x" = "Runner on First Tried Advancing",
  "runner_12_left.x" = "Runner on Second Tried Advancing",
  "runner_13_left.x" = "Runner on Third Tried Advancing",
  "batter_near_2b.x" = "Batter Attempted Towards Second",
  "dist_11_from_home_change.x" = "Distance Change From Runner on First",
  "dist_12_from_home_change.x" = "Distance Change From Runner on Second",
  "dist_13_from_home_change.x" = "Distance Change From Runner on Third",
  "catcher_fielded_cleanly.x" = "Catcher Fielded Throw Cleanly",
  "catcher_dist_from_home_change.x" = "Catcher Distance From Home Change",
  "throw_distance_to_home.x" = "Throw Distance",
  "less_90_speed_11.x" = "Max Speed of Runner From First (Past 3rd Base)",
  "less_90_speed_12.x" = "Max Speed of Runner From Second (Past 3rd Base)",
  "less_90_speed_13.x" = "Max Speed of Runner From Third (Last 45 Feet)",
  "throw_beat_runner.x" = "Throw Beat Runner"
)

cleaned_tsne <- tsne_merged %>%
  select(!ends_with(".y")) %>%  
  select(-starts_with("inv_")) %>% 
  select(-any_of(c("play_id", "throw_id", "Dim1", "Dim2")))

cluster_profiles <- cleaned_tsne %>%
  group_by(cluster) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE)) %>%
  ungroup()

cluster_profiles_long <- cluster_profiles %>%
  pivot_longer(cols = -cluster, names_to = "variable", values_to = "mean_value") %>%
  mutate(
    variable = recode(variable, !!!variable_renames),
    cluster = factor(cluster),
    mean_value = abs(mean_value)
  )

ggplot(cluster_profiles_long, aes(x = cluster, y = mean_value, fill = cluster)) +
  geom_col() +
  facet_wrap(~ variable, scales = "free_y") +
  labs(
    title = "Cluster Profiles: Mean Feature Values by Cluster",
    x = "Cluster",
    y = NULL
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 8, face = "bold"),
    legend.position = "none"
  )



#####SETUP DECISION TREES

variable_renames <- c(
  "throw_speed_mph" = "Throw Speed",
  "speed_10" = "Max Speed of Batter",
  "speed_11" = "Max Speed of Runner From First",
  "speed_12" = "Max Speed of Runner From Second",
  "speed_13" = "Max Speed of Runner From Third",
  "runner_11_left" = "Runner on First Tried Advancing",
  "runner_12_left" = "Runner on Second Tried Advancing",
  "runner_13_left" = "Runner on Third Tried Advancing",
  "batter_near_2b" = "Batter Attempted Towards Second",
  "dist_11_from_home_change" = "Distance Change From Runner on First",
  "dist_12_from_home_change" = "Distance Change From Runner on Second",
  "dist_13_from_home_change" = "Distance Change From Runner on Third",
  "catcher_fielded_cleanly" = "Catcher Fielded Throw Cleanly",
  "catcher_dist_from_home_change" = "Catcher Distance From Home Change",
  "throw_distance_to_home" = "Throw Distance",
  "less_90_speed_11" = "Runner From First Speed (Past 3rd)",
  "less_90_speed_12" = "Runner From Second Speed (Past 3rd)",
  "less_90_speed_13" = "Runner From Third Speed (Last 45ft)",
  "throw_beat_runner" = "Throw Beat Runner"
)

throw_modeling_clustered <- throw_modeling_clustered %>%
  mutate(
    base_state = case_when(
      !is.na(speed_11) & is.na(speed_12) & is.na(speed_13) ~ "1B",
      is.na(speed_11) & !is.na(speed_12) & is.na(speed_13) ~ "2B",
      is.na(speed_11) & is.na(speed_12) & !is.na(speed_13) ~ "3B",
      !is.na(speed_11) & !is.na(speed_12) & is.na(speed_13) ~ "1B_2B",
      !is.na(speed_11) & is.na(speed_12) & !is.na(speed_13) ~ "1B_3B",
      is.na(speed_11) & !is.na(speed_12) & !is.na(speed_13) ~ "2B_3B",
      !is.na(speed_11) & !is.na(speed_12) & !is.na(speed_13) ~ "Loaded",
      is.na(speed_11) & is.na(speed_12) & is.na(speed_13) ~ "Empty",
      TRUE ~ "Unknown"
    ),
    cluster = as.factor(cluster)
  )

feature_cols <- c(
  "throw_speed_mph", "throw_distance_to_home",
  "speed_10", "speed_11", "speed_12", "speed_13",
  "less_90_speed_11", "less_90_speed_12", "less_90_speed_13",
  "runner_11_left", "runner_12_left", "runner_13_left",
  "batter_near_2b", "catcher_fielded_cleanly",
  "catcher_dist_from_home_change",
  "dist_11_from_home_change", "dist_12_from_home_change", "dist_13_from_home_change",
  "throw_beat_runner"
)

data_3b <- throw_modeling_clustered %>%
  filter(base_state %in% c("1B_3B", "3B"))

data_2b <- throw_modeling_clustered %>%
  filter(base_state %in% c("1B_2B", "2B"))

data_both <- throw_modeling_clustered %>%
  filter(base_state %in% c("2B_3B", "Loaded"))

tree_formula <- as.formula(paste("cluster ~", paste(feature_cols, collapse = " + ")))

plot_tree_with_labels <- function(tree, title) {
  tree$frame$var <- ifelse(
    tree$frame$var %in% names(variable_renames),
    variable_renames[tree$frame$var],
    tree$frame$var
  )
  
  rpart.plot(tree, type = 2, extra = 100, fallen.leaves = TRUE, main = title)
}

decision_tree_3b <- rpart(
  formula = tree_formula,
  data = data_3b,
  method = "class",
  control = rpart.control(cp = 0.01, minsplit = 3, maxdepth = 3)
)
plot_tree_with_labels(decision_tree_3b, "Decision Tree Predicting Cluster (3B Tree)")

decision_tree_2b <- rpart(
  formula = tree_formula,
  data = data_2b,
  method = "class",
  control = rpart.control(cp = 0.01, minsplit = 3, maxdepth = 3)
)
plot_tree_with_labels(decision_tree_2b, "Decision Tree Predicting Cluster (2B Tree)")

decision_tree_both <- rpart(
  formula = tree_formula,
  data = data_both,
  method = "class",
  control = rpart.control(cp = 0.01, minsplit = 3, maxdepth = 3)
)
plot_tree_with_labels(decision_tree_both, "Decision Tree Predicting Cluster (Both Occupied)")


############



#####DO EXACT SAME THING WITH TEST DATA
throws_test <- throws_test %>%
  arrange(game_str, play_id, timestamp) %>%
  group_by(game_str, play_id) %>%
  mutate(
    row_id = row_number(),
    throw_start = if_else(event_code == 3, row_id, NA_integer_),
    throw_end = if_else(player_position == 0, row_id, NA_integer_)
  ) %>%
  fill(throw_start, .direction = "down") %>%
  fill(throw_end, .direction = "up") %>%
  ungroup() %>%
  filter(!is.na(throw_start), !is.na(throw_end), row_id >= throw_start, row_id <= throw_end) %>%
  group_by(game_str, play_id, throw_start) %>%
  mutate(throw_id = cur_group_id()) %>%
  ungroup()

throws_test <- throws_test %>% 
  distinct()

safe_max <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
safe_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
safe_sum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
safe_mean <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
safe_any <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)

throw_start_rows <- throws_test %>%
  filter(!is.na(throw_start)) %>%
  group_by(game_str, play_id, throw_id) %>%
  filter(timestamp == min(timestamp)) %>%
  slice(1) %>%
  ungroup()

throw_end_rows <- throws_test %>%
  filter(!is.na(throw_end)) %>%
  group_by(game_str, play_id, throw_id) %>%
  filter(timestamp == max(timestamp)) %>%
  slice(1) %>%
  ungroup()

catcher_fielding <- throws_test %>%
  filter(player_position == 2) %>%
  group_by(throw_id) %>%
  filter(row_id == max(row_id)) %>%
  summarise(catcher_event_code = first(event_code), .groups = "drop") %>%
  mutate(catcher_fielded_cleanly = case_when(
    catcher_event_code == 2 ~ 1,
    catcher_event_code == 9 ~ 0,
    TRUE ~ NA_real_
  ))

throw_features <- throws_test %>%
  group_by(throw_id) %>%
  summarise(
    game_str = first(game_str),
    play_id = first(play_id),
    throw_speed_mph = safe_max(throw_speed_mph),
    throw_distance_to_home = safe_min(throw_distance_to_home),
    speed_10 = safe_max(speed_10),
    speed_11 = safe_max(speed_11),
    speed_12 = safe_max(speed_12),
    speed_13 = safe_max(speed_13),
    less_90_speed_11 = safe_max(less_90_speed_11),
    less_90_speed_12 = safe_max(less_90_speed_12),
    less_90_speed_13 = safe_max(less_90_speed_13),
    runner_11_left = safe_any(runner_11_left),
    runner_12_left = safe_any(runner_12_left),
    runner_13_left = safe_any(runner_13_left),
    batter_near_2b = safe_any(batter_near_2b),
    throw_beat_runner = safe_max(throw_beat_runner),
    .groups = "drop"
  ) %>%
  mutate(across(c(runner_11_left, runner_12_left, 
                  runner_13_left, batter_near_2b, throw_beat_runner), as.numeric))

distance_cols <- c("dist_11_home", 
                   "dist_12_home", "dist_13_home", "catcher_dist_from_home")

start_distances <- throw_start_rows %>%
  select(throw_id, all_of(distance_cols)) %>%
  rename_with(~ paste0(.x, "_start"), all_of(distance_cols))

end_distances <- throw_end_rows %>%
  select(throw_id, all_of(distance_cols)) %>%
  rename_with(~ paste0(.x, "_end"), all_of(distance_cols))

throw_modeling_data <- throw_features %>%
  left_join(start_distances, by = "throw_id") %>%
  left_join(end_distances, by = "throw_id") %>%
  left_join(catcher_fielding %>% select(throw_id, catcher_fielded_cleanly), by = "throw_id") %>%
  mutate(
    catcher_dist_from_home_change = abs(catcher_dist_from_home_end - catcher_dist_from_home_start),
    dist_11_from_home_change = abs(dist_11_home_end - dist_11_home_start),
    dist_12_from_home_change = abs(dist_12_home_end - dist_12_home_start),
    dist_13_from_home_change = abs(dist_13_home_end - dist_13_home_start)
  ) %>%
  select(-ends_with("_start"), -ends_with("_end"))

throw_modeling_for_cluster <- throw_modeling_data %>%
  select(
    throw_id, game_str, play_id,
    throw_speed_mph,
    throw_distance_to_home,
    speed_10, speed_11, 
    speed_12, speed_13,
    less_90_speed_11, 
    less_90_speed_12, less_90_speed_13, runner_11_left, 
    runner_12_left, runner_13_left, batter_near_2b,
    catcher_fielded_cleanly,
    catcher_dist_from_home_change,
    dist_11_from_home_change, 
    dist_12_from_home_change, dist_13_from_home_change,
    throw_beat_runner
  )

gower_input <- throw_modeling_for_cluster %>%
  select(-throw_id, -game_str, -play_id)

gower_input_fixed <- gower_input %>%
  mutate(
    across(
      c(catcher_fielded_cleanly, runner_11_left, 
        runner_12_left, runner_13_left, batter_near_2b, throw_beat_runner),
      as.factor
    )
  )

gower_dist <- daisy(gower_input_fixed, metric = "gower")

set.seed(321)
pam_model <- pam(gower_dist, k = 4, diss = TRUE)

throw_modeling_clustered <- throw_modeling_for_cluster %>%
  mutate(cluster = pam_model$clustering)


#####TDS SCORES

throw_modeling_clustered <- throw_modeling_clustered %>%
  mutate(
    base_state = case_when(
      !is.na(speed_11) & is.na(speed_12) & is.na(speed_13) ~ "1B",
      is.na(speed_11) & !is.na(speed_12) & is.na(speed_13) ~ "2B",
      is.na(speed_11) & is.na(speed_12) & !is.na(speed_13) ~ "3B",
      !is.na(speed_11) & !is.na(speed_12) & is.na(speed_13) ~ "1B_2B",
      !is.na(speed_11) & is.na(speed_12) & !is.na(speed_13) ~ "1B_3B",
      is.na(speed_11) & !is.na(speed_12) & !is.na(speed_13) ~ "2B_3B",
      !is.na(speed_11) & !is.na(speed_12) & !is.na(speed_13) ~ "Loaded",
      is.na(speed_11) & is.na(speed_12) & is.na(speed_13) ~ "Empty",
      TRUE ~ "Unknown"
    ),
    cluster = as.factor(cluster)
  )

test_3b <- throw_modeling_clustered %>%
  filter(base_state %in% c("1B_3B", "3B"))

test_3b <- test_3b %>%
  mutate(predicted_cluster = case_when(
    throw_beat_runner == 0 ~ 1,
    throw_beat_runner == 1 & throw_distance_to_home >= 223 ~ 3,
    throw_beat_runner == 1 & throw_distance_to_home < 223 ~ 4,
    TRUE ~ NA
  ))


test_2b <- throw_modeling_clustered %>%
  filter(base_state %in% c("1B_2B", "2B"))

test_2b <- test_2b %>%
  mutate(predicted_cluster = case_when(
    batter_near_2b == 1 ~ 1,
    batter_near_2b == 0 & throw_beat_runner == 0 ~ 2,
    batter_near_2b == 0 & throw_beat_runner == 1 & speed_12 >= 7.6 ~ 3,
    batter_near_2b == 0 & throw_beat_runner == 1 & speed_12 < 7.6 ~ 4,
    TRUE ~ NA
  ))


test_both <- throw_modeling_clustered %>%
  filter(base_state %in% c("2B_3B", "Loaded"))

test_both <- test_both %>%
  mutate(predicted_cluster = case_when(
    speed_13 >= 13 & throw_beat_runner == 1 ~ 3, #cluster 4
    speed_13 >= 13 & throw_beat_runner == 0 ~ 2, #cluster 1
    speed_13 < 13 & speed_12 < 20 ~ 4, #cluster 2
    speed_13 < 13 & speed_12 >= 20 & batter_near_2b == 0 ~ 2, #cluster 1
    speed_13 < 13 & speed_12 >= 20 & batter_near_2b == 1 ~ 1, #cluster 3 
    TRUE ~ NA
  ))

combined_data <- bind_rows(test_2b, test_3b, test_both)

four_throw <- combined_data %>%
  filter(predicted_cluster == 4)

three_throw <- combined_data %>%
  filter(predicted_cluster == 3)

two_throw <- combined_data %>%
  filter(predicted_cluster == 2)

one_throw <- combined_data %>%
  filter(predicted_cluster == 1)

test_3b <- test_3b %>% 
  mutate(group = "3B Lead Runner")
test_2b <- test_2b %>% 
  mutate(group = "2B Lead Runner")
test_both <- test_both %>% 
  mutate(group = "2B+3B Both Occupied")




#####Chart Throws By Decisions/Group
all_grouped_throws <- combined_data %>%
  mutate(
    decision_label = case_when(
      predicted_cluster == 1 ~ "Bad Decision",
      predicted_cluster == 2 ~ "Fine Decision",
      predicted_cluster == 3 ~ "Good Decision",
      predicted_cluster == 4 ~ "Great Decision",
      TRUE ~ NA_character_
    )
  )

all_grouped_throws$decision_label <- factor(
  all_grouped_throws$decision_label,
  levels = c("Bad Decision", "Fine Decision", "Good Decision", "Great Decision")
)

ggplot(all_grouped_throws, aes(x = decision_label, fill = decision_label)) +
  geom_bar() +
  facet_wrap(~ group, scales = "free_y") +
  scale_fill_manual(
    name = "Decision Quality",
    values = c("Bad Decision" = "#D73027", 
               "Fine Decision" = "#FC8D59", 
               "Good Decision" = "#91BFDB", 
               "Great Decision" = "#4575B4")
  ) +
  labs(
    title = NULL,
    x = NULL,  
    y = "Number of Throws"
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_blank()    
  )
