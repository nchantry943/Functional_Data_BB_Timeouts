library(ncaahoopR)
library(tidyverse)
library(stringr)


pbp <- get_pbp_game(ids)

pbp <- pbp |>
  select(game_id, home, secs_remaining, description, win_prob, naive_win_prob)

pbp <- pbp |>
  mutate(secs_elapsed = 2400 - secs_remaining) |>
  mutate(BYU_Timeout = ifelse(str_detect(description, 'BYU'), 1, 0)) |>
  mutate(Media_Timeout = ifelse(str_detect(description, 'Official'), 1, 0)) |>
  mutate(Opp_Timeout = ifelse((BYU_Timeout == 0 & Media_Timeout == 0), 1, 0)) |>
  mutate(naive_win_prob = ifelse((home != 'BYU'), 1 - naive_win_prob, naive_win_prob)) |>
  mutate(IsHome = (home == 'BYU')) |>
  select(-description, -secs_remaining)

pbp <- pbp |>
  select(-description, -secs_remaining)
  

ggplot(data = pbp, mapping = aes(x = secs_elapsed, y = naive_win_prob, group = game_id, color = IsHome)) + 
  geom_line()


