library(tidyverse)

source('aoc_functions.R')

download_advent(2025, 1)

starting_number <- 50

output <- input %>%
  as_tibble() %>%
  mutate(direction = str_sub(value, 1, 1),
         amount = as.numeric(str_sub(value, 2)),
         actual_amount = amount %% 100,
         impact = case_when(direction == 'R' ~ amount,
                            direction == 'L' ~ -amount)) %>% 
  bind_rows(tibble(impact = 50), .) %>% 
  mutate(position = cumsum(impact)) %>%
  relocate(.after = last_col(), impact) %>%
  mutate(actual_postion = position %% 100)


output %>% 
  filter(actual_postion == 0)



# Part 2 ------------------------------------------------------------------

output_2 <- output %>% 
  mutate(right_click = ifelse(direction == 'R' &
                                amount >= actual_postion,
                              ifelse(actual_postion <= actual_amount, 1, 0) + 
                                floor(amount/100),
                              0),
         left_click = ifelse(direction == 'L' &
                                lag(actual_postion) <= amount,
                              ifelse(lag(actual_postion) <= actual_amount, 1, 0) + 
                               floor(amount/100),
                              0),
         click = right_click + left_click - ifelse(lag(actual_postion) == 0,
                                                   1,
                                                   0),
         floor(amount/100)) 

sum(output_2$click, na.rm = T)
