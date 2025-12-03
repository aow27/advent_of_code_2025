library(tidyverse)

source('aoc_functions.R')

download_advent(2025, 2)

basic_input <- '11-22,95-115,998-1012,1188511880-1188511890,222220-222224,
1698522-1698528,446443-446449,38593856-38593862,565653-565659,
824824821-824824827,2121212118-2121212124'

input

analysis <- input %>% 
  str_split(',') %>% unlist() %>% 
  tibble(id = .) %>% 
  mutate(split = str_split(id, '-'),
         range = map(split, 
                     ~ seq(.x[1], .x[2]) %>% as.character())) %>% 
  unnest_longer(range) %>% 
  mutate(length = str_count(range),
         # str_sub(range, 1, length/2),
         # str_sub(range, (length/2) + 1, length),
         equal_id = str_sub(range, 1, length/2) == 
           str_sub(range, (length/2) + 1, length)) 

analysis %>% 
  filter(equal_id) %>% 
  summarise(sum(range %>% as.numeric()))
  

# Part 2 ------------------------------------------------------------------

analysis_2 <- analysis %>% 
  
  mutate(mult_repeat = str_detect(range, regex('^(([1-9][0-9]*){1,})\\1+$'))) 



analysis_2 %>% 
  filter(mult_repeat) %>% 
  summarise(sum(range %>% as.numeric()))
  
  
  
  
