# loading library
library(tidyverse)
library(readxl)
library(here)

data_path <- here("data", "ricepest_survey_6667ed.xlsx")

survey6667 <- read_excel(path = data_path)

unkeep_var <- c("survey_date", "rice_ecosystem", "rice_stage", "rice_variety", "weed_infestration_pc",
"dominant_weed_type", "dominant_weed_species")

survey6667_keep <- survey6667 %>% dplyr::select(-all_of(unkeep_var))

# convert columns from rat_damage to orange_leaf_%
survey6667_keep_ed <- survey6667_keep %>% mutate(across(rat_damage_pc:orange_leaf_pc, as.numeric))

# ok i will work only with leaf_blast_pc
blast_epi <- survey6667_keep_ed %>% dplyr::select(province, lat, lon, leaf_blast_pc)

# change to leaf_blast_pc to to 0 or 1 if leaf_blast_pc is 0, 0 then
# less than 10 is 1, less than 30 is 2, less than 50 is 3, more than 50 is 4
blast_epi <- blast_epi %>% 
  mutate(leaf_blast_idx = cut(leaf_blast_pc, 
                                   breaks = c(-Inf, 0, 10, 30, 50, Inf), 
                                   labels = c("0", "1-10", "11-30", "31-50", ">50"), 
                                   right = TRUE, include.lowest = TRUE))


