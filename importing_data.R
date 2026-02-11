library(tidyverse)
library(readxl)
library(here)
library(janitor)

data_mgrossa <- read_excel(here("Data/BIO299 - Arctica islandica_01_english.xlsx")) |> 
  clean_names() |> 
  filter(!station == 3, !is.na(nemertean_number)) |> 
  mutate(infection_status = ifelse(nemertean_number == 0, "uninfected","infected"),
         infection_number = case_when(
           nemertean_number == 1 ~ "single",
           nemertean_number >= 2 ~ "multiple",
           nemertean_number == 0 ~ "uninfected"
         ))
