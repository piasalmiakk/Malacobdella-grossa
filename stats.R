library(tidyverse)

source(here("importing_data.R"))

tbl_total_infection <- data_mgrossa |> 
  group_by(infection_status, infection_number) |> 
  summarise(
    n = n(),
    .groups = "drop"
  )

tbl_station_infection <- data_mgrossa |> 
  group_by(station, infection_status, infection_number) |> 
  summarise(
    n = n(),
    .groups = "drop"
  )
tbl_total_infection
tbl_station
