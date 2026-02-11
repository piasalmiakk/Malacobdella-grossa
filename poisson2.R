library(tidyverse)
library(purrr)
library(here)

source(here("importing_data.R"))

set.seed(42) #setting seed for reproducability

# -- Simulating randomly assigning total number of nemerteans to total number of potential hosts -- #

total_nemerteans <- sum(data_mgrossa$nemertean_number) 
potential_hosts <- paste0("host", seq_len(nrow(data_mgrossa)))

sim_infections <- function(){
  # randomly assigning nemerteans to total amount of hosts
  sampled_hosts <- sample(x = potential_hosts,
                          size = total_nemerteans,
                          replace = TRUE)
  # fixing tables
  poisson_sample <- tibble(
    hosts = potential_hosts,
    nemertean_number = tabulate(match(sampled_hosts, potential_hosts),
                                nbins = length(potential_hosts))) |> 
    mutate(infection_number = case_when(
      nemertean_number == 1 ~ "single",
      nemertean_number >= 2 ~ "multiple",
      nemertean_number == 0 ~ "uninfected"))
  
  tbl_summary <- poisson_sample |> 
    group_by(infection_number) |> 
    summarise(n = n(),
              .groups = "drop")
}

# -- Repeating simulation 1000 times -- #

# number of repetitions
nrep <- 1000

# repeating simulations
sim_repeat <- replicate(nrep, sim_infections(), simplify = FALSE) |> 
  list_rbind() |> 
  group_by(infection_number) |> 
  summarise(n = mean(n),
            .groups = "drop") |> 
  mutate(type = "pred")

# -- Combining datasets and creating figure -- #

# cleaning observed dataset
data_obs <- data_mgrossa  |> 
  count(infection_number) |> 
  mutate(type = "obs")

# combinding observed and predicted datasets
data_sim_obs <- bind_rows(data_obs, sim_repeat) |> 
  mutate(infection_number = factor(infection_number, levels = c("uninfected","single","multiple")))

# creating barplot
plot_sim_obs <- data_sim_obs |> 
  ggplot(aes(
    x = infection_number,
    y = n,
    fill = type
  )) +
  facet_wrap(~type, # facetting by observed and predicted
             labeller = as_labeller(c(
               obs = "Observed infections",
               pred = "Predicted infectons"
             ))) +
  geom_col() +
  geom_text(aes( # adding n text on top of bars
    label = (round(n,0)), vjust = -0.3
  ),
  size = 3) +
  theme_bw() +
  scale_fill_manual(values = c(
    obs = "darkgrey",
    pred = "black"
  )) +
  labs(x = "Infection status") +
  guides(fill = "none") +
  scale_y_continuous(breaks = seq(0,100,20))

plot_sim_obs 

