library(tidyverse)

source("importing_data.R")

# -- Poisson distribution analysis -- #
lambda <- mean(data_mgrossa$infection_status == "infected")
#eandomly assign totr amount of parasutis to total host amoubt
#sample host ids n times (n = parasite number)
#do this many times and then make a plot
p_uninfected <- dpois(0,lambda)
p_single_infected <- dpois(1,lambda)
p_multi_infected <- 1 - p_uninfected - p_single_infected

tbl_poisson <- tibble(
  infection_number = c("uninfected", "single", "multiple"),
  probability = c(p_uninfected, p_single_infected, p_multi_infected),
  type = "poisson"
)

tbl_poisson

# -- Joining observed and predicted datasets -- #
data_obs <- data_mgrossa  |> 
  count(infection_number) |> 
  mutate(probability = n/sum(n),
         type = "obs")

data_obs_poisson <- bind_rows(data_obs, tbl_poisson) |> 
  mutate(infection_number = factor(infection_number, levels = c("uninfected","single","multiple")),
         type = factor(type, levels = c("poisson","obs")),
         n = if_else(
           type == "poisson",
           probability * sum(n[type == "obs"]),
           as.numeric(n)
         ))

# -- Observed vs predicted figure -- #

plot_prob <- ggplot(data_obs_poisson, aes(
  x = infection_number,
  y = probability,
  fill = type
)) +
  facet_wrap(~type,
             labeller = as_labeller(c(
               obs = "Observed probability",
               poisson = "Expected probability"
             ))) +
  geom_col() +
  geom_text(aes(
    label = (round(n,0)), vjust = -0.3
  ),
  size = 3) +
  theme_bw() +
  scale_fill_manual(values = c(
    obs = "darkgrey",
    poisson = "black"
  )) +
  labs(x = "Infection status") +
  guides(fill = "none") +
  scale_y_continuous(breaks = seq(0,0.8,0.1))

plot_prob 

