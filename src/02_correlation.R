# ==============================================
# Program: 02_correlation.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: find correlations between certain stocks
# ==============================================

library(tidyverse)
library(ggplot2)
library(rprojroot)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns_coll.csv") |>
		select(month, year, name, ln_ret, ln_mkt_m, cat)

tech_data <- data |> filter(cat == "tech")
health_data <- data |> filter(cat == "health")
energy_data <- data |> filter(cat == "energy")

# wide_data <- tech_data |> pivot_wider(names_from = name, values_from = c("ln_ret"))
tech_plot <- ggplot(tech_data, aes(x = ln_ret, y = ln_mkt_m)) + geom_point() + theme_minimal() +
		facet_wrap(vars(name), scales="free_x")
health_plot <- ggplot(health_data, aes(x = ln_ret, y = ln_mkt_m)) + geom_point() + theme_minimal() +
		facet_wrap(vars(name), scales="free_x")
energy_plot <- ggplot(energy_data, aes(x = ln_ret, y = ln_mkt_m)) + geom_point() + theme_minimal() +
		facet_wrap(vars(name), scales="free_x")

ggsave("tech_plot.png", tech_plot)
ggsave("health_plot.png", health_plot)
ggsave("energy_plot.png", energy_plot)

# find beta for each sector portfolio (imagine holding all the top stocks in a sector - how
## volatile would your returns be compared to the market?


