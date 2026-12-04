# =========================================
# Program: 03_distributions.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: Model daily return distributions
# =========================================

library(tidyverse)
library(rprojroot)
library(ggplot2)
library(lattice)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns.csv") |> mutate(Date = as.Date(Date, format="%Y-%m-%d"))

# first let's look only at SPY:
spy <- data |> filter(name == "spy")
# show(histogram(spy$ret))
# show(histogram(spy$log_ret))

# this looks normal
# let's check a stock, NVDA
nvda <- data |> filter(name =="nvda")
# show(histogram(nvda$ret))
# show(histogram(nvda$log_ret))

# looks normal as well
# now lets split the data into year-long chunks
data_by_year <- data |> mutate(year = format(Date, '%Y'), month = format(Date, '%m'))
# calculate the standard deviation and annualized volatility if we only had each year's data
data_by_year <- data_by_year |> group_by(name, year) |>
		arrange(year) |>
		summarize(daily_sd = sd(ret, na.rm = TRUE),
				 obs = sum(!is.na(ret)),
			   ann_vol_yr = daily_sd*sqrt(252),
			   weekly_vol_yr = daily_sd*sqrt(5),
			   ann_ret = prod(ret+1, na.rm=TRUE)-1) |>
		ungroup() |>
		filter(obs >= 200)
