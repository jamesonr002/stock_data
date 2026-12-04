#=======================================
# Program: 01_clean.R
# Author: Jameson Roth
# Date: 2026-11-24
# Purpose: Calculate daily returns from stocks and etfs, filter to only stocks with
## continuous data for 2010-2017
#=======================================

library(tidyverse)
library(rprojroot)

setwd(find_root(is_git_root))

stock_data <- read_csv("data/all_stocks.csv")
etf_data <- read_csv("data/all_etfs.csv")

all <- rbind(stock_data, etf_data) |> filter(format(Date, '%Y') >= 1999)

ret_data <- all |> group_by(name) |> arrange(Date) |> 
		mutate(ret = Close / lag(Close)-1,
			   mn_yr = format(Date, "%Y%m"),
			   group_min = first(Date),
			   group_last = last(Date)) |>
		filter(format(group_min, '%Y') == 1999, format(group_last, '%Y') == 2017)|>
		ungroup() |>
		mutate(log_ret = log(ret+1)) |>
		select(name, Date, mn_yr, ret, log_ret, last_close, first_close) |>
		group_by(name) |>
		mutate(daily_sd = sd(ret, na.rm = TRUE), ann_vol = daily_sd*sqrt(252)) |>
		ungroup() |>
		select(-daily_sd)

write_csv(ret_data, "data/all_returns.csv")
