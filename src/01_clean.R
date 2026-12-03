#=======================================
# Program: 01_clean.R
# Author: Jameson Roth
# Date: 2026-11-24
# Purpose: Calculate daily returns from stocks and etfs, filter to only stocks with continuous data for 2010-2017
#=======================================

library(tidyverse)
library(rprojroot)

setwd(find_root(is_git_root))

stock_data <- read_csv("data/all_stocks.csv")
etf_data <- read_csv("data/all_etfs.csv")

all <- rbind(stock_data, etf_data) |> filter(format(Date, '%Y') >= 2010)

ret_data <- all |> group_by(name) |> arrange(Date) |> 
		mutate(ret = Close / lag(Close)-1) |>
		mutate(log_ret = log(ret)) |>
		mutate(group_min = first(Date),
			   group_last = last(Date)) |>
		ungroup() |>
		filter(format(group_min, '%Y') == 2010, format(group_last, '%Y') == 2017)

write_csv("data/all_returns.csv")
