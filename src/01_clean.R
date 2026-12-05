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

stock_data <- read_csv("data/all_stocks.csv") |> mutate(etf = FALSE)
etf_data <- read_csv("data/all_etfs.csv") |> mutate(etf = TRUE)

tech <- c("aapl","nvda","msft","amd","mu","intc","googl")
health <- c("jnj","mrk","lly","bmy","abbv","pfe","san")
energy <- c("xom","cvx","bp","slb", "cop", "mpc")

all <- rbind(stock_data, etf_data) |> filter(format(Date, '%Y') >= 1999) |>
		mutate(year = format(Date, '%Y'),
			   month = format(Date, '%m'),
		cat = case_when(
						name %in% tech ~ "tech",
						name %in% health ~ "health",
						name %in% energy ~ "energy",
						TRUE ~ "other"
						))
ff_data_m <- read_csv("data/F-F_Research_Data_Factors.csv", skip=3) |>
		rename("mn_yr"="...1", "mrp_m" = "Mkt-RF", "rf_m"="RF") |>
		arrange(mn_yr) |>
		mutate(mkt_m = (mrp_m + rf_m)/100,
			   ln_mkt_m = log(mkt_m+1),
			   rf_m = rf_m/100,
			   mrp_m = mrp_m/100,
			   mrp_e = map_dbl(seq_along(mrp_m), function(i)
							   mean(mrp_m[seq_len(i-1)])),
			   er_mkt = rf_m+mrp_e,
			   month = substr(mn_yr, 5,7),
			   year = substr(mn_yr, 1,4)) |>
		select(month, year, mrp_m, mkt_m, rf_m, er_mkt, ln_mkt_m)
ff_data <- read_csv("data/F-F_Research_Data_Factors_daily.csv", skip=3) |>
		rename("Date"="...1", "mrp" = "Mkt-RF", "rf"="RF") |>
		mutate(mkt = (mrp + rf)/100,
			   ln_mkt = log(mkt+1),
			   rf = rf/100,
			   mrp = mrp/100,
			   Date = as.Date(Date, format="%Y%m%d"),) |>
		select(Date, mrp, mkt, rf, ln_mkt)

ret_data <- all |> group_by(name) |> arrange(Date) |> 
		mutate(ret = Close / lag(Close)-1,
			   ln_ret = log(ret+1)) |>
#			   group_min = first(Date),
#			   group_last = last(Date)) |>
#		filter(format(group_min, '%Y') == 1999, format(group_last, '%Y') == 2017)|>
		ungroup() |>
		select(name, Date, month, year, ret, ln_ret, cat) |>
		group_by(name, year, month) |>
		mutate(mn_ret = prod(ret+1, na.rm=TRUE)-1,
			   ln_mn_ret = log(mn_ret+1)) |>
		ungroup() |>
		group_by(name, year) |>
		mutate(ann_ret = prod(ret+1, na.rm=TRUE)-1,
			   ln_ann_ret = log(ann_ret+1),
			   annualized_vol = sd(ret)*sqrt(252)) |>
		ungroup() |>
		mutate(
			   ann_vol = sd(ann_ret),
			   mn_vol = sd(mn_ret)
			   ) |> drop_na() |>
		left_join(ff_data, by="Date")

collapsed_data <- ret_data |> group_by(name, month, year) |>
		summarize(mn_ret = first(mn_ret),
				  ln_ret = first(ln_ret),
				  ann_ret = first(ann_ret),
				  ln_mn_ret = first(ln_mn_ret),
				  ln_ann_ret = first(ln_ann_ret),
				  annualized_vol = first(annualized_vol),
				  ann_vol = first(ann_vol),
				  mn_vol = first(mn_vol),
				  cat = first(cat)
		) |> ungroup() |>
		left_join(ff_data_m, by=c("month","year"))

write_csv(ret_data, "data/all_returns_daily.csv")
write_csv(collapsed_data, "data/all_returns_coll.csv")
