# ============================================
# Program: 05_capm.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: try to predict returns for an imaginary portfolio
# ============================================

library(tidyverse)
library(rprojroot)
library(ggplot2)

data <- read_csv("data/all_returns.csv") |> mutate(mn_yr = as.character(mn_yr),
												Date = as.Date(Date, format='%Y-%m-%d'))

ff_data_m <- read_csv("data/F-F_Research_Data_Factors.csv", skip=3) |>
		rename("mn_yr"="...1", "mrp_m" = "Mkt-RF", "rf_m"="RF") |>
		arrange(mn_yr) |>
		mutate(mkt_m = (mrp_m + rf_m)/100,
			   rf_m = rf_m/100,
			   mrp_m = mrp_m/100,
			   mrp_e = map_dbl(seq_along(mrp_m), function(i)
							   mean(mrp_m[seq_len(i-1)])),
			   er_mkt = rf_m+mrp_e) |>
		select(mn_yr, mrp_m, mkt_m, rf_m, er_mkt)
ff_data <- read_csv("data/F-F_Research_Data_Factors_daily.csv", skip=3) |>
		rename("Date"="...1", "mrp" = "Mkt-RF", "rf"="RF") |>
		mutate(mkt = (mrp + rf)/100,
			   rf = rf/100,
			   mrp = mrp/100,
			   Date = as.Date(Date, format="%Y%m%d"),
			   mn_yr = as.character(format(Date, '%Y%m'))) |>
		select(Date, mn_yr, mrp, mkt, rf)

data <- data |> left_join(ff_data_m, by="mn_yr") |> left_join(ff_data, by=c("Date", "mn_yr")) |>
		mutate(mn_yr = as.Date(paste0(mn_yr, "01"), format='%Y%m%d'))
portfolio_s <- c("aapl","nvda")
portfolio_w <- c(0.75, 0.25)

# compute monthly betas for all stocks/etfs
betas <- data |> 
		filter(name %in% portfolio_s) |>
		arrange(name, Date) |> group_by(name) |> mutate(
					   beta_500 = map_dbl(seq_along(ret), function(i) {
										  idx <- tail(seq_len(i-1), 500)
										  if(length(idx) < 250) return(NA_real_)
										  cc <- complete.cases(ret[idx], mkt[idx])
										  if(sum(cc) < 250) return(NA_real_)
										  cov(ret[idx][cc], 
											  mkt[idx][cc])/
										  var(mkt[idx][cc])})
					   ) |> ungroup() |>
		select(Date, mn_yr, name, beta_500)
data <- left_join(data, betas, by=c("name", "Date", "mn_yr"))


wide_data <- data |> pivot_wider(id_cols=c("Date", "mn_yr","rf_m","mrp_m","mkt_m","rf","mkt","mrp","er_mkt"),
								 names_from = name, values_from = c("ret","log_ret", "beta_500"))

# capital asset pricing model
# TODO: make portfolio_ret column non-hardcoded
portfolio_data <- wide_data |>
				arrange(mn_yr, Date) |>
				group_by(mn_yr) |>
				summarize(
						  Date = max(Date),
						  ret_aapl = prod(1+ret_aapl, na.rm = TRUE)-1,
						  ret_nvda = prod(1+ret_nvda, na.rm = TRUE)-1,
						  beta_500_aapl = dplyr::last(beta_500_aapl),
						  beta_500_nvda = dplyr::last(beta_500_nvda),
						  rf_m = dplyr::last(rf_m),
						  mrp_m = dplyr::last(mrp_m),
						  mkt_m = dplyr::last(mkt_m),
						  er_mkt = dplyr::last(er_mkt),
						) |>
				ungroup() |>
				arrange(Date) |>
				mutate(portfolio_beta_500 = lag(beta_500_aapl*0.75+beta_500_nvda*0.25),
					   ar_m = ret_aapl*0.75 + ret_nvda*0.25,
					   er_m = rf_m+portfolio_beta_500*er_mkt
				) |>
				select(Date, mn_yr, ar_m, portfolio_beta_500,
					   rf_m, mrp_m, mkt_m, er_m, er_mkt)

monthly_data <- portfolio_data |>
		select(mn_yr, er_m, ar_m, mkt_m, er_mkt) |>
		pivot_longer(cols = c(ar_m, er_m),
					 names_to = "a_ex", values_to = "ret"
		)
capm <- ggplot(monthly_data, aes(x = mn_yr, y = ret, color = a_ex)) + geom_line() +
		theme_minimal()
		 
# er = rf + beta(rm-re), rm-re from https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html
# fama-french three factor model
