# ============================================
# Program: 05_capm.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: try to predict returns for an imaginary portfolio
# ============================================

library(tidyverse)
library(rprojroot)
library(ggplot2)

data <- read_csv("data/all_returns_coll.csv")

portfolio_s <- c("aapl","nvda")
portfolio_w <- c(0.75, 0.25)

# compute monthly betas for all stocks/etfs in portfolio
betas <- data |> 
		filter(name %in% portfolio_s) |>
		arrange(name, year, month) |> group_by(name) |> mutate(
					   beta_60 = map_dbl(seq_along(mn_ret), function(i) {
										  idx <- tail(seq_len(i-1), 60)
										  if(length(idx) < 24) return(NA_real_)
										  cc <- complete.cases(mn_ret[idx], mkt_m[idx])
										  if(sum(cc) < 24) return(NA_real_)
										  cov(mn_ret[idx][cc], 
											  mkt_m[idx][cc])/
										  var(mkt_m[idx][cc])})
					   ) |> ungroup() |>
		select(month, year, name, beta_60)
data <- left_join(data, betas, by=c("name", "year", "month"))


wide_data <- data |> pivot_wider(id_cols=c("year","month","rf_m",
										   "mrp_m","mkt_m", "er_mkt"),
								 names_from = name, values_from = c("mn_ret","ln_mn_ret", "beta_60")) |>
		select(month, year, mkt_m, er_mkt, mn_ret_aapl,
			   beta_60_aapl, mn_ret_nvda, beta_60_nvda, rf_m, mrp_m) |>
		arrange(year, month)

# capital asset pricing model
# TODO: make portfolio_ret column non-hardcoded
portfolio_data <- wide_data |>
				mutate(portfolio_beta_60 = lag(beta_60_aapl)*0.75+lag(beta_60_nvda)*0.25,
					   ar_p = mn_ret_aapl*0.75 + mn_ret_nvda*0.25,
					   er_p = rf_m+portfolio_beta_60*er_mkt
				) |>
				select(year, month, ar_p, er_p, portfolio_beta_60,
					   rf_m, mrp_m, mkt_m, er_mkt)

plot_data <- portfolio_data |> mutate(date = as.Date(paste0(year, month, "01"), format='%Y%m%d')) |>
		rename("Actual"="ar_p","Expected"="er_p","Market"="mkt_m") |>
		pivot_longer(cols=c("Actual", "Expected", "Market"), names_to="actual_expected", values_to = "ret")

capm <- ggplot(plot_data, aes(x = date, y = ret, color = actual_expected)) +
			   geom_line() +
			   theme_minimal() +
			   labs(x="Date",y="Return")
ggsave("figures/capm.png",capm)

# er = rf + beta(rm-re), rm-re from https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html
