# ============================================
# Program: 05_capm.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: try to predict returns for an imaginary portfolio
# ============================================

library(tidyverse)
library(rprojroot)
library(ggplot2)
library(modelsummary)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns_coll.csv")

portfolio_s <- c("aapl","msft")
portfolio_w <- c(0.75, 0.25)

init_plot_data <- data |> filter(name %in% portfolio_s) |>
					   pivot_wider(id_cols = c("year","month","mkt_m"),
					   names_from = name,
					   values_from = mn_ret) |>
					   mutate(portfolio_ret = aapl*0.75+msft*0.25) |> drop_na()
overall_beta <- cov(init_plot_data$mkt_m,
					init_plot_data$portfolio_ret)/var(init_plot_data$mkt_m)
model <- lm(portfolio_ret ~ mkt_m, data=init_plot_data)
# add regression table for export
msummary(model,
		 output="figures/init_regression.typ",
		  stars = TRUE,
		  fmt = fmt_significant(2),
		  gof_map = c("nobs","r.squared"),
		  coef_map= c("mkt_m"="Market Monthly Return"))



initial_plot <- ggplot(init_plot_data, aes(x=mkt_m,y=portfolio_ret)) +
				geom_point() +
				geom_smooth(method=lm, se=FALSE) +
				xlim(-0.3,0.3) + ylim(-0.3,0.3) +
				labs(x="Market Monthly Return",
					 y="Portfolio Monthly Return",
					 title="Market vs. Portfolio Monthly Return") +
				theme_minimal()
ggsave("figures/init_plot.png",initial_plot,width=150,height=150,units="mm")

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
			   beta_60_aapl, mn_ret_msft, beta_60_msft, rf_m, mrp_m) |>
		arrange(year, month)

# capital asset pricing model
# TODO: make portfolio_ret column non-hardcoded
portfolio_data <- wide_data |>
				mutate(portfolio_beta_60 = lag(beta_60_aapl)*0.75+lag(beta_60_msft)*0.25,
					   ar_p = mn_ret_aapl*0.75 + mn_ret_msft*0.25,
					   er_p = rf_m+portfolio_beta_60*er_mkt
				) |>
				select(year, month, ar_p, er_p, portfolio_beta_60,
					   rf_m, mrp_m, mkt_m, er_mkt)
avg_expected_return <- mean(portfolio_data$er_p,na.rm=TRUE)
avg_actual_return <- mean(portfolio_data$ar_p, na.rm=TRUE)

plot_data <- portfolio_data |> mutate(date = as.Date(paste0(year, month, "01"), format='%Y%m%d')) |>
		rename("Actual"="ar_p","Expected"="er_p","Market"="mkt_m") |>
		pivot_longer(cols=c("Actual", "Expected", "Market"), names_to="actual_expected", values_to = "ret")

capm <- ggplot(plot_data, aes(x = date, y = ret, color = actual_expected)) +
			   geom_line() +
			   theme_minimal() +
			   labs(x="Date",y="Return")
ggsave("figures/capm.png",capm,width=250,height=100,units="mm")
