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
daily_data <- read_csv("data/all_returns_daily.csv") |>
		select(month, year, name, ln_ret, ln_mkt, cat, ret, mkt) |>
		filter(cat != "other")
data <- read_csv("data/all_returns_coll.csv") |>
		select(month, year, name, ln_mn_ret, ln_mkt_m, cat, mn_ret, mkt_m) |>
		filter(cat != "other")

tech_data <- daily_data |> filter(cat == "tech")
health_data <- daily_data |> filter(cat == "health")
energy_data <- daily_data |> filter(cat == "energy")

# Full plots
tech_plot_full <- ggplot(data |> filter(cat=="tech"), aes(y = ln_mn_ret, x = ln_mkt_m)) + 
		geom_point(color = "blue", alpha=0.5) + 
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Technology Sector vs. Market") +
		theme_minimal() +
		facet_wrap(vars(name), scales="free_x")
health_plot_full <- ggplot(data |> filter(cat=="health"), aes(y = ln_mn_ret, x = ln_mkt_m)) +
		geom_point(color = "green", alpha = 0.5) +
		theme_minimal() +
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Healthcare Sector vs. Market") +
		facet_wrap(vars(name), scales="free_x")
energy_plot_full <- ggplot(data |> filter(cat=="energy"), aes(y = ln_mn_ret, x = ln_mkt_m)) +
		geom_point(color = "red", alpha=0.5) +
		theme_minimal() +
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Energy Sector vs. Market") +
		facet_wrap(vars(name), scales="free_x")

ggsave("figures/tech_plot_full.png", tech_plot_full,width=150,height=200,units="mm")
ggsave("figures/health_plot_full.png", health_plot_full,width=150,height=200,units="mm")
ggsave("figures/energy_plot_full.png", energy_plot_full,width=150,height=200,units="mm")



# Trimmed plots 
tech_plot_mn <- ggplot(data |> filter(cat=="tech",
									  name %in% c("aapl","nvda","googl")
									  ), aes(y = ln_mn_ret, x = ln_mkt_m)) + 
		geom_point(color = "blue", alpha=0.5) + 
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Technology Sector vs. Market") +
		theme_minimal() +
		facet_wrap(vars(name), scales="free_x")
health_plot_mn <- ggplot(data |> filter(cat=="health",
									  name %in% c("pfe","jnj","lly")
										), aes(y = ln_mn_ret, x = ln_mkt_m)) +
		geom_point(color = "green", alpha = 0.5) +
		theme_minimal() +
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Healthcare Sector vs. Market") +
		facet_wrap(vars(name), scales="free_x")
energy_plot_mn <- ggplot(data |> filter(cat=="energy",
									  name %in% c("bp","xom","cvx")
										), aes(y = ln_mn_ret, x = ln_mkt_m)) +
		geom_point(color = "red", alpha=0.5) +
		theme_minimal() +
		labs(x="Logged Market Monthly Return",
			 y="Logged Monthly Return",
			 title="Energy Sector vs. Market") +
		facet_wrap(vars(name), scales="free_x")

ggsave("figures/tech_plot_mn.png", tech_plot_mn,width=150,height=70,units="mm")
ggsave("figures/health_plot_mn.png", health_plot_mn,width=150,height=70,units="mm")
ggsave("figures/energy_plot_mn.png", energy_plot_mn,width=150,height=70,units="mm")


# find beta for each sector portfolio (imagine holding all the top stocks in a sector - how
## volatile would your returns be compared to the market?)
betas <- data |>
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
		select(month, year, name, beta_60, cat)
data <- left_join(data, betas, by=c("name", "year", "month","cat"))

data_means <- data |> drop_na() |> group_by(cat, year, month) |>
		summarize(avg_beta = mean(beta_60)) |> ungroup() |>
		mutate(date = as.Date(paste0(year, month, "01"), format='%Y%m%d')) |>
		arrange(date)
plot_betas <- ggplot(data_means, aes(x=date, y=avg_beta, color=cat)) +
		geom_line() +
		scale_y_continuous(breaks=seq(-1,3,0.1), limits=c(0, 2.5)) +
		theme_minimal() +
		labs(x="Date",y="Average Monthly Beta",title="Average Monthly Beta by Sector",
				color="Category")
ggsave("figures/betas_by_sector.png",plot_betas,width=175,height=100,units="mm")
