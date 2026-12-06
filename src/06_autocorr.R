# ==========================================
# Program: 06_autocorr.R
# Author: Jameson Roth
# Date: 2026 12 05
# Purpose: Find out if certain stocks exhibit autocorrelation
# ==========================================

library(tidyverse)
library(rprojroot)
library(ggplot2)
library(modelsummary)
setwd(find_root(is_git_root))

data_mn <- read_csv("data/all_returns_coll.csv") |> filter(name %in% c("msft","jnj","xom")) |>
		select(year, month, name, mn_ret) |>
		arrange(name, year, month) |> group_by(name) |>
		mutate(lagged_mn_ret = lag(mn_ret)) |> ungroup()

autocorr_plot_mn <- ggplot(data_mn, aes(x = lagged_mn_ret, y = mn_ret)) +
		geom_point() +
		geom_smooth(method=lm, se=FALSE) +
		theme_minimal() +
		labs(y="Monthly Return",x="Lagged Monthly Return",
			 title="Monthly Autocorrelation for Three Stocks") +
		facet_wrap(vars(name), scales="free_x")
ggsave("figures/autocorr_plot_mn.png",autocorr_plot_mn,width=200,height=100,units="mm")	

data <- read_csv("data/all_returns_daily.csv") |> filter(name %in% c("msft","jnj","xom")) |>
		select(Date, name, ret) |>
		arrange(name, Date) |> group_by(name) |>
		mutate(lagged_ret = lag(ret)) |> ungroup()

autocorr_plot <- ggplot(data, aes(x = lagged_ret, y = ret)) +
		geom_point() +
		geom_smooth(method=lm, se=FALSE) +
		theme_minimal() +
		labs(y="Daily Return",x="Lagged Daily Return",
			 title="Daily Autocorrelation for Three Stocks") +
		facet_wrap(vars(name), scales="free_x")
ggsave("figures/autocorr_plot.png",autocorr_plot,width=200,height=100,units="mm")	

autocorr_mod <- lm(ret ~ lagged_ret, data=data |> filter(name == "msft"))
autocorr_mn_mod <- lm(mn_ret ~ lagged_mn_ret, data=data_mn |> filter(name == "msft"))
