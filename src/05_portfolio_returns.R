# ============================================
# Program: 05_portfolio_returns.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: try to predict returns for an imaginary portfolio
# ============================================

library(tidyverse)
library(rprojroot)
library(ggplot2)

get_beta <- function(s){
		tmp <- right_join(spx, data |> filter(name == s), by="Date")
		lm(ret ~ spx_ret, data=tmp)$coefficients[2]
}

data <- read_csv("data/all_returns.csv")

# S&P 500 data from https://www.kaggle.com/datasets/rezanematpour/historical-s-and-p-500-gspc-index-data-19272025#:~:text=1%20File%20(CSV),%C2%B7%2089%20downloads
#spx <- read_csv("data/SP500.csv") |>
#		mutate(Date = as.Date(Date, format='%m/%d/%Y')) |>
#		filter(format(Date, '%Y') >= 2007, format(Date, '%Y') <= 2017) |>
#		mutate(spx_ret = Close/lag(Close)-1) |>
#		select(Date, spx_ret)

portfolio_s <- c("aapl","nvda")
portfolio_w <- c(0.75, 0.25)
portfolio_b <- sum(c(get_beta(portfolio_s[1]), get_beta(portfolio_s[2]))*portfolio_w)

# capital asset pricing model

## risk-free rate
## data from FRED 10-year treasury bond rate, inflation-indexed
# rf_data <- read_csv("data/DFII10.csv") |> rename("Date" = "observation_date", "rfr" = "DFII10")
#data_joined <- left_join(data, spx, by = "Date") #|> left_join(rf_data, by="Date")
wide_data <- data |> pivot_wider(id_cols="Date", names_from = name, values_from = c("ret","log_ret"))

# TODO: make portfolio_ret column non-hardcoded
# TODO: add portfolio monthly returns
portfolio_data <- wide_data |>
				mutate(portfolio_ret = ret_aapl*0.75+ret_nvda*0.25) |>
				select(Date, portfolio_ret)
## calculate beta= cov(re, rm)/variance(rm)
## get df of portfolio ret and sp ret for all dates
## beta = cov(portfolio_ret, spx_ret)/var(spx_ret)

# er = rf + beta(rm-re), rm-re from https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html
ff_data <- read_csv("data/F-F_Research_Data_Factors_daily.csv", skip=3) |>
		mutate(Date = as.Date(...1, format='%Y%m%d')) |>
		rename("mrp" = "Mkt-RF", "rf"="RF") |>
		mutate("mkt" = mrp + rf) |>
		filter(format(Date, '%Y') >= 2007, format(Date, '%Y') <= 2017) |> select(Date, mrp, mkt, rf)
portfolio_data <- portfolio_data |> left_join(ff_data, by="Date") |>
		mutate(mn_yr = format(Date, '%m-%Y')) |>
		group_by(mn_yr) |>
		mutate(beta = cov(portfolio_ret, mkt, use="complete.obs")/var(mkt, na.rm = TRUE)) |>
		ungroup() |>
		mutate(er_m = rf+beta*mrp)

# fama-french three factor model
