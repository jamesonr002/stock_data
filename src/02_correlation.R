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

tech <- c("aapl","nvda","msft","googl")
data <- read_csv("data/all_returns.csv") 

tech_data <- data |> filter(name %in% tech) |> select(Date, name, ret, log_ret)

wide_data <- tech_data |> pivot_wider(names_from = name, values_from = c("ret","log_ret"))

appl_googl <- ggplot(wide_data, aes(x = ret_aapl, y = ret_goog)) + geom_point() + theme_minimal()

nvda_googl <- ggplot(wide_data, aes(x = ret_nvda, y = ret_googl)) + geom_point() + theme_minimal()

# TODO: find correlations between all tech stock returns (6 plots total) and calculate correlation

# autocorrelations
appl <- ggplot(wide_data, aes(x = ret_appl, y = lag(ret_appl))) + geom_point()


