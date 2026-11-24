#=======================================
# Program: 01_returns.R
# Author: Jameson Roth
# Date: 2026-11-24
# Purpose: Calculate daily returns from stocks in cleaned data
#=======================================

library(tidyverse)
library(rprojroot)

setwd(find_root(is_git_root))

data <- read_csv("data/cleaned.csv")

summary(data)

data_grouped <- data |> group_by(name, Date) |>
		mutate(return = 0) |>
		ungroup()
glimpse(data_grouped)
