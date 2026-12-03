# ==========================================
# Program: 04_hypothesis_testing.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: Calculate the likelihood of observed differences in returns month-to-month
# ==========================================

library(tidyverse)
library(rprojroot)
library(ggplot2)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns.csv")

spy <- data |> filter(name == "spy")

# TODO: what is the best way to split these up? e.g. avg weekly vol calculated over the month, 
## monthly vol calculated from daily returns over each month,, etc.?
