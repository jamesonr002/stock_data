#===============================================
# Program: 00_clean.R
# Author: Jameson Roth
# Date: 15 Nov 2026
# Purpose: Clean stocks dataset by merging all stock-specific csv files
#===============================================

library(tidyverse)
library(rprojroot)

setwd(find_root(is_git_root))

files <- list.files("data/Stocks", pattern="*.txt", full.names=TRUE)
sample <- data.frame(
		Date = as.Date(character()),
		Open = numeric(),
		High = numeric(),
		Low = numeric(),
		Close = numeric(),
		Volume = numeric(),
		OpenInt = numeric()
)

for(f in files) {
		tmp <- read_csv(f, show_col_types = FALSE)
		tmp <- tmp |> mutate(name = f)
		sample <- sample |> rbind(tmp)
}

write_csv(sample, "data/clean/all_stocks.csv")
