#===============================================
# Program: 00_merge.R
# Author: Jameson Roth
# Date: 15 Nov 2026
# Purpose: Clean stocks dataset by merging all stock-specific txt files
#===============================================

library(tidyverse)
library(rprojroot)

setwd(find_root(is_git_root))

stocks <- list.files("data/Stocks", pattern="*.txt")
etfs <- list.files("data/ETFs", pattern="*.txt")

stocks_sample <- data.frame(
		Date = as.Date(character()),
		Open = numeric(),
		High = numeric(),
		Low = numeric(),
		Close = numeric(),
		Volume = numeric(),
		OpenInt = numeric()
)
etf_sample <- data.frame(
		Date = as.Date(character()),
		Open = numeric(),
		High = numeric(),
		Low = numeric(),
		Close = numeric(),
		Volume = numeric(),
		OpenInt = numeric()
)

for(f in stocks) {
		tmp <- read_csv(paste0("data/Stocks/",f), show_col_types = FALSE)
		tmp <- tmp |> mutate(name = gsub("\\.us\\.txt","",f))
		print(unique(tmp$name))
		stocks_sample <- stocks_sample |> rbind(tmp)
}

write_csv(stocks_sample, "all_stocks.csv")

for(f in etfs) {
		tmp <- read_csv(paste0("data/ETFs/",f), show_col_types = FALSE)
		tmp <- tmp |> mutate(name = gsub("\\.us\\.txt","",f))
		print(unique(tmp$name))
		etf_sample <- etf_sample |> rbind(tmp)
}

write_csv(etf_sample, "all_etfs.csv")
