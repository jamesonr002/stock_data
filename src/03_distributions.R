# =========================================
# Program: 03_distributions.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: Model return distributions
# =========================================

library(tidyverse)
library(rprojroot)
library(ggplot2)
library(lattice)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns_coll.csv") |> select(year, month, name, ln_ann_ret, ln_mn_ret,
mn_ret, ann_ret)

lo <- summary(data$ln_ann_ret)[2]-IQR(data$ln_ann_ret)*1.5
lo_m <- summary(data$ln_mn_ret)[2]-IQR(data$ln_mn_ret)*1.5
hi <- summary(data$ln_ann_ret)[5]+IQR(data$ln_ann_ret)*1.5
hi_m <- summary(data$ln_mn_ret)[5]+IQR(data$ln_mn_ret)*1.5
trimmed <- data |> filter(!(ln_ann_ret < lo), !(ln_ann_ret > hi), !(ln_mn_ret < lo_m),
						  !(ln_mn_ret > hi_m))

ann_returns <- ggplot(trimmed, aes(x = ln_ann_ret, y=after_stat(density))) +
		geom_histogram(binwidth = 0.1, fill = "#7fa7e3", colour="black") +
		stat_density(geom="line",position="identity",linewidth = 0.8) +
		labs(x = "Log Annual Returns, All Stocks and ETFs", y = "Density") +
		scale_x_continuous(breaks=seq(-0.8,0.8,0.1), limits=(c(-0.8,0.8))) +
		theme_minimal()

mn_returns <- ggplot(trimmed, aes(x = ln_mn_ret, y=after_stat(density))) +
		geom_histogram(binwidth = 0.1, fill = "#7fa7e3", colour="black") +
		stat_density(geom="line",position="identity",linewidth = 0.8) +
		labs(x = "Log Monthly Returns, All Stocks and ETFs", y = "Density") +
		scale_x_continuous(breaks=seq(-0.8,0.8,0.1), limits=(c(-0.8,0.8))) +
		theme_minimal()

ggsave("figures/mn_returns.png", mn_returns,width=150,height=75,units="mm")
ggsave("figures/ann_returns.png", ann_returns,width=150,height=75,units="mm")

# Binomial distribution: likelihood of positive return in a given month-year
data <- data |> mutate(pos_ret_ann = (ann_ret > 0),
					   pos_ret_mn = (mn_ret > 0))
n_trials <- nrow(data)
n_pos_ann <- sum(data$pos_ret_ann)
n_pos_mn <- sum(data$pos_ret_mn)
sample_p_ann <- n_pos_ann/n_trials
sample_p_mn <- n_pos_mn/n_trials

# if we were to hold 100 stocks over a year, this is the distribution of positive returns
## in a sample of 1,000 sets of 100 stocks
set.seed(14)
ann_binom <- as.data.frame(rbinom(1000, 100, sample_p_ann))
names(ann_binom) <- c('num_pos')

ann_binom_plt <- ggplot(ann_binom, aes(x=num_pos, y=after_stat(count/sum(count)))) +
						geom_histogram(fill = "#7fa7e3", colour="black",binwidth=3) +
						labs(x="Number of Stocks with Positive Annual Returns",
							 y="Frequency",
							 title="Distribution of Stocks with Positive Annual Returns") +
						geom_vline(xintercept=mean(ann_binom$num_pos), color="red",
								   linewidth=1) +
						scale_x_continuous(breaks=seq(40,80,10), limits=(c(40,80))) +
						theme_minimal()
ggsave("figures/ann_binom.png",ann_binom_plt,width=150,height=75,units="mm")

# if we were to hold 100 stocks over a month, this is the distribution of positive returns
## in a sample of 1,000 sets of 100 stocks
#set.seed(15)
mn_binom <- as.data.frame(rbinom(1000, 100, sample_p_mn))
names(mn_binom) <- c('num_pos')

mn_binom_plt <- ggplot(mn_binom, aes(x=num_pos, y=after_stat(count/sum(count)))) +
						geom_histogram(fill = "#7fa7e3", colour="black",binwidth=3) +
						geom_vline(xintercept=mean(mn_binom$num_pos), color="red",
								   linewidth=1) +
						labs(x="Number of Stocks with Positive Monthly Returns",
							 y="Frequency",
							 title="Distribution of Stocks with Positive Monthly Returns") +
						scale_x_continuous(breaks=seq(40,80,10), limits=(c(40,80))) +
						theme_minimal()
ggsave("figures/mn_binom.png",mn_binom_plt,width=150,height=75,units="mm")
