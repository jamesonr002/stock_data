# ==========================================
# Program: 04_hypothesis_testing.R
# Author: Jameson Roth
# Date: 2026 12 03
# Purpose: Calculate the likelihood of observed differences in returns month-to-month
# ==========================================

library(tidyverse)
library(rprojroot)
library(ggplot2)
library(fixest)

setwd(find_root(is_git_root))

data <- read_csv("data/all_returns_daily.csv")

# do the returns on energy stocks differ significantly given the time of year?
energy_data <- data |> filter(cat == "energy") |>
		mutate(winter = month %in% c("01","02","03","04","11","12"),
				mn_dummy = as.numeric(month),
				mn_name = case_when(
									month == "01" ~ "Jan.",
									month == "02" ~ "Feb.",
									month == "03" ~ "Mar.",
									month == "04" ~ "Apr.",
									month == "05" ~ "May",
									month == "06" ~ "Jun.",
									month == "07" ~ "Jul.",
									month == "08" ~ "Aug.",
									month == "09" ~ "Sep.",
									month == "10" ~ "Oct.",
									month == "11" ~ "Nov.",
									month == "12" ~ "Dec."
									))
energy_data$mn_name <- factor(energy_data$mn_name, levels = c("Jan.","Feb.","Mar.",
						"Apr.","May","Jun.","Jul.","Aug.","Sep.","Oct.","Nov.","Dec."))

plot <- ggplot(energy_data, aes(x=mn_name, y=ln_ret)) +
		labs(x="Month",y="Logged daily return",
			 title="Logged Daily Returns by Month, Jan. 1999- Nov. 2017") +
		geom_point(color = "green") +
		theme_minimal()
ggsave("figures/energy_ret_month.png",plot)

m_winter <- feols(ln_ret ~ winter | year + name, data=energy_data, cluster = ~Date)
m_mn <- feols(ln_ret ~ mn_dummy | year + name, data=energy_data, cluster = ~Date)
