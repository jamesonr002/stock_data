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
library(modelsummary)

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
			 title="Logged Daily Returns by Month, Jan. 1997- Nov. 2017") +
		geom_point(color = "green") +
		theme_minimal()
ggsave("figures/energy_ret_month.png",plot,width=150,height=75,units="mm")

m_winter <- feols(ln_ret ~ winter | year + name, data=energy_data)
m_mn <- feols(ln_ret ~ month | year + name, data=energy_data)
# add regression table for export
msummary(
		  m_mn,
		  output = "figures/energy_regression_mn.typ",
		  stars = TRUE,
		  fmt = fmt_significant(2),
		  coef_map = c("month02" = "Feb.",
					   "month03" = "Mar.",
					   "month04" = "Apr.",
					   "month05" = "May",
					   "month06" = "Jun.",
					   "month07" = "Jul.",
					   "month08" = "Aug.",
					   "month09" = "Sep.",
					   "month10" = "Oct.",
					   "month11" = "Nov.",
					   "month12" = "Dec."
		  ),
		 coef_omit="month02|month05|month06|month07|month08|month09|month10|month11|month12",
		  gof_map = c("nobs","r.squared")
)
msummary(
		  m_mn,
		  output = "figures/energy_regression_mn_full.typ",
		  stars = TRUE,
		  fmt = fmt_significant(2),
		  coef_map = c("month02" = "Feb.",
					   "month03" = "Mar.",
					   "month04" = "Apr.",
					   "month05" = "May",
					   "month06" = "Jun.",
					   "month07" = "Jul.",
					   "month08" = "Aug.",
					   "month09" = "Sep.",
					   "month10" = "Oct.",
					   "month11" = "Nov.",
					   "month12" = "Dec."
		  ),
		  gof_map = c("nobs","r.squared")
)
msummary(
		  m_winter,
		  output = "figures/energy_regression_winter.typ",
		  stars = TRUE,
		  fmt = fmt_significant(2),
		  gof_map = c("nobs","r.squared"),
		  coef_map = c("winterTRUE" = "Winter")
)
