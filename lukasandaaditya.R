library(tidyverse)
library(tidyquant)
library(readxl)
rr = RRimport
#view(rr)
glimpse(rr)

#make dataset quarterly
rr_q<- rr %>%
  group_by(Year, Quarter) %>%
  summarize(
    mps_t = sum(RESID,na.rm = T),
    .groups = "drop"
  ) 
#view(rr_q)
glimpse(rr_q)

#Controls and FFR (fred data)
fred_vars <- c("GDPC1", "CPIAUCSL", "UNRATE", "FEDFUNDS")
macro_data <- tq_get(fred_vars, get = "economic.data", from = "1969-01-01", to = "2007-12-31")

#view(macro_data)
macro_q <- macro_data %>%
  mutate(
    Year = year(date),
    Quarter = quarter(date)
  ) %>% 
  group_by(symbol, Year, Quarter) %>%
  summarize(
    value = mean(price, na.rm = T),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = symbol, values_from = value) %>%
  mutate(
    log_gdp = log(GDPC1),
    log_cpi = log(CPIAUCSL)
  )

glimpse(macro_q)
#view(macro_q)

#merge datasets
base_df <- rr_q %>% inner_join(macro_q, by = c("Year", "Quarter")) %>% filter(Year >= 1969 & Year <= 1996)

view(base_df)
glimpse(base_df)

#adding EBP data from Gilchrist and Zakrajsek
#make sure to substitute your own file directory
gz_data <- read.csv("~/Downloads/112536-V1/data/Data_AER_2010_0787/GZ_quarterly.csv", header=TRUE) 
View(gz_data)

#making Year and Quarter variables in G&Z data
gz_data <- gz_data %>%
  mutate(
    Year = as.numeric(substr(date, 1, 4)),
    Quarter = as.numeric(substr(date, 6, 6))
  )

#merging datasets again
base_df <- base_df %>%
  left_join(
    gz_data %>% select(Year, Quarter, ebp),
    by = c("Year", "Quarter")
  )