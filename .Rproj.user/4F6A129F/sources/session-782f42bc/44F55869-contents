library(tidyverse)
library(dataRetrieval)
library(ggplot2)
library(plotly)
library(lubridate)
library(ggpubr)

# P ---
# Load in data
p = read_csv('p_mm.csv')

# Change date format
p$date = mdy(p$date)

# Make water year
p$wyear = ifelse(month(p$date)>9, year(p$date)+1, year(p$date))

# add month column
p$month = month(p$date)

# check if there is missing values
sum(is.na(p$p_mm))

# Check for missing days & months
p |>
  group_by(wyear) |>
  summarize(n_days = n()) |>
  arrange(wyear) |>
  print(n = 39)
p |>
  group_by(wyear) |>
  summarize(n_months = n_distinct(month)) |>
  arrange(wyear) |>
  print(n = 39)

# filter to time frame 
p = filter(p, wyear >= 1988, wyear <= 2025)

# Total p for each year
p_annual = group_by(p, wyear) |>
  summarize(p_mm = sum(p_mm, na.rm = T))
# this would have been another way/time to filter: p_annual = filter(p_annual, wyear >= 1988)

# Mean p for each year
p_mean_annual = mean(p_annual$p_mm)

p_monthly = group_by(p, month, wyear) |>
  summarize(p_mm = sum(p_mm, na.rm = T))

# mean p for each month over the years
p_mean_monthly = group_by(p_monthly, month) |>
  summarize(p_mm = mean(p_mm))


# ET ---
# Load in data
et = read_csv('ET_mm.csv')

# Change date format
et$date = mdy(et$date)

# Make water year
et$wyear = ifelse(month(et$date)>9, year(et$date)+1, year(et$date))

# add month column
et$month = month(et$date)

# check if there is missing values
sum(is.na(p$p_mm))

# Check for missing days & months
p |>
  group_by(wyear) |>
  summarize(n_days = n()) |>
  arrange(wyear) |>
  print(n = 39)
p |>
  group_by(wyear) |>
  summarize(n_months = n_distinct(month)) |>
  arrange(wyear) |>
  print(n = 39)

# filter to time frame 
et = filter(et, wyear >= 1988, wyear <= 2025)

# Total et for each year
et_annual = group_by(et, wyear) |>
  summarize(ET_mm = sum(ET_mm, na.rm = T))
# what I had previously (idk why she changed it): et_annual = filter(et_annual, wyear >= 1988)

# Mean et for each year
et_mean_annual = mean(et_annual$ET_mm)

et_monthly = group_by(et, month, wyear) |>
  summarize(ET_mm = sum(ET_mm, na.rm = T))

# mean p for each month over the years
et_mean_monthly = group_by(et_monthly, month) |>
  summarize(ET_mm = mean(ET_mm))



# aridity index ---
ai_mean_annual = p_mean_annual/et_mean_annual



# get Q data ---
data_Q = readNWISdv(siteNumber = '14013000',
                  parameterCd = '00060',
                  startDate = '1987-10-01',
                  endDate = '2025-10-01') |>
  renameNWISColumns()

# convert Q from cfs to mm/d
data_Q$Q_mm = data_Q$Flow*86400/58.7/5280/5280*304.8

# month column and make wyear
data_Q$month = month(data_Q$Date)
data_Q$wyear = ifelse(data_Q$month>9, year(data_Q$Date)+1, year(data_Q$Date))

# check if there is missing values
sum(is.na(data_Q$Q_mm))

# Check for missing days & months
data_Q |>
  group_by(wyear) |>
  summarize(n_days = n()) |>
  arrange(wyear) |>
  print(n = 39)
data_Q |>
  group_by(wyear) |>
  summarize(n_months = n_distinct(month)) |>
  arrange(wyear) |>
  print(n = 39)

# filter to time frame 
data_Q = filter(data_Q, wyear >= 1988, wyear <= 2025)

# total annual Q
q_annual = group_by(data_Q, wyear) |>
  summarize(Q_mm = sum(Q_mm, na.rm = T))

# Mean q for each year
q_mean_annual = mean(q_annual$Q_mm)

q_monthly = group_by(data_Q, month, wyear) |>
  summarize(Q_mm = sum(Q_mm, na.rm = T))

# mean p for each month over the years
q_mean_monthly = group_by(q_monthly, month) |>
  summarize(Q_mm = mean(Q_mm))



# runoff ratio ---
runoff_ratio = q_mean_annual/p_mean_annual



# prepare for graph, create type column for each P, ET, and Q
p_mean_monthly$type = 'P'
et_mean_monthly$type = 'ET'
q_mean_monthly$type = 'Q'

# change column names for each so you can combine data
colnames(p_mean_monthly) = values = c('month', 'value', 'type')
colnames(et_mean_monthly) = values = c('month', 'value', 'type')
colnames(q_mean_monthly) = values = c('month', 'value', 'type')

# combine them
combined = rbind(p_mean_monthly, et_mean_monthly, q_mean_monthly)

# make graph of monthly P, ET, and Q 
P_ET_Q_plot = ggplot() +
  geom_line(data = combined, aes(x = month, y = value, color = type)) +
  labs(
    x = "Month",
    y = "Depth (mm)",
    color = "Type"
    ) +
  theme(legend.position = "bottom")
P_ET_Q_plot

# make graph of water year P and Q
p_wyear_plot = ggplot() +
  geom_point(data = p_annual, aes(x = wyear, y = p_mm)) +
  ggtitle('a. Annual Precipitation') +
  xlab('Water Year') +
  ylab('Depth (mm)')

q_wyear_plot = ggplot() +
  geom_point(data = q_annual, aes(x = wyear, y = Q_mm)) +
  ggtitle('b. Annual Streamflow') +
  xlab('Water Year') +
  ylab('Depth (mm)')

# Put P and Q plots into one
ggarrange(p_wyear_plot, q_wyear_plot, ncol = 1, nrow = 2)

# Cause I'm curious
ggplotly(P_ET_Q_plot)
ggplotly(p_wyear_plot)
ggplotly(q_wyear_plot)



