# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# long-term climate trend ----

### Author              : Shengman Lyu (shengman.lyu@gmail.com)
### Data used           : MeteoSwiss Chur station; CHELSA monthly data
### Date last modified  : 17.09.2026
### Purpose             : To plot long-term climate trend; 
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
library(readr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(lubridate)
library(Rchelsa)

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# MeteoSwiss Chur station  ----
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# load downloaded data is downloaded at: https://www.meteoswiss.admin.ch/services-and-publications/applications/ext/download-data-without-coding-skills.html#lang=en&mdt=normal&sid=CHU&col=ch.meteoschweiz.ogd-smn&di=monthly&pgid=&tr=historical&hdr=

# Chur data
chur <- read_delim('/Users/slyu1/LVSM/collaboration/Evelin/data/MeteoSwiss climate data/ogd-smn_chu_m.csv', delim=";") 

names(chur)

# Metadata: parameter abbreviations are explained in the parameter metadata
chur.meta <- read_delim('/Users/slyu1/LVSM/collaboration/Evelin/data/MeteoSwiss climate data/ogd-smn_meta_parameters.csv', delim = ";")

# parameters present in the Chur data
chur.para <- chur.meta %>% 
  filter(parameter_shortname %in% names(chur)) %>%
  select(parameter_shortname, parameter_description_en, parameter_group_en, parameter_granularity, parameter_decimals, parameter_datatype, parameter_unit)

# write.csv(chur.para, '/Users/slyu1/LVSM/collaboration/Evelin/data/MeteoSwiss climate data/Chur_parameters_Shengman_2026024.csv')

# get informaiton on MeteoSwiss Chur station (46.87057, 9.530761)
stations <- read_delim("~/LVSM/collaboration/Evelin/data/MeteoSwiss climate data/ogd-smn_meta_stations.csv", delim = ";")
stations %>% filter(station_abbr == "CHU") %>%
  select(station_name, station_height_masl, station_type_en, station_coordinates_wgs84_lat, station_coordinates_wgs84_lon, station_exposition_en) %>%
  .$station_coordinates_wgs84_lon

# Air temperature 2 m above ground; monthly mean
chur.temp <- chur %>%
  mutate(datetime = dmy_hm(reference_timestamp),
         month = floor_date(datetime, unit = "month"),
         year = year(datetime)) %>% 
  # the last 50 year
  filter(year >= 1980 & year <= 2023) %>%
  # calculate annual mean temperature
  group_by(year) %>%
  summarise(mean_temp = mean(tre200m0, na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x=year, y=mean_temp)) +
  # real data
  geom_line(linewidth = 0.5) +
  
  # temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5
  ) +
  # RangeX years
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "E",
       title = "Chur station (556 m)",
       x = "Year",
       y = "Annual mean\ntemperature (°C)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))
chur.temp

# fit temporal trend
gam.chur.temp <- chur %>%
  mutate(datetime = dmy_hm(reference_timestamp),
         month = floor_date(datetime, unit = "month"),
         year = year(datetime)) %>% 
  # the last 50 year
  filter(year >= 1980 & year <= 2025) %>%
  # calculate annual mean temperature
  group_by(year) %>%
  summarise(mean_temp = mean(tre200m0, na.rm = TRUE),
            .groups = "drop") %>%
  gam(
  mean_temp ~ s(year, k = 10),
  data = .,
  method = "REML"
)

# predict temperature in 2000 and 2021: temp increased by 1.3 
years <- data.frame(year = c(2000, 2021))
predict(gam.chur.temp,newdata = years,se.fit = TRUE)

# Precipitation; monthly total
chur.prec <- chur %>%
  mutate(datetime = dmy_hm(reference_timestamp),
         month = floor_date(datetime, unit = "month"),
         year = year(datetime)) %>%
  # the last 50 year
  filter(year >= 1980 & year <= 2023) %>%
  
  # calculate annual total precipitation
  group_by(year) %>%
  summarise(total_prec = sum(rre150m0, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x=year, y=total_prec)) +
  
  # real data
  geom_line(linewidth = 0.5) +
  
  # temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5
  ) +
  
  # RangeX years
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "F",
       title = "Chur station (556 m)",
       x = "Year",
       y = "Annual total\nprecipitation (mm)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))

# fit temporal trend
gam.chur.prec <- chur %>%
  mutate(datetime = dmy_hm(reference_timestamp),
         month = floor_date(datetime, unit = "month"),
         year = year(datetime)) %>% 
  # the last 50 year
  filter(year >= 1980 & year <= 2025) %>%
  # calculate annual total precipitation
  group_by(year) %>%
  summarise(total_prec = sum(rre150m0, na.rm = TRUE), .groups = "drop") %>%
  gam(
    total_prec ~ s(year, k = 10),
    data = .,
    method = "REML"
  )

# predict temperature in 2000 and 2021: temp increased by 1.3 
years <- data.frame(year = c(2000, 2021))
predict(gam.chur.prec, newdata = years, se.fit = TRUE)

# combine the two figures
chur.climate <- chur.temp / chur.prec +
  plot_layout(heights = c(1, 1))

# save the graph
#png("/Users/slyu1/LVSM/collaboration/Evelin/figures/Fig.Sx_Chur.climate_20260924.png", width = 5, height = 5, units="in", res=800)
chur.climate
dev.off()

# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# CHELSA monthly climate at the two study sites ----
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#Chur station: 46.87057, 9.530761
# above-range: 46.887925, 9.489562
# within-range: 46.869212, 9.490012

##### Extract monthly temperature -------------------------
# Define the timeframe
startdate <- as.Date("1979-02-01")
enddate   <- as.Date("2021-12-30")

# coordinates
coords <- data.frame(lon = c(9.530761, 9.489562, 9.490012),
                     lat = c(46.887925, 46.887925, 46.869212))


# Extract tas: near-surface (usually 2 meter) air temperature (unit = K)
tas_mult <- getChelsa("tas", coords = coords, 
                        startdate = startdate, enddate = enddate,
                        dataset = "chelsa-monthly")

# reshape the data
tas.reshape <- tas_mult %>%
  rename(time = 1, Chur = 2, `Above-range` = 3,`Within-range` = 4) %>%
  mutate(Chur = Chur - 273.15, `Above-range` = `Above-range` - 273.15, `Within-range` = `Within-range` - 273.15) %>%
  mutate(variable = "temperature") %>%
  mutate(date = ymd(str_extract(time, "\\d{4}-\\d{2}-\\d{2}$")),
         year = year(date),
         month = month(date))

# save the downloaded data
# write.csv(tas.reshape, '/Users/slyu1/LVSM/collaboration/Evelin/data/CHELSA monthly data/CHELSA_TAS_RangeX_1979-2021.csv')

##### Extract monthly precipitation -------------------------
# Define the timeframe
startdate <- as.Date("1979-01-01")
enddate   <- as.Date("2021-12-30")

# coordinates
coords <- data.frame(lon = c(9.530761, 9.489562, 9.490012),
                     lat = c(46.887925, 46.887925, 46.869212))


# Extract precipitation includes both liquid and solid phases (pr in unit = kg m-2 month-1)
pr_mult <- getChelsa("pr", coords = coords, 
                      startdate = startdate, enddate = enddate,
                      dataset = "chelsa-monthly")

# reshape the data
pr.reshape <- pr_mult %>%
  rename(time = 1, Chur = 2, `Above-range` = 3,`Within-range` = 4) %>%
  mutate(variable = "precipitation") %>%
  mutate(date = ymd(str_extract(time, "\\d{4}-\\d{2}-\\d{2}$")),
         year = year(date),
         month = month(date))

# save the downloaded data
# write.csv(pr.reshape, '/Users/slyu1/LVSM/collaboration/Evelin/data/CHELSA monthly data/CHELSA_PR_RangeX_1979-2021.csv')

##### Plot Chur climate from CHELSA -------------------------
tas.reshape <- read_csv('/Users/slyu1/LVSM/collaboration/Evelin/data/CHELSA monthly data/CHELSA_TAS_RangeX_1979-2021.csv')
pr.reshape <- read_csv('/Users/slyu1/LVSM/collaboration/Evelin/data/CHELSA monthly data/CHELSA_PR_RangeX_1979-2021.csv')

# Annual mean temperature
Chur.temp_CHELSA <- tas.reshape %>%
  # the last 50 year
  filter(year >= 1980 & year <= 2025) %>%
  
  # calculate yearly average
  group_by(year) %>%
  summarise(mean_temp = mean(Chur, na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x=year, y=mean_temp)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.2
  ) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  labs(x = "Year",
       y = "Annual mean\ntemperature (°C)") +
  labs(tag = "A") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12))

# Annual total precipitation
Chur.prec_CHELSA <- pr.reshape %>%
  # the last 50 year
  filter(year >= 1980 & year <= 2025) %>%
  
  # calculate yearly average
  group_by(year) %>%
  summarise(mean_temp = sum(Chur, na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x=year, y=mean_temp)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.2
  ) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  labs(x = "Year",
       y = "Annual total\nprecipitation (mm)") +
  labs(tag = "B") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12))

# Combine the two figures
chur.climate_CHELSA <- Chur.temp_CHELSA / Chur.prec_CHELSA +
  plot_layout(heights = c(1, 1))

# compare Chur station vs CHELSA data
chur.climate
chur.climate_CHELSA

##### Plot above-range climate -------------------------

#---
# Annual mean temperature
#---
above.temp <- tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x=year, y=mean_temp)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5
  ) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "A",
       title = "Above-range (2000 m)",
       x = "Year",
       y = "Annual mean\ntemperature (°C)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))
above.temp

# fit temporal trend
gam.above.temp <- tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  gam(
    mean_temp ~ s(year, k = 10),
    data = .,
    method = "REML"
  )

# predict temperature in 2000 and 2021: temp increased by 1.26 
years <- data.frame(year = c(2000, 2021))
predict(gam.above.temp, newdata = years, se.fit = TRUE)

# for writing: mean = 1.15, SD = 0.65
tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  filter(year >= 2000 & year <= 2021) %>%
  #.$mean_temp %>% mean()
  .$mean_temp %>% sd()

#---
# precipitation
#---
above.prec <- pr.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(total_prec = sum(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x=year, y=total_prec)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "B",
       title = "Above-range (2000 m)",
       x = "Year",
       y = "Annual total\nprecipitation (mm)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))
above.prec

# fit temporal trend
gam.above.prec <- pr.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(total_prec = sum(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  gam(
    total_prec ~ s(year, k = 10),
    data = .,
    method = "REML"
  )

# predict temperature in 2000 and 2021: temp increased by 1.26 
years <- data.frame(year = c(2000, 2021))
predict(gam.above.prec, newdata = years, se.fit = TRUE)

# for writing: mean = 1620.18, SD = 240.36
pr.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(total_prec = sum(`Above-range`, na.rm = TRUE), .groups = "drop") %>%
  filter(year >= 2000 & year <= 2021) %>%
  #.$total_prec %>% mean()
  .$total_prec %>% sd()

##### Plot within-range climate -------------------------
#---
# Annual mean temperature
#---
within.temp <- tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Within-range`, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x=year, y=mean_temp)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "C",
       title = "Within-range (1400 m)",
       x = "Year",
       y = "Annual mean\ntemperature (°C)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))

# fit temporal trend
gam.within.temp <- tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Within-range`, na.rm = TRUE), .groups = "drop") %>%
  gam(mean_temp ~ s(year, k = 10), data = ., method = "REML")

# predict temperature in 2000 and 2021: temp increased by 1.34
years <- data.frame(year = c(2000, 2021))
predict(gam.within.temp, newdata = years, se.fit = TRUE)

# for writing: mean = 4.3375, SD = 0.6614
tas.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(mean_temp = mean(`Within-range`, na.rm = TRUE), .groups = "drop") %>%
  filter(year >= 2000 & year <= 2021) %>%
  #.$mean_temp %>% mean()
  .$mean_temp %>% sd()

#---
# precipitation
#---
within.prec <- pr.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(total_prec = sum(`Within-range`, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x=year, y=total_prec)) +
  geom_line(linewidth = 0.5) +
  # add temporal trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 10),
    method.args = list(method = "REML"),
    colour = "black",
    fill = "grey",
    alpha = 0.5) +
  geom_vline(xintercept = 2021, linetype = "dashed") +
  geom_vline(xintercept = 2023, linetype = "dashed") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  ) +
  labs(tag = "D",
       title = "Within-range (1400 m)",
       x = "Year",
       y = "Annual total\nprecipitation (mm)") +
  theme(plot.tag.position = c(0.015, 1),
        plot.tag = element_text(face = "bold", size = 12),
        plot.title = element_text(size = 10))

within.prec

# for writing: mean = 1366.318, SD = 208.832
pr.reshape %>%
  filter(year >= 1980 & year <= 2025) %>%
  group_by(year) %>%
  summarise(total_prec = sum(`Within-range`, na.rm = TRUE), .groups = "drop") %>%
  filter(year >= 2000 & year <= 2021) %>%
  #.$total_prec %>% mean()
  .$total_prec %>% sd()

##### FIGURE Sx -------------------------
# combine the six figures
climate <- 
  (above.temp  | above.prec) /
  (within.temp | within.prec) /
  (chur.temp   | chur.prec)

climate

# save the graph
png("/Users/slyu1/LVSM/collaboration/Evelin/figures/Fig.Sx_climate_1979-2021_20260924.png", width = 7.6, height = 6.6, units="in", res=800)
climate
dev.off()

