library(readr)
library(tidyverse)

# nyc_crashes <- read_csv("https://data.cityofnewyork.us/api/views/h9gi-nx95/rows.csv?accessType=DOWNLOAD")

# spec(nyc_crashes)
# codes and ids should be strings not numbers, so I will reread the data 
# specifying column types
nyc_crashes <- read_csv(
  "https://data.cityofnewyork.us/api/views/h9gi-nx95/rows.csv?accessType=DOWNLOAD",
  col_types = cols(
    .default = col_guess(),
    `ZIP CODE` = col_character(),
    COLLISION_ID = col_character()
  ))
spec(nyc_crashes)

# I am going to rename the columns
nyc_crashes <- nyc_crashes |>
  rename(
    date = `CRASH DATE`,
    time = `CRASH TIME`,
    borough = BOROUGH,
    zip = `ZIP CODE`,
    latitude = LATITUDE,
    longitude = LONGITUDE,
    location = LOCATION,
    street = `ON STREET NAME`,
    cross_street = `CROSS STREET NAME`,
    address = `OFF STREET NAME`,
    injured = `NUMBER OF PERSONS INJURED`,
    killed = `NUMBER OF PERSONS KILLED`,
    pedestrians_injured = `NUMBER OF PEDESTRIANS INJURED`,
    pedestrians_killed = `NUMBER OF PEDESTRIANS KILLED`,
    cyclists_injured = `NUMBER OF CYCLIST INJURED`,
    cyclists_killed = `NUMBER OF CYCLIST KILLED`,
    motorists_injured = `NUMBER OF MOTORIST INJURED`,
    motorists_killed = `NUMBER OF MOTORIST KILLED`,
    vehicle1_factor =  `CONTRIBUTING FACTOR VEHICLE 1`,
    vehicle2_factor = `CONTRIBUTING FACTOR VEHICLE 2`,
    vehicle3_factor = `CONTRIBUTING FACTOR VEHICLE 3`,
    vehicle4_factor = `CONTRIBUTING FACTOR VEHICLE 4`,
    vehicle5_factor = `CONTRIBUTING FACTOR VEHICLE 5`,
    id = COLLISION_ID,
    vehicle1_type = `VEHICLE TYPE CODE 1`,
    vehicle2_type = `VEHICLE TYPE CODE 2`,
    vehicle3_type = `VEHICLE TYPE CODE 3`,
    vehicle4_type = `VEHICLE TYPE CODE 4`,
    vehicle5_type = `VEHICLE TYPE CODE 5`
  )
# and get rid of the spec since the names no longer match
attr(nyc_crashes, "spec") <- NULL

# make the date info more useful
nyc_crashes$date <- as.Date(nyc_crashes$date, format="%m/%d/%Y")
nyc_crashes$year <- as.numeric(format(nyc_crashes$date, "%Y"))
nyc_crashes$month <- as.numeric(format(nyc_crashes$date, "%m"))
nyc_crashes$month_label <- format(nyc_crashes$date, "%b")
nyc_crashes$weekday <- format(nyc_crashes$date, "%a")
nyc_crashes$hour <- floor(as.numeric(nyc_crashes$time) / 3600)

# Now lets look at the data
str(nyc_crashes)
summary(nyc_crashes)
sapply(nyc_crashes, function(x) sum(is.na(x)))

ggplot(nyc_crashes, aes(hour)) +
  geom_bar() +
  labs(title="Crashes by Hour of Day")
ggplot(nyc_crashes, aes(weekday)) +
  geom_bar() +
  labs(title="Crashes by Day of Week")
ggplot(nyc_crashes, aes(month)) +
  geom_bar() +
  labs(title="Crashes by Month")
ggplot(nyc_crashes, aes(year)) +
  geom_bar() +
  labs(title="Crashes by Year")

nyc_crashes2 <- nyc_crashes
nyc_crashes2$borough <- as.factor(nyc_crashes2$borough)
nyc_crashes2$year <- as.factor(nyc_crashes2$year)
nyc_crashes2$month <- as.factor(nyc_crashes2$month)
nyc_crashes2$hour <- as.factor(nyc_crashes2$hour)
weekday_levels <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
nyc_crashes2$weekday <- factor(nyc_crashes2$weekday, levels = weekday_levels, ordered = TRUE)

ggplot(nyc_crashes2, aes(hour)) +
  geom_bar() +
  labs(title="Crashes by Hour of Day")
ggplot(nyc_crashes2, aes(weekday)) +
  geom_bar() +
  labs(title="Crashes by Day of Week")
ggplot(nyc_crashes2, aes(month)) +
  geom_bar() +
  labs(title="Crashes by Month")
ggplot(nyc_crashes2, aes(year)) +
  geom_bar() +
  labs(title="Crashes by Year")

nyc_crashes2 <- nyc_crashes2 %>%
  mutate(
    year_month = format(date, "%Y-%m"),
    year_month = factor(year_month,
                        levels = sort(unique(year_month)),
                        ordered = TRUE)
  )

by_month <- nyc_crashes2 %>% group_by(year_month)
summary_by_month <- by_month %>% summarise(
  total_crashes = n(),
  
  # boroughs
  bronx = sum(borough == "BRONX", na.rm=TRUE),
  brooklyn = sum(borough == "BROOKLYN", na.rm=TRUE),
  manhattan = sum(borough == "MANHATTAN", na.rm=TRUE),
  queens = sum(borough == "QUEENS", na.rm=TRUE),
  staten_island = sum(borough == "STATEN ISLAND", na.rm=TRUE),
  
  # total injuries, deaths
  total_injured = sum(injured, na.rm=TRUE),
  total_killed = sum(killed, na.rm=TRUE),
  total_pedestrians_injured = sum(pedestrians_injured, na.rm=TRUE),
  total_pedestrians_killed = sum(pedestrians_killed, na.rm=TRUE),
  total_cyclists_injured = sum(cyclists_injured, na.rm=TRUE),
  total_cyclists_killed = sum(cyclists_killed, na.rm=TRUE),
  total_motorists_injured = sum(motorists_injured, na.rm=TRUE),
  total_motorists_killed = sum(motorists_killed, na.rm=TRUE),
  
  # fatal crashes, injury crashes
  injury_crashes = sum(injured > 0, na.rm=TRUE),
  fatal_crashes = sum(killed > 0, na.rm=TRUE),
  pedestrian_injury_crashes = sum(pedestrians_injured > 0, na.rm=TRUE),
  pedestrian_fatal_crashes = sum(pedestrians_killed > 0, na.rm=TRUE),
  cyclist_injury_crashes = sum(cyclists_injured > 0, na.rm=TRUE),
  cyclist_fatal_crashes = sum(cyclists_killed > 0, na.rm=TRUE),
  motorist_injury_crashes = sum(motorists_injured > 0, na.rm=TRUE),
  motorist_fatal_crashes = sum(motorists_killed > 0, na.rm=TRUE),
  
  injury_proportion = sum(injured > 0, na.rm=TRUE) / n(),
  fatal_proportion = sum(killed > 0, na.rm=TRUE) / n(),
  pedestrian_injury_proportion = sum(pedestrians_injured > 0, na.rm=TRUE) / n(),
  pedestrian_fatal_proportion  = sum(pedestrians_killed > 0, na.rm=TRUE) / n(),
  cyclist_injury_proportion = sum(cyclists_injured > 0, na.rm=TRUE) / n(),
  cyclist_fatal_proportion = sum(cyclists_killed > 0, na.rm=TRUE) / n(),
  motorist_injury_proportion = sum(motorists_injured > 0, na.rm=TRUE) / n(),
  motorist_fatal_proportion = sum(motorists_killed > 0, na.rm=TRUE) / n(),
  
  # days, times
  sunday_crashes    = sum(weekday == "Sun", na.rm=TRUE),
  monday_crashes    = sum(weekday == "Mon", na.rm=TRUE),
  tuesday_crashes   = sum(weekday == "Tue", na.rm=TRUE),
  wednesday_crashes = sum(weekday == "Wed", na.rm=TRUE),
  thursday_crashes  = sum(weekday == "Thu", na.rm=TRUE),
  friday_crashes    = sum(weekday == "Fri", na.rm=TRUE),
  saturday_crashes  = sum(weekday == "Sat", na.rm=TRUE),
  
  hour_00 = sum(hour == "0", na.rm=TRUE),
  hour_01 = sum(hour == "1", na.rm=TRUE),
  hour_02 = sum(hour == "2", na.rm=TRUE),
  hour_03 = sum(hour == "3", na.rm=TRUE),
  hour_04 = sum(hour == "4", na.rm=TRUE),
  hour_05 = sum(hour == "5", na.rm=TRUE),
  hour_06 = sum(hour == "6", na.rm=TRUE),
  hour_07 = sum(hour == "7", na.rm=TRUE),
  hour_08 = sum(hour == "8", na.rm=TRUE),
  hour_09 = sum(hour == "9", na.rm=TRUE),
  hour_10 = sum(hour == "10", na.rm=TRUE),
  hour_11 = sum(hour == "11", na.rm=TRUE),
  hour_12 = sum(hour == "12", na.rm=TRUE),
  hour_13 = sum(hour == "13", na.rm=TRUE),
  hour_14 = sum(hour == "14", na.rm=TRUE),
  hour_15 = sum(hour == "15", na.rm=TRUE),
  hour_16 = sum(hour == "16", na.rm=TRUE),
  hour_17 = sum(hour == "17", na.rm=TRUE),
  hour_18 = sum(hour == "18", na.rm=TRUE),
  hour_19 = sum(hour == "19", na.rm=TRUE),
  hour_20 = sum(hour == "20", na.rm=TRUE),
  hour_21 = sum(hour == "21", na.rm=TRUE),
  hour_22 = sum(hour == "22", na.rm=TRUE),
  hour_23 = sum(hour == "23", na.rm=TRUE)
  )

str(summary_by_month)

breaks_6 <- summary_by_month$year_month[
  seq(1, nrow(summary_by_month), by = 6)
]

summary_by_month %>% 
  ggplot(aes(x = year_month, y = total_crashes, group = 1)) +
  geom_line() +
  scale_x_discrete(breaks = breaks_6)

summary_by_month %>%
  select(
    year_month,
    injury_proportion, 
    fatal_proportion, 
    pedestrian_injury_proportion, 
    pedestrian_fatal_proportion
  ) %>%
  pivot_longer(
    -year_month,
    names_to = "metric",
    values_to = "value"
  )

summary_by_month %>%
  select(
    year_month,
    injury_proportion, 
    fatal_proportion, 
    pedestrian_injury_proportion, 
    pedestrian_fatal_proportion
  ) %>%
  pivot_longer(
    -year_month,
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year_month, y = value, color = metric, group = metric)) +
  geom_line() +
  scale_x_discrete(breaks = breaks_6) +
  labs(
    title = "Crash Proportions Over Time",
    x = "Month",
    y = "Proportion",
    color = "Metric"
  )

summary_by_month %>%
  select(
    year_month,
    fatal_proportion,
    pedestrian_fatal_proportion,
    cyclist_fatal_proportion,
    motorist_fatal_proportion
  ) %>%
  pivot_longer(
    -year_month,
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year_month, y = value, color = metric, group = metric)) +
  geom_line() +
  scale_x_discrete(breaks = breaks_6) +
  labs(
    title = "Crash Proportions Over Time",
    x = "Month",
    y = "Proportion",
    color = "Metric"
  )

summary_by_year <- summary_by_month %>%
  mutate(year = as.integer(substr(as.character(year_month), 1, 4))) %>%
  group_by(year) %>%
  summarise(
    total_crashes = sum(total_crashes),
    total_injured = sum(total_injured),
    total_killed = sum(total_killed),
    pedestrians_killed = sum(total_pedestrians_killed),
    injury_proportion = mean(injury_proportion),
    fatal_proportion = mean(fatal_proportion),
    pedestrian_injury_proportion = mean(pedestrian_injury_proportion),
    pedestrian_fatal_proportion = mean(pedestrian_fatal_proportion),
    cyclist_injury_proportion = mean(cyclist_injury_proportion),
    cyclist_fatal_proportion = mean(cyclist_fatal_proportion),
    motorist_injury_proportion = mean(motorist_injury_proportion),
    motorist_fatal_proportion = mean(motorist_fatal_proportion)
  )

summary_by_year

summary_by_year %>%
  pivot_longer(
    cols = c(total_crashes, total_injured, total_killed),
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year, y = value, color = metric, group = metric)) +
  geom_line() +
  scale_x_continuous(breaks = summary_by_year$year) +
  labs(
    title = "Total Crashes Per Year",
    x = "Year",
    y = "Crashes"
  )

summary_by_year %>%
  select(
    year,
    injury_proportion,
    fatal_proportion,
    pedestrian_injury_proportion,
    pedestrian_fatal_proportion
  ) %>%
  pivot_longer(
    -year,
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year, y = value, color = metric, group = metric)) +
  geom_line() +
  labs(
    title = "Crash Proportions Over Time (Yearly)",
    x = "Year",
    y = "Proportion",
    color = "Metric"
  )

summary_by_year %>%
  select(
    year,
    fatal_proportion,
    pedestrian_fatal_proportion,
    cyclist_fatal_proportion,
    motorist_fatal_proportion
  ) %>%
  pivot_longer(
    -year,
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year, y = value, color = metric, group = metric)) +
  geom_line() +
  labs(
    title = "Fatal Crash Proportions Over Time (Yearly)",
    x = "Year",
    y = "Proportion",
    color = "Metric"
  )

summary_by_year %>%
  select(
    year,
    injury_proportion,
    pedestrian_injury_proportion,
    cyclist_injury_proportion,
    motorist_injury_proportion
  ) %>%
  pivot_longer(
    -year,
    names_to = "metric",
    values_to = "value"
  ) %>%
  ggplot(aes(x = year, y = value, color = metric, group = metric)) +
  geom_line() +
  labs(
    title = "Injurious Crash Proportions Over Time (Yearly)",
    x = "Year",
    y = "Proportion",
    color = "Metric"
  )

# based on these graphs, it seems like fatalities of all kinds went up, not
# just pedestrian fatalities, while total number of crashes went down. This
# seems different from the findings I read about in Construction Physics.

summary_by_year %>%
  ggplot(aes(x = year, y = pedestrians_killed)) +
  geom_line() +
  labs(title = "Pedestrian Deaths")

summary_by_year %>%
  mutate(
    other_killed = total_killed - pedestrians_killed
  ) %>%
  select(
    year,
    other_killed,
    pedestrians_killed
  ) %>%
  pivot_longer(
    -year
  ) %>%
  ggplot(aes(x = year, y = value, color = name, group = name)) +
  geom_line()

str(summary_by_month)
summary_by_month %>%
  mutate(
    other_killed = total_killed - total_pedestrians_killed
  ) %>%
  select(
    year_month,
    other_killed,
    total_pedestrians_killed
  ) %>%
  pivot_longer(
    -year_month
  ) %>%
  ggplot(aes(x = year_month, y = value, color = name, group = name)) +
  geom_line()


summary_by_year %>%
  ggplot(aes(x = as.numeric(as.character(year)), y = pedestrians_killed)) +
  geom_line() +
  geom_smooth(method = "loess", se = FALSE) +
  labs(x = "Year", y = "Pedestrian Fatalities")

library(zoo)

summary_by_month %>%
  mutate(
    total_killed_ma12 = rollmean(total_killed, k = 12, fill = NA, align = "right")
  ) %>%
  ggplot(aes(x = year_month)) +
  geom_line(aes(y = total_killed, group=1), alpha = 0.3) +
  geom_line(aes(y = total_killed_ma12,group=1), size = 1.2, color = "red")

summary_by_year %>%
  arrange(year) %>%
  mutate(
    yoy_change = (total_killed - lag(total_killed)) / lag(total_killed)
  ) %>%
  ggplot(aes(x = year, y = yoy_change)) +
  geom_col()
