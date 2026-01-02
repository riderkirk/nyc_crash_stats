nyc_crashes <- read_csv(
  "https://data.cityofnewyork.us/api/views/h9gi-nx95/rows.csv?accessType=DOWNLOAD",
  col_types = cols(
    .default = col_guess(),
    `ZIP CODE` = col_character(),
    COLLISION_ID = col_character()
  ))

# rename columns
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

# break down date information and convert stuff to factors
nyc_crashes$date <- as.Date(nyc_crashes$date, format="%m/%d/%Y")
nyc_crashes$year <- factor(format(nyc_crashes$date, "%Y"),
                           levels = sort(unique(format(nyc_crashes$date, "%Y"))),
                           ordered = TRUE)
nyc_crashes$month <- factor(format(nyc_crashes$date, "%m"),
                            levels = sort(unique(format(nyc_crashes$date, "%m"))),
                            ordered = TRUE)
nyc_crashes$month_label <- factor(format(nyc_crashes$date, "%b"),
                                  levels = month.abb,
                                  ordered = TRUE)
nyc_crashes$weekday <- factor(format(nyc_crashes$date, "%a"),
                              levels = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"),
                              ordered = TRUE)
nyc_crashes$hour <- factor(floor(as.numeric(nyc_crashes$time) / 3600),
                           levels = 0:23,
                           ordered = TRUE)
nyc_crashes$year_month <- factor(format(nyc_crashes$date, "%Y-%m"),
                                 levels = sort(unique(format(nyc_crashes$date, "%Y-%m"))),
                                 ordered = TRUE)
nyc_crashes$borough <- factor(nyc_crashes$borough)

# I also want to inspect the vehicle_factor and vehicle_type columns
unique(nyc_crashes$vehicle1_factor) # there are 62 different "contributing factors"
unique(nyc_crashes$vehicle1_type) # there are almost 2000 vehicle types.
# I will convert these to factors as well
nyc_crashes$vehicle1_factor <- factor(nyc_crashes$vehicle1_factor)
nyc_crashes$vehicle2_factor <- factor(nyc_crashes$vehicle2_factor)
nyc_crashes$vehicle3_factor <- factor(nyc_crashes$vehicle3_factor)
nyc_crashes$vehicle4_factor <- factor(nyc_crashes$vehicle4_factor)

nyc_crashes$vehicle1_type <- factor(nyc_crashes$vehicle1_type)
nyc_crashes$vehicle2_type <- factor(nyc_crashes$vehicle2_type)
nyc_crashes$vehicle3_type <- factor(nyc_crashes$vehicle3_type)
nyc_crashes$vehicle4_type <- factor(nyc_crashes$vehicle4_type)

str(nyc_crashes) 
# here I notice that the data starts at 2012-07,
# this means that both 2012 and 2025 are incomplete years so I should be careful 
# when I am comparing years.
summary(nyc_crashes)
sapply(nyc_crashes, function(x) sum(is.na(x)))
# I notice that the location and vehicle related columns have a lot of na values,
# that's okay, but I also notice that there are 18 rows where injured is na and 
# 31 rows where killed is na. This is strange given that none of the more specific
# columns about injuries and deaths have any na values.
tmp <- nyc_crashes %>% filter(is.na(injured) | is.na(killed))
tmp
# on closer inspection, nothing else is jumping out to me as strange about these rows,
# and given that it is only 37 out of over 2 million rows I think it will be okay
# to just ignore them if necessary

nyc_crashes %>%
  count(year_month) %>%
  ggplot(aes(year_month, n, group=1)) +
  geom_line() +
  scale_x_discrete(breaks = levels(nyc_crashes$year_month)[seq(12,length(nyc_crashes$year_month),by=12)]) +
  labs(title="Monthly NYC Crashes", x="Month", y="Crashes")

nyc_crashes %>%
  filter(year != 2012 & year != 2025) %>%
  count(year) %>%
  ggplot(aes(year, n, group=1)) +
  geom_line() +
  labs(title="Yearly NYC Crashes", x="Year", y="Crashes")

# crashes appeared to be increasing prior to the covid shutdowns but since then
# they have continued to decrease

nyc_crashes_summary_by_year <- nyc_crashes %>%
  group_by(year) %>%
  summarise(
    crashes = n(),
    deaths = sum(killed, na.rm=TRUE),
    pedestrian_deaths = sum(pedestrians_killed, na.rm=TRUE),
    other_deaths = sum(killed, na.rm=TRUE) - sum(pedestrians_killed, na.rm=TRUE),
    
    fatal_prop = sum(killed > 0, na.rm = TRUE)/n(),
    pedestrian_fatal_prop = sum(pedestrians_killed > 0, na.rm = TRUE)/n(),
    other_fatal_prop = (sum(killed > 0, na.rm = TRUE) - sum(pedestrians_killed > 0, na.rm = TRUE))/n()
  )

nyc_crashes_summary_by_year %>%
  filter(year!=2012 & year!=2025) %>%
  select(
    year,
    pedestrian_deaths,
    other_deaths
  ) %>%
  pivot_longer(-year) %>%
  ggplot(aes(year, value, color=name, group = name)) +
  geom_line() +
  labs(title = "Pedestrian Deaths vs. Other Deaths", x = "Year", y = "Deaths")

nyc_crashes_summary_by_year %>%
  select(
    year,
    fatal_prop,
    pedestrian_fatal_prop,
    other_fatal_prop
  ) %>%
  pivot_longer(
    -year
  ) %>%
  ggplot(aes(x = year, y = value, color = name, group = name)) +
  geom_line() +
  labs(
    title = "Fatal Crash Proportions Over Time",
    x = "Year",
    y = "Proportion",
    color = "Metric"
  )
  

suv_truck_types = c("Station Wagon/Sport Utility Vehicle", "SPORT UTILITY / STATION WAGON", "Pick-up Truck", "PICK-UP TRUCK")

yearly_mean_deaths_by_vehicle_type <- nyc_crashes %>%
  mutate(suv_or_truck = vehicle1_type %in% suv_truck_types |
           vehicle2_type %in% suv_truck_types |
           vehicle3_type %in% suv_truck_types |
           vehicle4_type %in% suv_truck_types) %>%
  group_by(suv_or_truck,year) %>%
  summarise(
    crashes = n(),
    mean_pedestrians_killed = mean(pedestrians_killed, na.rm=TRUE)
  ) 

yearly_mean_deaths_by_vehicle_type

yearly_mean_deaths_by_vehicle_type %>%
  ggplot(aes(x=year, y=mean_pedestrians_killed, color=suv_or_truck, group=suv_or_truck)) +
  geom_line()


df <- nyc_crashes %>%
  filter(year != 2012 & year != 2025) %>%
  group_by(year) %>%
  summarise(
    crashes = n(),
    suv_pickup_crashes = sum(vehicle1_type %in% suv_truck_types |
                        vehicle2_type %in% suv_truck_types |
                        vehicle3_type %in% suv_truck_types |
                        vehicle4_type %in% suv_truck_types),
    pedestrians_killed = sum(pedestrians_killed)
  )

m1 <- lm(pedestrians_killed ~ suv_pickup_crashes, data=df)
summary(m1)

df %>% ggplot(aes(suv_pickup_crashes,pedestrians_killed)) +
  geom_point() +
  geom_abline(slope=0.0001,intercept=122, col="darkblue")
    

df <- nyc_crashes %>%
  filter(year != 2012 & year != 2025) %>%
  mutate(
    pedestrian_killed = pedestrians_killed > 0,
    suv_or_truck = vehicle1_type %in% suv_truck_types |
      vehicle2_type %in% suv_truck_types |
      vehicle3_type %in% suv_truck_types |
      vehicle4_type %in% suv_truck_types)
df$year <- droplevels(df$year)
df

t <- table(df$pedestrian_killed, df$suv_or_truck)
t
chisq.test(t,correct=FALSE)

df2 <- df %>%
  filter(year == 2013 | year == 2024)
df2$year <- droplevels(df2$year)
df2

t <- table(df2$year,df2$suv_or_truck)
t
chisq.test(t, correct=FALSE)

nyc_crashes_summary_by_year <- nyc_crashes %>%
  group_by(year) %>%
  summarise(
    crashes = n(),
    pedestrian_fatal = sum(pedestrians_injured > 0, na.rm = TRUE)
  )

prop.trend.test(nyc_crashes_summary_by_year$pedestrian_fatal, nyc_crashes_summary_by_year$crashes)

nyc_crashes_summary_by_year$pedestrian_fatal / nyc_crashes_summary_by_year$crashes


