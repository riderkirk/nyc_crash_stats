nyc_crashes %>%
  count(hour) %>%
  ggplot(aes(hour, n)) +
  geom_col() +
  labs(title="Crashes by hour", x="Hour", y="Crashes")

nyc_crashes %>%
  count(weekday) %>%
  ggplot(aes(weekday, n)) +
  geom_col() +
  labs(title="Crashes by weekday", x="Weekday", y="Crashes")

nyc_crashes %>%
  count(month) %>%
  ggplot(aes(month, n)) +
  geom_col() +
  labs(title="Crashes by month", x="Month", y="Crashes")
nyc_crashes %>%
  count(vehicle1_type, sort = TRUE)

suv_truck_types = c("Station Wagon/Sport Utility Vehicle", "SPORT UTILITY / STATION WAGON", "Pick-up Truck", "PICK-UP TRUCK")

df <- nyc_crashes %>% 
  select(
    vehicle1_type,
    vehicle2_type,
    vehicle3_type,
    vehicle4_type,
    killed,
    year
  ) %>%
  filter(!is.na(vehicle1_type) & vehicle1_type != "UNKNOWN") %>%
  mutate(suv_truck =
           vehicle1_type %in% suv_truck_types |
           vehicle2_type %in% suv_truck_types |
           vehicle3_type %in% suv_truck_types |
           vehicle4_type %in% suv_truck_types)
t <- table(df$suv_truck, df$killed > 0)
t
chisq.test(t, correct=FALSE)
t <- table(df$suv_truck, df$year)
t
chisq.test(t, correct=FALSE)

nyc_crashes %>%
  count(vehicle1_factor, sort = TRUE)

