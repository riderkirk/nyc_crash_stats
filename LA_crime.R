library(readr)
library(dplyr)

# City of Los Angeles Crime Data from 2020 to Present
# https://catalog.data.gov/dataset/crime-data-from-2020-to-present/resource/5eb6507e-fa82-4595-a604-023f8a326099
LA_crime <- read_csv("https://data.lacity.org/api/views/2nrs-mtv8/rows.csv?accessType=DOWNLOAD")
# poblems reported after reading in data
# 64 rows had some number in the 800-999 range in column 24 when 
# they were expected to be true/false values.
problems(LA_crime)
names(LA_crime)[24]
str(LA_crime)
spec(LA_crime)
# it looks like read_csv recorded column 24, 'Crm Cd 4' as a col_logical(), 
# i.e. a true/false value when they should be a crime code. I will reread the data
# specifying the column types manually
LA_crime_2 <- read_csv(
  "https://data.lacity.org/api/views/2nrs-mtv8/rows.csv?accessType=DOWNLOAD",
  col_types = cols(
    DR_NO = col_character(),
    `Date Rptd` = col_character(),
    `DATE OCC` = col_character(),
    `TIME OCC` = col_character(),
    AREA = col_character(),
    `AREA NAME` = col_character(),
    `Rpt Dist No` = col_character(),
    `Part 1-2` = col_character(),
    `Crm Cd` = col_character(),
    `Crm Cd Desc` = col_character(),
    Mocodes = col_character(),
    `Vict Age` = col_double(),
    `Vict Sex` = col_character(),
    `Vict Descent` = col_character(),
    `Premis Cd` = col_character(),
    `Premis Desc` = col_character(),
    `Weapon Used Cd` = col_character(),
    `Weapon Desc` = col_character(),
    Status = col_character(),
    `Status Desc` = col_character(),
    `Crm Cd 1` = col_character(),
    `Crm Cd 2` = col_character(),
    `Crm Cd 3` = col_character(),
    `Crm Cd 4` = col_character(),
    LOCATION = col_character(),
    `Cross Street` = col_character(),
    LAT = col_double(),
    LON = col_double()
  ))

# no problems this time
problems(LA_crime_2)
spec(LA_crime_2)

# now I want to rename the columns, I am referencing the column descriptions
# here(https://data.lacity.org/Public-Safety/Crime-Data-from-2020-to-Present/2nrs-mtv8/about_data)
# for more information
LA_crime_2 <- LA_crime_2 |> 
  rename(
    record_number = DR_NO,
    date_reported = `Date Rptd`,
    date_occurred = `DATE OCC`,
    time_occurred = `TIME OCC`,
    area_number = AREA,
    area_name = `AREA NAME`,
    sub_area = `Rpt Dist No`,
    part = `Part 1-2`,
    crime_code = `Crm Cd`,
    crime_code_desc = `Crm Cd Desc`,
    mocodes = Mocodes,
    victim_age = `Vict Age`,
    victim_sex = `Vict Sex`,
    victim_descent = `Vict Descent`,
    premis_code = `Premis Cd`,
    premis_desc = `Premis Desc`,
    weapon_used_code = `Weapon Used Cd`,
    weapon_desc = `Weapon Desc`,
    status = Status,
    status_desc = `Status Desc`,
    crime_code_1 = `Crm Cd 1`,
    crime_code_2 = `Crm Cd 2`,
    crime_code_3 = `Crm Cd 3`,
    crime_code_4 = `Crm Cd 4`,
    location = LOCATION,
    cross_street = `Cross Street`,
    latitude = LAT,
    longitude = LON
  )

# now let's look at the data
str(LA_crime_3)
summary(LA_crime_3)