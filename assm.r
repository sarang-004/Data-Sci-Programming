install.packages("crimedata")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("lubridate")

library(crimedata)
library(dplyr)
library(ggplot2)
library(lubridate)

available_data <- list_crime_data()
head(available_data)

personal_robberies <- get_crime_data(
  years = 2009:2010,
  cities = c("Chicago", "Detroit"),
  type = "core"
) %>%
  filter(offense_type == "personal robbery")

head(personal_robberies)

personal_robberies %>%
  mutate(year = year(date_single)) %>%
  group_by(city_name, year) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = year, y = count, fill = city_name)) +
  geom_col(position = "dodge") +
  labs(
    title = "Personal Robberies in Chicago and Detroit (2009–2010)",
    x = "Year",
    y = "Number of Robberies",
    fill = "City"
  ) +
  theme_minimal()

crime_sf <- get_crime_data(
  cities = "Fort Worth",
  years = 2014:2017,
  type = "core",
  output = "sf"
) %>%
  filter(offense_group == "homicide offenses") %>%
  mutate(offense_year = year(date_single))

ggplot(crime_sf) +
  geom_sf(color = "red", alpha = 0.6) +
  facet_wrap(vars(offense_year)) +
  labs(
    title = "Homicide Offenses in Fort Worth (2014–2017)",
    subtitle = "Data source: Crime Open Database (CODE)",
    x = "",
    y = ""
  ) +
  theme_minimal()

data("homicides15")
head(homicides15)

data("nycvehiclethefts")
head(nycvehiclethefts)

nycvehiclethefts %>%
  mutate(year = year(date_single)) %>%
  group_by(year) %>%
  summarise(count = n()) %>%
  ggplot(aes(x = year, y = count)) +
  geom_line(size = 1.2, color = "blue") +
  geom_point(size = 2) +
  labs(
    title = "Vehicle Thefts in New York City (2014–2017)",
    y = "Number of Thefts",
    x = "Year"
  ) +
  theme_minimal()
