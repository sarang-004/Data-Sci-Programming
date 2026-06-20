
install.packages(c("tidyverse", "lubridate", "forcats", "scales", "viridis", "RcppRoll", "corrplot"))
library(tidyverse)
library(lubridate)
library(forcats)
library(scales)
library(viridis)
library(RcppRoll)
library(corrplot)

crime <- read.csv("C:/Users/Sarang/Downloads/Copy of Crimes_-_One_year_prior_to_present - Crimes_-_One_year_prior_to_present.csv", stringsAsFactors = FALSE)
names(crime) <- str_trim(make.names(names(crime)))

crime <- crime %>%
  filter(!is.na(LATITUDE), !is.na(LONGITUDE)) %>%
  rename(
    Date = DATE..OF.OCCURRENCE,
    primary_description = PRIMARY.DESCRIPTION,
    beat = BEAT,
    Arrest = ARREST
  )
crime_clean <- crime %>%
  mutate(
    crime = fct_recode(primary_description,
                       "DAMAGE" = "CRIMINAL DAMAGE",
                       "DRUG" = "NARCOTICS",
                       "DRUG" = "OTHER NARCOTIC VIOLATION",
                       "FRAUD" = "DECEPTIVE PRACTICE",
                       "MVT" = "MOTOR VEHICLE THEFT",
                       "NONVIOLENT" = "LIQUOR LAW VIOLATION",
                       "NONVIOLENT" = "CONCEALED CARRY LICENSE VIOLATION",
                       "NONVIOLENT" = "STALKING",
                       "NONVIOLENT" = "INTIMIDATION",
                       "NONVIOLENT" = "GAMBLING",
                       "NONVIOLENT" = "OBSCENITY",
                       "NONVIOLENT" = "PUBLIC INDECENCY",
                       "NONVIOLENT" = "INTERFERENCE WITH PUBLIC OFFICER",
                       "NONVIOLENT" = "PUBLIC PEACE VIOLATION",
                       "NONVIOLENT" = "NON-CRIMINAL",
                       "OTHER" = "OTHER OFFENSE",
                       "SEX" = "HUMAN TRAFFICKING",
                       "SEX" = "CRIMINAL SEXUAL ASSAULT",
                       "SEX" = "SEX OFFENSE",
                       "SEX" = "CRIM SEXUAL ASSAULT",
                       "SEX" = "PROSTITUTION",
                       "TRESSPASS" = "CRIMINAL TRESPASS",
                       "VIOLENT" = "KIDNAPPING",
                       "VIOLENT" = "WEAPONS VIOLATION",
                       "VIOLENT" = "OFFENSE INVOLVING CHILDREN"
    ),
    crime_type = fct_recode(crime,
                            "VIOLENT" = "SEX",
                            "VIOLENT" = "ARSON",
                            "VIOLENT" = "ASSAULT",
                            "VIOLENT" = "HOMICIDE",
                            "VIOLENT" = "VIOLENT",
                            "VIOLENT" = "BATTERY",
                            "NONVIOLENT" = "BURGLARY",
                            "NONVIOLENT" = "DAMAGE",
                            "NONVIOLENT" = "DRUG",
                            "NONVIOLENT" = "FRAUD",
                            "NONVIOLENT" = "MVT",
                            "NONVIOLENT" = "NONVIOLENT",
                            "NONVIOLENT" = "ROBBERY",
                            "NONVIOLENT" = "THEFT",
                            "NONVIOLENT" = "TRESSPASS",
                            "NONVIOLENT" = "OTHER"
    )
  )

  

crime_clean <- crime %>%
  mutate(
    Date = mdy_hms(Date),
    date = as.Date(Date)
  ) %>%
  group_by(beat, date) %>%
  summarise(count = n(), arrest = sum(Arrest == TRUE)) %>%
  ungroup()

beats <- crime_clean %>% distinct(beat)
dates <- crime_clean %>% distinct(date)
temp <- expand_grid(beats, dates) %>% arrange(beat)

model_data <- temp %>%
  left_join(crime_clean, by = c("beat", "date")) %>%
  mutate(count = replace_na(count, 0),
         arrest = replace_na(arrest, 0))

model_data <- model_data %>%
  mutate(day = wday(date, abbr = TRUE, label = TRUE),
         month = month(date, abbr = TRUE, label = TRUE),
         day = as_factor(day),
         month = as_factor(month))

model_data <- model_data %>%
  arrange(beat, date) %>%
  group_by(beat) %>%
  mutate(
    past_crime1 = lag(count),
    past_crime7 = roll_sum(count, n = 7, align = 'right', fill = NA),
    past_crime30 = roll_sum(count, n = 30, align = 'right', fill = NA)
  ) %>%
  ungroup()

model_data <- model_data %>%
  mutate(policing = sample(0:1, nrow(model_data), replace = TRUE),
         crime_trend = sample(0:1, nrow(model_data), replace = TRUE))

M <- model_data %>%
  select(count, past_crime1, past_crime7, past_crime30, policing, crime_trend) %>%
  cor(use = "complete.obs")

corrplot.mixed(M, order = "hclust", number.cex = 0.9)