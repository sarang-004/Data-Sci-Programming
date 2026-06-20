install.packages(c("hms", "dplyr", "magrittr", "tidyverse", "scales", "lubridate", "viridis", "RcppRoll", "MASS", "modelr", "corrplot"))
library(dplyr) 
library(magrittr) 
library(tidyverse) 

crime_raw <- read.csv("C:/Users/Sarang/Downloads/Copy of Crimes_-_One_year_prior_to_present - Crimes_-_One_year_prior_to_present.csv") 
set.seed(123) 

names(crime_raw)<-str_to_lower(names(crime_raw)) %>% 
  str_replace_all(" ","_") %>% 
  str_replace_all("__","_") %>% 
  str_replace_all("#","_num") 

print(head(crime_raw)) 
print(str(crime_raw)) 
print(summary(crime_raw)) 
crime_raw <- crime_raw %>% 
  mutate(arrest = if_else(arrest == "true" | arrest == "TRUE", 1, 0)) 

crime_raw %>% 
  group_by(case.) %>% 
  mutate(count=n()) %>% 
  filter(count>1) 

names(crime_raw)


crime_no_dup<-filter(distinct(crime_raw,case.,.keep_all=TRUE)) 

crime_no_dup %>% 
  group_by(case.) %>% 
  summarize(count=n()) %>% 
  filter(count>1) 
crime_no_dup <- crime_no_dup %>% 
  mutate(date..of.occurrence = mdy_hms(date..of.occurrence)) 

library(lubridate)
library(hms)

crime_clean <- crime_no_dup %>%
  mutate(
    time = hms::as.hms(hour(date..of.occurrence) * 3600 + minute(date..of.occurrence) * 60),
    date = date(date..of.occurrence),
    time_group = cut(
      as.numeric(time),
      breaks = c(0, 6*3600, 12*3600, 18*3600, 24*3600 - 1),
      labels = c("00-06", "06-12", "12-18", "18-00"),
      include.lowest = TRUE
    )
  )

crime_clean %>% dplyr::select(case., date..of.occurrence, date, time, time_group) 

crime_clean %>% group_by(time_group) %>% summarize(count=n()) 

crime_clean <- crime_clean %>% 
  mutate( 
    day=wday(date,label=TRUE,abbr=TRUE), 
    month=month(date,label=TRUE,abbr=TRUE) 
  ) 

crime_clean %>% dplyr::select(case., date..of.occurrence, day, month) 

(t <- crime %>%
    group_by(primary_description) %>%
    summarise(count = n()) %>%
    arrange(desc(count))) 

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
                       "TRESPASS" = "CRIMINAL TRESPASS",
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

crime_clean %>% 
  group_by(crime) %>% 
  summarize(count=n()) %>% 
  arrange(desc(count)) 

library(scales) 

crime_clean %>%  
  group_by(crime) %>% 
  summarise(count=n()) %>% 
  ggplot(aes(x = reorder(crime,count), y = count)) + 
  geom_bar(stat = "identity", fill = "#756bb1") + 
  labs(x ="Crimes", y = "Number of crimes", title = "Crimes in Chicago") +  
  scale_y_continuous(label = comma) + 
  coord_flip() 

library(tidyverse)
library(lubridate)
library(hms)

crime_clean <- crime_raw %>%
  mutate(
    datetime = mdy_hms(`date..of.occurrence`),
    date = as.Date(datetime),
    time = hms::as.hms(hour(datetime) * 3600 + minute(datetime) * 60),
    time_group = cut(
      as.numeric(time),
      breaks = c(0, 6*3600, 12*3600, 18*3600, 24*3600 - 1),
      labels = c("00-06", "06-12", "12-18", "18-00"),
      include.lowest = TRUE
    ),
    day = wday(date, label = TRUE, abbr = TRUE),
    month = month(date, label = TRUE, abbr = TRUE)
  )

crime_clean %>%
  ggplot(aes(x = time_group)) +
  geom_bar(fill = "hotpink2") +
  labs(x = "Time of day", y = "Number of crimes", title = "Crimes by Time of Day") +
  theme_minimal()

crime_clean %>%
  ggplot(aes(x = day)) +
  geom_bar(fill = "lightpink2") +
  labs(x = "Day of week", y = "Number of crimes", title = "Crimes by Day of Week") +
  theme_minimal()

crime_clean %>%
  ggplot(aes(x = month)) +
  geom_bar(fill = "lightblue4") +
  labs(x = "Month", y = "Number of crimes", title = "Crimes by Month") +
  theme_minimal()

library(viridis) 
library(scales) 

crime_clean <- crime_clean %>%
  mutate(
    crime = fct_recode(primary.description,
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
                       "TRESPASS" = "CRIMINAL TRESPASS",
                       "VIOLENT" = "KIDNAPPING",
                       "VIOLENT" = "WEAPONS VIOLATION",
                       "VIOLENT" = "OFFENSE INVOLVING CHILDREN"
    )
  )

crime_clean %>% 
  group_by(crime,time_group) %>% 
  summarise(count=n()) %>% 
  ggplot(aes(x=crime, y=time_group)) + 
  geom_tile(aes(fill=count)) + 
  labs(x="Crime", y = "Time of day", title="Theft occurs most often between noon and 6pm") + 
  scale_fill_viridis_c("Number of Crimes",label=comma) + 
  coord_flip() 

crime_clean %>% 
  group_by(crime,day) %>% 
  summarise(count=n()) %>% 
  ggplot(aes(x=crime, y=day)) + 
  geom_tile(aes(fill=count)) + 
  labs(x="Crime", y = "Day of week", title="Battery is more prevelant on Sundays") + 
  scale_fill_viridis_c("Number of Crimes",label=comma) + 
  coord_flip() 

crime_clean %>% 
  group_by(crime,month) %>% 
  summarise(count=n()) %>% 
  ggplot(aes(x=crime, y=month)) + 
  geom_tile(aes(fill=count)) + 
  labs(x="Crime", y = "Month of year", title="Summer is popular for crimes") + 
  scale_fill_viridis_c("Number of Crimes",label=comma) + 
  coord_flip() 


crime_agg <- crime_clean %>%
  group_by(crime, arrest, beat, date, x.coordinate, y.coordinate, time_group, day, month) %>%
  summarise(count = n(), .groups = "drop") %>%
  arrange(desc(count)) 
crime_agg %>% 
  ungroup() %>% 
  summarize(count_beats=n_distinct(beat), 
            count_date=n_distinct(date)) 

(beats <- crime_agg %>% 
    ungroup() %>% 
    distinct(beat) %>% 
    arrange(beat)) 

(dates <- crime_agg %>% 
    ungroup() %>% 
    distinct(date) %>% 
    arrange(date)) 

(temp <- expand_grid(beats, dates) %>% 
    arrange(beat)) 

(model_data <- crime_agg %>% 
    ungroup() %>% 
    group_by(beat,date) %>% 
    summarize(count=sum(count,na.rm=TRUE), 
              arrest=sum(as.numeric(arrest)-1,na.rm=TRUE))) 

model_data <- temp %>% 
  left_join(model_data, by = c("beat", "date")) %>% 
  mutate( 
    arrest = replace_na(arrest, 0), 
    count = replace_na(count, 0) 
  ) 

model_data <- model_data %>% 
  mutate( 
    day = wday(date, abbr = TRUE, label = TRUE), 
    month = month(date, abbr = TRUE, label = TRUE), 
    day = as_factor(day), 
    month = as_factor(month) 
  ) 

library(RcppRoll) 

(model_data <- model_data %>% 
    ungroup() %>% 
    arrange(beat,date) %>% 
    group_by(beat) %>% 
    mutate( 
      past_crime1=lag(count), 
      past_crime7=roll_sum(count, n = 7, align = 'right', fill=NA))) 

(model_data <- model_data %>% 
    mutate(past_crime30=roll_sum(count, n = 30, align = 'right', fill=NA))) 

(model_data <- model_data %>%  
    mutate( 
      past_crime1 = if_else(is.na(past_crime1),mean(past_crime1,na.rm = TRUE),past_crime1), 
      past_crime7 = if_else(is.na(past_crime7),mean(past_crime7,na.rm = TRUE),past_crime7), 
      past_crime30 = if_else(is.na(past_crime30), mean(past_crime30,na.rm = 
                                                         TRUE),past_crime30)) 
) 

(model_data <- model_data %>% 
    mutate( 
      past_arrest30=roll_sum(arrest, n = 30, align = 'right', fill=NA), 
      past_arrest30 = if_else(is.na(past_arrest30), mean(past_arrest30,na.rm = 
                                                           TRUE),past_arrest30) 
    )) 

(model_data <- model_data %>% 
    mutate(policing=if_else(past_crime30 == 0, 0, past_arrest30/past_crime30))) 

(model_data <- model_data %>% 
    mutate(crime_trend = if_else(past_crime30 == 0, 0, past_crime7/past_crime30))) 

(model_data <- model_data %>% 
    mutate(season=fct_recode(month, 
                             "spring"="Mar", 
                             "spring"="Apr", 
                             "spring"="May", 
                             "summer"="Jun", 
                             "summer"="Jul", 
                             "summer"="Aug", 
                             "fall"="Sep", 
                             "fall"="Oct", 
                             "fall"="Nov", 
                             "winter"="Dec", 
                             "winter"="Jan", 
                             "winter"="Feb" 
    ), 
    season=as_factor(season) 
    ) 
) 

model_data %>% 
  ungroup() %>% 
  dplyr::select(count, past_crime1, past_crime7, past_crime30, policing, crime_trend, day, 
                season) 

library(corrplot) 
M <- model_data %>%  
  ungroup() %>% 
  dplyr::select(count, past_crime1, past_crime7, past_crime30, policing, crime_trend) %>% 
  cor() 

corrplot.mixed(M, order = "hclust", number.cex = 0.9) 

library(modelr) 

(model_dat <- model_data %>%  
    ungroup() %>%  
    mutate(season_summer=if_else(season=='summer',1,0), 
           season_winter=if_else(season=='winter',1,0), 
           season_spring=if_else(season=='spring',1,0), 
           season_fall=if_else(season=='fall',1,0)) %>% 
    arrange(date)) 

preds_x <- model_matrix(model_dat,count ~ past_crime1 + past_crime7 + past_crime30 + 
                          policing + crime_trend + day + season_spring + season_summer + season_winter + season_fall 
                        + I(past_crime30^2) - 1) 

ids_mod<-model_dat %>% 
  dplyr::select(beat,date,count) 

ids_mod_filtered <- ids_mod %>%
  filter(row_number() %in% rownames(preds_x))


(modeling_data <- bind_cols(ids_mod_filtered, preds_x) %>%
    arrange(date) %>%
    rename(past_crime_sq = `I(past_crime30^2)`)
) 

inTrain<-c(1:floor(nrow(modeling_data)*0.90)) 
(training<-modeling_data[inTrain,]) 
(test<-modeling_data[-inTrain,]) 

mean(training$count) 
var(training$count) 

library(MASS) 

crime_nb <- glm.nb(count ~ past_crime1 + past_crime7 + past_crime30 + 
                     past_crime_sq + policing + crime_trend + 
                     daySun + dayMon + dayTue + dayWed + dayThu + dayFri + daySat + 
                     season_spring + season_summer + season_winter + season_fall, 
                   data = training) 

summary(crime_nb) 

pred_nb <- predict(crime_nb, newdata = test, type = "response") 

sqrt(mean((test$count - pred_nb)^2))