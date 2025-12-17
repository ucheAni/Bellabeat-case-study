#' ---
#' title: 'Bellabeat Case study: How can a wellness company play it smart?'
#' ---
#' ## Introduction
#' Bellabeat is a women-focused wellness technology company founded in 2013. The company designs beautifully crafted smart wellness devices such as the Leaf tracker, Time watch, and Spring smart water bottle that connect to the Bellabeat app, which provides insights into activity, sleep, stress, menstrual cycle, and mindfulness habits.
#' it is a data-driven, health-focused brand empowering women to understand and improve their daily wellness.
#' 
#' ## Business Task
#' Bellabeat wants to understand how consumers use smart wearable devices so it can identify opportunities to strengthen its marketing strategy for one of its products. Public smart-device data from 30 people will be analysed to uncover patterns in daily activity, sleep, and device engagement.
#' The goal will be to find trends that exist in smart device usage, how these trends might apply specifically to Bellabeat customers and how these insights can inform Bellabeat’s marketing strategy for the product I choose (e.g Leaf, Time, or Spring).
#' The insights will be compiled into a report that includes analysis, visualisations, and recommendations for Bellabeat leadership.
#' 
#' ## The dataset
#' The primary dataset is the Fitbit Fitness Tracker Data, a public dataset available on Kaggle with data on the daily activity, sleep, steps, and other metrics from 30 Fitbit users
#' It contains multiple CSV files in wide format containing minute-level and daily-level data on total steps, activity intensity minutes, sleep duration and patterns, calories burned, heart rate and sedentary behavior
#' Bellabeat does not provide internal customer data for this case study. The Fitbit dataset is a suitable proxy to understand general wearable-device behavior that can be applied to Bellabeat users.
#' 
#' ### Limitations
#' * It is a small sample and may not represent global wearable-device users and 
#' * It has pretty limited demographic info (no segmentation by age or lifestyle)
#' * Some data were inconsistently recorded across users
#' * It is an older dataset usage patterns may not reflect current trends
#' 
#' ## Setting up my environment
#' Notes: setting up my R environment by loading some packages
#' 
## ----installing & loading environment--------------------------------------------------------
install.packages("tidyverse")
install.packages("hms")

## ----message=FALSE, warning=FALSE------------------------------------------------------------
library(tidyverse)
library(hms)

#' 
#' 
#' Uploading the files, I will be working with 4 of them
#' 
## ----loading the files, message=FALSE, warning=FALSE-----------------------------------------
daily_activity <- read_csv("dailyActivity_merged.csv")
heartrate <- read_csv("heartrate_seconds_merged.csv")
hourly_steps <- read_csv("hourlySteps_merged.csv")
hourly_Calories <- read_csv("hourlyCalories_merged.csv")

#' 
#' Exploring the csv files, one at a time
#' 
## --------------------------------------------------------------------------------------------
head(daily_activity)
head(heartrate)
head(hourly_steps)
head(hourly_Calories)

#' 
#' 
#' Checking for duplicates
#' 
## ----duplicates------------------------------------------------------------------------------
sum(duplicated(daily_activity))
sum(duplicated(heartrate))
sum(duplicated(hourly_steps))
sum(duplicated(hourly_Calories))

#' 
#' checking for missing values
#' 
## --------------------------------------------------------------------------------------------
colSums(is.na(daily_activity))
colSums(is.na(heartrate))
colSums(is.na(hourly_steps))
colSums(is.na(hourly_Calories))

#' 
## ----exploring the structures----------------------------------------------------------------
str(daily_activity)
str(heartrate)
str(hourly_steps)
str(hourly_Calories)

#' 
#' checking the number of individuals from the Id
#' 
## --------------------------------------------------------------------------------------------
n_distinct(daily_activity$Id)
n_distinct(heartrate$Id)
n_distinct(hourly_steps$Id)
n_distinct(hourly_Calories$Id)

#' 
#' Analysing the data;
#' Changing the datatype of the date from a string to a proper date format and assigning the days of the week to the dates.
#' 
## --------------------------------------------------------------------------------------------
daily_activity <- daily_activity%>%
  mutate(date = as.Date(mdy(ActivityDate)),
         numeric_day = wday(date, week_start = 1),
         day_week = factor(numeric_day, 
                           levels = 1:7, labels = c("Monday", "Tuesday","Wednesday",
                                                    "Thursday", "Friday", "Saturday",
                                                    "Sunday")))

#' 
#' Analysing the average daily steps;
#' 
## --------------------------------------------------------------------------------------------
average_daily <- daily_activity%>%
  group_by(day_week)%>%
  summarise(
    avg_steps = mean(TotalSteps))

#' 
#' Visualising the data
#' 
## ----plotting the average steps done on the days of the week---------------------------------
ggplot(data=average_daily, aes(x= day_week, y= avg_steps)) +geom_col(fill = "steelblue") + 
  labs(title="Average step count per day", x="Weekday", y="Step count")

#' 
#' From the chart, it can be seen that the most steps are done on Wednesdays with Mondays and Saturdays following closely.
#' The least steps are done on Tuesdays and Sundays(which would normally be a rest day).
#' 
## --------------------------------------------------------------------------------------------
minutes_comparison <- daily_activity%>%
   group_by(ActivityDate)%>%
   summarise(
     avg_VeryActive = mean(VeryActiveMinutes), avg_FairlyActive = mean(FairlyActiveMinutes),
     avg_LightlyActive = mean(LightlyActiveMinutes), avg_Sedentary = mean(SedentaryMinutes))
ggplot(data = minutes_comparison, aes (x = ActivityDate)) +
  geom_bar(aes(y= avg_Sedentary, fill = "SedentaryMinutes"), stat = "identity") +
  geom_bar(aes(y= avg_LightlyActive, fill = "LightlyActive"), stat = "identity") +
  geom_bar(aes(y= avg_FairlyActive, fill = "FairlyActive"), stat = "identity") +
  geom_bar(aes(y= avg_VeryActive, fill = "Very Active"), stat = "identity")+
  labs(
    title= "Mean Activities per Days",
    x= "Date",
    y= "Minutes"
  ) + 
  scale_fill_manual(values = c("SedentaryMinutes" = "lightblue", "LightlyActive" = "lightyellow", "FairlyActive" = "lightgreen", "Very Active" = "#CC79A7"))+
  theme(axis.text.x= element_text(angle = 45, hjust= 1))

#' 
#' There's quite a lot of sedentary minutes daily from the graph and this could be a good marketing opportunity.
#' 
#' Comparing the steps to Calories
#' 
## --------------------------------------------------------------------------------------------
ggplot(data = daily_activity, aes(x=TotalSteps, y= Calories)) + geom_point() + labs(title = "Steps Vs Calories", x= "Steps", y= "Calories")

#' 
#' As expected, it can be seen that there is a positive correlation between steps and calories ie more steps in means more calories being burned.
#' 
#' Next up I shall be analysing the heartrate data
#' 
#' Adding a new column that changes the datatype of the "Time" column 
#' 
## --------------------------------------------------------------------------------------------
heartrate <- heartrate%>%
  mutate(
    datetime = mdy_hms(Time),
    date = as.Date(datetime),
    time = format(datetime, "%H:%M:%S")
  )

#' 
#' 
#' Converting time from a string
#' 
## --------------------------------------------------------------------------------------------
heartrate <- heartrate %>%
  mutate(
    time = hms::as_hms(time)
    )

#' 
#' Grouping the time of the day by periods
#' 
## --------------------------------------------------------------------------------------------
heartrate$time <- as_hms(heartrate$time)
heartrate<- heartrate%>%
  mutate(
    period= factor(
      case_when(
      time >= as_hms("05:00:00") & time < as_hms("12:00:00") ~ "morning",
      time >= as_hms("12:00:00") & time < as_hms("17:00:00") ~ "afternoon",
      time >= as_hms("17:00:00") & time < as_hms("22:00:00") ~ "night",
      TRUE ~ "bedtime"
    ), 
    levels = c("morning", "afternoon", "night", "bedtime")
  )
  )

#' 
#' Checking the mean heartrate for the period of the day
#' 
## --------------------------------------------------------------------------------------------
heart_rate <- heartrate%>%
  group_by(period)%>%
  summarise(avg_hr = mean(Value))
ggplot(data = heart_rate, aes(x=period, y= avg_hr))+geom_col(fill = "steelblue") + labs(title = "Heartrate V Period", x= "period of day", y = "Mean heartrate")

#' 
#' From the graph it can be seen that the most heart rates tend to be in the afternoon with the lowest being during bedtime.
#' 
#' Next, I shall be analysing the hourly steps and hourly Calories data, during exploration I discovered that both datasets have the exact same entries and observations in the Id and ActivityHour columns and so I would be joining both datasets
#' 
## --------------------------------------------------------------------------------------------
Steps_n_Cal <- inner_join(hourly_steps, hourly_Calories, by = c("Id", "ActivityHour"))

#' 
#' 
#' Separating the Time and date in different columns
#' 
## --------------------------------------------------------------------------------------------
Steps_n_Cal <- Steps_n_Cal%>%
  mutate(
    datetime = mdy_hms(ActivityHour),
    date = as.Date(datetime),
    time = format(datetime, "%H:%M:%S")
  )

#' 
#' Analysing the time of the day when people take the most steps on the average
#' 
## --------------------------------------------------------------------------------------------
Steps_n_Calories <- Steps_n_Cal%>%
  select(-ActivityHour,-datetime)%>%
  group_by(time)%>%
  summarise(avg_steps = mean(StepTotal))
ggplot(data = Steps_n_Calories, aes(x=time, y= avg_steps))+geom_point() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) + labs(title= "Step count at time of the day", x= "Time", y="Mean Steps")

#' 
#' To show the trend line;
#' 
## --------------------------------------------------------------------------------------------
Steps_n_Cal$time <- as.POSIXct(Steps_n_Cal$time, format = "%H:%M:%S")
Steps_n_Calories <- Steps_n_Cal%>%
  mutate(hour = hour(time))

average_steps <- Steps_n_Calories%>%
  select(-ActivityHour,-datetime)%>%
  group_by(hour)%>%
  summarise(avg_steps = mean(StepTotal))

ggplot(data = average_steps, aes(x=hour, y= avg_steps))+
  geom_point() + geom_smooth(method = "loess", colour = "red")  + 
   scale_x_continuous(breaks = seq(0, 23, by = 1)) +
  labs(title= "Step count at time of the day", x= "Time", y="Mean Steps")

#' 
#' Quite obvious on the average most steps are done by 1200hrs and 1900hrs which might be a case of lunch breaks and close of work  respectively.
#' The most steps are between 0900hrs and 1900hrs
#' 
#' 
#' 
#' ## Recommendation
#' 
#' During the analysis of the dataset, several trends were identified. These insights were used to form conclusions and generate the recommendations below:
#' 
#' **Higher step counts were observed on Mondays, Wednesdays, and Saturdays.** 
#' This presents a good opportunity for Bellabeat to market its Spring water bottle and Leaf products. The Spring can help users stay hydrated during active days, while the Leaf can help them monitor their daily step count.
#' 
#' **The dataset showed a high number of sedentary minutes.** 
#' Bellabeat could use this insight to encourage users to incorporate more movement into their routines and promote the Leaf as a tool for tracking overall wellness and inactivity levels.
#' 
#' **An increase in steps corresponded with higher calories burned.** 
#' Highlighting this relationship to users could motivate them to increase their physical activity to achieve better fitness outcomes.
#' 
#' **Heart rate peaks were recorded in the afternoon.** 
#' Bellabeat could market the Leaf and Spring products as tools for monitoring stress and hydration, helping users maintain healthy heart rate levels throughout the day.
#' 
#' ## Summary
#' 
#' **The findings indicate several marketing opportunities for Bellabeat. With targeted and strategic messaging based on user activity patterns, there is strong potential for increased product engagement and conversion.**
#' 
#' 
#' 
