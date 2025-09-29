#insert necessary packages
install.packages('tidyverse')
library(tidyverse)

#rename datasets
daily_activity <- dailyActivity_merged
hourly_steps <- hourlySteps_merged
sleep_day <- sleepDay_merged
weight_log <- weightLogInfo_merged

#clean data
colnames(daily_activity)
daily_activity <- daily_activity %>%
  mutate(activity_date = mdy(ActivityDate)) %>%
  distinct()

colnames(sleep_day)
sleep_day <- sleep_day %>%
  mutate(sleep_day = mdy_hms(SleepDay)) %>%
  distinct()

colnames(weight_log)
weight_log <- weight_log %>%
  mutate(date = mdy_hms(Date)) %>%
  distinct()

colnames(hourly_steps)
hourly_steps <- hourly_steps %>%
  mutate(
    activity_hour = parse_date_time(ActivityHour, orders = "mdY IMS p"),
    hour = hour(activity_hour)
  ) %>%
  distinct()

glimpse(hourly_steps)
head(hourly_steps$activity_hour)

#Summarise insights
daily_activity %>%
  summarise(
    avg_steps = mean(TotalSteps, na.rm=TRUE),
    avg_calories = mean(Calories, na.rm=TRUE),
    avg_active_minutes = mean(VeryActiveMinutes + FairlyActiveMinutes, na.rm=TRUE)
  )

daily_activity %>%
  summarise(percent_10k = mean(TotalSteps >= 10000) * 100)

sleep_day %>%
  summarise(
    avg_sleep_hours = mean(TotalMinutesAsleep, na.rm=TRUE) / 60
  )

daily_activity %>%
  mutate(weekday = wday(ActivityDate, label=TRUE)) %>%
  group_by(weekday) %>%
  summarise(avg_steps = mean(TotalSteps, na.rm=TRUE)) %>%
  arrange(desc(avg_steps))

daily_activity %>% 
  mutate(ActivityDate = mdy(ActivityDate))

hourly_steps %>%
  group_by(hour) %>%
  summarise(avg_steps = mean(StepTotal, na.rm=TRUE)) %>%
  arrange(hour)

#Visualisation
ggplot(daily_activity, aes(x=TotalSteps, y=Calories)) +
  geom_point(alpha=0.4, color="steelblue") +
  geom_smooth(method="lm", se=FALSE, color="red") +
  labs(title="Steps vs Calories Burned")

daily_activity %>%
  mutate(weekday = wday(ActivityDate, label=TRUE)) %>%
  group_by(weekday) %>%
  summarise(avg_steps = mean(TotalSteps, na.rm=TRUE)) %>%
  ggplot(aes(x=weekday, y=avg_steps, fill=weekday)) +
  geom_col(show.legend=FALSE) +
  labs(title="Average Steps by Day of Week", y="Avg Steps", x="Weekday")

hourly_steps %>%
  group_by(hour) %>%
  summarise(avg_steps = mean(StepTotal, na.rm=TRUE)) %>%
  ggplot(aes(x=hour, y=avg_steps)) +
  geom_line(color="purple", size=1.2) +
  scale_x_continuous(
    breaks = 0:23,
    labels = function(x) paste0(ifelse(x == 0, 12, ifelse(x > 12, x-12, x)), 
                                c("AM","AM","AM","AM","AM","AM","AM","AM","AM","AM","AM","PM",
                                  "PM","PM","PM","PM","PM","PM","PM","PM","PM","PM","PM","AM")[x+1])
  ) +
  labs(title="Average Steps by Hour of Day", x="Hour of Day", y="Average Steps")

sleep_day <- sleep_day %>%
  mutate(SleepDay = mdy_hms(SleepDay))

head(sleep_day$SleepDay)
class(sleep_day$SleepDay)

sleep_day %>%
  mutate(date = as_date(SleepDay)) %>%
  group_by(date) %>%
  summarise(hours_asleep = mean(TotalMinutesAsleep)/60) %>%
  ggplot(aes(x=date, y=hours_asleep)) +
  geom_line(color="darkgreen") +
  labs(title="Sleep Duration Over Time", x="Date", y="Hours Asleep")


