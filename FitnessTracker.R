install.packages('tidyverse')
install.packages('lubridate')
install.packages('tidyr')
install.packages('dplyr')
install.packages('ggplot2')


library(tidyverse)
library(lubridate)
library(tidyr)
library(dplyr)
library(ggplot2)



#importing csvs

activityData <- read.csv("./Bellabeat Data/dailyActivity_merged.csv")
caloriesData <- read.csv("Bellabeat Data/hourlyCalories_merged.csv")
intensitiesData <- read.csv("Bellabeat Data/hourlyIntensities_merged.csv")
sleepData <- read.csv("Bellabeat Data/sleepDay_merged.csv")
weightData <- read.csv("Bellabeat Data/weightLogInfo_merged.csv")
stepsData <- read.csv("Bellabeat Data/dailySteps_merged.csv")

#checking the problems with the data

str(activityData)
str(caloriesData)
str(intensitiesData)
str(sleepData)
str(weightData)
str(StepsData)

# it can be seen that date field is in character datatype which can make our analysis a bit difficult so we have to change this into timestamp

#activity timestamp data transformation
activityData$ActivityDate = as.POSIXct(activityData$ActivityDate,format="%m/%d/%Y",tz=Sys.timezone())
activityData$date <- format(activityData$ActivityDate,format = "%m/%d/%y")

#calories timestamp data transformation

caloriesData$ActivityHour = as.POSIXct(caloriesData$ActivityHour,format="%m/%d/%Y %I:%M:%S %p",tz=Sys.timezone())
caloriesData$time <- format(caloriesData$ActivityHour,format = "%H:%M:%S")
caloriesData$date <- format(caloriesData$ActivityHour,format = "%m/%d/%y")

#intensities timestamp data transformation

intensitiesData$ActivityHour = as.POSIXct(intensitiesData$ActivityHour,format="%m/%d/%Y %I:%M:%S %p",tz=Sys.timezone())
intensitiesData$date = format(intensitiesData$ActivityHour,format = "%m/%d/%y")
intensitiesData$time = format(intensitiesData$ActivityHour,format = "%H:%M:%S")

#sleep timestamp data transformation

sleepData$SleepDay = as.POSIXct(sleepData$SleepDay,format = "%m/%d/%Y %I:%M:%S %p", tz = Sys.timezone())
sleepData$date = format(sleepData$SleepDay,format = "%m/%d/%y")

#Steps timestamp data transformation

stepsData$ActivityDay = as.POSIXct(stepsData$ActivityDay,format = "%m/%d/%Y", tz = Sys.timezone())
stepsData$date = format(stepsData$ActivityDay,format = "%m/%d/%y")
head(stepsData)

#Weight timestamp data transformation

weightData$Date = as.POSIXct(weightData$Date,format = "%m/%d/%Y  %I:%M:%S %p", tz=Sys.timezone())
weightData$date = format(weightData$Date,format="%m/%d/%y")
weightData$time = format(weightData$Date,format = "%H:%M:%S")

#After transformation we can explore the data

n_distinct(activityData$Id)
n_distinct(caloriesData$Id)
n_distinct(intensitiesData$Id)
n_distinct(sleepData$Id)
n_distinct(weightData$Id)

#There are 33 participants in the activity, calories, and intensities datasets, 24 participants in the sleep dataset, 
# and only 8 participants in the weight dataset. Since the weight dataset includes data from just 8 individuals, it is not sufficient to draw meaningful 
#conclusions or make reliable recommendations.

#Now, let’s take a look at the summary statistics for these datasets.

#activity
activityData %>% select(TotalSteps,TotalDistance,SedentaryMinutes,Calories) %>% summary()

#exploring total number of active minutes per category

activityData %>% select(VeryActiveMinutes,FairlyActiveMinutes,LightlyActiveMinutes) %>% summary()



#Calories
caloriesData %>% select(Calories) %>% summary()

#Intensities
intensitiesData %>% select(TotalIntensity) %>% summary()

#SleepData
sleepData %>% select(TotalSleepRecords,TotalMinutesAsleep,TotalTimeInBed) %>% summary()

#Weight
weightData %>% select(WeightKg,BMI) %>% summary()

#Steps
stepsData %>% select(StepTotal) %>% summary()

#Key Insights from the Summary:
  
  # -The average sedentary time is about 991 minutes (roughly 16 hours), which is quite high and should ideally be reduced.

  # -Most participants fall into the lightly active category.

  # -On average, participants sleep once per day for around 7 hours.

  # -The average daily step count is 7,638, which is slightly below the level associated with significant health benefits.
    #According to CDC research, walking 8,000 steps per day is linked to a 51% lower risk of death from all causes, while 12,000 steps per day reduces that risk by 65% compared to only 4,000 steps.

#Merging Data

#before data visualization, we will merge sleep and activity dataset with respect to columns id and date.

combinedData <- merge(sleepData,activityData,by=c('Id','date'))
head(combinedData)

head(stepsData)

#Visualization
#total steps vs total calories



ggplot(combinedData, aes(x = TotalSteps, y = Calories)) +
  geom_point(color = "#2E86C1", size = 1, alpha = 0.9) +  
  geom_smooth(method = "lm", se = TRUE, color = "#E74C3C", size = 1) +  
  theme_minimal(base_size = 14) +  
  labs(
    title = "Relationship between calories and total steps",
    subtitle = "Scatter plot with regression line and confidence interval",
    x = "Total Steps",
    y = "Calories"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 16, color = "#2C3E50"),
    plot.subtitle = element_text(size = 12, color = "#34495E"),
    panel.grid.minor = element_blank()
  )

# The graph between calories and total steps shows positive correlation

#total minutes asleep vs total time in bed

ggplot(sleepData, aes(x = TotalMinutesAsleep, y = TotalTimeInBed)) +
  geom_point(color = "#2E86C1", size = 0.7, alpha = 0.9) +  # scatter points
  geom_smooth(method = "lm", se = TRUE, color = "#E74C3C", size = 0.7) +  # correlation line (linear regression)
  theme_minimal(base_size = 14) +  # clean, modern theme
  labs(
    title = "Relationship between minutes asleep and total time in bed",
    subtitle = "Scatter plot with regression line and confidence interval",
    x = "Minutes asleep",
    y = "Total time in bed",
    caption = "Data: Sleep"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 16, color = "#2C3E50"),
    plot.subtitle = element_text(size = 12, color = "#34495E"),
    panel.grid.minor = element_blank()
  )

#Since Total Minutes Asleep and Total Time in Bed show a linear relationship, encouraging users to go to bed on time—such as through sleep reminders—could help improve their overall sleep.

#total intensities vs time

intensitiesGrouped <- intensitiesData %>%
  group_by(time) %>%
  drop_na() %>%
  summarise(average_total_intensities = mean(TotalIntensity))




ggplot(intensitiesGrouped, aes(x = time, y = average_total_intensities)) +
  geom_col(fill = "red", color = "white", width = 0.7, alpha = 0.9) +  
  geom_text(aes(label = round(average_total_intensities, 1)), 
            vjust = -0.3, size = 3, color = "#2C3E50") + 
  theme_minimal(base_size = 10) +
  labs(
    title = "Average Total Intensities by Time",
    subtitle = "Mean total intensity levels across different time periods",
    x = "Time of Day",
    y = "Average Total Intensity"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 18, color = "#2C3E50", hjust = 0.5),
    plot.subtitle = element_text(size = 12, color = "#636e72", hjust = 0.5),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 9),
    axis.text.y = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),  
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "#ecf0f1"),
    axis.title = element_text(size = 10, color = "#2C3E50")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))  

#The chart shows that users are most active between 5 p.m. and 7 p.m., likely after work hours. Bellabeat can use this insight to send motivational notifications during this time to encourage users to exercise or stay active.

#total minutes asleep vs sedentary

ggplot(combinedData, aes(x = SedentaryMinutes, y = TotalMinutesAsleep)) +
  geom_point(color = "#2E86C1", size = 0.8, alpha = 0.9) +  # scatter points
  geom_smooth(method = "lm", se = TRUE, color = "#E74C3C", size = 0.7) +  
  theme_minimal(base_size = 14) +  # clean, modern theme
  labs(
    title = "Relationship between minutes asleep and sedentary minutes",
    subtitle = "Scatter plot with regression line and confidence interval",
    x = "Minutes asleep",
    y = "Sedentary Minutes",
   
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 16, color = "#2C3E50"),
    plot.subtitle = element_text(size = 12, color = "#34495E"),
    panel.grid.minor = element_blank()
  )

#From the following graph, we can infer that users who spend more time in a sedentary state tend to sleep fewer minutes.

#daily steps vs bmi

head(stepsData)
head(weightData)

str(stepsData)
str(weightData)

combinedBmiandStepsData <- merge(stepsData,weightData,by=c('Id','date'))
head(combinedWeightandIntensitiesData)

ggplot(combinedWeightandIntensitiesData, aes(x = StepTotal, y = BMI)) +
  geom_point(color = "red", alpha = 0.7, size = 0.9) +
  geom_smooth(method = "lm", color = "#1f78b4", se = TRUE) +
  labs(
    title = "Relationship between Body Mass Index and total steps",
    x = "StepTotal",
    y = "BMI"
  ) +
  theme_minimal()
# The graph suggests that individuals who take more than 10,000 steps per day generally have a healthier body mass index (BMI). Based on this insight, the app could encourage users to maintain a consistent daily step count to support better health.


#Recommendations for bellabeat users

#1. The results showed that taking more steps helps burn calories. Bellabeat can use this insight to offer daily step tracking and diet plans that help users manage their calorie intake
#2. With the help of in app notifications bellabeat app can help users by providing a sleeping routine and help reduce sendatary time  to help improve quality of sleep.
#3. The chart indicates that users tend to be most active between 5 p.m. and 7 p.m. This suggests that many prefer engaging in physical activities—such as going to the gym or taking walks—after work hours.
    #Based on this insight, the Bellabeat app could send motivational notifications during this period to encourage users to stay active.
#4. Lastly, Bellabeat should help users maintain a healthy body mass index by sending personalized recommendations for activities such as walking, running, or swimming.

