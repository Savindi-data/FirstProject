install.packages(c("tidyverse", "lubridate", "janitor", "readr", "ggplot2", "skimr"))
library(tidyverse)
library(lubridate)
library(janitor)
library(readr)
library(ggplot2)
library(skimr)
setwd("C:/Users/perer/Desktop/Cyclistic-Data")
getwd()
list.files()
list.files(pattern = "*.csv")

library(tidyverse)

# Read all .csv files and combine them into one dataframe
all_trips <- list.files(pattern = "*.csv") %>%
  map_df(read_csv)

glimpse(all_trips)

library(janitor)

all_trips <- clean_names(all_trips)

#Explore Dataset Structure

dim(all_trips)      # See number of rows and columns
colnames(all_trips) # See column names
head(all_trips)     # See first few rows

library(lubridate)

all_trips <- all_trips %>%
  mutate(
    started_at = ymd_hms(started_at),
    ended_at = ymd_hms(ended_at),
    ride_length = as.numeric(difftime(ended_at, started_at, units = "mins")),
    day_of_week = wday(started_at, label = TRUE, abbr = FALSE)
  )

#Remove the problematic columns

all_trips <- all_trips %>%
  filter(
    !is.na(ride_length),
    ride_length > 0,
    member_casual %in% c("member", "casual")
  )

# Some descriptive summary statistics

summary(all_trips)

#more focused insights

mean(all_trips$ride_length)       # average ride duration
median(all_trips$ride_length)     # median ride duration
max(all_trips$ride_length)        # longest ride
min(all_trips$ride_length)        # shortest ride (>0 only due to cleaning)

#Comparing members vs casual riders

all_trips %>%
  group_by(member_casual) %>%
  summarise(
    avg_duration = mean(ride_length),
    median_duration = median(ride_length),
    max_duration = max(ride_length),
    ride_count = n()
  )

#Investigate anomalies

# Find ride lengths under 1 minute or over 1440 minutes (24 hours)
outliers <- all_trips %>%
  filter(ride_length < 1 | ride_length > 1440)

View(outliers)

#Count how many are very short:
all_trips %>%
  filter(ride_length < 1) %>%
  count(member_casual)

#Count how many are very long:
all_trips %>%
  filter(ride_length > 1440) %>%
  count(member_casual)

#Visualize ride_length distribution
#Use a histogram to spot where most rides fall:
all_trips %>%
  ggplot(aes(x = ride_length)) +
  geom_histogram(binwidth = 5) +
  xlim(0, 100) +   # Zoom in to focus on typical rides
  labs(title = "Distribution of Ride Lengths", x = "Ride Length (minutes)", y = "Count")

#Calculate Percentage of Rides Between 1 and 60 Minutes
all_trips %>%
  summarise(
    total_rides = n(),
    rides_1_to_60 = sum(ride_length >= 1 & ride_length <= 60),
    percent_1_to_60 = (rides_1_to_60 / total_rides) * 100
  )

# Step 1: Count total rides by user type
total_by_type <- all_trips %>%
  group_by(member_casual) %>%
  summarise(total_rides = n())

# Step 2: Count rides between 1 and 60 minutes by user type
between_1_60_by_type <- all_trips %>%
  filter(ride_length >= 1, ride_length <= 60) %>%
  group_by(member_casual) %>%
  summarise(rides_1_to_60 = n())

# Step 3: Join both dataframes to calculate percentages
summary_by_type <- left_join(total_by_type, between_1_60_by_type, by = "member_casual") %>%
  mutate(
    percent_within_group = (rides_1_to_60 / total_rides) * 100
  )

# Step 4: Calculate total rides in 1–60 min range across all users
total_1_60 <- sum(summary_by_type$rides_1_to_60)

# Step 5: Add percentage out of all 1–60 min rides
summary_by_type <- summary_by_type %>%
  mutate(
    percent_of_all_1_to_60 = (rides_1_to_60 / total_1_60) * 100
  )

# Step 6: View the final result
summary_by_type

#My findings say that of all participants 95.4%, of all members 91.4% and of all casuals 97.7% belong in 1-60 minute category. Hence, Investigating those who don't belong in 1-60 category.

# Create a new dataframe of outliers
outliers <- all_trips %>%
  filter(ride_length < 1 | ride_length > 60)

# View first few rows
head(outliers)

# Summary of outliers
summary(outliers)

# Count of outliers by user type
outliers %>%
  group_by(member_casual) %>%
  summarise(count = n())

# Optionally: View rideable types or start/end station names for patterns
outliers %>%
  count(rideable_type, sort = TRUE)

outliers %>%
  count(start_station_name, sort = TRUE)

outliers %>%
  count(end_station_name, sort = TRUE)


# We can see that Casual riders are more likely to produce abnormal data — possibly due to:
# *Lack of experience or responsibility (e.g., not ending the ride properly)
# *GPS drift or unstructured dockless rides (esp. on electric bikes)
# *System errors (like failed trip completion)

#More freedom = more potential for outliers

#Electric bikes being most common aligns with casual users often choosing convenient/fast options.
#And the missing station names support that these rides may not be tracked reliably

#Proving the above theory by plots

#showing casuals generate significantly more anomalies.

library(ggplot2)

outliers %>%
  count(member_casual) %>%
  ggplot(aes(x = member_casual, y = n, fill = member_casual)) +
  geom_col() +
  labs(
    title = "Outliers by User Type",
    x = "User Type",
    y = "Number of Outlier Rides"
  ) +
  theme_minimal()

#proving electric bikes dominate the outlier category.

outliers %>%
  count(rideable_type) %>%
  ggplot(aes(x = rideable_type, y = n, fill = rideable_type)) +
  geom_col() +
  labs(
    title = "Outliers by Rideable Type",
    x = "Rideable Type",
    y = "Count of Outlier Rides"
  ) +
  theme_minimal()

#Explaing the missing start station names

outliers %>%
  mutate(start_station_missing = is.na(start_station_name)) %>%
  count(start_station_missing) %>%
  ggplot(aes(x = start_station_missing, y = n, fill = start_station_missing)) +
  geom_col() +
  scale_x_discrete(labels = c("No", "Yes")) +
  labs(
    title = "Missing Start Station Name in Outliers",
    x = "Is Start Station Missing?",
    y = "Number of Rides"
  ) +
  theme_minimal()





#Explaing the missing end station names

outliers %>%
  mutate(end_station_missing = is.na(end_station_name)) %>%
  count(end_station_missing) %>%
  ggplot(aes(x = end_station_missing, y = n, fill = end_station_missing)) +
  geom_col() +
  scale_x_discrete(labels = c("No", "Yes")) +
  labs(
    title = "Missing End Station Name in Outliers",
    x = "Is End Station Missing?",
    y = "Number of Rides"
  ) +
  theme_minimal()


#Based on the above insights, we decided to exclude rides shorter than 1 minute or longer than 60 minutes, as they likely reflect:Data inconsistencies, Improper usage behaviors, Lack of structure in casual rides. This helps improve the accuracy and representativeness of the analysis going forward.
#It is better to keep the original version and the version with removed data in CSVs. 

# Create a cleaned version of all_trips with ride_length between 1 and 60 minutes
all_trips_clean <- all_trips %>%
  filter(ride_length >= 1, ride_length <= 60)

#Checking whether it has worked

# Check the number of rows after filtering
nrow(all_trips_clean)

# Check the range of ride lengths
summary(all_trips_clean$ride_length)

# Save both versions to disk
write_csv(all_trips, "all_trips_original.csv")
write_csv(all_trips_clean, "all_trips_clean.csv")

#Checking my working directory
getwd()

#Move on with analysis

library(dplyr)
library(lubridate)

library(tidyverse)

# Load the cleaned dataset into a new object
cleaned_trips <- read_csv("all_trips_clean.csv")


# Summary of ride_length
summary(cleaned_trips$ride_length)

# Average and median ride length by user type
cleaned_trips %>%
  group_by(member_casual) %>%
  summarise(
    average_duration = mean(ride_length),
    median_duration = median(ride_length),
    number_of_rides = n()
  )

# Ride count by day of week and user type
cleaned_trips %>%
  group_by(member_casual, day_of_week) %>%
  summarise(number_of_rides = n()) %>%
  arrange(member_casual, day_of_week)

#1. Average and Median Ride Lengths
#Observed:“Casuals spend 15.1 minutes on average, members only 11.2 minutes.”
#This suggests that casual users ride longer per trip, perhaps because they’re riding for leisure or exploration, while members may use bikes more efficiently for commutes or errands.

#2. Ride Volume Comparison
#Observed: “Members are almost two times as casuals.”
#Members: 3,461,753
#Casuals: 1,877,989
#So members take about 1.84× more rides than casuals.

#3. Weekly Patterns
#Observed:“Casuals’ numbers are highest on weekends. Members’ numbers highest on weekdays.”
#Casuals peak on weekends, probably for fun/exercise.
#Members peak on weekdays, likely for routine or commute.

#4. Behavioral Interpretation
#Observed:“Casuals ride longer but less frequently, maybe once on a weekend.”
#“Members ride more frequently, probably short commutes across the week.”
#Members seem to incorporate cycling into their routine

#5. Business Strategy Recommendation
#Observed:“If the company could market the idea that making cycling part of your daily lifestyle is beneficial… it might convert casuals into members.”

#6.Suggestions
#Promoting weekday perks for casuals.
#Campaigns like “Cycle to Work” or “5-day Streak Rewards”.
#Discounted monthly memberships to test the lifestyle.

#Proving the insights with plots

# Load required libraries
library(tidyverse)
library(lubridate)

# Load cleaned data
all_trips_clean <- read_csv("all_trips_clean.csv")

# Convert started_at column to date-time format and extract date-related features
all_trips_clean <- all_trips_clean %>%
  mutate(
    started_at = ymd_hms(started_at),
    date = as_date(started_at),
    day_of_week = wday(started_at, label = TRUE, abbr = FALSE),
    month = month(started_at, label = TRUE, abbr = FALSE),
    hour = hour(started_at)
  )

#Visualizing usage patterns over the week

# Calculate percentages by day_of_week and member_casual
weekday_percent <- all_trips_clean %>%
  count(member_casual, day_of_week) %>%
  group_by(member_casual) %>%
  mutate(percent = n / sum(n) * 100)

# Bar chart
ggplot(weekday_percent, aes(x = day_of_week, y = percent, fill = member_casual)) +
  geom_col(position = "dodge") +
  labs(
    title = "Percentage of Rides by Day of the Week",
    x = "Day of the Week", y = "Percentage",
    fill = "User Type"
  ) +
  theme_minimal()

#Checking whether usage varies by month or season.

# Count rides per month and user type
monthly_trend <- all_trips_clean %>%
  count(member_casual, month)

# Line chart
ggplot(monthly_trend, aes(x = month, y = n, color = member_casual, group = member_casual)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Monthly Ride Trends by User Type",
    x = "Month", y = "Number of Rides",
    color = "User Type"
  ) +
  theme_minimal()


#Shows whether casuals ride more in evenings/weekends vs members in mornings.

hourly_trend <- all_trips_clean %>%
  count(member_casual, hour)

ggplot(hourly_trend, aes(x = hour, y = n, fill = member_casual)) +
  geom_col(position = "dodge") +
  labs(
    title = "Hourly Ride Distribution by User Type",
    x = "Hour of Day", y = "Number of Rides",
    fill = "User Type"
  ) +
  theme_minimal()


# Top 10 Start Stations
top_start_stations <- all_trips_clean %>%
  filter(!is.na(start_station_name)) %>%
  count(start_station_name) %>%
  arrange(desc(n)) %>%
  slice_head(n = 10)

# Pie chart
ggplot(top_start_stations, aes(x = "", y = n, fill = start_station_name)) +
  geom_col(width = 1) +
  coord_polar(theta = "y") +
  labs(title = "Top 10 Start Stations") +
  theme_void() +
  theme(legend.position = "right")

library(dplyr)

start_station_counts <- all_trips_clean %>%
  group_by(start_station_name, member_casual) %>%
  summarise(ride_count = n(), .groups = "drop") %>%
  group_by(start_station_name) %>%
  mutate(
    percent = round(ride_count / sum(ride_count) * 100, 2)
  ) %>%
  arrange(desc(ride_count))

head(start_station_counts, 10)


#Insight Review

#1. NA as start station (member: 645,056 / casual: 358,803)
#✔️ Valid Insight: Over 1 million rides have no recorded start station. That is a major data integrity issue. It's likely due to GPS errors, system glitches, or employee lapses in input. It’s reasonable to say the company should investigate and reduce such missing values, especially for members, which may affect internal performance metrics.

#2. Streeter Dr & Grand Ave – highest casual riders (41,235)
#✔️ Spot On: This is the single largest user base for casual rides, and significantly higher than any other member or casual group in properly named stations. Your suggestion that the company should study what makes this location attractive (e.g., near a tourist spot, beach, downtown, or event venue) is excellent. Then they can design campaigns to convert these users to members, such as discount offers or on-site sign-up booths.

#3. Michigan Ave & Oak St – lowest among top 10 (19,667)
#✔️ Good Catch: It has the lowest ride count among top 10, and mostly casual. It’s logical to recommend further study — maybe it’s harder to access, has poor bike availability, or is not well-maintained.

#Present These Insights Visually

library(dplyr)

# Create a summarized table of start station, user type, ride counts, and percentages
top_start_stations <- all_trips %>%
  group_by(start_station_name, member_casual) %>%
  summarise(ride_count = n(), .groups = "drop") %>%
  group_by(start_station_name) %>%
  mutate(percent = round(ride_count / sum(ride_count) * 100, 1)) %>%
  ungroup() %>%
  arrange(desc(ride_count)) %>%
  slice_head(n = 10)

library(ggplot2)

# Now plot the data
ggplot(top_start_stations, aes(x = reorder(start_station_name, ride_count), 
                               y = ride_count, fill = member_casual)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  labs(title = "Top 10 Start Stations by Ride Count and User Type",
       x = "Start Station",
       y = "Ride Count",
       fill = "User Type") +
  theme_minimal()

library(dplyr)

# Create a summarized table for end stations
top_end_stations <- all_trips %>%
  group_by(end_station_name, member_casual) %>%
  summarise(ride_count = n(), .groups = "drop") %>%
  group_by(end_station_name) %>%
  mutate(percent = round(ride_count / sum(ride_count) * 100, 1)) %>%
  ungroup() %>%
  arrange(desc(ride_count)) %>%
  slice_head(n = 10)

library(ggplot2)

ggplot(top_end_stations, aes(x = reorder(end_station_name, ride_count), 
                             y = ride_count, fill = member_casual)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  labs(title = "Top 10 End Stations by Ride Count and User Type",
       x = "End Station",
       y = "Ride Count",
       fill = "User Type") +
  theme_minimal()
