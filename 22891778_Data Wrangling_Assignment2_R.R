#BUSWDR Assignment 2
#Case Study: Analysing Road Accidents in Victoria, Australia
#Arnab Mitra Utsab
#ID: 22891778

###############################################################################


getwd()
list.files()

install.packages(c("tidyverse", "lubridate", "janitor"))

library(tidyverse)
library(lubridate)
library(janitor)

accident <- read_csv("accident.csv") %>% clean_names()
node     <- read_csv("node.csv") %>% clean_names()
person   <- read_csv("person.csv") %>% clean_names()
atmo     <- read_csv("atmospheric_cond.csv") %>% clean_names()

getwd()
list.files()

accident <- read_csv("accident.csv") %>% clean_names()
node     <- read_csv("node.csv") %>% clean_names()
person   <- read_csv("person.csv") %>% clean_names()
atmo     <- read_csv("atmospheric_cond.csv") %>% clean_names()

#Here I check, what if my files are working correctly or not
glimpse(accident)
glimpse(node)
glimpse(person)
glimpse(atmo)

##2
nrow(accident)
nrow(node)
nrow(person)
nrow(atmo)

#Tables Names:
#accident = accident-level info
#node = location info (linked to accidents)
#person = people involved (many per accident)
#atmo = weather conditions (many per accident)*/

#an accident-level dataset
#a person-level master dataset

names(accident)
names(node)
names(person)
names(atmo)

"accident_no" %in% names(accident)
"accident_no" %in% names(node)
"accident_no" %in% names(person)
"accident_no" %in% names(atmo)

#Also for node:

"node_id" %in% names(node)
"node_id" %in% names(accident)

##Weather table often has multiple rows per accident.So I create ONE row per accident:


atmo_summary <- atmo %>%
  group_by(accident_no) %>%
  summarise(
    atmosph_cond_all = paste(unique(atmosph_cond_desc), collapse = ", "),
    .groups = "drop"
  )

nrow(atmo)
nrow(atmo_summary)

##Now I build Build Accident-level dataset, This will be used for:
#1 speed zone analysis
#2time patterns
#3fatalities per crash
#4day-of-week
#5location analysis

acc_df <- accident %>%
  left_join(node, by = c("accident_no", "node_id")) %>%
  left_join(atmo_summary, by = "accident_no")

nrow(accident)
nrow(acc_df)

glimpse(acc_df)


#Now I build Person-level master dataset, This is for:
#1.age group analysis
#2.road user type
#3.helmet / seatbelt
#4.filtering 3000+ records


df <- person %>%
  left_join(accident, by = "accident_no") %>%
  left_join(node, by = c("accident_no", "node_id")) %>%
  left_join(atmo_summary, by = "accident_no")

nrow(person)
nrow(df)

glimpse(df)

#Sanity checks for duplicates
n_distinct(acc_df$accident_no)
n_distinct(df$accident_no)

#Save intermediate datasets
write_csv(acc_df, "accident_master.csv")
write_csv(df, "person_master.csv")

#Just For Test, If my dataset is perfectly working or not:
nrow(accident)
nrow(acc_df)
nrow(person)
nrow(df)


#3
#Missing value summary function (percent missing per column)
missing_report <- function(data) {
  data %>%
    summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
    pivot_longer(everything(), names_to = "column", values_to = "pct_missing") %>%
    filter(pct_missing > 0) %>%
    arrange(desc(pct_missing))
}

miss_acc <- missing_report(acc_df)
miss_person <- missing_report(df)

miss_acc
miss_person

##quick view of top 15 missing columns:

miss_acc %>% slice_head(n = 15)
miss_person %>% slice_head(n = 15)

#I Apply missing value handling to accident-level dataset

names(acc_df)

#Now impute accident dataset:

acc_df_clean <- acc_df %>%
  mutate(across(where(is.character), ~ replace_na(., "Unknown"))) %>%
  mutate(across(where(is.numeric), ~ if_else(is.na(.), median(., na.rm = TRUE), .)))

#Checking Missing Values:
missing_report(acc_df_clean) %>% slice_head(n = 15)

#Apply missing value handling to person-level dataset

df_clean <- df %>%
  mutate(across(where(is.character), ~ replace_na(., "Unknown"))) %>%
  mutate(across(where(is.numeric), ~ if_else(is.na(.), median(., na.rm = TRUE), .)))

missing_report(df_clean) %>% slice_head(n = 15) #Check

##Sanity check that row counts did not change
nrow(acc_df); nrow(acc_df_clean)
nrow(df); nrow(df_clean)

#Save Changed Version
write_csv(acc_df_clean, "accident_master_clean.csv")
write_csv(df_clean, "person_master_clean.csv")

missing_report(acc_df) %>% slice_head(n = 10)
missing_report(df) %>% slice_head(n = 10)


##4
#Inspect SPEED_ZONE values (find weird codes)
acc_df_clean %>%
  count(speed_zone, sort = TRUE) %>%
  print(n = 30)


acc_df_clean %>%
  count(speed_zone, sort = TRUE) %>%
  print(n = 30)

#Clean SPEED_ZONE into a new column

#Rule:
  
#If speed_zone is 777, 888, or 999 -> treat as missing (Unknown)
#Otherwise keep it as numeric

acc_df_clean <- acc_df_clean %>%
  mutate(
    speed_zone_clean = if_else(speed_zone %in% c(777, 888, 999), NA_real_, as.numeric(speed_zone))
  )
#Just For Checking
acc_df_clean %>%
  count(speed_zone_clean, sort = TRUE) %>%
  print(n = 20)


#Create speed categories (Low / Medium / High)
#Create a function (so I can mention used a reusable function in the report):

speed_class <- function(sz) {
  case_when(
    is.na(sz) ~ "Unknown",
    sz <= 50 ~ "Low Speed",
    sz >= 60 & sz <= 90 ~ "Medium Speed",
    sz >= 100 ~ "High Speed",
    TRUE ~ "Other"
  )
}

acc_df_clean <- acc_df_clean %>%
  mutate(speed_group = speed_class(speed_zone_clean))

#Check distribution:

acc_df_clean %>%
  count(speed_group, sort = TRUE)

#“Unknown” label instead of NA
acc_df_clean <- acc_df_clean %>%
  mutate(
    speed_zone_label = if_else(is.na(speed_zone_clean), "Unknown", as.character(speed_zone_clean))
  )

acc_df_clean %>% count(speed_zone, sort = TRUE) %>% slice_head(n = 15)
acc_df_clean %>% count(speed_group, sort = TRUE)

#Medium Speed 102912
#2 Low Speed     43623
#3 High Speed    28337
#4 Unknown       13776


##5
## Count crashes where location/crash description includes "head on"


head_on_count <- acc_df_clean %>%
  filter(str_detect(dca_desc, regex("head on", ignore_case = TRUE))) %>%
  summarise(total = n_distinct(accident_no)) %>%
  pull(total)

head_on_count


names(acc_df_clean) %>% sort()

##Count crashes in Ballarat or Bendigo with at least 2 fatalities
ballarat_bendigo_2fatal <- acc_df_clean %>%
  filter(
    str_detect(lga_name, regex("ballarat|bendigo", ignore_case = TRUE)),
    no_persons_killed >= 2
  ) %>%
  summarise(total = n_distinct(accident_no)) %>%
  pull(total)

ballarat_bendigo_2fatal

#Save the results cleanly for my report

step5_results <- tibble(
  metric = c("Head-on crashes", "Ballarat/Bendigo crashes with 2+ fatalities"),
  value = c(head_on_count, ballarat_bendigo_2fatal)
)

step5_results

#Checking my result-5 is correct or not: 

head_on_count
ballarat_bendigo_2fatal


##6--Check the weekday column exists
#Usually it’s day_week_desc. Confirm quickly:
names(acc_df_clean)

#Group by day of week + total incidents
dow_counts <- acc_df_clean %>%
  group_by(day_week_desc) %>%
  summarise(
    total_incidents = n_distinct(accident_no),
    .groups = "drop"
  ) %>%
  arrange(desc(total_incidents))

dow_counts

#Optional  (good for report)

ggplot(dow_counts, aes(x = reorder(day_week_desc, -total_incidents), y = total_incidents)) +
  geom_col() +
  labs(
    title = "Total Accidents by Day of Week",
    x = "Day of Week",
    y = "Total Incidents"
  )

dow_counts 


##7 Check the date and time format

acc_df_clean %>% 
  select(accident_date, accident_time) %>% 
  slice_head(n = 10)

#Checking one value
acc_df_clean %>% summarise(sample_date = first(accident_date), sample_time = first(accident_time))

#Creating accident_datetime correctly

acc_df_clean <- acc_df_clean %>%
  mutate(
    accident_datetime = dmy(accident_date) + hms(accident_time)
  )
acc_df_clean <- acc_df_clean %>%
  mutate(
    accident_datetime = ymd(accident_date) + hms(accident_time)
  )

acc_df_clean <- acc_df_clean %>%
  mutate(
    accident_time_fixed = if_else(str_count(accident_time, ":") == 1,
                                  paste0(accident_time, ":00"),
                                  accident_time),
    accident_datetime = dmy(accident_date) + hms(accident_time_fixed)
  )

# Create hour, day_of_month, month
acc_df_clean <- acc_df_clean %>%
  mutate(
    hour = hour(accident_datetime),
    day_of_month = day(accident_datetime),
    month = month(accident_datetime, label = TRUE, abbr = TRUE)
  )

#Checking New Columns
acc_df_clean %>%
  select(accident_no, accident_date, accident_time, accident_datetime, hour, day_of_month, month) %>%
  slice_head(n = 10)

#Checking If any Parsing Failed:

sum(is.na(acc_df_clean$accident_datetime))

#Checking the result of Step-7

acc_df_clean %>% select(accident_date, accident_time) %>% slice_head(n = 5)
sum(is.na(acc_df_clean$accident_datetime))


##8
#Create the speed classification function
speed_class <- function(sz) {
  case_when(
    is.na(sz) ~ "Unknown",
    sz <= 50 ~ "Low Speed",
    sz >= 60 & sz <= 90 ~ "Medium Speed",
    sz >= 100 ~ "High Speed",
    TRUE ~ "Other"
  )
}

acc_df_clean <- acc_df_clean %>%
  mutate(speed_group = speed_class(speed_zone_clean))

##Validate that it worked
#Checking COunts Per Class:
acc_df_clean %>% count(speed_group, sort = TRUE)

#Spot check a few rows to make sure classifications make sense:

acc_df_clean %>%
  select(accident_no, speed_zone, speed_zone_clean, speed_group) %>%
  slice_sample(n = 15)

#check the unique speed zones inside each group:
acc_df_clean %>%
  filter(!is.na(speed_zone_clean)) %>%
  group_by(speed_group) %>%
  summarise(zones = paste(sort(unique(speed_zone_clean)), collapse = ", "), .groups = "drop")


#Checking step 8

acc_df_clean %>% count(speed_group, sort = TRUE)

##9 deaths per accident by road geometry and accident type
# Build the comparison table

fatality_tbl <- acc_df_clean %>%
  group_by(road_geometry_desc, accident_type_desc) %>%
  summarise(
    accidents = n_distinct(accident_no),
    deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = deaths / accidents,
    .groups = "drop"
  ) %>%
  arrange(desc(deaths_per_accident))

fatality_tbl %>% slice_head(n = 15)

#Remove tiny groups (so the “highest” is not misleading)

fatality_tbl_50 <- fatality_tbl %>%
  filter(accidents >= 50) %>%
  arrange(desc(deaths_per_accident))

fatality_tbl_50 %>% slice_head(n = 15)

fatality_tbl_30 <- fatality_tbl %>%
  filter(accidents >= 30) %>%
  arrange(desc(deaths_per_accident))

fatality_tbl_30 %>% slice_head(n = 15)

#Insigt of Top 10:(Plot)

top10 <- fatality_tbl_50 %>% slice_head(n = 10)

ggplot(top10,
       aes(x = reorder(paste(road_geometry_desc, accident_type_desc, sep = " | "),
                       deaths_per_accident),
           y = deaths_per_accident)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Highest fatality rates by road geometry and accident type",
    x = "Road geometry | Accident type",
    y = "Deaths per accident"
  )

nrow(top10)
top10

fatality_tbl_50 %>% slice_head(n = 10)

##10 Check the actual column names first

names(df_clean)

#Filter criteria and checking record count
df_step10 <- df_clean %>%
  filter(
    speed_zone %in% c(50, 60),  # if you want to use speed_zone_clean, swap it in
    age_group %in% c("18-21", "22-25"),
    accident_type_desc %in% c("Collision with vehicle", "Struck Pedestrian"),
    str_detect(atmosph_cond_all, regex("Clear|Raining", ignore_case = TRUE))
  )

nrow(df_step10)


#If fewer than 3000 rows, broaden criteria

df_step10 <- df_clean %>%
  filter(
    speed_zone %in% c(40, 50, 60, 80),
    age_group %in% c("18-21", "22-25"),
    accident_type_desc %in% c("Collision with vehicle", "Struck Pedestrian"),
    str_detect(atmosph_cond_all, regex("Clear|Raining", ignore_case = TRUE))
  )

nrow(df_step10)

#Add one more age group:
df_step10 <- df_clean %>%
  filter(
    speed_zone %in% c(40, 50, 60, 80),
    age_group %in% c("18-21", "22-25", "26-29"),
    accident_type_desc %in% c("Collision with vehicle", "Struck Pedestrian"),
    str_detect(atmosph_cond_all, regex("Clear|Raining", ignore_case = TRUE))
  )

nrow(df_step10)


#Add another accident type

df_clean %>% count(accident_type_desc, sort = TRUE) %>% slice_head(n = 15)


#Discuss observations from the filtered data frame
#Speed Zone:
df_step10 %>% count(speed_zone, sort = TRUE)

#Distribution by age group
df_step10 %>% count(age_group, sort = TRUE)

#Distribution by accident type
df_step10 %>% count(accident_type_desc, sort = TRUE)

#Weather split
df_step10 %>% 
  mutate(weather_group = case_when(
    str_detect(atmosph_cond_all, regex("raining", ignore_case = TRUE)) ~ "Raining",
    str_detect(atmosph_cond_all, regex("clear", ignore_case = TRUE)) ~ "Clear",
    TRUE ~ "Other"
  )) %>%
  count(weather_group, sort = TRUE)

#Severity and fatalities (if present in your merged df)

df_step10 %>%
  summarise(
    accidents = n_distinct(accident_no),
    deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = deaths / accidents
  )

df_step10 %>% count(severity, sort = TRUE)

df_step10 %>% count(speed_zone, sort = TRUE) %>% slice_head(n = 5)
df_step10 %>% count(age_group, sort = TRUE) %>% slice_head(n = 5)
df_step10 %>% count(accident_type_desc, sort = TRUE) %>% slice_head(n = 5)

names(df_clean)
c("speed_zone","speed_zone_clean","age_group","accident_type_desc","atmosph_cond_all","no_persons_killed","severity") %in% names(df_clean)

#10B: Inspect the actual values (this is the real fix)

df_clean %>% count(speed_zone, sort = TRUE) %>% slice_head(n = 20)
df_clean %>% count(speed_zone_clean, sort = TRUE) %>% slice_head(n = 20)

#Age group values
df_clean %>% count(age_group, sort = TRUE) %>% slice_head(n = 30)

#Accident type values
df_clean %>% count(accident_type_desc, sort = TRUE) %>% slice_head(n = 30)

#Weather values
df_clean %>%
  count(atmosph_cond_all, sort = TRUE) %>%
  slice_head(n = 30)
#A “safe” filtering method that will definitely return rows

df_step10 <- df_clean %>%
  filter(
    speed_zone %in% c("50", "60", "80", "100"),  # keep as character to match your output showing <chr>
    age_group %in% c("18-21", "22-25", "26-29", "30-39"),
    str_detect(accident_type_desc, regex("collision|pedestrian|vehicle", ignore_case = TRUE)),
    str_detect(atmosph_cond_all, regex("clear|fine|rain|fog", ignore_case = TRUE))
  )

nrow(df_step10)

#Make sure it is 3000+ rows

nrow(df_step10)

#Broaden speed zones (take top 8 zones automatically)

top_zones <- df_clean %>%
  count(speed_zone, sort = TRUE) %>%
  slice_head(n = 8) %>%
  pull(speed_zone)

top_zones

#Filtering top zoner: 
df_step10 <- df_clean %>%
  filter(
    speed_zone %in% top_zones,
    age_group %in% c("18-21", "22-25", "26-29", "30-39", "40-49"),
    str_detect(accident_type_desc, regex("collision|pedestrian|vehicle", ignore_case = TRUE)),
    str_detect(atmosph_cond_all, regex("clear|fine|rain|fog", ignore_case = TRUE))
  )

nrow(df_step10)

#Producing required “observations” from df_step10

df_step10 %>% count(speed_zone, sort = TRUE) %>% slice_head(n = 10)
df_step10 %>% count(age_group, sort = TRUE) %>% slice_head(n = 10)
df_step10 %>% count(accident_type_desc, sort = TRUE) %>% slice_head(n = 10)

df_step10 %>%
  mutate(weather_group = case_when(
    str_detect(atmosph_cond_all, regex("rain", ignore_case = TRUE)) ~ "Rain",
    str_detect(atmosph_cond_all, regex("clear|fine", ignore_case = TRUE)) ~ "Clear/Fine",
    str_detect(atmosph_cond_all, regex("fog", ignore_case = TRUE)) ~ "Fog",
    TRUE ~ "Other"
  )) %>%
  count(weather_group, sort = TRUE)


#Accident outcomes (Columns exists)
df_step10 %>%
  summarise(
    accidents = n_distinct(accident_no),
    deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = deaths / accidents
  )


#Answer checking for 10:
df_clean %>% count(speed_zone, sort = TRUE) %>% slice_head(n = 10)
df_clean %>% count(age_group, sort = TRUE) %>% slice_head(n = 20)
df_clean %>% count(accident_type_desc, sort = TRUE) %>% slice_head(n = 20)
df_clean %>% count(atmosph_cond_all, sort = TRUE) %>% slice_head(n = 20)

##11- Visualise distribution of accidents across speed zones

#Prepare a clean speed zone field for plotting
speed_dist <- acc_df_clean %>%
  mutate(
    speed_zone_plot = as.character(speed_zone),
    speed_zone_plot = if_else(speed_zone_plot %in% c("888","999","Unknown"), NA_character_, speed_zone_plot)
  ) %>%
  filter(!is.na(speed_zone_plot)) %>%
  count(speed_zone_plot, sort = TRUE)

#show top zones
speed_dist %>% print(n = 20)

#Plot (clear and readable)

ggplot(speed_dist, aes(x = reorder(speed_zone_plot, -n), y = n)) +
  geom_col() +
  labs(
    title = "Distribution of Accidents by Speed Zone",
    x = "Speed Zone (km/h)",
    y = "Number of Accidents"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

speed_dist_top10 <- speed_dist %>% slice_head(n = 10)



speed_dist %>% slice_head(n = 10)

##12
#Identify top LGAs by number of accidents

top_lga <- acc_df_clean %>%
  filter(!is.na(lga_name), lga_name != "Unknown") %>%
  count(lga_name, sort = TRUE) %>%
  slice_head(n = 15)

top_lga

#Bar chart - Top 15 LGAs

ggplot(top_lga,
       aes(x = reorder(lga_name, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 15 Local Government Areas by Accident Count",
    x = "Local Government Area",
    y = "Number of Accidents"
  )


#Accident types by LGA (composition)
lga_type <- acc_df_clean %>%
  semi_join(top_lga, by = "lga_name") %>%
  count(lga_name, accident_type_desc) %>%
  group_by(lga_name) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()


#Heatmap of accident type mix by LGA

ggplot(lga_type,
       aes(x = accident_type_desc,
           y = lga_name,
           fill = prop)) +
  geom_tile() +
  labs(
    title = "Proportion of Accident Types Across Major LGAs",
    x = "Accident Type",
    y = "Local Government Area",
    fill = "Proportion"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#12- FInalised
top_lga
lga_type %>% group_by(lga_name) %>% slice_max(prop, n = 2)

##13

#Create severity flags and aggregate by road geometry

geom_metrics <- acc_df_clean %>%
  mutate(
    is_fatal = no_persons_killed > 0,
    is_severe = severity %in% c("Fatal accident", "Serious injury accident")
  ) %>%
  group_by(road_geometry_desc) %>%
  summarise(
    accidents = n_distinct(accident_no),
    total_deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = total_deaths / accidents,
    fatal_accident_rate = mean(is_fatal, na.rm = TRUE),
    severe_accident_rate = mean(is_severe, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(accidents))

geom_metrics

#Optional: remove “Unknown” to keep the table cleaner
geom_metrics_clean <- geom_metrics %>%
  filter(!is.na(road_geometry_desc), road_geometry_desc != "Unknown")

geom_metrics_clean


#Visualisations to illustrate relationships
#Accident frequency by road geometry
ggplot(geom_metrics_clean, aes(x = reorder(road_geometry_desc, accidents), y = accidents)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Accident Frequency by Road Geometry",
    x = "Road geometry",
    y = "Number of accidents"
  )

#Severe accident rate by road geometry
ggplot(geom_metrics_clean, aes(x = reorder(road_geometry_desc, severe_accident_rate),
                               y = severe_accident_rate)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Severe Accident Rate by Road Geometry",
    x = "Road geometry",
    y = "Severe accident rate"
  )


#Fatality intensity (deaths per accident) by road geometry

ggplot(geom_metrics_clean, aes(x = reorder(road_geometry_desc, deaths_per_accident),
                               y = deaths_per_accident)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Deaths per Accident by Road Geometry",
    x = "Road geometry",
    y = "Deaths per accident"
  )


#Result of 13-

geom_metrics_clean %>% slice_head(n = 10)
geom_metrics_clean %>% arrange(desc(severe_accident_rate)) %>% slice_head(n = 5)
geom_metrics_clean %>% arrange(desc(deaths_per_accident)) %>% slice_head(n = 5)

##14- Visualise accident timing vs frequency and compute useful stats

#Create additional time features - Create weekday label, hour bins, and year-month for trend.

acc_time <- acc_df_clean %>%
  filter(!is.na(accident_datetime)) %>%
  mutate(
    weekday = wday(accident_datetime, label = TRUE, abbr = TRUE),
    hour = hour(accident_datetime),
    month = month(accident_datetime, label = TRUE, abbr = TRUE),
    year_month = floor_date(accident_datetime, unit = "month"),
    hour_bin = case_when(
      hour >= 0  & hour <= 5  ~ "00-05",
      hour >= 6  & hour <= 9  ~ "06-09",
      hour >= 10 & hour <= 15 ~ "10-15",
      hour >= 16 & hour <= 19 ~ "16-19",
      TRUE ~ "20-23"
    )
  )

#Accident frequency by hour of day
hourly <- acc_time %>%
  count(hour)

ggplot(hourly, aes(x = hour, y = n)) +
  geom_line() +
  labs(
    title = "Accident Frequency by Hour of Day",
    x = "Hour of Day",
    y = "Number of Accidents"
  )

#Weekday vs hour heatmap (strong visual for marks)
heat <- acc_time %>%
  count(weekday, hour)

ggplot(heat, aes(x = hour, y = weekday, fill = n)) +
  geom_tile() +
  labs(
    title = "Accident Frequency by Weekday and Hour",
    x = "Hour of Day",
    y = "Day of Week",
    fill = "Accidents"
  )


#Accident frequency by hour bins (readable summary)

hour_bin_counts <- acc_time %>%
  count(hour_bin) %>%
  mutate(pct = n / sum(n))

hour_bin_counts

#Plot

ggplot(hour_bin_counts, aes(x = hour_bin, y = n)) +
  geom_col() +
  labs(
    title = "Accident Frequency by Time Block",
    x = "Time interval",
    y = "Number of accidents"
  )

#Monthly Trend 

monthly <- acc_time %>%
  count(year_month)

ggplot(monthly, aes(x = year_month, y = n)) +
  geom_line() +
  labs(
    title = "Accident Frequency Over Time (Monthly)",
    x = "Month",
    y = "Number of accidents"
  )


#14- Final Result for analysis

hour_bin_counts
hourly %>% arrange(desc(n)) %>% slice_head(n = 5)

##15-- Visualisations and analysis of patterns, trends, anomalies,

acc15 <- acc_df_clean %>%
  mutate(
    # Outcomes
    is_fatal_accident = no_persons_killed > 0,
    is_severe_accident = severity %in% c("Fatal accident", "Serious injury accident"),
    
    # Weather grouping (keep it simple and consistent)
    weather_group = case_when(
      str_detect(atmosph_cond_all, regex("raining", ignore_case = TRUE)) ~ "Raining",
      str_detect(atmosph_cond_all, regex("fog", ignore_case = TRUE)) ~ "Fog",
      str_detect(atmosph_cond_all, regex("clear", ignore_case = TRUE)) ~ "Clear",
      TRUE ~ "Other"
    )
  )

speed_class <- function(sz) {
  case_when(
    is.na(sz) ~ "Unknown",
    sz <= 50 ~ "Low Speed",
    sz >= 60 & sz <= 90 ~ "Medium Speed",
    sz >= 100 ~ "High Speed",
    TRUE ~ "Other"
  )
}

acc15 <- acc15 %>%
  mutate(speed_group = speed_class(speed_zone_clean))


#Create a reusable summary function (accidents, severity, fatalities)
summ_outcomes <- function(data, group_var) {
  data %>%
    group_by({{ group_var }}) %>%
    summarise(
      accidents = n_distinct(accident_no),
      deaths = sum(no_persons_killed, na.rm = TRUE),
      deaths_per_accident = deaths / accidents,
      severe_rate = mean(is_severe_accident, na.rm = TRUE),
      fatal_accident_rate = mean(is_fatal_accident, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(accidents))
}

#factor 1- Speed group
speed_out <- summ_outcomes(acc15, speed_group)
speed_out

#Plot accidents and deaths per accident:

ggplot(speed_out, aes(x = reorder(speed_group, accidents), y = accidents)) +
  geom_col() +
  coord_flip() +
  labs(title = "Accident Frequency by Speed Group", x = "Speed group", y = "Accidents")

ggplot(speed_out, aes(x = reorder(speed_group, deaths_per_accident), y = deaths_per_accident)) +
  geom_col() +
  coord_flip() +
  labs(title = "Deaths per Accident by Speed Group", x = "Speed group", y = "Deaths per accident")


#Factor 2- Light condition
light_out <- summ_outcomes(acc15, light_condition)
light_out


ggplot(light_out, aes(x = reorder(light_condition, deaths_per_accident), y = deaths_per_accident)) +
  geom_col() +
  coord_flip() +
  labs(title = "Deaths per Accident by Light Condition", x = "Light condition", y = "Deaths per accident")


#Factor 3: Weather group


weather_out <- summ_outcomes(acc15, weather_group)
weather_out


ggplot(weather_out, aes(x = reorder(weather_group, deaths_per_accident), y = deaths_per_accident)) +
  geom_col() +
  coord_flip() +
  labs(title = "Deaths per Accident by Weather Condition", x = "Weather", y = "Deaths per accident")

#Factor 4: Accident type

type_out <- summ_outcomes(acc15, accident_type_desc)
type_out

type_top <- type_out %>% slice_head(n = 8)

ggplot(type_top, aes(x = reorder(accident_type_desc, accidents), y = accidents)) +
  geom_col() +
  coord_flip() +
  labs(title = "Top Accident Types by Frequency", x = "Accident type", y = "Accidents")



#Interaction 1: Speed group × Light condition

speed_light <- acc15 %>%
  group_by(speed_group, light_condition) %>%
  summarise(
    accidents = n_distinct(accident_no),
    deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = deaths / accidents,
    severe_rate = mean(is_severe_accident, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(accidents >= 200) %>%  # stabilises rates, adjust if needed
  arrange(desc(deaths_per_accident))

speed_light %>% slice_head(n = 15)

#Heatmap
ggplot(speed_light, aes(x = speed_group, y = light_condition, fill = deaths_per_accident)) +
  geom_tile() +
  labs(
    title = "Interaction: Deaths per Accident by Speed Group and Light Condition",
    x = "Speed group",
    y = "Light condition",
    fill = "Deaths per accident"
  )


#Interaction 2: Speed group × Weather

speed_weather <- acc15 %>%
  group_by(speed_group, weather_group) %>%
  summarise(
    accidents = n_distinct(accident_no),
    deaths = sum(no_persons_killed, na.rm = TRUE),
    deaths_per_accident = deaths / accidents,
    severe_rate = mean(is_severe_accident, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(accidents >= 200) %>%
  arrange(desc(deaths_per_accident))

speed_weather %>% slice_head(n = 15)



ggplot(speed_weather, aes(x = speed_group, y = weather_group, fill = deaths_per_accident)) +
  geom_tile() +
  labs(
    title = "Interaction: Deaths per Accident by Speed Group and Weather",
    x = "Speed group",
    y = "Weather",
    fill = "Deaths per accident"
  )


#15- Result and narrative

speed_out %>% arrange(desc(deaths_per_accident)) %>% slice_head(n = 5)
light_out %>% arrange(desc(deaths_per_accident)) %>% slice_head(n = 5)
weather_out %>% arrange(desc(deaths_per_accident)) %>% slice_head(n = 5)
type_out %>% arrange(desc(deaths_per_accident)) %>% slice_head(n = 5)

speed_light %>% slice_head(n = 10)
speed_weather %>% slice_head(n = 10)



