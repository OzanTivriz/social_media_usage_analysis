library(tidyverse)
library(janitor) # to clean some column names
library(reshape2) # for heatmap

social_media <- read.csv("socail_media/Mental_Health_and_Social_Media_Balance_Dataset.csv")

# need to clear column names
social_media_v2 <- social_media %>%
  clean_names()

str(social_media_v2)

# make it better
social_media_v2 <- social_media_v2 %>% 
  rename(
    screen_time = daily_screen_time_hrs,
    sleep_quality = sleep_quality_1_10,
    stress_level = stress_level_1_10,
    detox_days = days_without_social_media,
    exercise_days = exercise_frequency_week,
    happiness_index = happiness_index_1_10,
    platform = social_media_platform
  )

# detox days cannot exceed 7 days per week
# also if a person doesnt use social media 7 days of week, there should not---
# be a data about usage

table(social_media_v2$detox_days)

social_media_v2 <- social_media_v2 %>% 
  filter(detox_days<7)

# creating a vector for social media graph colours
platform_colour <- c(
  "Facebook" = "#1877F2",
  "Instagram"  = "#C13584",
  "LinkedIn" = "#0A66C2",
  "TikTok" = "#25F4EE",
  "X (Twitter)" = "#0AB9F0",
  "YouTube" = "#FF0000"
)

# screen time summary
screen_time_platform <- social_media_v2 %>% 
  group_by(platform) %>% 
  summarise(
    mean_screen_time = mean(screen_time),
    med_screen_time = median(screen_time)
  )

# age summary
age_platform <- social_media_v2 %>% 
  group_by(platform) %>% 
  summarise(
    mean_age = mean(age),
    med_age = median(age)
  )

# exercise days summary
exercise_platform <- social_media_v2 %>% 
  group_by(platform) %>% 
  summarise(
    mean_exercise = mean(exercise_days),
    med_exercise  = median(exercise_days)
  )



# ----------------------------------------------------------------------------
# gender by social media
ggplot(social_media_v2) +
  geom_bar(aes(x = platform, fill=gender), position = "dodge")+
  theme_minimal()+
  labs(
    title = "Platform Users by Gender",
    x = "Platform",
    y = "Count",
    fill = "Gender"
  )+
  scale_fill_manual(values = c("Male" = "#7CB9E8",
                               "Female" = "pink",
                               "Other" = "gray"))

# sceen time summary
ggplot(screen_time_platform, aes(x = platform, y= mean_screen_time, fill = platform)) +
  geom_bar(stat = "identity") + 
  geom_point(aes(y = med_screen_time), size = 2, color = "black") +
  theme_minimal() +
  scale_fill_manual(values = platform_colour) +
  geom_text(aes(y = med_screen_time, label = med_screen_time), vjust = 2) +
  labs (
    title = "Screen Time per Platform",
    x = "Social Media Platform",
    y = "Mean Screen Time"
  ) +
  theme(legend.position = "none")


# age summary  
ggplot(age_platform, aes(x = platform, y= mean_age, fill = platform)) +
  geom_bar(stat = "identity") + 
  geom_point(aes(y = med_age), size = 2, color = "black") +
  theme_minimal() +
  scale_fill_manual(values = platform_colour) +
  geom_text(aes(y = med_age, label = med_age), vjust = 2.5) +
  labs (
    title = "Age per Platform",
    x = "Social Media Platform",
    y = "Mean Age"
  ) +
  theme(legend.position = "none")


# exercise platform
ggplot(exercise_platform, aes(x = platform, y= mean_exercise, fill = platform)) +
  geom_bar(stat = "identity") + 
  geom_point(aes(y = med_exercise), size = 2, color = "black") +
  theme_minimal() +
  scale_fill_manual(values = platform_colour) +
  geom_text(aes(y = med_exercise, label = med_exercise), vjust = 2.5) +
  labs (
    title = "Excercise Frequency per Platform",
    x = "Social Media Platform",
    y = "Mean Exercise Frequency"
  ) +
  theme(legend.position = "none")





# finding correlation
cor_df <- social_media_v2 %>% 
  select(screen_time, sleep_quality, stress_level, detox_days, exercise_days, happiness_index)

# renaming for better visualization
cor_df <- cor_df %>% 
  rename(
    ScreenTime = screen_time,
    SleepQuality = sleep_quality,
    StressLevel = stress_level,
    DetoxDays = detox_days,
    ExerciseDays = exercise_days,
    HappinessScore = happiness_index
  )

# correlation
cor(cor_df, use = "complete.obs")

# melting
melted_cor <- melt(cor(cor_df[,c("ScreenTime",
                                 "SleepQuality",
                                 "StressLevel",
                                 "DetoxDays",
                                 "ExerciseDays",
                                 "HappinessScore")],
                       use = "complete.obs"))

# corr heatmap
ggplot(melted_cor, aes(Var1, Var2, fill=value)) +
  geom_tile()+
  geom_text(aes(label = round(value,2)),color="black", size= 4) +
  scale_fill_gradient2(low = "red", mid = "white", high= "red", midpoint = 0) +
  theme_minimal()+
  theme(legend.position = "none")+
  labs(
    title = "Correlation Heatmap",
    x = " ",
    y = " "
  )


# # screen time happines
# ggplot(social_media_v2, aes(x = screen_time, y = happiness_index))+
#   geom_smooth()+
#   theme_minimal() +
#   coord_cartesian(ylim = c(0, 10)) +
#   labs (
#     title = "Screen Time & Happiness Score",
#     x = "Screen Time",
#     y = "Happiness Score"
#   )

# # screen time stress
# ggplot(social_media_v2, aes(x = screen_time, y = stress_level))+
#   geom_smooth()+
#   theme_minimal() +
#   coord_cartesian(ylim = c(0, 10)) +
#   labs (
#     title = "Screen Time & Stress Level",
#     x = "Screen Time",
#     y = "Stress Level"
#   )

# # screen time sleep
# ggplot(social_media_v2, aes(x = screen_time, y = sleep_quality))+
#   geom_smooth()+
#   theme_minimal() +
#   coord_cartesian(ylim = c(0, 10)) +
#   labs (
#     title = "Screen Time & Sleep Quality",
#     x = "Screen Time",
#     y = "Sleep Quality"
#   )


# 3 in one my masterpiece 
ggplot()+
  geom_smooth(data = social_media_v2, aes(x = screen_time,
                                          y = happiness_index,
                                          color = "Happiness Index"),
              se = FALSE, size = 1.3) +
  geom_smooth(data = social_media_v2, aes(x = screen_time,
                                          y = stress_level,
                                          color = "Stress Level"),
              se = FALSE, size = 1.3) +
  geom_smooth(data=social_media_v2, aes(x = screen_time,
                                        y  =sleep_quality,
                                        color = "Sleep Quality"),
              se = FALSE, size =1.3)+
  theme_minimal()+
  labs(
    title = "Screen Time vs Well-Being Metrics",
    x = "Screen Time",
    y = "Score 0-10",
    colour = "Metrics"
  ) +
  geom_text(data = data.frame(
    screen_time = c(max(social_media_v2$screen_time),
                    max(social_media_v2$screen_time),
                    max(social_media_v2$screen_time)),
    score = c (4,9,2.9),
    label = c ("Happiness", "Stress", "Sleep"),
    color = c ("Happiness Index","Stress Level","Sleep Quality")
  ),
  aes(x = screen_time, y= score, label=label, color = color),
  hjust = 0.7)+
  theme(legend.position = "none")+
  scale_y_continuous(
    limits = c(0,10),
    breaks = seq(0,10,2)
  )


# sleep quality vs happiness and stress geom smooth
ggplot()+
  geom_smooth(data = social_media_v2, aes(x = sleep_quality,
                                          y = happiness_index,
                                          color = "Happiness Index"),
              se = FALSE, size = 1.3) +
  geom_smooth(data = social_media_v2, aes(x = sleep_quality,
                                          y = stress_level,
                                          color = "Stress Level"),
              se = FALSE, size = 1.3) +
  theme_minimal()+
  labs(
    title = "Sleep Quality vs Happiness and Stress",
    x = "Sleep Quality",
    y = "Score 0-10",
    colour = "Metrics"
  ) +
  geom_text(data = data.frame(
    sleep_quality = c(max(social_media_v2$sleep_quality),
                    max(social_media_v2$sleep_quality)),
    score = c (9,4),
    label = c ("Happiness", "Stress"),
    color = c ("Happiness Index","Stress Level")
  ),
  aes(x = sleep_quality, y= score, label=label, color = color),
  hjust = 0.7)+
  theme(legend.position = "none")+
  scale_y_continuous(
    limits = c(0,10),
    breaks = seq(0,10,2)
  )

