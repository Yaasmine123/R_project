# =========================
# 01_debut.R
# =========================

# 1) Installer les packages (une seule fois)
packs <- c("tidyverse", "lubridate", "janitor")
to_install <- packs[!packs %in% rownames(installed.packages())]
if(length(to_install) > 0) install.packages(to_install)

# 2) Charger les packages
library(tidyverse)
library(lubridate)
library(janitor)

# 3) Charger les datasets
# PARTIE A — DATA “BEST TIME TO POST” (Instagram)
insta <- read_csv("data/Instagram_Analytics.csv", show_col_types = FALSE) %>%
  clean_names()

insta_time <- insta %>%
  mutate(
    upload_date = ymd_hms(upload_date),
    hour = hour(upload_date),
    day_num = wday(upload_date, week_start = 1),  # 1=Lun ... 7=Dim
    day = factor(day_num, levels = 1:7, labels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")),
    platform = "Instagram"
  ) %>%
  filter(!is.na(upload_date), !is.na(hour), !is.na(day))

final_best_time_instagram <- insta_time %>%
  group_by(platform, day, hour) %>%
  summarise(
    avg_engagement = mean(engagement_rate, na.rm = TRUE),
    avg_reach = mean(reach, na.rm = TRUE),
    n_posts = n(),
    .groups = "drop"
  )

write_csv(final_best_time_instagram, "outputs/final_best_time_instagram.csv")
 

# PARTIE B — DATA “ÂGE / PLATEFORME” (Students)
students <- read_csv("data/Students Social Media Addiction.csv",
                     show_col_types = FALSE) %>%
  clean_names()

students_age <- students %>%
  mutate(
    age_group = case_when(
      age < 18 ~ "teens",
      age >= 18 & age <= 24 ~ "young_adults",
      age >= 25 & age <= 44 ~ "adults",
      age >= 45 & age <= 54 ~ "older_adults",
      age >= 55 ~ "seniors",
      TRUE ~ NA_character_
    )
  )

final_age_groups_platforms <- students_age %>%
  filter(!is.na(age_group), !is.na(most_used_platform)) %>%
  group_by(age_group, most_used_platform) %>%
  summarise(
    n = n(),
    avg_daily_usage = mean(avg_daily_usage_hours, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(age_group) %>%
  mutate(
    percentage = 100 * n / sum(n)
  ) %>%
  ungroup() %>%
  rename(platform = most_used_platform)

write_csv(final_age_groups_platforms, "outputs/final_age_groups_platforms.csv")

