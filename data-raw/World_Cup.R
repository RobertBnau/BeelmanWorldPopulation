library(tidyverse)
library(stringr)
library(rvest)
library(readxl)
library(cowplot)

# The 2026 tournament has been completed and should be included. The 2030
# tournament is still upcoming, so it remains excluded from the analysis.
last_completed_world_cup <- 2026

# Keep only the columns needed from the tournament table and clean text
# inserted by Wikipedia's footnotes or formatting.
load("~/NAU Classes/STA 445/Final Exam/BeelmanWorldPopulation/data-raw/tournament_table.rda")
tournament_clean <- tournament_table %>%
  select(1:2) %>%
  setNames(c("Year", "Hosts")) %>%
  mutate(
    Year = as.numeric(str_extract(as.character(Year), "\\d{4}")),
    Hosts = as.character(Hosts),
    Hosts = str_remove_all(Hosts, "\\[[^]]*\\]"),
    Hosts = str_squish(Hosts)
  ) %>%
  filter(!is.na(Year), Year <= last_completed_world_cup) %>%
  distinct(Year, .keep_all = TRUE)

# The first three columns of Table 12 are Year, Matches, and Goals.
# The 1978 table entry can appear twice because two top-scorer rows are
# shown; distinct() retains only one row per tournament year.
load("data-raw/goals_table.rda")
goals_clean <- goals_table %>%
  select(1:3) %>%
  setNames(c("Year", "Matches", "Goals")) %>%
  mutate(
    Year = as.numeric(str_extract(as.character(Year), "\\d{4}")),
    Matches = as.numeric(str_remove_all(as.character(Matches), "[^0-9]")),
    Goals = as.numeric(str_remove_all(as.character(Goals), "[^0-9]"))
  ) %>%
  filter(!is.na(Year), Year <= last_completed_world_cup) %>%
  distinct(Year, .keep_all = TRUE)

# The first four columns of Table 17 are Year, Matches, Total attendance,
# and Average attendance. The raw table has duplicate "Attendance" names,
# so subset by position before assigning unique names. Averageattendance is
# recalculated manually below.
load("data-raw/attendance_table.rda")
attendance_clean <- as.data.frame(attendance_table, check.names = FALSE)[, 1:4, drop = FALSE]
names(attendance_clean) <- c("Year", "Matches", "Totalattendance", "Averageattendance")
attendance_clean <- attendance_clean %>%
  mutate(
    Year = as.numeric(str_extract(as.character(Year), "\\d{4}")),
    Matches = as.numeric(str_remove_all(as.character(Matches), "[^0-9]")),
    Totalattendance = as.numeric(str_remove_all(as.character(Totalattendance), "[^0-9]")),
    Averageattendance = as.numeric(str_remove_all(as.character(Averageattendance), "[^0-9]"))
  ) %>%
  filter(!is.na(Year), Year <= last_completed_world_cup) %>%
  distinct(Year, .keep_all = TRUE)

# Join the three cleaned tables and retain exactly the requested columns.
World_Cup <- tournament_clean %>%
  inner_join(goals_clean %>% select(Year, Goals), by = "Year") %>%
  inner_join(attendance_clean %>% select(Year, Matches, Totalattendance), by = "Year") %>%
  mutate(
    Averageattendance = Totalattendance / Matches
  ) %>%
  select(Year, Hosts, Matches, Goals, Totalattendance, Averageattendance) %>%
  arrange(Year)

World_Cup <- World_Cup %>%
  mutate(
    WorldCup = str_remove_all(paste0(Year, Hosts), "\\s+")
  ) %>%
  select(WorldCup, Matches, Goals, Totalattendance, Averageattendance)
