library(dplyr)
library(stringr)
library(readxl)
library(readr)
library(ggplot2)


# --- HELPER: Load subject group mapping ---
load_group_mapping <- function(file) {
  lines <- readLines(file)
  lines <- gsub("^[ ]*\\d+\\.", "", lines)
  pairs <- strsplit(lines, ": ")
  setNames(sapply(pairs, `[`, 2), sapply(pairs, `[`, 1))
}

# --- HELPER: Apply subject grouping and aggregate ---
# Assign each subject to a broad group or keep original name if no mapping exist 
apply_grouping <- function(df, subject_col, value_cols, mapping) {
  df$Subject_Group <- mapping[df[[subject_col]]]
  df$Subject_Group[is.na(df$Subject_Group)] <- df[[subject_col]][is.na(df$Subject_Group)]
  df %>%
    group_by(Subject_Group) %>%
    summarize(across(all_of(value_cols), sum, na.rm = TRUE), .groups = "drop")
}

# =============================================================
# 1. GERMAN DATA
# =============================================================
setwd("C:/Users/arvin/Desktop/Arvind/Work/2025-2026/University/Semester 2/Microeconometrics/Midterm/Data")#CHANGE TO WHERE DATA ZIP IS LOCATED
unzip("Data.zip")

german_raw <- read_excel("21311-0003_en.xlsx")

german_mapping <- load_group_mapping("Groups.txt")

german_data_combined <- german_raw %>%
  mutate(
    is_wt_row = !is.na(str_extract(`Students: Germany, semester, nationality, sex, subject`, "WT \\d{4}/\\d{2}")),
    group = cumsum(is_wt_row),
    year = 1997 + group
  ) %>%
  filter(year >= 2014, year <= 2025) %>%
  select(year, Subject = ...2, Overall_Total = ...19) %>%
  mutate(
    Overall_Total = suppressWarnings(as.numeric(Overall_Total)),
    Subject_Group = unname(german_mapping[Subject])
  ) %>%
  filter(!is.na(Overall_Total)) %>%
  filter(!is.na(Subject_Group)) %>%
  group_by(year, Subject_Group) %>%
  summarise(Y = sum(Overall_Total, na.rm = TRUE), .groups = "drop") %>%
  group_by(year) %>%
  # Convert to share
  mutate(
    Total_Year = sum(Y, na.rm = TRUE),
    Share = Y / Total_Year
  ) %>%
  ungroup() %>%
  mutate(
  Post = as.integer(year >= 2021),
  British = 0,
  Country = "Germany",
  Subject_Group = as.factor(Subject_Group)
  )


# =============================================================
# 2. UK DATA
# =============================================================

uk_mapping <- load_group_mapping("Groups 2.txt")

files <- list.files(pattern = "\\.csv$")

uk_data_combined <- files %>%
  lapply(function(file) {
    yr <- as.integer(str_match(file, "20(\\d{2})-")[2]) + 2000
    
    read_csv(file, skip = 13, col_names = TRUE, show_col_types = FALSE) %>%
      filter(Number != 0) %>%
      mutate(subject_code = str_extract(`CAH level subject`, "^\\d{2}")) %>%
      group_by(subject_code) %>%
      summarise(
        `CAH level subject` = first(`CAH level subject`),
        Number = sum(Number, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        Subject_Group = coalesce(uk_mapping[`CAH level subject`], `CAH level subject`),
        year = yr
      ) %>%
      group_by(year, Subject_Group) %>%
      summarise(Y = sum(Number, na.rm = TRUE), .groups = "drop")
  }) %>%
  bind_rows() %>%
  mutate(
    Subject_Group = as.character(Subject_Group)
  ) %>%
  filter(Subject_Group != "Total") %>%
  # Convert to share
  group_by(year) %>%
  mutate(
    Total_Year = sum(Y, na.rm = TRUE),
    Share = Y / Total_Year
  ) %>%
  ungroup() %>%
  mutate(
    Post = as.integer(year >= 2020),
    British = 1,
    Country = "UK",
    Subject_Group = as.factor(Subject_Group)
  )

# =============================================================
# 3. COMBINE DATA
# =============================================================

combined_data <- bind_rows(
  german_data_combined %>% select(year, Subject_Group, Y, Share, Post, British, Country),
  uk_data_combined %>% select(year, Subject_Group, Y, Share, Post, British, Country)
)

combined_data <- combined_data %>%
  mutate(
    British = as.factor(British),
    Post = as.factor(Post),
    Subject_Group = as.factor(Subject_Group)
  )

combined_data$British <- relevel(combined_data$British, ref = "0")   # Germany baseline
combined_data$Post <- relevel(combined_data$Post, ref = "0")         # pre-Brexit baseline

# =============================================================
# 4. REGRESSION USING SUBJECT SHARES
# =============================================================

did_model_share <- lm(Share ~ British * Post * Subject_Group, data = combined_data)
summary(did_model_share)
plot(did_model_share)

# =============================================================
# 5. PLOT OF DATA
# =============================================================
plot_data <- bind_rows(
  uk_data_combined %>% mutate(Country = "UK"),
  german_data_combined %>% mutate(Country = "Germany")
)

ggplot(plot_data, aes(x = year, y = Share, colour = Subject_Group, group = Subject_Group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2020, linetype = "dashed", colour = "black", linewidth = 1) +
  annotate("text",
           x = 2020.2,
           y = max(plot_data$Share, na.rm = TRUE),
           label = "Post period",
           hjust = 0,
           vjust = 1) +
  facet_wrap(~ Country, scales = "free_y") +
  labs(
    title = "University Subject Shares by Subject Group (2014–2025)",
    x = "Year",
    y = "Share of total students",
    colour = "Subject Group"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "bottom",
    legend.text = element_text(size = 11)
  )


# =============================================================
# COMMON TRENDS TEST — Practical 5, Exercise 1
# =============================================================


# --- Step 1: Create the two time dummies ---
combined_data_pt5 <- combined_data %>%
  mutate(
    year_int = as.integer(as.character(year)),
    d1t = as.integer(year_int == 2019),      # t=1: 2019 (pre-treatment lead)
    d2t = as.integer(year_int >= 2020),      # t=2: post-treatment
  )

# --- Step 2: Estimate the Practical 5 specification ---
# Note: Subject_Group included additively as a control for composition
pt5_model <- lm(Y ~ British + d1t + d2t + British:d1t + British:d2t,data = combined_data_pt5)

summary(pt5_model)
