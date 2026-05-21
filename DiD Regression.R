library(dplyr)
library(stringr)
library(readxl)
library(readr)

setwd("C:/Users/arvin/Desktop/Arvind/Work/2025-2026/University/Semester 2/Microeconometrics/Midterm/Datasets")

# --- HELPER: Load subject group mapping ---
load_group_mapping <- function(file) {
  lines <- readLines(file)
  lines <- gsub("^[ ]*\\d+\\.", "", lines)
  pairs <- strsplit(lines, ": ")
  setNames(sapply(pairs, `[`, 2), sapply(pairs, `[`, 1))
}

# --- HELPER: Apply subject grouping and aggregate ---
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

german_raw <- read_excel("21311-0003_en.xlsx")

german_data_combined <- german_raw %>%
  mutate(
    is_wt_row = !is.na(str_extract(`Students: Germany, semester, nationality, sex, subject`, "WT \\d{4}/\\d{2}")),
    group     = cumsum(is_wt_row),
    year      = 1997 + group
  ) %>%
  filter(year >= 2014, year <= 2025) %>%
  select(year, Subject = ...2, German_Total = ...7, Foreign_Total = ...13, Overall_Total = ...19) %>%
  mutate(across(c(German_Total, Foreign_Total, Overall_Total), as.integer)) %>%
  na.omit() %>%
  filter(Overall_Total >= 10000)

german_mapping <- load_group_mapping("Groups.txt")

german_data_combined <- german_data_combined %>%
  mutate(Subject_Group = coalesce(german_mapping[Subject], Subject)) %>%
  group_by(year, Subject_Group) %>%
  summarize(across(c(German_Total, Foreign_Total, Overall_Total), sum, na.rm = TRUE), .groups = "drop") %>%
  filter(Subject_Group != "Total") %>%
  mutate(
    Post          = as.integer(year >= 2020),
    Subject_Group = as.factor(Subject_Group)
  )

# =============================================================
# 2. UK DATA
# =============================================================

uk_mapping <- load_group_mapping("Groups 2.txt")

uk_data_combined <- list.files(pattern = "table-49-\\(20\\d{2}-\\d{2}\\).csv") %>%
  lapply(function(file) {
    yr <- as.integer(str_match(file, "20(\\d{2})-")[2]) + 2000
    read_csv(file, skip = 13, col_names = TRUE) %>%
      filter(Number != 0) %>%
      mutate(subject_code = str_extract(`CAH level subject`, "^\\d{2}")) %>%
      group_by(subject_code) %>%
      summarize(`CAH level subject` = first(`CAH level subject`), Number = sum(Number), .groups = "drop") %>%
      mutate(
        Subject_Group = coalesce(uk_mapping[`CAH level subject`], `CAH level subject`),
        year = yr
      ) %>%
      group_by(year, Subject_Group) %>%
      summarize(Number = sum(Number, na.rm = TRUE), .groups = "drop")
  }) %>%
  bind_rows() %>%
  filter(Subject_Group != "Total") %>%
  mutate(
    Post          = as.integer(year >= 2020),
    Subject_Group = as.factor(Subject_Group)
  )

# =============================================================
# 3. REGRESSIONS  
# =============================================================

german_model <- lm(Overall_Total ~ Post * Subject_Group, data = german_data_combined)
summary(german_model)

uk_model <- lm(Number ~ Post * Subject_Group, data = uk_data_combined)
summary(uk_model)


library(ggplot2)
library(dplyr)

# =============================================================
# 4. GERMAN PLOT
# =============================================================

german_plot_data <- german_data_combined %>%
  group_by(year, Subject_Group) %>%
  summarize(Overall_Total = sum(Overall_Total, na.rm = TRUE), .groups = "drop")

german_plot <- ggplot(german_plot_data, aes(x = year, y = Overall_Total / 1000, 
                                            color = Subject_Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2020, linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = 2020.1, y = max(german_plot_data$Overall_Total / 1000) * 0.95,
           label = "Post period", hjust = 0, size = 3.5) +
  scale_x_continuous(breaks = 2014:2025) +
  labs(
    title    = "German University Enrolment by Subject Group (2014–2025)",
    x        = "Year",
    y        = "Students (thousands)",
    color    = "Subject Group"
  ) +
  theme_minimal() +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold"),
    plot.title       = element_text(face = "bold", hjust = 0.5)
  )

# =============================================================
# 5. UK PLOT
# =============================================================

uk_plot_data <- uk_data_combined %>%
  group_by(year, Subject_Group) %>%
  summarize(Number = sum(Number, na.rm = TRUE), .groups = "drop")

uk_plot <- ggplot(uk_plot_data, aes(x = year, y = Number / 1000,
                                    color = Subject_Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2020, linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = 2020.1, y = max(uk_plot_data$Number / 1000) * 0.95,
           label = "Post period", hjust = 0, size = 3.5) +
  scale_x_continuous(breaks = 2014:2025) +
  labs(
    title = "UK University Enrolment by Subject Group (2014–2025)",
    x     = "Year",
    y     = "Students (thousands)",
    color = "Subject Group"
  ) +
  theme_minimal() +
  theme(
    axis.text.x     = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    legend.title    = element_text(face = "bold"),
    plot.title      = element_text(face = "bold", hjust = 0.5)
  )

# =============================================================
# 6. COMBINED PANEL (side by side)
# =============================================================
library(patchwork)

combined_plot <- german_plot + uk_plot +
  plot_layout(ncol = 2, guides = "collect") &
  theme(legend.position = "bottom")

# =============================================================
# DISPLAY / SAVE
# =============================================================

print(german_plot)
print(uk_plot)
print(combined_plot)

# =============================================================
# COMMON TRENDS TEST — Practical 5, Exercise 1 (Exact Specification)
# =============================================================
# Y_igt = β0 + β1*British + β2*d1t + β3*d2t 
#             + θ_{-1}*(British × d1t) 
#             + τ*(British × d2t) 
#             + u_igt
#
# Where:
#   t = 0 (reference): 2014–2018  — pre-pre period
#   d1t = 1 if year == 2019       — t=1: pre-treatment period (the "lead")
#   d2t = 1 if year >= 2020       — t=2: post-treatment period
#
# Key result from PS5: θ_{-1} = 0 iff common trends holds between t=0 and t=1
# τ is the DiD ATT estimate
# =============================================================

library(dplyr)
library(ggplot2)
library(broom)

# --- Step 1: Create the two time dummies ---
combined_data_pt5 <- combined_data %>%
  mutate(
    year_int = as.integer(as.character(year)),
    d1t = as.integer(year_int == 2019),      # t=1: 2019 (pre-treatment lead)
    d2t = as.integer(year_int >= 2020),      # t=2: post-treatment
    British_num = as.integer(as.character(British))  # ensure numeric not factor
  )

# --- Step 2: Estimate the Practical 5 specification ---
# Note: Subject_Group included additively as a control for composition
pt5_model <- lm(Share ~ British_num + d1t + d2t 
                + British_num:d1t 
                + British_num:d2t 
                + Subject_Group,
                data = combined_data_pt5)

summary(pt5_model)

# --- Step 3: Extract and display the key coefficients ---
pt5_results <- tidy(pt5_model, conf.int = TRUE) %>%
  filter(term %in% c("British_num", "d1t", "d2t",
                     "British_num:d1t", "British_num:d2t"))

cat("\n================================================================\n")
cat("Practical 5, Exercise 1 — Key Coefficients\n")
cat("================================================================\n")
cat(sprintf("β1  (British main effect):          %.6f  (se: %.6f, p: %.4f)\n",
            pt5_results$estimate[pt5_results$term == "British_num"],
            pt5_results$std.error[pt5_results$term == "British_num"],
            pt5_results$p.value[pt5_results$term == "British_num"]))
cat(sprintf("β2  (d1t: year == 2019):            %.6f  (se: %.6f, p: %.4f)\n",
            pt5_results$estimate[pt5_results$term == "d1t"],
            pt5_results$std.error[pt5_results$term == "d1t"],
            pt5_results$p.value[pt5_results$term == "d1t"]))
cat(sprintf("β3  (d2t: year >= 2020):            %.6f  (se: %.6f, p: %.4f)\n",
            pt5_results$estimate[pt5_results$term == "d2t"],
            pt5_results$std.error[pt5_results$term == "d2t"],
            pt5_results$p.value[pt5_results$term == "d2t"]))
cat(sprintf("θ-1 (British × d1t) [LEAD]:         %.6f  (se: %.6f, p: %.4f)\n",
            pt5_results$estimate[pt5_results$term == "British_num:d1t"],
            pt5_results$std.error[pt5_results$term == "British_num:d1t"],
            pt5_results$p.value[pt5_results$term == "British_num:d1t"]))
cat(sprintf("τ   (British × d2t) [DiD ATT]:      %.6f  (se: %.6f, p: %.4f)\n",
            pt5_results$estimate[pt5_results$term == "British_num:d2t"],
            pt5_results$std.error[pt5_results$term == "British_num:d2t"],
            pt5_results$p.value[pt5_results$term == "British_num:d2t"]))

# --- Step 4: Test θ_{-1} = 0 (the formal common trends test) ---
cat("\n================================================================\n")
cat("Common Trends Test: H0: θ_{-1} = 0\n")
cat("i.e. H0: British_num:d1t = 0\n")
cat("Reject H0 → pre-trends differ → parallel trends violated\n")
cat("Fail to reject → consistent with parallel trends\n")
cat("================================================================\n\n")

# t-test directly from summary (single restriction)
theta_row <- pt5_results %>% filter(term == "British_num:d1t")
cat(sprintf("t-statistic: %.4f\n", theta_row$estimate / theta_row$std.error))
cat(sprintf("p-value:     %.4f\n", theta_row$p.value))
cat(sprintf("95%% CI:      [%.6f, %.6f]\n", theta_row$conf.low, theta_row$conf.high))

if (theta_row$p.value > 0.05) {
  cat("\nResult: Fail to reject H0 → Common trends assumption is supported.\n")
} else {
  cat("\nResult: Reject H0 → Evidence against parallel trends.\n")
}

# --- Step 5: Visualise the 3-period DiD ---
# Compute group-period means for the canonical DiD plot
means_plot <- combined_data_pt5 %>%
  mutate(
    Period = case_when(
      year_int <= 2018 ~ "t=0\n(2014-2018)",
      year_int == 2019 ~ "t=1\n(2019)",
      year_int >= 2020 ~ "t=2\n(2020-2024)"
    ),
    Period = factor(Period, levels = c("t=0\n(2014-2018)",
                                       "t=1\n(2019)",
                                       "t=2\n(2020-2024)")),
    Group = ifelse(British_num == 1, "UK (Treated)", "Germany (Control)")
  ) %>%
  group_by(Group, Period) %>%
  summarise(mean_Share = mean(Share, na.rm = TRUE), .groups = "drop")

ggplot(means_plot, aes(x = Period, y = mean_Share,
                       color = Group, group = Group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  # Annotate θ_{-1} (the lead gap at t=1)
  annotate("segment",
           x = 2, xend = 2,
           y = means_plot$mean_Share[means_plot$Group == "Germany (Control)" &
                                       means_plot$Period == "t=1\n(2019)"],
           yend = means_plot$mean_Share[means_plot$Group == "UK (Treated)" &
                                          means_plot$Period == "t=1\n(2019)"],
           linetype = "dotted", color = "black", linewidth = 1) +
  annotate("text", x = 2.08,
           y = mean(means_plot$mean_Share[means_plot$Period == "t=1\n(2019)"]),
           label = expression(theta[-1] ~ "(should be 0)"),
           hjust = 0, size = 3.5) +
  # Annotate τ (the DiD gap at t=2)
  annotate("segment",
           x = 3, xend = 3,
           y = means_plot$mean_Share[means_plot$Group == "Germany (Control)" &
                                       means_plot$Period == "t=2\n(2020-2024)"],
           yend = means_plot$mean_Share[means_plot$Group == "UK (Treated)" &
                                          means_plot$Period == "t=2\n(2020-2024)"],
           linetype = "dotted", color = "black", linewidth = 1) +
  annotate("text", x = 3.08,
           y = mean(means_plot$mean_Share[means_plot$Period == "t=2\n(2020-2024)"]),
           label = expression(tau ~ "(DiD ATT)"),
           hjust = 0, size = 3.5) +
  scale_color_manual(values = c("UK (Treated)" = "#D6604D",
                                "Germany (Control)" = "#2166AC")) +
  labs(
    title    = "Common Trends Test: 3-Period DiD",
    subtitle = expression(paste(
      "Parallel trends requires ", theta[-1], " = 0: ",
      "UK and Germany should move together from t=0 to t=1"
    )),
    x        = "Period",
    y        = "Mean Share of Total Students",
    color    = NULL,
    caption  = "t=0: 2014-2018 (reference) | t=1: 2019 (lead) | t=2: 2020-2024 (post-treatment)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, color = "grey40", size = 11),
    legend.position = "bottom"
  )