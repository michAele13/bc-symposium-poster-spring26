#==============================================================================
# LIBRARIES
#==============================================================================
install.packages("tidyverse")
install.packages("haven")
install.packages("survey")
install.packages("broom")
install.packages("scales")
install.packages("patchwork")
install.packages("extrafont")
install.packages("modelsummary")
install.packages("gt")
install.packages("webshot2")

library(tidyverse)
library(haven)
library(survey)
library(broom)
library(scales)
library(patchwork)
library(extrafont)
library(modelsummary)
library(gt)
library(webshot2)
loadfonts(device = "win")
#==============================================================================
# LOAD RAW DATA
#==============================================================================
cps_raw <- read.csv("C:/Users/amand/RStudio/CPS_allData2015_2025.gz")

### VARIABLES ###
# YEAR (2015-2025)
# MONTH (April)
# AGE (16 - 65)
# SEX (M/F)
# RACE (100,200,300-999)
# EMPSTAT
# LABORFORCE
# UHRSWORKT
# EDUC
# DIFFANY
# COVIDTELEW
# TELWRKPAY
# TELWRKHR

# ASECCFLAG, ASECWTH, ASECWT
# CPSID, CPSIDP, CPSIDV
# HWTFINL, WTFINL, PERNUM, SERIAL

raw_check <- read.csv("C:/Users/amand/RStudio/CPS_allData2015_2025.gz")
table(raw_check$LABFORCE)
#==============================================================================
# DATASET 1 - EMPLOYMENT ANALYSIS (2015-2025)
# Includes unemployed, used for employment rate charts and regression
#==============================================================================
disability_emp <- cps_raw %>%
  filter(MONTH == 4) %>%
  filter(AGE >= 18 & AGE <= 64) %>%
  filter(EMPSTAT %in% c(10, 12, 20, 21, 22)) %>%
  mutate(
    employment = ifelse(EMPSTAT %in% c(10, 12), 1, 0),
    difficulty = ifelse(DIFFANY == 2, 1, 0),
    disability_status = ifelse(difficulty == 1,
                               "With Disability", "Without Disability"),
    education = case_when(
      EDUC <= 72 ~ "HS or Less",
      EDUC >= 73 & EDUC <= 110 ~ "Some College",
      EDUC >= 111 & EDUC <= 122 ~ "College Grad",
      EDUC >= 123 ~ "Advanced Degree",
      TRUE ~ NA_character_
    ),
    bach_plus = ifelse(EDUC >= 111, 1, 0),
    white = ifelse(RACE == 100, 1, 0),
    black = ifelse(RACE == 200, 1, 0),
    other = ifelse(RACE > 200, 1, 0)
  ) %>%
  filter(!is.na(difficulty))

emp_age_groups <- disability_emp %>%
  mutate(age_group = case_when(
    AGE >= 18 & AGE <= 29 ~ "18-29",
    AGE >= 30 & AGE <= 44 ~ "30-44",
    AGE >= 45 & AGE <= 64 ~ "45-64",
    TRUE ~ NA_character_
  )) %>%
  drop_na(age_group)

#==============================================================================
# DATASET 2 - WFH ANALYSIS (2023-2025)
# Employed only, used for telework charts
#==============================================================================
cps_clean <- cps_raw %>%
  filter(MONTH == 4) %>%
  filter(AGE >= 18 & AGE <= 64) %>%
  filter(EMPSTAT %in% c(10, 12)) %>%
  mutate(
    has_disability = case_when(
      DIFFANY == 2 ~ 1,
      DIFFANY == 1 ~ 0,
      TRUE ~ NA_real_
    ),
    disability_status = ifelse(has_disability == 1,
                               "With Disability", "Without Disability"),
    wfh_hours = case_when(
      TELWRKHR >= 1 & TELWRKHR <= 80 ~ TELWRKHR,
      TELWRKHR == 999 ~ 0,
      TRUE ~ NA_real_
    ),
    wfh_any = case_when(
      TELWRKHR >= 1 & TELWRKHR <= 80 ~ 1,
      TELWRKHR == 999 ~ 0,
      TRUE ~ NA_real_
    ),
    wfh_fulltime = ifelse(TELWRKHR >= 35 & TELWRKHR <= 80, 1, 0),
    wfh_hybrid = ifelse(TELWRKHR >= 1 & TELWRKHR < 35, 1, 0),
    education = case_when(
      EDUC <= 72 ~ "HS or Less",
      EDUC >= 73 & EDUC <= 110 ~ "Some College",
      EDUC >= 111 & EDUC <= 122 ~ "College Grad",
      EDUC >= 123 ~ "Advanced Degree",
      TRUE ~ NA_character_
    ),
    age_group = case_when(
      AGE >= 18 & AGE <= 29 ~ "18-29",
      AGE >= 30 & AGE <= 44 ~ "30-44",
      AGE >= 45 & AGE <= 64 ~ "45-64"
    )
  ) %>%
  filter(!is.na(has_disability))

cps_analysis <- cps_clean %>% filter(!is.na(wfh_any))

#==============================================================================
# ENHANCED DESCRIPTIVE STATISTICS (by: D. Belyn)
#==============================================================================
# 1. WFH patterns by year and disability
wfh_detailed <- cps_analysis %>%
  group_by(YEAR, disability_status) %>%
  summarise(
    n = n(),
    wfh_any_rate = weighted.mean(wfh_any, WTFINL) * 100,
    wfh_fulltime_rate = weighted.mean(wfh_fulltime, WTFINL, na.rm=TRUE) * 100,
    wfh_hybrid_rate = weighted.mean(wfh_hybrid, WTFINL, na.rm=TRUE) * 100,
    avg_wfh_hours = weighted.mean(wfh_hours, WTFINL, na.rm=TRUE),
    median_wfh_hours = median(wfh_hours, na.rm=TRUE),
    .groups = "drop"
  )

print(wfh_detailed)

# 2. WFH by education and disability
wfh_education <- cps_analysis %>%
  filter(!is.na(education)) %>%
  group_by(education, disability_status) %>%
  summarise(
    n = n(),
    wfh_rate = weighted.mean(wfh_any, WTFINL) * 100,
    avg_hours = weighted.mean(wfh_hours, WTFINL, na.rm=TRUE),
    .groups = "drop"
  )

print(wfh_education)

# 3. WFH by age group and disability
wfh_age <- cps_analysis %>%
  group_by(age_group, disability_status) %>%
  summarise(
    n = n(),
    wfh_rate = weighted.mean(wfh_any, WTFINL) * 100,
    avg_hours = weighted.mean(wfh_hours, WTFINL, na.rm=TRUE),
    .groups = "drop")

print(wfh_age)

# 4. Distribution of WFH hours
wfh_distribution <- cps_analysis %>%
  filter(wfh_hours > 0) %>%
  group_by(disability_status) %>%
  summarise(
    mean = weighted.mean(wfh_hours, WTFINL),
    median = median(wfh_hours),
    q25 = quantile(wfh_hours, 0.25),
    q75 = quantile(wfh_hours, 0.75),
    .groups = "drop")

print(wfh_distribution)

#==============================================================================
# THEME AND COLOR PALETTES (by: A. Marrero)
#==============================================================================
palette_inclusive <- c(
  "With Disability" = "#7CC3A2",
  "Without Disability" = "#0A7C7E"
)

palette_categories <- c(
  "No WFH" = "#2B3A4E",
  "Occasional (1-19 hrs)" = "#E9B34A",
  "Part-Time (20-34 hrs)" = "#FF6B4A",
  "Full-Time (35+ hrs)" = "#9B59B5"
)

palette_gap <- c(
  "Any WFH Rate (pp)" = "#E9B34A",
  "Full-Time WFH Rate (pp)" = "#FF6B4A",
  "Avg WFH Hours Difference" = "#9B59B5"
)

theme_inclusive <- theme_minimal() +
  theme(
    text = element_text(family = "Arial", color = "#2B3A4E"),
    plot.title = element_text(face = "bold", size = 13, color = "#2B3A4E"),
    plot.subtitle = element_text(size = 10, color = "#2B3A4E"),
    plot.background = element_rect(fill = "#F4F1EB", color = NA),
    panel.background = element_rect(fill = "#F4F1EB", color = NA),
    panel.grid.major = element_line(color = "#E0DED8"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "#2B3A4E"),
    axis.title = element_text(color = "#2B3A4E"),
    legend.position = "bottom",
    legend.text = element_text(color = "#2B3A4E")
  )

#==============================================================================
# CHARTS BELOW
#==============================================================================

#==============================================================================
# VISUALIZATION 1: Employment Rate by Disability Status (by: A. Marrero)
#==============================================================================
# Calculate employment rates by year and disability
emp_by_year_disability <- disability_emp %>%
  mutate(disability = ifelse(difficulty == 1, "With Disability", "Without Disability")) %>%
  group_by(YEAR, disability) %>%
  summarise(
    p = mean(employment),
    n = n(),
    se = sqrt(p * (1 - p) / n),
    lower = p - 1.96 * se,
    upper = p + 1.96 * se,
    .groups = "drop"
  )

# Plot
a <- ggplot(emp_by_year_disability, aes(x = as.factor(YEAR), y = p, fill = disability)) +
  geom_col(position = position_dodge(width = 0.8)) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = position_dodge(width = 0.8),
    width = 0.25
  ) +
  geom_text(aes(y = 0.85, label = scales::percent(p, accuracy = 0.1)),
            position = position_dodge(width = 0.8),
            vjust = 0.35, hjust = -0.2, angle = 90, size = 3) +
  scale_y_continuous(labels = scales::percent) +
  coord_cartesian(ylim = c(0.80, 1)) +
  labs(
    title = "Employment Rate by Disability Status Across Years",
    subtitle = "April data, 2015-2025",
    x = "Year",
    y = "Employment Rate (95% CI)",
    fill = "Disability Status"
  ) +
  scale_fill_manual(values = c("With Disability" = "#7CC3A2", 
                               "Without Disability" = "#0A7C7E")) +
  theme_minimal() +
  theme(legend.position = "bottom")+
  theme_inclusive

print(a)
ggsave(
  filename = "Employment_Rate_2015_2025.jpeg",
  plot = a,
  width = 9,
  height = 8,
  dpi = 300
)

#==============================================================================
# VISUALIZATION 2: Employment Gap between Disabled and Non-Disabled Workers 
# (by: L. Urwick)
#==============================================================================
april_lf_coef <- function(year_value){
  df_year <- cps_raw %>%
    filter(YEAR == year_value, MONTH == 4) %>%
    filter(AGE >= 18 & AGE <= 64) %>%
    mutate(
      in_lf = if_else(LABFORCE == 2, 1, 0),
      female = if_else(SEX == 2, 1, 0),
      educ_cat = case_when(
        EDUC < 73 ~ "Some_HS",
        EDUC == 73 ~ "HS",
        EDUC %in% c(81,91,92) ~ "Associate",
        EDUC == 111 ~ "Bachelors",
        EDUC >= 123 ~ "Graduate",
        TRUE ~ NA_character_
      ),
      race_cat = case_when(
        RACE == 100 ~ "White",
        RACE == 200 ~ "Black",
        TRUE ~ "Other"
      ),
      diffany = case_when(
        DIFFANY == 2 ~ 1,
        DIFFANY == 1 ~ 0,
        TRUE ~ NA_real_
      )
    ) %>%
    mutate(
      educ_cat = factor(educ_cat),
      race_cat = factor(race_cat)
    ) %>%
    filter(
      !is.na(in_lf),
      !is.na(female),
      !is.na(race_cat),
      !is.na(educ_cat),
      !is.na(diffany)
    )
  
  model <- lm(in_lf ~ female + race_cat + educ_cat + diffany, data = df_year)
  
  coef_val <- coef(model)["diffany"]
  se_val <- summary(model)$coefficients["diffany", "Std. Error"]
  
  data.frame(
    year = year_value,
    coef = coef_val,
    se = se_val
  )
}

results_lf <- bind_rows(lapply(2015:2025, april_lf_coef))

results_lf <- results_lf %>%
  mutate(
    coef_pp = coef * -100,
    se_pp = se * 100,
    gap_change = coef_pp - lag(coef_pp)
  )

# Graph
p <- ggplot(results_lf, aes(x = year, y = coef_pp)) +
  
  # Zero reference line
  # geom_hline(
   # yintercept = 0,
    # linetype = "dashed",
    # color = "#0A7C7E",
    # linewidth = 0.8
  # ) +
  
  # COVID marker
  geom_vline(
    xintercept = 2020,
    linetype = "dashed",
    color = "#0A7C7E",
    linewidth = 1
  ) +
  
  # Line and points
  geom_line(color = "#7CC3A2", linewidth = 1.3, na.rm = TRUE) +
  geom_point(color = "#7CC3A2", size = 3) +
  geom_text(
    aes(
      x = year + 0.15,
      y=coef_pp + 2,
      label = ifelse(year == 2015, "", sprintf("%.1f%%", gap_change))
      ),
    angle=90,
    size=3.5,
    color="#7CC3A2"
  ) +
  
  # Confidence intervals
  geom_errorbar(
    aes(ymin = coef_pp - 1.96 * se_pp,
        ymax = coef_pp + 1.96 * se_pp),
    width = 0.15,
    color = "#0A7C7E",
    linewidth = 0.8
  ) +
  
  # COVID text label
  annotate(
    "text",
    x = 2020,
    y = 34,
    label = "COVID-19",
    angle = 90,
    color = "#0A7C7E",
    size = 5,
    fontface = "bold",
    vjust = 1.5
  ) +
  
  scale_x_continuous(breaks = 2015:2025) +
  
  labs(
    title = "Employment Gap between Disabled and Non-Disabled Workers",
    subtitle = "Percentage point gap (Non-Disabled minus Disabled), 
                April each year, 2015–2025",
    x = "Year",
    y = "Change in Gap (Percentage Points)"
  ) +
  
  theme_inclusive +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.title = element_text(face = "bold")
  ) +
  coord_cartesian(ylim = c(32, 48))

# Show graph
print(p)

# Save as JPEG
ggsave(
  filename = "Disability_LF_Gap_2015_2025.jpeg",
  plot = p,
  width = 9,
  height = 6,
  dpi = 300
)

#==============================================================================
# VISUALIZATION 3: WFH by Education Level (by: D. Belyn)
#==============================================================================

wfh_education <- cps_analysis %>%
  filter(!is.na(education)) %>%
  group_by(education, disability_status) %>%
  summarise(
    n = n(),
    wfh_rate = weighted.mean(wfh_any, WTFINL) * 100,
    p = weighted.mean(wfh_any, WTFINL),
    se = sqrt(p * (1 - p) / n),
    lower = (p - 1.96 * se) * 100,
    upper = (p + 1.96 * se) * 100,
    avg_hours = weighted.mean(wfh_hours, WTFINL, na.rm = TRUE),
    .groups = "drop"
  )

p3 <- ggplot(wfh_education, aes(x = reorder(education, wfh_rate), 
                                y = wfh_rate, fill = disability_status)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = position_dodge(width = 0.8),
    width = 0.25
  ) +
  geom_text(aes(y=-2,label = paste0(round(wfh_rate, 1), "%")), 
            position = position_dodge(width = 0.8), 
            vjust = -0.4, size = 3, color = "#2B3A4E") +
  coord_cartesian(ylim = c(-1, 45)) +
  labs(
    title = "WFH Rates by Education Level and Disability Status",
    subtitle = "Pooled 2023-2025 Data",
    x = "",
    y = "WFH Rate (%)",
    fill = "Disability Status"
  ) +
  scale_fill_manual(values = c("With Disability" = "#7CC3A2", 
                               "Without Disability" = "#0A7C7E")) +
  theme_inclusive +
  theme(
    plot.title = element_text(face = "bold", size = 13)
  )

print(p3)
ggsave("wfh_by_education.png", p3, width = 8, height = 6, dpi = 300)
#==============================================================================
# VISUALIZATION 4: WFH by Age Group (by: D. Belyn)
#==============================================================================

wfh_age <- cps_analysis %>%
  group_by(age_group, disability_status) %>%
  summarise(
    n = n(),
    wfh_rate = weighted.mean(wfh_any, WTFINL) * 100,
    p = weighted.mean(wfh_any, WTFINL),
    se = sqrt(p * (1 - p) / n),
    lower = (p - 1.96 * se) * 100,
    upper = (p + 1.96 * se) * 100,
    avg_hours = weighted.mean(wfh_hours, WTFINL, na.rm = TRUE),
    .groups = "drop"
  )

p4 <- ggplot(wfh_age, aes(x = age_group, y = wfh_rate, fill = disability_status)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = position_dodge(width = 0.8),
    width = 0.25
  ) +
  geom_text(aes(y=-2,label = paste0(round(wfh_rate, 1), "%")), 
            position = position_dodge(width = 0.8), 
            vjust = -0.5, size = 3.5, color = "#2B3A4E") +
  coord_cartesian(ylim = c(-1, 28)) +
  labs(
    title = "WFH Rates by Age Group and Disability Status",
    subtitle = "Pooled 2023-2025 Data",
    x = "Age Group",
    y = "WFH Rate (%)",
    fill = "Disability Status"
  ) +
  scale_fill_manual(values = c("With Disability" = "#7CC3A2", 
                               "Without Disability" = "#0A7C7E")) +
  theme_inclusive +
  theme(
    plot.title = element_text(face = "bold", size = 13)
  )

print(p4)
ggsave("wfh_by_age.png", p4, width = 8, height = 6, dpi = 300)

#==============================================================================
# VISUALIZATION 5: WFH Rates Over Time (Multiple Metrics) (by: D. Belyn)
#==============================================================================

wfh_detailed <- cps_analysis %>%
  group_by(YEAR, disability_status) %>%
  summarise(
    n = n(),
    wfh_any_rate = weighted.mean(wfh_any, WTFINL) * 100,
    wfh_fulltime_rate = weighted.mean(wfh_fulltime, WTFINL) * 100,
    wfh_hybrid_rate = weighted.mean(wfh_hybrid, WTFINL) * 100,
    # Standard errors for each metric
    se_any = sqrt((wfh_any_rate/100) * (1 - wfh_any_rate/100) / n) * 100,
    se_fulltime = sqrt((wfh_fulltime_rate/100) * (1 - wfh_fulltime_rate/100) / n) * 100,
    se_hybrid = sqrt((wfh_hybrid_rate/100) * (1 - wfh_hybrid_rate/100) / n) * 100,
    avg_wfh_hours = weighted.mean(wfh_hours, WTFINL, na.rm = TRUE),
    .groups = "drop"
  )

p1 <- wfh_detailed %>%
  select(YEAR, disability_status, wfh_any_rate, wfh_fulltime_rate, wfh_hybrid_rate,
         se_any, se_fulltime, se_hybrid) %>%
  pivot_longer(
    cols = c(wfh_any_rate, wfh_fulltime_rate, wfh_hybrid_rate),
    names_to = "metric", values_to = "rate"
  ) %>%
  mutate(
    se = case_when(
      metric == "wfh_any_rate" ~ se_any,
      metric == "wfh_fulltime_rate" ~ se_fulltime,
      metric == "wfh_hybrid_rate" ~ se_hybrid
    ),
    lower = rate - 1.96 * se,
    upper = rate + 1.96 * se,
    metric = case_when(
      metric == "wfh_any_rate" ~ "Any WFH",
      metric == "wfh_fulltime_rate" ~ "Full-Time WFH (35+ hrs)",
      metric == "wfh_hybrid_rate" ~ "Hybrid WFH (1-34 hrs)"
    )
  ) %>%
  ggplot(aes(x = YEAR, y = rate, color = disability_status, linetype = disability_status)) +
  geom_ribbon(aes(ymin = lower, ymax = upper, fill = disability_status), 
              alpha = 0.15, color = NA) +
  geom_line(size = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~metric, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(2023, 2024, 2025)) +
  labs(
    title = "Work from Home Patterns by Disability Status (2023-2025)",
    subtitle = "April CPS Data, Employed Adults Ages 18-64",
    x = "Year",
    y = "Percentage (%)",
    color = "Disability Status",
    linetype = "Disability Status",
    fill = "Disability Status"
  ) +
  scale_color_manual(values = c("With Disability" = "#7CC3A2",
                                "Without Disability" = "#0A7C7E")) +
  scale_fill_manual(values = c("With Disability" = "#7CC3A2",
                               "Without Disability" = "#0A7C7E")) +
  theme_inclusive +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    strip.text = element_text(face = "bold", size = 10)
  )

print(p1)
ggsave("wfh_patterns_over_time.png", p1, width = 8, height = 6, dpi = 300)

#=============================================================================
# TABLE: Regression of education and age (by: A. Marrero)
#=============================================================================

logit_mod2 <- glm(employment ~ difficulty + education + age_group, 
                  data = emp_age_groups,
                  family = binomial(link = "logit"))

summary(logit_mod2)

reg_table <- data.frame(
  Variable = c("Intercept", "Disability Status", "High School or Less", 
               "Some College", "College Graduate"),
  Estimate = c("3.46***", "-0.76***", "-1.48***", "-0.95***", "-0.38***"),
  p_value = c("<0.001", "<0.001", "<0.001", "<0.001", "<0.001")
)

reg_table %>%
  gt() %>%
  tab_header(
    title = "Logistic Regression: Predictors of Employment"
  ) %>%
  fmt_number(columns = Estimate, decimals = 2) %>%
  tab_source_note("* p<0.05, ** p<0.01, *** p<0.001") %>%
  tab_options(
    heading.background.color = "#0A7C7E",
    column_labels.background.color = "#7CC3A2"
  ) %>%
  gtsave("regression_table.png")
