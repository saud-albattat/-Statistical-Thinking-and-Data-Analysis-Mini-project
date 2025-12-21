Introduction to Statistical Thinking and Data Analysis mini-project
================
Saud
2025-12-15

- [1. Project Overview and
  Objectives](#1-project-overview-and-objectives)
  - [Data Dictionary](#data-dictionary)
- [2. Setup and Data Cleaning](#2-setup-and-data-cleaning)
- [3. Objective 1: Factors for ESSVR
  Completion](#3-objective-1-factors-for-essvr-completion)
- [4. Objective 2: ESSVR Effect on Return to Work
  (RTW)](#4-objective-2-essvr-effect-on-return-to-work-rtw)
- [5. Objective 3: Impact on Health & Quality of
  Life](#5-objective-3-impact-on-health--quality-of-life)

## 1. Project Overview and Objectives

This project analyzes the outcomes of the ESSVR (Early Supported Stroke
Discharge Vocational Rehabilitation) trial. The analysis focuses on
three specific research objectives:

- **Objective 1:** To understand factors that might contribute to the
  successful completion of the ESSVR programme.
- **Objective 2:** To understand whether the ESSVR programme affected
  return to work (RTW) post-stroke.
- **Objective 3:** To critically evaluate whether the ESSVR programme
  affected health and quality of life, as measured by the composite
  health score.

### Data Dictionary

| Variable             | Description                                          |
|:---------------------|:-----------------------------------------------------|
| `id`                 | Individual identification number                     |
| `sex`                | Male or Female                                       |
| `age`                | Age in years                                         |
| `region`             | North West, South East, West Midlands, or North East |
| `work_status_pre`    | Work status prior to stroke                          |
| `hpw_pre`            | Hours per week worked prior to stroke                |
| `stroke_severity`    | Severity of stroke: Minor, Moderate, Severe          |
| `alloc`              | Allocation: ESSVR or Usual Care                      |
| `rtw_flg`            | Indicator: Returned to work                          |
| `rtw_dte`            | Date returned to work                                |
| `essvr_complete_flg` | Completion of ESSVR rehabilitation components        |
| `health_score`       | Composite health score (0-100) at 12 months          |

------------------------------------------------------------------------

## 2. Setup and Data Cleaning

``` r
# Load necessary libraries
library(tidyverse) 
library(survival)
library(survminer)
library(broom)
```

``` r
# Assuming data is loaded into environment as 'stroke_rtw'
# Add na.strings to treat empty cells as NA
data_working <- read.csv("stroke_rtw.csv", na.strings = c("", "NA"))
```

``` r
# Standardizing data types and cleaning factors
data_working <- data_working %>%
  mutate(
    # Logic for ESSVR completion status
    essvr_complete_flg = ifelse(alloc == "Usual Care" & is.na(essvr_complete_flg), 
                                "Not Applicable", essvr_complete_flg),
    essvr_complete_flg = case_when(
      essvr_complete_flg == 0 ~ "Not Successful",
      essvr_complete_flg == 1 ~ "Successful",
      TRUE ~ as.character(essvr_complete_flg)
    ),
    # Factor conversions
    sex = factor(sex, levels = c("Female", "Male")),
    stroke_severity = factor(stroke_severity),
    region = factor(region),
    alloc = factor(alloc),
    work_status_pre = factor(work_status_pre),
    rtw_flg = factor(rtw_flg),
    # Numeric conversions
    age = as.numeric(age),
    hpw_pre = as.numeric(hpw_pre)
  )

# Create a filtered dataset specifically for ESSVR analysis (Objective 1)
data_filtered <- data_working %>%
  filter(essvr_complete_flg != "Not Applicable") %>%
  mutate(
    essvr_complete_flg_binary = ifelse(essvr_complete_flg == "Successful", 1, 0),
    essvr_complete_flg = factor(essvr_complete_flg_binary, labels = c("Didnt complete", "Complete"))
  )
```

------------------------------------------------------------------------

## 3. Objective 1: Factors for ESSVR Completion

*Goal: To identify patient characteristics that predict successful
program completion.*

We use **Logistic Regression** for this binary outcome (Complete vs. Did
Not Complete).

``` r
# Visual Check: Age vs Completion
ggplot(data_filtered, aes(x = essvr_complete_flg, y = age, fill = essvr_complete_flg)) +
  geom_boxplot() +
  labs(title = "Objective 1: Age Distribution by ESSVR Completion", 
       x = "Completion Status", y = "Age") +
  theme_minimal()
```

![](Mini_project_files/figure-gfm/obj1_eda-1.png)<!-- -->

``` r
# Visual Check: working hours vs Completion
ggplot(data_filtered, aes(x = hpw_pre, fill = essvr_complete_flg)) +
  geom_histogram(position = "dodge", bins = 30) +
  labs(title = "Histogram of Hours Worked per Week by ESSVR Completion Status", x = "Hours Worked per Week", y = "Count") +
  theme_minimal()
```

![](Mini_project_files/figure-gfm/obj1_eda-2.png)<!-- -->

``` r
# Logistic Regression Model
# Relevel sex to reference "Male"
data_filtered$sex <- relevel(data_filtered$sex, ref = "Male")

logistic_model <- glm(essvr_complete_flg ~ age + sex + work_status_pre + hpw_pre + stroke_severity, 
                      data = data_filtered, family = binomial)

# Extract Odds Ratios
tidy_logit <- tidy(logistic_model, conf.int = TRUE, exponentiate = TRUE) %>%
  mutate(significance = ifelse(p.value < 0.05, "Significant", "Not Significant"))

# Visualization of Odds Ratios
ggplot(tidy_logit, aes(x = reorder(term, estimate), y = estimate, ymin = conf.low, ymax = conf.high, color = significance)) +
  geom_pointrange() +
  coord_flip() +
  labs(title = "Obj 1 Results: Predictors of ESSVR Completion (Odds Ratios)",
       x = "Predictor", y = "Odds Ratio (95% CI)") +
  scale_y_continuous(trans = 'log10') +
  theme_minimal() +
  scale_color_manual(values = c("Significant" = "blue", "Not Significant" = "red"))
```

![](Mini_project_files/figure-gfm/obj1_model-1.png)<!-- -->

------------------------------------------------------------------------

## 4. Objective 2: ESSVR Effect on Return to Work (RTW)

*Goal: To determine if the intervention (ESSVR) speeds up or increases
the likelihood of returning to work compared to usual care.*

We use **Survival Analysis** (Kaplan-Meier and Cox Regression).

``` r
# Prepare Survival Data
data_surv <- data_working %>%
  mutate(
    time_to_event = as.numeric(ifelse(!is.na(rtw_dte), 
                                      as.Date(rtw_dte) - as.Date(randomisation_dte), 
                                      as.Date(exit_assessment_dte) - as.Date(randomisation_dte))),
    event = ifelse(!is.na(rtw_dte), 1, 0) # 1 = Returned to work
  )

# Kaplan-Meier Curve
km_fit <- survfit(Surv(time_to_event, event) ~ alloc, data = data_surv)

ggsurvplot(km_fit, data = data_surv, 
           pval = TRUE, conf.int = TRUE, risk.table = TRUE, 
           title = "Obj 2: Time to Return to Work by Allocation",
           palette = c("#E7B800", "#2E9FDF"),
           ggtheme = theme_minimal())
```

![](Mini_project_files/figure-gfm/obj2_setup-1.png)<!-- -->

``` r
# Cox Proportional Hazards Model
# Split time to handle non-proportional hazards if necessary
data_surv_split <- survSplit(Surv(time_to_event, event) ~ ., data = data_surv, 
                             cut = c(30, 60, 90), episode = "time_group") %>%
  arrange(id, time_group) %>%
  group_by(id) %>%
  mutate(tstart = lag(time_to_event, default = 0)) %>%
  ungroup()

cox_model <- coxph(Surv(tstart, time_to_event, event) ~ alloc + time_group + age + sex + stroke_severity + work_status_pre + hpw_pre, 
                   data = data_surv_split)

# Visualizing Hazard Ratios
cox_results <- tidy(cox_model, conf.int = TRUE) %>%
  mutate(significance = ifelse(p.value < 0.05, "Significant", "Not Significant"),
         color = ifelse(significance == "Significant", "blue", "red"))

ggplot(cox_results, aes(x = term, y = estimate, ymin = conf.low, ymax = conf.high, color = color)) +
  geom_pointrange() +
  geom_hline(yintercept = 1, linetype = "dashed") +
  coord_flip() +
  labs(title = "Obj 2 Results: Cox Regression Hazard Ratios",
       subtitle = "Impact of ESSVR allocation on RTW rate controlling for other factors",
       y = "Hazard Ratio") +
  theme_minimal() +
  scale_color_identity()
```

![](Mini_project_files/figure-gfm/obj2_cox-1.png)<!-- -->

------------------------------------------------------------------------

## 5. Objective 3: Impact on Health & Quality of Life

*Goal: To evaluate if ESSVR improved the composite health score compared
to usual care.*

We use a **T-test** for simple comparison and **Linear Regression** to
control for confounders.

``` r
# Simple comparison
boxplot(health_score ~ alloc, data = data_working, 
        main = "Obj 3: Health Score Distribution by Group", 
        col = c("lightblue", "lightgreen"))
```

![](Mini_project_files/figure-gfm/obj3_ttest-1.png)<!-- -->

``` r
t.test(health_score ~ alloc, data = data_working)
```

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  health_score by alloc
    ## t = 1.2943, df = 1055.4, p-value = 0.1958
    ## alternative hypothesis: true difference in means between group ESSVR and group Usual Care is not equal to 0
    ## 95 percent confidence interval:
    ##  -0.5814933  2.8351607
    ## sample estimates:
    ##      mean in group ESSVR mean in group Usual Care 
    ##                 40.89279                 39.76596

``` r
# Linear Regression (Adjusted analysis)
lm_model <- lm(health_score ~ age + sex + work_status_pre + stroke_severity + alloc, data = data_working)

lm_summary <- tidy(lm_model) %>%
  mutate(significance = ifelse(p.value < 0.05, "Significant", "Not Significant")) %>% print()
```

    ## # A tibble: 10 × 6
    ##    term                       estimate std.error statistic  p.value significance
    ##    <chr>                         <dbl>     <dbl>     <dbl>    <dbl> <chr>       
    ##  1 (Intercept)                  58.2      3.55      16.4   8.31e-54 Significant 
    ##  2 age                          -0.170    0.0544    -3.12  1.86e- 3 Significant 
    ##  3 sexMale                      -3.63     0.912     -3.98  7.22e- 5 Significant 
    ##  4 work_status_preContractor    -1.65     1.71      -0.967 3.34e- 1 Not Signifi…
    ##  5 work_status_preFixedTerm     -2.19     1.47      -1.48  1.38e- 1 Not Signifi…
    ##  6 work_status_prePermanent     -1.26     1.31      -0.957 3.39e- 1 Not Signifi…
    ##  7 work_status_preSelfEmploy…   -2.30     1.64      -1.40  1.61e- 1 Not Signifi…
    ##  8 stroke_severityModerate      -4.45     0.915     -4.86  1.37e- 6 Significant 
    ##  9 stroke_severitySevere        -8.51     1.27      -6.73  2.86e-11 Significant 
    ## 10 allocUsual Care              -1.41     0.842     -1.67  9.51e- 2 Not Signifi…

``` r
ggplot(lm_summary, aes(x = term, y = estimate, color = significance)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error), width = 0.2) +
  coord_flip() +
  scale_color_manual(values = c("Significant" = "blue", "Not Significant" = "red")) +
  labs(title = "Obj 3 Results: Linear Regression for Health Score",
       subtitle = "Estimates showing impact on health score",
       y = "Estimate (Change in Score)") +
  theme_minimal()
```

![](Mini_project_files/figure-gfm/obj3_linear-1.png)<!-- -->
