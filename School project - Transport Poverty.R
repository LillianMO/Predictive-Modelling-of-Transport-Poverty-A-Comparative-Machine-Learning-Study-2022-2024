library(tidyverse)


# BDAT 604: Group Project Dataset

simulate_numcws <- function(n = 500000, seed = 604) {
  library(tidyverse)
  set.seed(seed)
  
  # -- 1. IDENTIFIERS ----------------------------------------------------------
  
  respondent_id  <- 1:n
  household_id   <- sample(1:(n * 0.4), n, replace = TRUE)
  
  country <- sample(
    c("Ghana", "Nigeria", "Kenya", "Ethiopia",
      "Senegal", "South Africa"),
    n, TRUE,
    prob = c(0.20, 0.25, 0.18, 0.12, 0.10, 0.15)
  )
  
  city <- case_when(
    country == "Ghana"        ~ sample(c("Accra", "Kumasi"), n, TRUE,
                                       prob = c(0.70, 0.30)),
    country == "Nigeria"      ~ sample(c("Lagos", "Abuja", "Kano"), n, TRUE,
                                       prob = c(0.55, 0.30, 0.15)),
    country == "Kenya"        ~ sample(c("Nairobi", "Mombasa"), n, TRUE,
                                       prob = c(0.75, 0.25)),
    country == "Ethiopia"     ~ sample(c("Addis Ababa"), n, TRUE),
    country == "Senegal"      ~ sample(c("Dakar"), n, TRUE),
    country == "South Africa" ~ sample(c("Johannesburg", "Cape Town"), n, TRUE,
                                       prob = c(0.60, 0.40)),
    TRUE ~ "Unknown"
  )
  
  city_tier <- case_when(
    city %in% c("Lagos", "Nairobi", "Johannesburg",
                "Cape Town", "Accra") ~ "Tier1",
    city %in% c("Abuja", "Addis Ababa",
                "Dakar", "Kumasi")    ~ "Tier2",
    TRUE                              ~ "Tier3"
  )
  
  survey_year <- sample(2022:2024, n, TRUE,
                        prob = c(0.30, 0.35, 0.35))
  
  survey_month <- sample(1:12, n, TRUE)
  
  # -- 2. DEMOGRAPHICS ---------------------------------------------------------
  
  age <- pmax(16, pmin(75, round(rnorm(n, mean = 34, sd = 11))))
  
  sex <- sample(c("Male", "Female"), n, TRUE,
                prob = c(0.52, 0.48))
  
  education <- sample(
    c("None", "Primary", "Secondary",
      "Tertiary", "Postgraduate"),
    n, TRUE,
    prob = c(0.06, 0.18, 0.32, 0.33, 0.11)
  )
  
  marital_status <- sample(
    c("Single", "Married", "Divorced", "Widowed"),
    n, TRUE,
    prob = c(0.38, 0.48, 0.09, 0.05)
  )
  
  household_size <- pmax(1, round(rnorm(n, mean = 4.2, sd = 1.8)))
  
  num_children <- pmax(0, rpois(n, lambda = ifelse(
    marital_status == "Married", 2.1, 0.8
  )))
  
  # -- 3. EMPLOYMENT & INCOME --------------------------------------------------
  
  employment_type <- sample(
    c("Formal", "Informal", "Self-employed",
      "Unemployed", "Student"),
    n, TRUE,
    prob = c(0.32, 0.28, 0.22, 0.10, 0.08)
  )
  
  sector <- case_when(
    employment_type %in% c("Formal", "Informal") ~
      sample(c("Public", "Private", "NGO"), n, TRUE,
             prob = c(0.30, 0.62, 0.08)),
    employment_type == "Self-employed" ~ "Private",
    TRUE ~ "None"
  )
  
  # Monthly income in USD (PPP-adjusted)
  base_income <- case_when(
    education == "None"          ~  180,
    education == "Primary"       ~  280,
    education == "Secondary"     ~  420,
    education == "Tertiary"      ~  780,
    education == "Postgraduate"  ~ 1400,
    TRUE ~ 420
  )
  
  monthly_income <- round(
    base_income *
      ifelse(sex == "Male", 1.15, 1.0) *
      ifelse(city_tier == "Tier1", 1.35,
             ifelse(city_tier == "Tier2", 1.10, 1.0)) *
      case_when(
        employment_type == "Formal"       ~ 1.20,
        employment_type == "Informal"     ~ 0.75,
        employment_type == "Self-employed"~ 1.00,
        employment_type == "Unemployed"   ~ 0.15,
        employment_type == "Student"      ~ 0.25,
        TRUE ~ 1.0
      ) *
      rlnorm(n, 0, 0.35),
    2
  )
  
  # -- 4. TRANSPORT BEHAVIOUR --------------------------------------------------
  
  primary_mode <- sample(
    c("Bus", "Minibus/Trotro", "Motorcycle taxi",
      "Private car", "Walking", "Train/Metro"),
    n, TRUE,
    prob = c(0.22, 0.28, 0.18, 0.14, 0.12, 0.06)
  )
  
  has_private_vehicle <- rbinom(n, 1, prob = plogis(
    -2.5 +
      0.04 * (monthly_income / 100) -
      0.5  * (employment_type == "Unemployed") +
      0.4  * (city_tier == "Tier1")
  ))
  
  num_transfers <- pmax(0, rpois(n, lambda = case_when(
    primary_mode == "Bus"             ~ 1.8,
    primary_mode == "Minibus/Trotro"  ~ 1.2,
    primary_mode == "Motorcycle taxi" ~ 0.4,
    primary_mode == "Private car"     ~ 0.1,
    primary_mode == "Walking"         ~ 0.0,
    primary_mode == "Train/Metro"     ~ 0.9,
    TRUE ~ 1.0
  )))
  
  # One-way commute time (minutes)
  commute_time_mins <- pmax(
    5,
    round(
      rnorm(
        n,
        mean = case_when(
          city_tier == "Tier1" ~ 65,
          city_tier == "Tier2" ~ 48,
          TRUE                 ~ 35
        ) +
          8 * num_transfers +
          ifelse(primary_mode == "Walking", -20, 0) +
          ifelse(primary_mode == "Private car", -10, 0),
        sd = 22
      )
    )
  )
  
  # Monthly transport cost (USD)
  base_cost <- case_when(
    primary_mode == "Bus"             ~ 18,
    primary_mode == "Minibus/Trotro"  ~ 25,
    primary_mode == "Motorcycle taxi" ~ 35,
    primary_mode == "Private car"     ~ 80,
    primary_mode == "Walking"         ~  2,
    primary_mode == "Train/Metro"     ~ 22,
    TRUE ~ 20
  )
  
  monthly_transport_cost <- round(
    base_cost *
      (1 + 0.008 * commute_time_mins) *
      (1 + 0.3 * num_transfers) *
      ifelse(city_tier == "Tier1", 1.25, 1.0) *
      rlnorm(n, 0, 0.25),
    2
  )
  
  # Transport cost as share of income
  transport_cost_pct <- monthly_transport_cost /
    pmax(monthly_income, 50)
  
  # -- 5. ROAD & SAFETY CONDITIONS ---------------------------------------------
  
  road_quality_score <- pmin(10, pmax(1, round(
    rnorm(
      n,
      mean = case_when(
        city_tier == "Tier1" ~ 6.2,
        city_tier == "Tier2" ~ 5.0,
        TRUE                 ~ 3.8
      ),
      sd = 1.5
    ),
    1
  )))
  
  experienced_accident <- rbinom(n, 1, prob = plogis(
    -3.5 +
      0.4  * (primary_mode == "Motorcycle taxi") +
      0.3  * (primary_mode == "Minibus/Trotro") -
      0.08 * road_quality_score +
      0.015 * commute_time_mins +
      0.2  * (city_tier == "Tier3")
  ))
  
  # -- 6. HEALTH & WELLBEING ---------------------------------------------------
  
  bmi <- pmax(16, pmin(45, rnorm(
    n,
    mean = 24.5 + 0.06 * (age - 25) +
      ifelse(sex == "Female", 0.8, 0),
    sd = 4.2
  )))
  
  physical_activity_days <- pmax(0, pmin(7, round(
    7 - 0.04 * commute_time_mins +
      2.0 * (primary_mode == "Walking") +
      rnorm(n, 0, 1.5)
  )))
  
  # Annual health expenditure (USD)
  annual_health_expenditure <- round(
    pmax(0,
         50 +
           1.2 * age +
           30  * (bmi > 30) +
           80  * experienced_accident +
           20  * (physical_activity_days < 2) -
           15  * (physical_activity_days > 4) +
           0.05 * monthly_income +
           rlnorm(n, 0, 0.5) * 40
    ),
    2
  )
  
  # Stress level (latent variable used to generate outcomes)
  stress_latent <- (
    0.03  * commute_time_mins +
      0.5   * num_transfers -
      0.1   * road_quality_score +
      0.8   * experienced_accident -
      0.002 * monthly_income +
      0.4   * (employment_type == "Unemployed") -
      0.3   * (primary_mode == "Private car") +
      0.2   * (primary_mode == "Walking") * (-1) +
      rnorm(n, 0, 1.0)
  )
  
  # Binary: high stress (top ~35%)
  high_stress <- as.integer(stress_latent >
                              quantile(stress_latent, 0.65))
  
  # Commute satisfaction (1-5 Likert, ordered)
  commute_satisfaction <- pmin(5, pmax(1, round(
    5.5 -
      0.025 * commute_time_mins -
      0.4   * num_transfers +
      0.15  * road_quality_score -
      0.5   * high_stress +
      0.3   * (primary_mode == "Private car") +
      0.2   * (primary_mode == "Walking") +
      rnorm(n, 0, 0.8)
  )))
  
  # -- 7. JOB & ACCESSIBILITY --------------------------------------------------
  
  years_at_job <- pmax(0, round(
    rlnorm(n, meanlog = 1.2, sdlog = 0.9)
  ))
  
  job_accessibility_score <- pmin(100, pmax(0, round(
    60 -
      0.15 * commute_time_mins +
      5.0  * (city_tier == "Tier1") +
      3.0  * (city_tier == "Tier2") +
      0.01 * monthly_income +
      2.0  * (primary_mode %in% c("Train/Metro", "Bus")) -
      3.0  * (employment_type == "Unemployed") +
      rnorm(n, 0, 10),
    1
  )))
  
  # -- 8. DIGITAL & INFRASTRUCTURE ---------------------------------------------
  
  has_smartphone    <- rbinom(n, 1, prob = plogis(
    -1.0 + 0.03 * (monthly_income / 100) +
      0.5 * (education %in% c("Tertiary", "Postgraduate")) +
      0.4 * (city_tier == "Tier1")
  ))
  
  uses_ride_app     <- rbinom(n, 1, prob = ifelse(
    has_smartphone == 1,
    plogis(-1.5 + 0.02 * (monthly_income / 100) +
             0.6 * (city_tier == "Tier1")),
    0
  ))
  
  internet_access   <- rbinom(n, 1, prob = plogis(
    -0.5 + 0.8 * has_smartphone +
      0.3 * (city_tier == "Tier1")
  ))
  
  # -- 9. BEHAVIOURAL OUTCOMES -------------------------------------------------
  
  # Intent to switch primary transport mode
  mode_switch_intent <- rbinom(n, 1, prob = plogis(
    -1.0 +
      0.03  * commute_time_mins +
      0.4   * num_transfers -
      0.15  * commute_satisfaction +
      0.5   * high_stress -
      0.3   * (primary_mode == "Private car") +
      0.2   * uses_ride_app +
      rnorm(n, 0, 0.3)
  ))
  
  # Transport poverty: spending > 25% of income on transport
  transport_poverty <- as.integer(transport_cost_pct > 0.25)
  
  # Tenure risk / job loss in past 12 months
  job_loss_12m <- rbinom(n, 1, prob = plogis(
    -3.0 +
      0.5  * high_stress +
      0.4  * (employment_type == "Informal") +
      0.8  * (employment_type == "Unemployed") -
      0.02 * years_at_job +
      0.3  * (commute_time_mins > 90) +
      rnorm(n, 0, 0.3)
  ))
  
  # -- 10. SURVEY METADATA -----------------------------------------------------
  
  survey_date <- as.Date("2022-01-01") +
    days(sample(0:1094, n, TRUE))
  
  interview_mode <- sample(
    c("Face-to-face", "Phone", "Online"),
    n, TRUE,
    prob = c(0.45, 0.35, 0.20)
  )
  
  # -- 11. ASSEMBLE DATA FRAME --------------------------------------------------
  
  data.frame(
    # Identifiers
    respondent_id,
    household_id,
    
    # Geography & time
    country,
    city,
    city_tier,
    survey_year,
    survey_month,
    survey_date,
    interview_mode,
    
    # Demographics
    age,
    sex,
    education,
    marital_status,
    household_size,
    num_children,
    
    # Employment & income
    employment_type,
    sector,
    monthly_income,
    years_at_job,
    
    # Transport behaviour
    primary_mode,
    has_private_vehicle,
    num_transfers,
    commute_time_mins,
    monthly_transport_cost,
    transport_cost_pct,
    
    # Road & safety
    road_quality_score,
    experienced_accident,
    
    # Health & wellbeing
    bmi,
    physical_activity_days,
    annual_health_expenditure,
    stress_latent,
    
    # Job & accessibility
    job_accessibility_score,
    
    # Digital
    has_smartphone,
    uses_ride_app,
    internet_access,
    
    # Outcomes
    commute_satisfaction,
    high_stress,
    mode_switch_intent,
    transport_poverty,
    job_loss_12m,
    
    stringsAsFactors = FALSE
  )
}


library(skimr)
library(tidymodels)
library(glmnet)
library(kernlab)
library(xgboost)
library(shapviz)
library(DALEX)
library(DALEXtra)
library(sparklyr)
library(broom)

#------ 1.2 Exploratory Data Analysis ----------------------------------

#> seed is set to 3569 before data is generated to ensure reproducibility
set.seed(3569)

#> the 500000 rows are generated before sampling 15000 from it
population_1 <- simulate_numcws(n = 500000, seed = 3569)

#> 15000 rows will be used
sample_1 <- sample(nrow(population_1), 15000)

#> we subset the 13 variables to be used in modelling, which falls within the cap
predictors <- c("country", "city_tier", "age", "education", "household_size",
                "employment_type", "sector", "monthly_income", "primary_mode",
                "has_private_vehicle", "num_transfers", "road_quality_score",
                "uses_ride_app")

#> transport_poverty is transformed to a labelled factor to aid in plot and table
#> interpretation. city_tier is transformed to an unordered factor because it has
#> no ranking property and education to an ordered factor because order matters
numcws_sample <- population_1[sample_1, c(predictors, "transport_poverty")] %>%
  mutate(
    transport_poverty = factor(transport_poverty, levels = c(0, 1),
                               labels = c("Not in poverty", "In poverty")),
    city_tier   = factor(city_tier, levels = c("Tier1", "Tier2", "Tier3")),
    education   = factor(education, levels = c("None", "Primary", "Secondary",
                                               "Tertiary", "Postgraduate"),
                         ordered = TRUE)
  )

glimpse(numcws_sample)
sum(is.na(numcws_sample))
skim(numcws_sample)

# a histogram to show the distribution of transport_poverty
ggplot(numcws_sample, aes(x = transport_poverty, fill = transport_poverty)) +
  geom_bar() +
  labs(title = "Figure 1. Distribution of transport_poverty",
       x = "Category of transport_poverty", y = "Number of Respondents", 
       caption = "Source: Simulated NUMCWS sample (n = 15,000)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("fig1_outcome_distribution.png", width = 6, height = 4, dpi = 150)

  
        
#> Since our outcome is binary in nature, we used a bar chart and
#> not a histogram to show the distribution. Visually, it is seen that the 
#> proportion of respondents in poverty is significantly lower than the 
#> proportion not in poverty


# checking the class balance of transport_poverty 
class_balance <- numcws_sample %>%
  count(transport_poverty) %>%
  mutate(proportion = round(n / sum(n), 2))
print(class_balance)

write.csv(class_balance, "table_class_balance.csv", row.names = FALSE)

#> We will be checking the class balance, not skewness, because the outcome 
#> is binary in nature. The proportion of respondents in poverty is 0.22, and
#> those not in poverty is 0.78. This affirms the results obtained from the
#> bar chart above.


# summary statistics for predictors, stratified by transport_poverty

#> The variables at this stage are split into continuous and categorical 
#> because we are finding summary statistics for the predictors. Just as 
#> summary statistics such as mean, median and standard deviation is not 
#> meaningful for categorical predictors, proportion is also not meaningful
#> for continuous variables.

# a. for continuous predictors: mean/median/SD by transport_poverty
continuous_vars <- c("age", "household_size", "monthly_income",
                     "num_transfers", "road_quality_score")

continuous_summary <- numcws_sample %>%
  group_by(transport_poverty) %>%
  summarise(across(all_of(continuous_vars),
                   list(mean = ~round(mean(.x), 2),
                        median = ~round(median(.x), 2),
                        sd = ~round(sd(.x), 2)),
                   .names = "{.col}_{.fn}"),
            .groups = "drop")
print(continuous_summary)


# b. for categorical predictors: proportion within each transport_poverty group
categorical_vars <- c("country", "city_tier", "education", "employment_type",
                      "sector", "primary_mode", "has_private_vehicle",
                      "uses_ride_app")

categorical_summary <- map(categorical_vars, function(v) {
  numcws_sample %>%
    mutate(level = as.character(.data[[v]])) %>%
    group_by(level) %>%
    summarise(
      n = n(),
      pct_of_sample  = round(100 * n() / nrow(numcws_sample), 1),
      pct_in_poverty = round(100 * mean(transport_poverty == "In poverty"), 1),
      .groups = "drop"
    ) %>%
    mutate(variable = v) %>%
    relocate(variable)
}) %>%
  bind_rows()
print(categorical_summary, n = 60)

write.csv(continuous_summary, "table_continuous_summary.csv", row.names = FALSE)
write.csv(categorical_summary, "table_categorical_summary.csv", row.names = FALSE)

#> bind_rows() refused to work initially due to the differences in data type of
#> has_private_vehicle and uses_ride_app, which are binary columns, and the 
#> remaining variables, which are strings. mutate(.level = as.character(.data[[v]]))
#> was added to correct the binary columns to strings.   


# 2 bivariate plots

# Plot A: monthly_income vs transport_poverty
ggplot(numcws_sample, aes(x = transport_poverty, y = monthly_income, fill = transport_poverty)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_log10() +
  labs(title = "Figure 2. Monthly income by transport poverty status",
       x = NULL, y = "Monthly income (USD, log scale)",
       caption = "Source: Simulated NUMCWS sample (n = 15,000)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("fig2_income_by_poverty.png", width = 6, height = 4, dpi = 150)

#> A boxplot is used to show the relationship between monthly income and 
#> transport poverty. A boxplot is most appropriate since monthly income is 
#> continuous in nature, whiles transport_poverty is discrete.
#> scale_y_log10() is used because income is right skewed.

# Plot B: primary_mode vs transport_poverty
ggplot(numcws_sample, aes(x = fct_infreq(primary_mode), fill = transport_poverty)) +
  geom_bar(position = "fill") +
  coord_flip() +
  labs(title = "Figure 3. Transport poverty rate by primary commuting mode",
       x = NULL, y = "Proportion",
       fill = NULL,
       caption = "Source: Simulated NUMCWS sample (n = 15,000)") +
  theme_minimal()
ggsave("fig3_mode_by_poverty.png", width = 6, height = 4, dpi = 150)

#> A stacked bar chart is used to compare the mode of transport to transport_poverty.
#> fct_infreq(primary_mode) is used to order the bars by how common each mode is,
#>  rather than alphabetically.



##############################################
set.seed(3569)

# -- 0. Build the modelling dataset ------------------------------------------

n_model <- 15000
model_df <- population_1[sample_1, c(predictors, "transport_poverty")] %>%
  mutate(
    transport_poverty = factor(transport_poverty, levels = c(1, 0),
                               labels = c("Yes", "No")),   # "Yes" = in poverty
    education = factor(as.character(education),
                       levels = c("None", "Primary", "Secondary",
                                  "Tertiary", "Postgraduate"))
  )
#> Education is treated as an unordered factor for the dummy encoding since keeping 
#> it ordered would give polynomial contrasts that are harder to interpret.

# -- 1. Train/test split ------------------------------------------------------
set.seed(3569)
data_split <- initial_split(model_df, prop = 0.8, strata = transport_poverty)
train_set <- training(data_split)
test_set  <- testing(data_split)




#########------ TASK 2 - Regularised Logistic Regression (Elastic Net) ----------############

# Preprocessing recipe
log_recipe <- recipe(transport_poverty ~ ., data = train_set) %>%
  step_log(monthly_income, num_transfers, offset = 1) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_nzv(all_predictors()) %>%
  step_normalize(all_numeric_predictors())

# -- 2.2 Regularisation choice: Elastic Net ----------------------------------
log_spec <- logistic_reg(penalty = tune(), mixture = tune()) %>%
  set_engine("glmnet") %>%
  set_mode("classification")

log_wf <- workflow() %>%
  add_recipe(log_recipe) %>%
  add_model(log_spec)


# Hyperparameter tuning (10-fold CV)
set.seed(3569)
cv_folds <- vfold_cv(train_set, v = 10, strata = transport_poverty)

log_grid <- grid_regular(
  penalty(range = c(-6, -0.5)), 
  mixture(range = c(0, 1)),        
  levels = c(penalty = 30, mixture = 5)
)

log_time <- system.time({
  log_tune <- tune_grid(
    log_wf,
    resamples = cv_folds,
    grid = log_grid,
    metrics = metric_set(roc_auc, f_meas, accuracy)
  )
})

show_best(log_tune, metric = "roc_auc", n = 5)
best_log_params <- select_best(log_tune, metric = "roc_auc")
print(best_log_params)

# Regularisation path plot: coefficients vs lambda, for the chosen mixture.
final_log_wf <- finalize_workflow(log_wf, best_log_params)

log_time_fit <- system.time({
  log_final_fit <- last_fit(
    final_log_wf,
    split = data_split,
    metrics = metric_set(roc_auc, f_meas, accuracy)
  )
})
  
glmnet_engine_fit <- extract_fit_engine(extract_workflow(log_final_fit))
all_terms <- rownames(glmnet_engine_fit$beta)

top_terms <- c("monthly_income", "primary_mode_Walking", "primary_mode_Private.car",
               "num_transfers", "primary_mode_Motorcycle.taxi")
top_idx <- match(top_terms, all_terms)

png("figure4_regularization_path.png", width = 800, height = 600)
plot(glmnet_engine_fit, xvar = "lambda", label = TRUE)
# glmnet 5.0 plots -log(lambda) on the x axis, so the marker goes at -log(penalty)
abline(v = -log(best_log_params$penalty), lty = 2, col = "red")
title("Figure 4. Regularisation path")
legend("topleft", legend = paste0(top_idx, ": ", top_terms),
       col = top_idx, lty = 1, lwd = 2, cex = 0.8, bty = "n",
       title = "Selected predictors")
dev.off()



# Final model performance & interpretation 
log_test_metrics <- collect_metrics(log_final_fit)
print(log_test_metrics) 

log_preds <- collect_predictions(log_final_fit)
conf_mat(log_preds, truth = transport_poverty, estimate = .pred_class)
#> The results obtained here is consistent with what our results above.

log_coefs <- tidy(extract_fit_parsnip(log_final_fit)) %>%
  filter(term != "(Intercept)", estimate != 0) %>%
  arrange(desc(abs(estimate)))
log_coefs <- log_coefs %>%
  mutate(estimate_poverty_direction = -estimate)
print(log_coefs, n = Inf)

# Predictors shrunk to exactly zero 
zeroed_predictors <- tidy(extract_fit_parsnip(log_final_fit)) %>%
  filter(estimate == 0, term != "(Intercept)")

#> For the actual model fit, glmnet uses the first factor level (in poverty) as the reference and predicts on the second level (not in poverty). The results obtained prior to creating the estimate_poverty_direction fell in line with Figure 4, and makes sense in the context of "not in poverty" rather than "in poverty". estimate_poverty_direction is hence added to allow the results be interpreted in the sense of "in poverty". 


############-------------TASK 3 - Support Vector Machine (RBF kernel)--------###############


# -- 3.1 Kernel choice and subsampling justification -------------------------
set.seed(3569)
svm_train <- train_set %>% slice_sample(n = 4000)

svm_recipe <- log_recipe

svm_spec <- svm_rbf(cost = tune(), rbf_sigma = tune()) %>%
  set_engine("kernlab") %>%
  set_mode("classification")

svm_wf <- workflow() %>%
  add_recipe(svm_recipe) %>%
  add_model(svm_spec)

# -- 3.2 Hyperparameter tuning (5-fold CV) -----------------------------------
set.seed(3569)
svm_folds <- vfold_cv(svm_train, v = 5, strata = transport_poverty)

svm_grid <- grid_space_filling(
  cost(range = c(-3, 3)), 
  rbf_sigma(range = c(-4, 0)), 
  size = 15, 
  type = "latin_hypercube")

svm_time <- system.time({
  svm_tune <- tune_grid(
    svm_wf,
    resamples = svm_folds,
    grid = svm_grid,
    metrics = metric_set(roc_auc, f_meas, accuracy)
  )
})

show_best(svm_tune, metric = "roc_auc", n = 5)
best_svm_params <- select_best(svm_tune, metric = "roc_auc")
print(best_svm_params)

### Tuning profile plot 
autoplot(svm_tune) +
  labs(title = "Figure 5. SVM tuning profile (cost x rbf_sigma)",
       caption = "Source: 5-fold CV on 4,000-row training subsample")
ggsave("fig5_svm_tuning_profile.png", width = 7, height = 5, dpi = 150)


# -- 3.3 Final model evaluation ----------------------------------------------
final_svm_wf <- finalize_workflow(svm_wf, best_svm_params)

svm_fit_time <- system.time({
  final_svm_fit <- fit(final_svm_wf, data = train_set)
})
  
svm_test_preds <- augment(final_svm_fit, new_data = test_set)

svm_test_metrics <- bind_rows(
  roc_auc(svm_test_preds, truth = transport_poverty, .pred_Yes),
  f_meas(svm_test_preds, truth = transport_poverty, estimate = .pred_class),
  accuracy(svm_test_preds, truth = transport_poverty, estimate = .pred_class)
)
print(svm_test_metrics)

conf_mat(svm_test_preds, truth = transport_poverty, estimate = .pred_class)

kern_engine_fit <- extract_fit_engine(final_svm_fit)
n_support_vectors <- kernlab::nSV(kern_engine_fit)
cat("Number of support vectors:", n_support_vectors,
    "out of", nrow(train_set), "training rows\n")


# -- 3.4 Comparison with Task 2 -----------------------------------------------
comparison_2_vs_3 <- tibble(
  Model = c("Elastic Net Logistic Regression", "SVM (RBF kernel)"),
  Test_AUC = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "roc_auc"],
    svm_test_metrics$.estimate[svm_test_metrics$.metric == "roc_auc"]
  ),
  Test_F1 = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "f_meas"],
    svm_test_metrics$.estimate[svm_test_metrics$.metric == "f_meas"]
  ),
  Approx_CV_tuning_time_sec = c(log_time[["elapsed"]], svm_time[["elapsed"]]),
  Interpretability = c(
    "High - standardised coefficients map directly to predictors",
    "Low - kernel-based decision boundary, no direct coefficients"
  ),
  Training_rows_used = c(nrow(train_set), nrow(train_set))
)
print(comparison_2_vs_3)

write.csv(comparison_2_vs_3, "comparison_2_vs_3.csv", row.names = FALSE)



##################------------ TASK 4- XGBOOST ------------###################

# -- 4.1 Algorithm choice and justification ----------------------------------
class_balance_check <- train_set %>% 
  count(transport_poverty) %>% 
  mutate(pct = round(100*n/sum(n),1))
print(class_balance_check)

imbalance_ratio <- with(class_balance_check, n[transport_poverty == "No"] / n[transport_poverty == "Yes"])
cat("Class ratio (No:Yes):", round(imbalance_ratio, 2), "\n")

tree_recipe <- recipe(transport_poverty ~ ., data = train_set) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_nzv(all_predictors())

xgb_spec <- boost_tree(
  trees = 500,
  tree_depth = tune(),
  learn_rate = tune(),
  loss_reduction = tune(),
  min_n = tune()
) %>%
  set_engine("xgboost", scale_pos_weight = !!imbalance_ratio) %>%
  set_mode("classification")

xgb_wf <- workflow() %>%
  add_recipe(tree_recipe) %>%
  add_model(xgb_spec)

set.seed(3569)
xgb_folds <- vfold_cv(train_set, v = 5, strata = transport_poverty)

xgb_grid <- grid_space_filling(
  tree_depth(range = c(3L, 10L)),
  learn_rate(range = c(-3, -0.5)),
  loss_reduction(range = c(-5, 1)),
  min_n(range = c(2L, 30L)),
  size = 25,
  type = "latin_hypercube"
)

xgb_time <- system.time({
  xgb_tune <- tune_grid(
    xgb_wf,
    resamples = xgb_folds,
    grid = xgb_grid,
    metrics = metric_set(roc_auc, f_meas, accuracy)
  )
})

show_best(xgb_tune, metric = "roc_auc", n = 5)
best_xgb_params <- select_best(xgb_tune, metric = "roc_auc")
print(best_xgb_params)

final_xgb_wf <- finalize_workflow(xgb_wf, best_xgb_params)

set.seed(3569)
xgb_fit_time <- system.time({
  final_xgb_fit <- fit(final_xgb_wf, data = train_set)
})

xgb_test_preds <- augment(final_xgb_fit, new_data = test_set)

xgb_test_metrics <- bind_rows(
  roc_auc(xgb_test_preds, truth = transport_poverty, .pred_Yes),
  f_meas(xgb_test_preds, truth = transport_poverty, estimate = .pred_class),
  accuracy(xgb_test_preds, truth = transport_poverty, estimate = .pred_class)
)
print(xgb_test_metrics)


# -- 4.3 Global explainability ----------------------------------

xgb_recipe_prepped <- extract_recipe(final_xgb_fit)
train_baked <- bake(xgb_recipe_prepped, new_data = train_set, all_predictors())
test_baked  <- bake(xgb_recipe_prepped, new_data = test_set,  all_predictors())

xgb_engine_fit <- extract_fit_engine(final_xgb_fit)

#> parsnip fits and predicts XGBoost through a SPARSE matrix (zeros stored as
#> missing entries), and XGBoost routes missing entries differently from explicit
#> zeros. The SHAP step must therefore use the same sparse form, otherwise the
#> SHAP values describe different tree paths from the ones the model actually uses.
test_sparse <- xgboost::xgb.DMatrix(Matrix::Matrix(as.matrix(test_baked), sparse = TRUE), missing = NA)
stopifnot(all.equal(predict(xgb_engine_fit, test_sparse), xgb_test_preds$.pred_Yes, tolerance = 1e-6))
shp_test <- shapviz(xgb_engine_fit,
                    X_pred = test_sparse,
                    X = test_baked)

sv_importance(shp_test, kind = "bar", max_display = 10) +
  labs(title = "Figure 6. SHAP-based variable importance (top 10)",
       caption = "Source: SHAP values on held-out test set")
ggsave("fig6_shap_importance_bar.png", width = 7, height = 5, dpi = 150)

sv_importance(shp_test, kind = "beeswarm", max_display = 10) +
  labs(title = "Figure 7. SHAP beeswarm - global feature impact",
       caption = "Source: SHAP values on held-out test set")
ggsave("fig7_shap_beeswarm.png", width = 7, height = 5, dpi = 150)

xgb_explainer <- explain_tidymodels(
  final_xgb_fit,
  data = train_set %>% select(-transport_poverty),
  y = as.numeric(train_set$transport_poverty == "Yes"),
  predict_function = function(model, newdata) {
    predict(model, newdata, type = "prob")$.pred_Yes
  },
  label = "XGBoost",
  verbose = FALSE
)

pdp_income <- model_profile(xgb_explainer, variables = "monthly_income", type = "partial")
pdp_income_plot <- pdp_income$agr_profiles %>% as_tibble() %>%
  ggplot(aes(`_x_`, `_yhat_`)) + geom_line(colour = "#1F6FB2", linewidth = 1) +
  labs(title = "Figure 8. Partial Dependence Plot for monthly_income",
       x = "Monthly income (USD)", y = "Average predicted P(in poverty)",
       caption = "Source: XGBoost model, PDP via DALEX") + theme_minimal()
ggsave("fig8_pdp_income.png", plot = pdp_income_plot, width = 7, height = 5, dpi = 150, bg = "white")

pdp_transfers <- model_profile(xgb_explainer, variables = "num_transfers", type = "partial")
pdp_transfers_plot <- pdp_transfers$agr_profiles %>% as_tibble() %>%
  ggplot(aes(`_x_`, `_yhat_`)) + geom_line(colour = "#B8351E", linewidth = 1) + geom_point(colour = "#B8351E") +
  labs(title = "Figure 9. Partial Dependence Plot for num_transfers",
       x = "Number of transfers", y = "Average predicted P(in poverty)",
       caption = "Source: XGBoost model, PDP via DALEX") + theme_minimal()
ggsave("fig9_pdp_transfers.png", plot = pdp_transfers_plot, width = 7, height = 5, dpi = 150, bg = "white")


# ------ 4.4 Local explainability --------------------------------

typical_pool <- which(xgb_test_preds$transport_poverty == "Yes" &
                        xgb_test_preds$.pred_Yes >= 0.85 &
                        xgb_test_preds$.pred_Yes <= 0.95)
typical_income_median <- median(test_set$monthly_income[test_set$transport_poverty == "Yes"])
typical_idx <- typical_pool[which.min(abs(test_set$monthly_income[typical_pool] - typical_income_median))]
borderline_idx <- which.min(abs(xgb_test_preds$.pred_Yes - 0.5))

naive_median_income <- median(test_set$monthly_income)
naive_pred <- ifelse(test_set$monthly_income < naive_median_income, "Yes", "No")
mismatch_idx <- which(as.character(xgb_test_preds$.pred_class) != naive_pred)
surprising_idx <- mismatch_idx[which.max(abs(xgb_test_preds$.pred_Yes[mismatch_idx] - 0.5))]

cat("Row indices selected - typical:", typical_idx,
    "| borderline:", borderline_idx,
    "| surprising:", surprising_idx, "\n")

sv_waterfall(shp_test, row_id = typical_idx) +
  labs(title = "Figure 10. SHAP waterfall for Typical Case")
ggsave("fig10_waterfall_typical.png", width = 7, height = 5, dpi = 150)

sv_waterfall(shp_test, row_id = borderline_idx) +
  labs(title = "Figure 11. SHAP waterfall for Borderline Case")
ggsave("fig11_waterfall_borderline.png", width = 7, height = 5, dpi = 150)

sv_waterfall(shp_test, row_id = surprising_idx) +
  labs(title = "Figure 12. SHAP waterfall for Surprising Case")
ggsave("fig12_waterfall_surprising.png", width = 7, height = 5, dpi = 150)

case_profiles <- bind_rows(
  test_set[typical_idx, predictors] %>% mutate(case = "Typical", p_poverty = xgb_test_preds$.pred_Yes[typical_idx], truth = as.character(test_set$transport_poverty[typical_idx])),
  test_set[borderline_idx, predictors] %>% mutate(case = "Borderline", p_poverty = xgb_test_preds$.pred_Yes[borderline_idx], truth = as.character(test_set$transport_poverty[borderline_idx])),
  test_set[surprising_idx, predictors] %>% mutate(case = "Surprising", p_poverty = xgb_test_preds$.pred_Yes[surprising_idx], truth = as.character(test_set$transport_poverty[surprising_idx]))
) %>% relocate(case, truth, p_poverty)
write.csv(case_profiles, "task4_case_profiles.csv", row.names = FALSE)

cat("\n--- Typical case features ---\n")
print(test_set[typical_idx, predictors])
cat("Predicted P(poverty):", round(xgb_test_preds$.pred_Yes[typical_idx], 3), "\n")

cat("\n--- Borderline case features ---\n")
print(test_set[borderline_idx, predictors])
cat("Predicted P(poverty):", round(xgb_test_preds$.pred_Yes[borderline_idx], 3), "\n")

cat("\n--- Surprising case features ---\n")
print(test_set[surprising_idx, predictors])
cat("Predicted P(poverty):", round(xgb_test_preds$.pred_Yes[surprising_idx], 3),
    "| naive (income-only) prediction:", naive_pred[surprising_idx], "\n")




##################----- TASK 5 - Distributed Training with sparklyr ------############

# -- 5.1 Connect to local Spark session --------------------------------------
sc <- spark_connect(master = "local[*]", version = "3.4.1")

# -- 5.2 Generate a larger dataset (750000) -----------------
N_SPARK <- 750000
set.seed(3569)
full_pop_large <- simulate_numcws(n = N_SPARK, seed = 3569)

# Log income before copying, so Spark sees the same transformed income as the Task 2 recipe.
spark_input <- full_pop_large[, c(predictors, "transport_poverty")] %>%
  mutate(log_income = log(monthly_income)) %>%
  select(-monthly_income)

spark_tbl <- copy_to(sc, spark_input, "numcws_spark", overwrite = TRUE)

splits <- sdf_random_split(spark_tbl, training = 0.8, test = 0.2, seed = 3569)
spark_train <- splits$training
spark_test  <- splits$test

# The Task 2 test set, copied to Spark, so every model in Task 6 is scored on the same rows.
shared_test <- test_set %>%
  mutate(transport_poverty = as.integer(transport_poverty == "Yes"),
         log_income = log(monthly_income)) %>%
  select(-monthly_income) %>%
  mutate(across(where(is.factor), as.character))
shared_test_tbl <- copy_to(sc, shared_test, "shared_test", overwrite = TRUE)

model_formula <- transport_poverty ~ country + city_tier + age + education +
  household_size + employment_type + sector + log_income + primary_mode +
  has_private_vehicle + num_transfers + road_quality_score + uses_ride_app

# Scores a Spark model on the shared test set with the same yardstick metrics as Tasks 2 to 4.
score_on_shared_test <- function(spark_fit) {
  p <- ml_predict(spark_fit, shared_test_tbl) %>%
    select(transport_poverty, probability_1) %>%
    collect()
  truth <- factor(p$transport_poverty, levels = c(1, 0), labels = c("Yes", "No"))
  pred_class <- factor(if_else(p$probability_1 >= 0.5, "Yes", "No"), levels = c("Yes", "No"))
  tibble(
    roc_auc  = roc_auc_vec(truth, p$probability_1),
    f_meas   = f_meas_vec(truth, pred_class),
    accuracy = accuracy_vec(truth, pred_class)
  )
}

# -- 5.3 Fit logistic regression via Spark MLlib -----------------------------
spark_reg_param    <- best_log_params$penalty
spark_elastic_mix  <- best_log_params$mixture

spark_time <- system.time({
  spark_log_fit <- ml_logistic_regression(
    spark_train,
    formula = model_formula,
    family = "binomial",
    reg_param = spark_reg_param,
    elastic_net_param = spark_elastic_mix
  )
})

# AUC on Spark's own holdout (kept for reference only)
spark_holdout_auc <- ml_binary_classification_evaluator(
  ml_predict(spark_log_fit, spark_test), label_col = "transport_poverty",
  raw_prediction_col = "rawPrediction", metric_name = "areaUnderROC"
)

# Metrics on the shared Task 2 test set (these go in every comparison table)
spark_shared <- score_on_shared_test(spark_log_fit)
spark_auc <- spark_shared$roc_auc
spark_f1  <- spark_shared$f_meas

cat("Spark logistic regression - holdout AUC:", round(spark_holdout_auc, 4),
    "| shared test AUC:", round(spark_auc, 4),
    "| shared test F1 (in poverty):", round(spark_f1, 4),
    "| Training time (sec):", round(spark_time[["elapsed"]], 1), "\n")

# -- 5.4 Compare with Task 2 results -----------------------------------------
task2_vs_spark <- tibble(
  Model = c("Task 2: glmnet Elastic Net (n ~16,000 train)",
            paste0("Task 5: Spark Elastic Net (n ~", round(N_SPARK*0.8), " train)")),
  Test_AUC = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "roc_auc"],
    spark_auc
  ),
  Test_F1_in_poverty = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "f_meas"],
    spark_f1
  ),
  Training_time_sec = c(log_time[["elapsed"]], spark_time[["elapsed"]])
)
print(task2_vs_spark)
write.csv(task2_vs_spark, "task5_vs_task2_comparison.csv", row.names = FALSE)


# -- 5.5 Coefficient / feature importance interpretation ---------------------
spark_coefs <- tidy(spark_log_fit) %>%
  rename(term = features, estimate = coefficients) %>%
  filter(term != "(Intercept)") %>%
  arrange(desc(abs(estimate)))
print(spark_coefs, n = Inf)
write.csv(spark_coefs, "task5_spark_coefficients.csv", row.names = FALSE)



###########-------- Spark Random Forest compared with XGBoost ---------------#############

spark_rf_time <- system.time({
  spark_rf_fit <- ml_random_forest(
    spark_train,
    formula = model_formula,
    type = "classification",
    num_trees = 200,
    max_depth = 10,
    seed = 3569
  )
})

spark_rf_shared <- score_on_shared_test(spark_rf_fit)
spark_rf_auc <- spark_rf_shared$roc_auc
spark_rf_f1  <- spark_rf_shared$f_meas

cat("Spark Random Forest - Test AUC:", round(spark_rf_auc, 4),
    "| Test F1 (in poverty):", round(spark_rf_f1, 4), "\n")

task4_vs_spark_rf <- tibble(
  Model = c("Task 4: XGBoost (n ~16,000 train)",
            paste0("Bonus: Spark Random Forest (n ~", round(N_SPARK*0.8), " train)")),
  Test_AUC = c(
    xgb_test_metrics$.estimate[xgb_test_metrics$.metric == "roc_auc"],
    spark_rf_auc
  ),
  Test_F1_in_poverty = c(
    xgb_test_metrics$.estimate[xgb_test_metrics$.metric == "f_meas"],
    spark_rf_f1
  )
)
print(task4_vs_spark_rf)
write.csv(task4_vs_spark_rf, "task5_bonus_vs_task4_comparison.csv", row.names = FALSE)

spark_rf_importance <- ml_feature_importances(spark_rf_fit)
print(spark_rf_importance)
write.csv(spark_rf_importance, "task5_bonus_spark_rf_importance.csv", row.names = FALSE)


# -- 5.8 Disconnect -----------------------------------------------------------
spark_disconnect(sc)




################--------- TASK 6 -------######################3

#-- Build the comparison table ----------------------------------------------
comparison_table <- tibble(
  Model = c(
    "Elastic Net Logistic Regression (Task 2)",
    "SVM - RBF kernel (Task 3)",
    "XGBoost (Task 4)",
    "Spark Elastic Net Logistic Regression (Task 5)",
    "Spark Random Forest (Task 5 bonus)"
  ),
  Primary_metric_AUC = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "roc_auc"],
    svm_test_metrics$.estimate[svm_test_metrics$.metric == "roc_auc"],
    xgb_test_metrics$.estimate[xgb_test_metrics$.metric == "roc_auc"],
    spark_auc,
    spark_rf_auc
  ),
  Secondary_metric_F1_in_poverty = c(
    log_test_metrics$.estimate[log_test_metrics$.metric == "f_meas"],
    svm_test_metrics$.estimate[svm_test_metrics$.metric == "f_meas"],
    xgb_test_metrics$.estimate[xgb_test_metrics$.metric == "f_meas"],
    spark_f1,
    spark_rf_f1
  ),
  Tuning_time_sec = c(
    round(log_time[["elapsed"]], 1),
    round(svm_time[["elapsed"]], 1),
    round(xgb_time[["elapsed"]], 1),
    NA, NA
  ),
  Final_fit_time_sec = c(
    round(log_time_fit[["elapsed"]], 1),
    round(svm_fit_time[["elapsed"]], 1),
    round(xgb_fit_time[["elapsed"]], 1),
    round(spark_time[["elapsed"]], 1),
    round(spark_rf_time[["elapsed"]], 1)
  ),
  Training_rows = c(
    nrow(train_set),
    nrow(train_set),
    nrow(train_set),
    round(0.8 * N_SPARK),
    round(0.8 * N_SPARK)
  ),
  Interpretability = c(
    "High - standardised coefficients map directly to predictors",
    "Low - kernel-based boundary, no direct coefficients",
    "Medium - not directly interpretable, but SHAP/PDP recover global and local explanations",
    "High - same interpretable coefficients as Task 2, at larger scale",
    "Medium - feature importances only, no direction of effect"
  )
)

cat("Table 5. Comparative performance of all fitted models\n")
print(comparison_table, width = Inf)
cat("Source: all five models scored on the same held-out test set from Task 2;\n")
cat("metrics target the 'in poverty' class.\n")
write.csv(comparison_table, "task6_comparison_table.csv", row.names = FALSE)




# Save every object so the report numbers can be checked after the run.
save.image("transport_poverty_results.RData")
cat("SCRIPT_DONE\n")
