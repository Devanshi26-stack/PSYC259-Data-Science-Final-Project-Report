#first merging all so that it saves in one document


library(here)
library(dplyr)
library(countrycode)

main_path <- here()
psych_folder    <- file.path(main_path, "Psychological Measure Variables")
outcome_folder  <- file.path(main_path, "Behavioral Outcome Variables")
covariates_folder <- file.path(main_path, "Covariates")
un_member_states  <- read.csv(file.path(main_path, "un_member_states_193.csv"))

# Part 1. Psychological indices ------------------------------------------------------
# The two WVS files have country names but no ISO3 codes, so I add codes here.
# I drop Northern Ireland on purpose (my "United Kingdom" row is Great Britain).
political_leadership <- read.csv(file.path(psych_folder, "Political Leadership",
                                           "political_leadership_2item_composite.csv")) %>%
  filter(Country != "Northern Ireland") %>%
  transmute(iso3 = countrycode(Country, "country.name", "iso3c"), Political_Leadership)

working_women <- read.csv(file.path(psych_folder, "Working Women", "working_women_composite.csv")) %>%
  filter(Country != "Northern Ireland") %>%
  transmute(iso3 = countrycode(Country, "country.name", "iso3c"), Working_Women)

abstract_stereotypes <- read.csv(file.path(psych_folder, "Abstract Gender Stereotypes",
                                           "abstract_gender_stereotypes_composite.csv")) %>%
  select(iso3, Abstract_Gender_Stereotypes, early_alphabet_flag)

# Part 2. Outcomes -------------------------------------------------------------------
health <- read.csv(file.path(outcome_folder, "Health Outcomes", "health_composite.csv")) %>%
  select(iso3, Health)

employment <- read.csv(file.path(outcome_folder, "Empowerment_Employment", "employment_outcomes.csv")) %>%
  select(iso3, Employment, Parliament_Seats, Labor_Force_Participation)

institutional_rights <- read.csv(file.path(outcome_folder, "Institutional Right",
                                           "institutional_rights_outcome.csv")) %>%
  select(iso3, Institutional_Rights_share, any_unequal_law)

# Part 3. Covariates -----------------------------------------------------------------
gini <- read.csv(file.path(covariates_folder, "gini_covariate.csv")) %>% select(iso3, GINI)
gdp  <- read.csv(file.path(covariates_folder, "gdp_covariate.csv")) %>% select(iso3, log_GDP_per_capita)

# Part 4. Merge, keeping UN member states only --------------------------------------
# I start from the UN list, so every row is one UN member state and nothing else.
analysis_data <- un_member_states %>%
  select(iso3, Country = country_name) %>%
  left_join(political_leadership, by = "iso3") %>%
  left_join(working_women,        by = "iso3") %>%
  left_join(abstract_stereotypes, by = "iso3") %>%
  left_join(health,               by = "iso3") %>%
  left_join(employment,           by = "iso3") %>%
  left_join(institutional_rights, by = "iso3") %>%
  left_join(gini,                 by = "iso3") %>%
  left_join(gdp,                  by = "iso3")

nrow(analysis_data)                  # I expect 193, one row per UN member
sum(duplicated(analysis_data$iso3))  # I expect 0

# how many UN members have each variable?
colSums(!is.na(analysis_data[, -(1:2)]))

# Part 5. How many countries will each model have? ----------------------------------
predictor_names <- c("Political_Leadership", "Working_Women", "Abstract_Gender_Stereotypes")
outcome_names   <- c("Health", "Employment", "Parliament_Seats",
                     "Labor_Force_Participation", "Institutional_Rights_share")

count_complete <- function(variables) sum(complete.cases(analysis_data[variables]))

model_sizes <- expand.grid(predictor = predictor_names, outcome = outcome_names,
                           stringsAsFactors = FALSE) %>%
  rowwise() %>%
  mutate(n_main_GINI       = count_complete(c(predictor, outcome, "GINI")),
         n_robust_GINI_GDP = count_complete(c(predictor, outcome, "GINI", "log_GDP_per_capita")),
         n_no_covariates   = count_complete(c(predictor, outcome))) %>%
  ungroup()

print(model_sizes, n = Inf)

# Part 6. Save -------------------------------------------------------------------------
write.csv(analysis_data, file.path(main_path, "analysis_dataset.csv"), row.names = FALSE)





library(here)
library(dplyr)

main_path <- here()
analysis_data <- read.csv(file.path(main_path, "analysis_dataset.csv"))

nrow(analysis_data)   # I expect 193

predictor_names <- c("Political_Leadership", "Working_Women", "Abstract_Gender_Stereotypes")
outcome_names   <- c("Health", "Employment", "Parliament_Seats",
                     "Labor_Force_Participation", "Institutional_Rights_share")




# I keep only countries with every variable in this model, z-score all of them within that
# sample, fit the regression, and return the predictor's results as one row.
run_one_model <- function(data, predictor, outcome, covariates) {
  model_variables <- c(outcome, predictor, covariates)
  model_data <- data[complete.cases(data[model_variables]), model_variables]
  model_data[] <- lapply(model_data, function(x) as.numeric(scale(x)))
  
  model_formula <- reformulate(c(predictor, covariates), response = outcome)
  fitted_model  <- lm(model_formula, data = model_data)
  
  predictor_row <- summary(fitted_model)$coefficients[predictor, ]
  confidence    <- confint(fitted_model)[predictor, ]
  
  data.frame(predictor  = predictor,
             outcome    = outcome,
             covariates = paste(covariates, collapse = " + "),
             n          = nrow(model_data),
             beta       = unname(predictor_row["Estimate"]),
             se         = unname(predictor_row["Std. Error"]),
             ci_low     = unname(confidence[1]),
             ci_high    = unname(confidence[2]),
             p          = unname(predictor_row["Pr(>|t|)"]),
             r_squared  = summary(fitted_model)$r.squared)
}

# quick test on one model before running all 15
run_one_model(analysis_data, "Political_Leadership", "Health", "GINI")


##running all the regression models
# Model 1: Does Political Leadership bias predict women's Health outcomes, controlling for GINI?

model_1_vars <- c("Health", "Political_Leadership", "GINI")
model_1_data <- analysis_data[complete.cases(analysis_data[model_1_vars]), model_1_vars]
model_1_data[] <- lapply(model_1_data, function(x) as.numeric(scale(x)))

nrow(model_1_data)   # 77 countries in this model

model_1 <- lm(Health ~ Political_Leadership + GINI, data = model_1_data)
summary(model_1)
round(confint(model_1), 2)   # 95% confidence intervals

# Model 2: Does Working Women bias predict women's Health outcomes, controlling for GINI?

model_2_vars <- c("Health", "Working_Women", "GINI")
model_2_data <- analysis_data[complete.cases(analysis_data[model_2_vars]), model_2_vars]
model_2_data[] <- lapply(model_2_data, function(x) as.numeric(scale(x)))

nrow(model_2_data)   # 77 countries in this model

model_2 <- lm(Health ~ Working_Women + GINI, data = model_2_data)
summary(model_2)
round(confint(model_2), 2)


# Model 3: Do abstract gender stereotypes predict women's Health outcomes, controlling for GINI?

model_3_vars <- c("Health", "Abstract_Gender_Stereotypes", "GINI")
model_3_data <- analysis_data[complete.cases(analysis_data[model_3_vars]), model_3_vars]
model_3_data[] <- lapply(model_3_data, function(x) as.numeric(scale(x)))

nrow(model_3_data)   # 76 countries in this model

model_3 <- lm(Health ~ Abstract_Gender_Stereotypes + GINI, data = model_3_data)
summary(model_3)
round(confint(model_3), 2)

# Model 4: Does Political Leadership bias predict women's Employment outcomes, controlling for GINI?

model_4_vars <- c("Employment", "Political_Leadership", "GINI")
model_4_data <- analysis_data[complete.cases(analysis_data[model_4_vars]), model_4_vars]
model_4_data[] <- lapply(model_4_data, function(x) as.numeric(scale(x)))

nrow(model_4_data)   # 77 countries in this model

model_4 <- lm(Employment ~ Political_Leadership + GINI, data = model_4_data)
summary(model_4)
round(confint(model_4), 2)


# Model 5: Does Working Women bias predict women's Employment outcomes, controlling for GINI?

model_5_vars <- c("Employment", "Working_Women", "GINI")
model_5_data <- analysis_data[complete.cases(analysis_data[model_5_vars]), model_5_vars]
model_5_data[] <- lapply(model_5_data, function(x) as.numeric(scale(x)))

nrow(model_5_data)   # 77 countries in this model

model_5 <- lm(Employment ~ Working_Women + GINI, data = model_5_data)
summary(model_5)
round(confint(model_5), 2)


# Model 6: Do abstract gender stereotypes predict women's Employment outcomes, controlling for GINI?

model_6_vars <- c("Employment", "Abstract_Gender_Stereotypes", "GINI")
model_6_data <- analysis_data[complete.cases(analysis_data[model_6_vars]), model_6_vars]

model_6_data[] <- lapply(model_6_data, function(x) as.numeric(scale(x)))

nrow(model_6_data)   # 76 countries in this model

model_6 <- lm(Employment ~ Abstract_Gender_Stereotypes + GINI, data = model_6_data)
summary(model_6)
round(confint(model_6), 2)

# Model 7: Does Political Leadership bias predict fewer parliament seats for women, controlling for GINI?

model_7_vars <- c("Parliament_Seats", "Political_Leadership", "GINI")
model_7_data <- analysis_data[complete.cases(analysis_data[model_7_vars]), model_7_vars]
model_7_data[] <- lapply(model_7_data, function(x) as.numeric(scale(x)))

nrow(model_7_data)   # 77 countries in this model

model_7 <- lm(Parliament_Seats ~ Political_Leadership + GINI, data = model_7_data)
summary(model_7)
round(confint(model_7), 2)

# Model 8: Parliament Seats ~ Working Women + GINI
model_8_vars <- c("Parliament_Seats", "Working_Women", "GINI")
model_8_data <- analysis_data[complete.cases(analysis_data[model_8_vars]), model_8_vars]
model_8_data[] <- lapply(model_8_data, function(x) as.numeric(scale(x)))
nrow(model_8_data)
model_8 <- lm(Parliament_Seats ~ Working_Women + GINI, data = model_8_data)
summary(model_8)
round(confint(model_8), 2)

#Model 9: Parliament Seats ~ Abstract Gender Stereotypes + GINI
model_9_vars <- c("Parliament_Seats", "Abstract_Gender_Stereotypes", "GINI")
model_9_data <- analysis_data[complete.cases(analysis_data[model_9_vars]), model_9_vars]
model_9_data[] <- lapply(model_9_data, function(x) as.numeric(scale(x)))
nrow(model_9_data)
model_9 <- lm(Parliament_Seats ~ Abstract_Gender_Stereotypes + GINI, data = model_9_data)
summary(model_9)
round(confint(model_9), 2)

# Model 10: Labor Force Participation ~ Political Leadership + GINI
model_10_vars <- c("Labor_Force_Participation", "Political_Leadership", "GINI")
model_10_data <- analysis_data[complete.cases(analysis_data[model_10_vars]), model_10_vars]
model_10_data[] <- lapply(model_10_data, function(x) as.numeric(scale(x)))
nrow(model_10_data)
model_10 <- lm(Labor_Force_Participation ~ Political_Leadership + GINI, data = model_10_data)
summary(model_10)
round(confint(model_10), 2)

#Model 11: Labor Force Participation ~ Working Women + GINI
model_11_vars <- c("Labor_Force_Participation", "Working_Women", "GINI")
model_11_data <- analysis_data[complete.cases(analysis_data[model_11_vars]), model_11_vars]
model_11_data[] <- lapply(model_11_data, function(x) as.numeric(scale(x)))
nrow(model_11_data)
model_11 <- lm(Labor_Force_Participation ~ Working_Women + GINI, data = model_11_data)
summary(model_11)
round(confint(model_11), 2)

#Model 12: Labor Force Participation ~ Abstract Gender Stereotypes + GINI
model_12_vars <- c("Labor_Force_Participation", "Abstract_Gender_Stereotypes", "GINI")
model_12_data <- analysis_data[complete.cases(analysis_data[model_12_vars]), model_12_vars]
model_12_data[] <- lapply(model_12_data, function(x) as.numeric(scale(x)))
nrow(model_12_data)
model_12 <- lm(Labor_Force_Participation ~ Abstract_Gender_Stereotypes + GINI, data = model_12_data)
summary(model_12)
round(confint(model_12), 2)

#Model 13: Institutional Rights ~ Political Leadership + GINI
model_13_vars <- c("Institutional_Rights_share", "Political_Leadership", "GINI")
model_13_data <- analysis_data[complete.cases(analysis_data[model_13_vars]), model_13_vars]
model_13_data[] <- lapply(model_13_data, function(x) as.numeric(scale(x)))
nrow(model_13_data)
model_13 <- lm(Institutional_Rights_share ~ Political_Leadership + GINI, data = model_13_data)
summary(model_13)

round(confint(model_13), 2)

#Model 14: Institutional Rights ~ Working Women + GINI
model_14_vars <- c("Institutional_Rights_share", "Working_Women", "GINI")
model_14_data <- analysis_data[complete.cases(analysis_data[model_14_vars]), model_14_vars]
model_14_data[] <- lapply(model_14_data, function(x) as.numeric(scale(x)))
nrow(model_14_data)
model_14 <- lm(Institutional_Rights_share ~ Working_Women + GINI, data = model_14_data)
summary(model_14)
round(confint(model_14), 2)

#Model 15: Institutional Rights ~ Abstract Gender Stereotypes + GINI
model_15_vars <- c("Institutional_Rights_share", "Abstract_Gender_Stereotypes", "GINI")
model_15_data <- analysis_data[complete.cases(analysis_data[model_15_vars]), model_15_vars]
model_15_data[] <- lapply(model_15_data, function(x) as.numeric(scale(x)))
nrow(model_15_data)
model_15 <- lm(Institutional_Rights_share ~ Abstract_Gender_Stereotypes + GINI, data = model_15_data)
summary(model_15)
round(confint(model_15), 2)

##seperate models

# VIF for every predictor in a fitted model
compute_vif <- function(fitted_model) {
  model_frame <- model.frame(fitted_model)
  predictors  <- attr(terms(fitted_model), "term.labels")
  sapply(predictors, function(x) {
    others <- setdiff(predictors, x)
    1 / (1 - summary(lm(reformulate(others, response = x), data = model_frame))$r.squared)
  })
}

simultaneous_predictors <- c("Political_Leadership", "Working_Women",
                             "Abstract_Gender_Stereotypes", "GINI")


# Model S1: Health 
s1_vars <- c("Health", simultaneous_predictors)
s1_data <- analysis_data[complete.cases(analysis_data[s1_vars]), s1_vars]
s1_data[] <- lapply(s1_data, function(x) as.numeric(scale(x)))
nrow(s1_data)
model_s1 <- lm(Health ~ Political_Leadership + Working_Women + Abstract_Gender_Stereotypes + GINI,
               data = s1_data)
summary(model_s1)
round(confint(model_s1), 2)
round(compute_vif(model_s1), 2)

# Model S2: Employment
s2_vars <- c("Employment", simultaneous_predictors)
s2_data <- analysis_data[complete.cases(analysis_data[s2_vars]), s2_vars]
s2_data[] <- lapply(s2_data, function(x) as.numeric(scale(x)))
nrow(s2_data)
model_s2 <- lm(Employment ~ Political_Leadership + Working_Women + Abstract_Gender_Stereotypes + GINI,
               data = s2_data)
summary(model_s2)
round(confint(model_s2), 2)
round(compute_vif(model_s2), 2)

# Model S3: Parliament Seats
s3_vars <- c("Parliament_Seats", simultaneous_predictors)
s3_data <- analysis_data[complete.cases(analysis_data[s3_vars]), s3_vars]
s3_data[] <- lapply(s3_data, function(x) as.numeric(scale(x)))
nrow(s3_data)
model_s3 <- lm(Parliament_Seats ~ Political_Leadership + Working_Women + Abstract_Gender_Stereotypes + GINI,
               data = s3_data)
summary(model_s3)
round(confint(model_s3), 2)
round(compute_vif(model_s3), 2)

# Model S4: Labor Force Participation
s4_vars <- c("Labor_Force_Participation", simultaneous_predictors)
s4_data <- analysis_data[complete.cases(analysis_data[s4_vars]), s4_vars]
s4_data[] <- lapply(s4_data, function(x) as.numeric(scale(x)))
nrow(s4_data)
model_s4 <- lm(Labor_Force_Participation ~ Political_Leadership + Working_Women + Abstract_Gender_Stereotypes + GINI,
               data = s4_data)
summary(model_s4)
round(confint(model_s4), 2)
round(compute_vif(model_s4), 2)

# Model S5: Institutional Rights
s5_vars <- c("Institutional_Rights_share", simultaneous_predictors)
s5_data <- analysis_data[complete.cases(analysis_data[s5_vars]), s5_vars]
s5_data[] <- lapply(s5_data, function(x) as.numeric(scale(x)))
nrow(s5_data)
model_s5 <- lm(Institutional_Rights_share ~ Political_Leadership + Working_Women + Abstract_Gender_Stereotypes + GINI,
               data = s5_data)
summary(model_s5)
round(confint(model_s5), 2)
round(compute_vif(model_s5), 2)


#demographics

library(here)
library(dplyr)
library(psych)     
library(sandwich) 
install.packages("zoo")
library(lmtest)     

main_path <- here()
analysis_data <- read.csv(file.path(main_path, "analysis_dataset.csv"))

gdp_download_folder <- "C:/Users/18582/Desktop/UCR/1-1 MEETINGS/Summer 2025 Meetings/UN and Gender Inequality/SYP Data Analysis and Code_1120/GDP_PPP"

# check the exact file name first
list.files(gdp_download_folder)

file.copy(from = file.path(gdp_download_folder, "Metadata_Country_API_NY.GDP.PCAP.PP.CD_DS2_en_csv_v2_78481.csv"),
          to   = file.path(main_path, "Covariates", "GDP_country_metadata.csv"))
# World Bank region and income group for each country (from the GDP download's metadata).
# The first column name starts with invisible characters, so I rename it by position.
country_groups <- read.csv(file.path(main_path, "Covariates", "GDP_country_metadata.csv"),
                           check.names = FALSE)
names(country_groups)[1] <- "iso3"
country_groups <- country_groups %>% select(iso3, Region, IncomeGroup)

analysis_data <- analysis_data %>% left_join(country_groups, by = "iso3")
sum(is.na(analysis_data$Region) | analysis_data$Region == "")   # I expect 0

main_wvs_sample <- analysis_data %>%
  filter(!is.na(Political_Leadership), !is.na(GINI), !is.na(Health))
nrow(main_wvs_sample)   

# Raw (not z-scored within models) values of every analysis variable, for the main sample.
analysis_variables <- c("Political_Leadership", "Working_Women", "Abstract_Gender_Stereotypes",
                        "Health", "Employment", "Parliament_Seats", "Labor_Force_Participation",
                        "Institutional_Rights_share", "GINI", "log_GDP_per_capita")

descriptives_table <- psych::describe(main_wvs_sample[analysis_variables])[, c("n", "mean", "sd", "min", "max", "skew")]
round(descriptives_table, 2)





#graphs


library(here)
library(dplyr)
library(ggplot2)
library(ggrepel)    
library(sandwich)  
library(lmtest)     

main_path <- here()
analysis_data <- read.csv(file.path(main_path, "analysis_dataset.csv"))
figures_folder <- file.path(main_path, "Figures")
dir.create(figures_folder, showWarnings = FALSE)

# My chart colors and ink (one shared look for every figure)
color_main      <- "#2a78d6"   # blue: main series
color_secondary <- "#eb6834"   # orange: second series (Figure 3 only)
ink_primary     <- "#0b0b0b"
ink_secondary   <- "#52514e"
ink_muted       <- "#898781"
grid_color      <- "#e1e0d9"

theme_project <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = grid_color, linewidth = 0.3),
        axis.text  = element_text(color = ink_muted),
        axis.title = element_text(color = ink_secondary),
        plot.title = element_text(color = ink_primary, face = "bold"),
        plot.subtitle = element_text(color = ink_secondary),
        plot.caption  = element_text(color = ink_muted, hjust = 0),
        strip.text = element_text(color = ink_primary, face = "bold", hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top", legend.title = element_blank(),
        legend.text = element_text(color = ink_secondary))

# readable labels for the figures
predictor_labels <- c(Political_Leadership = "Political Leadership",
                      Working_Women = "Working Women",
                      Abstract_Gender_Stereotypes = "Abstract Gender Stereotypes")
outcome_labels <- c(Health = "Health",
                    Employment = "Employment",
                    Parliament_Seats = "Parliament Seats",
                    Labor_Force_Participation = "Labor Force Participation",
                    Institutional_Rights_share = "Institutional Rights")




fit_with_robust_ci <- function(predictor, outcome) {
  model_variables <- c(outcome, predictor, "GINI")
  model_data <- analysis_data[complete.cases(analysis_data[model_variables]), model_variables]
  model_data[] <- lapply(model_data, function(x) as.numeric(scale(x)))
  fitted_model <- lm(reformulate(c(predictor, "GINI"), response = outcome), data = model_data)
  robust_vcov  <- vcovHC(fitted_model, type = "HC3")
  robust_ci    <- coefci(fitted_model, vcov. = robust_vcov)[predictor, ]
  robust_p     <- coeftest(fitted_model, vcov. = robust_vcov)[predictor, 4]
  data.frame(predictor = predictor, outcome = outcome, n = nobs(fitted_model),
             beta = coef(fitted_model)[predictor],
             ci_low = robust_ci[1], ci_high = robust_ci[2], p_robust = robust_p)
}

model_grid <- expand.grid(predictor = names(predictor_labels), outcome = names(outcome_labels),
                          stringsAsFactors = FALSE)

coefficient_results <- do.call(rbind, lapply(seq_len(nrow(model_grid)), function(i)
  fit_with_robust_ci(model_grid$predictor[i], model_grid$outcome[i])))
rownames(coefficient_results) <- NULL

# Benjamini-Hochberg correction on the 15 robust p values
coefficient_results$p_robust_BH <- p.adjust(coefficient_results$p_robust, method = "BH")
coefficient_results$significant <- ifelse(coefficient_results$p_robust_BH < .05,
                                          "Significant after correction (BH, robust SE)",
                                          "Not significant")

coefficient_results %>%
  mutate(across(c(beta, ci_low, ci_high), ~ round(.x, 2)),
         across(c(p_robust, p_robust_BH), ~ signif(.x, 2))) %>%
  select(predictor, outcome, n, beta, ci_low, ci_high, p_robust, p_robust_BH)




figure_1_data <- coefficient_results %>%
  mutate(predictor = factor(predictor_labels[predictor], levels = rev(predictor_labels)),
         outcome   = factor(outcome_labels[outcome], levels = outcome_labels))

figure_1 <- ggplot(figure_1_data, aes(x = beta, y = predictor)) +
  geom_vline(xintercept = 0, color = "#c3c2b7", linewidth = 0.5) +
  geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0, color = color_main, linewidth = 0.8) +
  geom_point(aes(shape = significant), size = 3, color = color_main, fill = color_main, stroke = 1) +
  scale_shape_manual(values = c("Significant after correction (BH, robust SE)" = 21,
                                "Not significant" = 1)) +
  facet_wrap(~ outcome, ncol = 1) +
  labs(title = "Gender bias and women's outcomes across countries",
       subtitle = "Standardized coefficients controlling for GINI,\nwith robust (HC3) 95% confidence intervals",
       x = "Standardized coefficient (positive = more bias, worse outcomes for women)",
       y = NULL,
       caption = "n = 77 (WVS indices) and 76 (Abstract Gender Stereotypes). One predictor per model.") +
  theme_project

figure_1
ggsave(file.path(figures_folder, "figure_1_coefficient_plot.png"), figure_1,
       width = 7.5, height = 8, dpi = 300, bg = "#fcfcfb")
