#i am first putting together the psychological variables 
#i will aggregate all and standardize or reverse code where needed
#first starting with political leadership - this has two variables 

library(here)
library(readxl)
library(dplyr)
library(tidyverse)
library(psych)

main_path <- here()
poli_leadership_folder <- file.path(main_path, "Psychological Measure Variables", "Political Leadership")


read_wvs_item <- function(file_name, new_score_name) {
  read_excel(file.path(poli_leadership_folder, file_name)) %>%
    select(Country, `FINAL SCORE`) %>%
    rename(!!new_score_name := `FINAL SCORE`)
}


men_better_political_leaders <- read_wvs_item("INDEX 38 FS.xlsx", "men_better_political_leaders")
gender_equality_politics     <- read_wvs_item("INDEX 39 FS.xlsx", "gender_equality_politics")
men_better_business_execs    <- read_wvs_item("INDEX 44 FS.xlsx", "men_better_business_execs")


poli_leadership_items <- men_better_political_leaders %>%
  full_join(gender_equality_politics, by = "Country") %>%
  full_join(men_better_business_execs, by = "Country")

poli_leadership_items <- poli_leadership_items %>%
  mutate(Country = recode(Country, "Great Britain" = "United Kingdom"))

nrow(poli_leadership_items)                     # I expect 92 countries
sum(duplicated(poli_leadership_items$Country))  # I expect 0
sum(!complete.cases(poli_leadership_items))     # I expect 0 (no missing scores)

round(cor(poli_leadership_items[c("men_better_political_leaders", "gender_equality_politics",
                                  "men_better_business_execs")]), 3)


summary(poli_leadership_items$men_better_political_leaders +
          poli_leadership_items$gender_equality_politics)

poli_leadership_vars <- c("men_better_political_leaders", "men_better_business_execs")


poli_leadership_scores <- poli_leadership_items %>%
  select(Country, all_of(poli_leadership_vars)) %>%
  mutate(across(all_of(poli_leadership_vars),
                ~ as.numeric(scale(.x)),
                .names = "{.col}_z")) %>%
  mutate(Political_Leadership = rowMeans(across(ends_with("_z")), na.rm = FALSE))

spearman_brown <- function(r) (2 * r) / (1 + r)

poli_leadership_r <- cor(poli_leadership_scores$men_better_political_leaders,
                         poli_leadership_scores$men_better_business_execs)

data.frame(n_countries    = sum(!is.na(poli_leadership_scores$Political_Leadership)),
           inter_item_r   = round(poli_leadership_r, 3),
           spearman_brown = round(spearman_brown(poli_leadership_r), 3))

round(cor(poli_leadership_scores[c("Political_Leadership", poli_leadership_vars)]), 3)
poli_leadership_scores %>% arrange(Political_Leadership) %>%
  select(Country, Political_Leadership) %>% head(5)   # least bias
poli_leadership_scores %>% arrange(desc(Political_Leadership)) %>%
  select(Country, Political_Leadership) %>% head(5)   # most bias


write.csv(poli_leadership_scores,
          file.path(poli_leadership_folder, "political_leadership_2item_composite.csv"),
          row.names = FALSE)
getwd()


#now for working women: 
#this also has three varibales
#Pre-school child suffers with working mother, Problem if women have more income than husband, Gender equality in jobs (reverse coded)
#all from WVS

library(psych)


main_path <- here()
working_women_folder   <- file.path(main_path, "Psychological Measure Variables", "Working Women")

read_wvs_item <- function(folder, file_name, new_score_name) {
  read_excel(file.path(folder, file_name)) %>%
    select(Country, `FINAL SCORE`) %>%
    rename(!!new_score_name := `FINAL SCORE`)
}

preschool_child_suffers <- read_wvs_item(working_women_folder, "INDEX 42 FS.xlsx", "preschool_child_suffers")
gender_equality_jobs    <- read_wvs_item(working_women_folder, "INDEX 45 FS.xlsx", "gender_equality_jobs")
problem_wife_earns_more <- read_wvs_item(working_women_folder, "INDEX 47 FS.xlsx", "problem_wife_earns_more")


working_women_items <- preschool_child_suffers %>%
  full_join(gender_equality_jobs, by = "Country") %>%
  full_join(problem_wife_earns_more, by = "Country") %>%
  mutate(Country = recode(Country, "Great Britain" = "United Kingdom"))

nrow(working_women_items)                     # I expect 92 countries
sum(duplicated(working_women_items$Country))  # I expect 0
colSums(is.na(working_women_items))           # Index 47 is missing for 26 countries

working_women_items$Country[is.na(working_women_items$problem_wife_earns_more)]


working_women_raw_vars <- c("preschool_child_suffers", "gender_equality_jobs", "problem_wife_earns_more")
round(cor(working_women_items[working_women_raw_vars], use = "pairwise.complete.obs"), 3)

working_women_scores <- working_women_items %>%
  mutate(preschool_child_suffers_z     =  as.numeric(scale(preschool_child_suffers)),
         gender_equality_jobs_z_rev    = -as.numeric(scale(gender_equality_jobs)),
         problem_wife_earns_more_z     =  as.numeric(scale(problem_wife_earns_more)))

working_women_vars <- c("preschool_child_suffers_z", "gender_equality_jobs_z_rev",
                        "problem_wife_earns_more_z")


round(cor(working_women_scores[working_women_vars], use = "pairwise.complete.obs"), 3)

# I set my rule here on purpose instead of letting na.rm = TRUE decide for me.
# min_items_required = 2 -> 92 countries (the 26 European countries are scored on 42 + 45)
# min_items_required = 3 -> 66 countries (only countries with all three items)
min_items_required <- 2

working_women_scores <- working_women_scores %>%
  mutate(n_items_available = rowSums(!is.na(across(all_of(working_women_vars)))),
         Working_Women = ifelse(n_items_available >= min_items_required,
                                rowMeans(across(all_of(working_women_vars)), na.rm = TRUE),
                                NA))

table(working_women_scores$n_items_available)
sum(!is.na(working_women_scores$Working_Women))

#FYI: Working Women and Political Leadership correlate at r = .84, and Index 45 alone
# correlates .93 with Political Leadership (more than with the other Working Women items).

write.csv(working_women_scores,
          file.path(working_women_folder, "working_women_composite.csv"),
          row.names = FALSE)
getwd()


#now working on abstract gender stereotypes 

main_path <- here()
abstract_stereotypes_folder <- file.path(main_path, "Psychological Measure Variables", "Abstract Gender Stereotypes")

gender_career_raw  <- read.csv(file.path(abstract_stereotypes_folder, "GenderCareer_CountryLevel17_23.csv"))
gender_science_raw <- read.csv(file.path(abstract_stereotypes_folder, "GenderScience_CountryLevel17_23.csv"))

colnames(gender_career_raw)
colnames(gender_science_raw)

max(abs(gender_career_raw$explicit_career_family_gender_stereotypes -
          (gender_career_raw$mean_assocareer - gender_career_raw$mean_assofamily)), na.rm = TRUE)
max(abs(gender_science_raw$explicit_science_liberalarts_gender_stereotypes -
          (gender_science_raw$mean_lscience_7 - gender_science_raw$mean_larts_7)), na.rm = TRUE)

library(countrycode)

my_custom_codes <- c("Kosovo" = "XKX", "Micronesia" = "FSM")

gender_career_raw$iso3 <- countrycode(gender_career_raw$country_name, "country.name", "iso3c",
                                      custom_match = my_custom_codes)
gender_science_raw$iso3 <- countrycode(gender_science_raw$country_name, "country.name", "iso3c",
                                       custom_match = my_custom_codes)

gender_career_raw$country_name[is.na(gender_career_raw$iso3)]
gender_science_raw$country_name[is.na(gender_science_raw$iso3)]


gender_career_raw %>% filter(!is.na(iso3)) %>% count(iso3) %>% filter(n > 1)



weighted_mean_safe <- function(values, weights) {
  usable <- !is.na(values) & !is.na(weights) & weights > 0
  if (!any(usable)) return(NA)
  sum(values[usable] * weights[usable]) / sum(weights[usable])
}

gender_career_country <- gender_career_raw %>%
  filter(!is.na(iso3)) %>%
  group_by(iso3) %>%
  summarise(career_implicit   = weighted_mean_safe(mean_D_biep_Male_Career_all, n_nonmiss_D),
            career_explicit   = weighted_mean_safe(explicit_career_family_gender_stereotypes,
                                                   n_nonmiss_explicit_diff),
            career_n_implicit = sum(n_nonmiss_D, na.rm = TRUE),
            career_n_explicit = sum(n_nonmiss_explicit_diff, na.rm = TRUE),
            .groups = "drop")


gender_science_country <- gender_science_raw %>%
  filter(!is.na(iso3)) %>%
  group_by(iso3) %>%
  summarise(science_implicit   = weighted_mean_safe(mean_D_biep_Male_Science_all, n_nonmiss_D),
            science_explicit   = weighted_mean_safe(explicit_science_liberalarts_gender_stereotypes, N),
            science_n_implicit = sum(n_nonmiss_D, na.rm = TRUE),
            science_n_total    = sum(N, na.rm = TRUE),
            .groups = "drop")

abstract_stereotypes_items <- full_join(gender_career_country, gender_science_country, by = "iso3")
nrow(abstract_stereotypes_items) 

# I keep a country only if BOTH IATs have at least this many completed sessions.
min_iat_n <- 100

abstract_stereotypes_items <- abstract_stereotypes_items %>%
  filter(career_n_implicit >= min_iat_n, science_n_implicit >= min_iat_n)

nrow(abstract_stereotypes_items)


# Antarctica and US Minor Outlying Islands are essentially uninhabited, and American Samoa
# (about 45,000 people) has almost 300 IAT sessions. I drop them BEFORE z-scoring so they
# do not shift the means and SDs. I keep Hong Kong, Puerto Rico, and Taiwan: large,
# believable samples, and WVS surveys each one as a separate society.
non_country_entries <- c("ATA", "UMI", "ASM")

abstract_stereotypes_items <- abstract_stereotypes_items %>%
  filter(!iso3 %in% non_country_entries)

nrow(abstract_stereotypes_items)

abstract_stereotypes_items <- abstract_stereotypes_items %>%
  mutate(Country = countrycode(iso3, "iso3c", "country.name", custom_match = c("XKX" = "Kosovo")),
         early_alphabet_flag = substr(Country, 1, 1) == "A")

abstract_stereotypes_items %>% filter(early_alphabet_flag) %>% pull(Country)

abstract_stereotypes_vars <- c("career_implicit_z", "science_implicit_z",
                               "career_explicit_z", "science_explicit_z")


#standaridizing and all

#Standardize and combine-
# I z-score each item across the 92 countries, then average. A country needs all four items.
abstract_stereotypes_vars <- c("career_implicit_z", "science_implicit_z",
                               "career_explicit_z", "science_explicit_z")

abstract_stereotypes_scores <- abstract_stereotypes_items %>%
  mutate(career_implicit_z  = as.numeric(scale(career_implicit)),
         science_implicit_z = as.numeric(scale(science_implicit)),
         career_explicit_z  = as.numeric(scale(career_explicit)),
         science_explicit_z = as.numeric(scale(science_explicit))) %>%
  mutate(Abstract_Gender_Stereotypes = rowMeans(across(all_of(abstract_stereotypes_vars)), na.rm = FALSE))

# how different are the flagged "A" countries from everyone else?
abstract_stereotypes_scores %>%
  group_by(early_alphabet_flag) %>%
  summarise(n = n(), mean_score = round(mean(Abstract_Gender_Stereotypes), 2))

#Reliability 
round(cor(abstract_stereotypes_scores[abstract_stereotypes_vars], use = "complete.obs"), 3)
abstract_stereotypes_alpha <- psych::alpha(abstract_stereotypes_scores[abstract_stereotypes_vars])
abstract_stereotypes_alpha$total[c("raw_alpha", "std.alpha")]
abstract_stereotypes_alpha$alpha.drop[, c("raw_alpha", "std.alpha")]

#Link the WVS indices to the Project Implicit index by ISO3 code 
poli_leadership_scores <- read.csv(file.path(poli_leadership_folder, "political_leadership_2item_composite.csv"))
working_women_scores   <- read.csv(file.path(working_women_folder, "working_women_composite.csv"))

wvs_indices <- poli_leadership_scores %>%
  select(Country, Political_Leadership) %>%
  full_join(working_women_scores %>% select(Country, Working_Women), by = "Country") %>%
  filter(Country != "Northern Ireland") %>%   # I drop it on purpose; my UK row is Great Britain
  mutate(iso3 = countrycode(Country, "country.name", "iso3c"))

# every WVS country should get exactly one code, and no code should repeat
sum(is.na(wvs_indices$iso3))         # I expect 0
sum(duplicated(wvs_indices$iso3))    # I expect 0

all_psych_indices <- wvs_indices %>%
  select(-Country) %>%
  inner_join(abstract_stereotypes_scores %>%
               select(iso3, Country, Abstract_Gender_Stereotypes, early_alphabet_flag),
             by = "iso3")
nrow(all_psych_indices)   # WVS countries that also pass my Project Implicit rules

psych_index_names <- c("Political_Leadership", "Working_Women", "Abstract_Gender_Stereotypes")

# all countries
round(cor(all_psych_indices[psych_index_names], use = "pairwise.complete.obs"), 3)

# sensitivity check: without the flagged "A" countries
all_psych_indices_no_A <- all_psych_indices %>% filter(!early_alphabet_flag)
nrow(all_psych_indices_no_A)
round(cor(all_psych_indices_no_A[psych_index_names], use = "pairwise.complete.obs"), 3)

# Part 8. Save -------------------------------------------------------------------------
# (close this CSV in Excel first, or R cannot overwrite it)
write.csv(abstract_stereotypes_scores,
          file.path(abstract_stereotypes_folder, "abstract_gender_stereotypes_composite.csv"),
          row.names = FALSE)

# final checks
nrow(abstract_stereotypes_items)   
nrow(all_psych_indices)           
nrow(all_psych_indices_no_A)       

##### END OF PSYCHOLOGICAL VARIABLES 




