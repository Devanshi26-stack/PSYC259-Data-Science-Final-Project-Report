library(here)
library(dplyr)

main_path <- here()
covariates_folder <- file.path(main_path, "GINI")
un_member_states  <- read.csv(file.path(main_path, "un_member_states_193.csv"))

list.files(covariates_folder)


dir.create(file.path(main_path, "Covariates"), showWarnings = FALSE)

file.copy(from = "C:/Users/18582/Desktop/UCR/1-1 MEETINGS/Summer 2025 Meetings/UN and Gender Inequality/SYP Data Analysis and Code_1120/GINI/GINI.csv",
          to   = file.path(main_path, "Covariates", "GINI.csv"))

covariates_folder <- file.path(main_path, "Covariates")
list.files(covariates_folder)

gini_raw <- read.csv(file.path(covariates_folder, "GINI.csv"),
                     na.strings = "..", check.names = FALSE)

nrow(gini_raw)
names(gini_raw)

# The file already has ISO3 codes in "Country Code", so I do not need countrycode here.
# This also drops the regional groups and the blank and footer rows at the bottom.
gini_un <- gini_raw %>%
  filter(`Country Code` %in% un_member_states$iso3)

nrow(gini_un)                                  # I expect 193
sum(duplicated(gini_un$`Country Code`))        # I expect 0



gini_years <- grep("^20(1[7-9]|2[0-3])", names(gini_un), value = TRUE)
gini_years                                     # the seven year columns, 2017 to 2023

gini_scores <- gini_un %>%
  transmute(iso3 = `Country Code`,
            Country = `Country Name`,
            gini_n_years = rowSums(!is.na(across(all_of(gini_years)))),
            GINI = ifelse(gini_n_years > 0,
                          rowMeans(across(all_of(gini_years)), na.rm = TRUE),
                          NA))

sum(!is.na(gini_scores$GINI))                  # countries with a GINI value
table(gini_scores$gini_n_years)                # how many years each country has
summary(gini_scores$GINI)



# most equal countries (lowest GINI)
gini_scores %>% filter(!is.na(GINI)) %>% arrange(GINI) %>%
  select(Country, GINI, gini_n_years) %>% head(5)

# most unequal countries (highest GINI)
gini_scores %>% filter(!is.na(GINI)) %>% arrange(desc(GINI)) %>%
  select(Country, GINI, gini_n_years) %>% head(5)


# (if this CSV is open in Excel, close it first)
write.csv(gini_scores,
          file.path(covariates_folder, "gini_covariate.csv"),
          row.names = FALSE)

file.exists(file.path(covariates_folder, "gini_covariate.csv"))
