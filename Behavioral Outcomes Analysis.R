#i will not start with behavioral outcomnes
#we have health, employment and institutional rights

#04_health_outcomes.R
# Step 4: I build my Health outcome index from three items, using UN member states only.
#   1. Adolescent birth rate (births per 1,000 women ages 15 to 19), mean 2017 to 2023
#   2. Maternal mortality ratio (deaths per 100,000 live births), mean 2017 to 2023
#   3. Index 19: cause of death by communicable diseases and maternal, prenatal, and
#      nutrition conditions, female (World Bank SH.DTH.COMM.FE.ZS, share of female deaths)
# For all three, higher = WORSE outcomes for women.


library(here)
library(dplyr)
library(psych)
library(countrycode)

main_path <- here()
health_folder <- file.path(main_path, "Behavioral Outcome Variables", "Health Outcomes")

# my list of the 193 UN member states (ISO3 codes); I use this same file for every outcome
un_member_states <- read.csv(file.path(main_path, "un_member_states_193.csv"))
nrow(un_member_states)

# quick check that R can see my three health files
list.files(health_folder)


adolescent_birth_raw    <- readRDS(file.path(health_folder, "Adolescent_Birth_Rate_new18.rds"))
maternal_mortality_raw  <- readRDS(file.path(health_folder, "Materna_Mortality_rate_new_17.rds"))
communicable_deaths_raw <- readRDS(file.path(health_folder, "index19_non_standardized_aggregated_score.rds"))

# how many rows each file has, and what its columns are called
nrow(adolescent_birth_raw);    names(adolescent_birth_raw)
nrow(maternal_mortality_raw);  names(maternal_mortality_raw)
nrow(communicable_deaths_raw); names(communicable_deaths_raw)


# The World Bank file (Index 19) also has 48 regional groups ("Arab World", "High income",
# "World"). They get no ISO3 code, so they drop out later.
adolescent_birth <- adolescent_birth_raw %>%
  transmute(iso3 = countrycode(country, "country.name", "iso3c"),
            adolescent_birth_rate = mean_2017_2023_ABR)

maternal_mortality <- maternal_mortality_raw %>%
  transmute(iso3 = countrycode(country, "country.name", "iso3c"),
            maternal_mortality_ratio = mean_2017_2023_maternaldeath)

communicable_deaths <- communicable_deaths_raw %>%
  transmute(iso3 = countrycode(Country_Name, "country.name", "iso3c"),
            communicable_deaths_share = Final_Score)

# Which names did not get a code? For the first two files I expect none.
# (Watch for "Türkiye" and "Côte d'Ivoire": Turkey is in my WVS data, so it must not drop out.)
adolescent_birth_raw$country[is.na(adolescent_birth$iso3)]
maternal_mortality_raw$country[is.na(maternal_mortality$iso3)]

# For Index 19, I expect only the 48 regional groups
length(communicable_deaths_raw$Country_Name[is.na(communicable_deaths$iso3)])
communicable_deaths_raw$Country_Name[is.na(communicable_deaths$iso3)]

# Turkey should have a code in all three files
c("TUR" %in% adolescent_birth$iso3, "TUR" %in% maternal_mortality$iso3, "TUR" %in% communicable_deaths$iso3)


health_items <- adolescent_birth %>%
  full_join(maternal_mortality, by = "iso3") %>%
  full_join(communicable_deaths, by = "iso3") %>%
  filter(iso3 %in% un_member_states$iso3)

nrow(health_items)                    # countries with at least one item
sum(duplicated(health_items$iso3))    # I expect 0
colSums(is.na(health_items))          # missing values per item

# which UN members are missing an item?
health_items %>%
  filter(!complete.cases(.)) %>%
  mutate(Country = countrycode(iso3, "iso3c", "country.name")) %>%
  select(Country, adolescent_birth_rate, maternal_mortality_ratio, communicable_deaths_share)


# Skew tells me how lopsided each item is. About 0 is symmetric; above 1 means a long
# right tail, where a few countries have very high values.
health_raw_vars <- c("adolescent_birth_rate", "maternal_mortality_ratio", "communicable_deaths_share")
round(sapply(health_items[health_raw_vars], psych::skew, na.rm = TRUE), 2)

# maternal mortality after a log transformation
round(psych::skew(log(health_items$maternal_mortality_ratio), na.rm = TRUE), 2)

# the median and maximum show why
summary(health_items$maternal_mortality_ratio)


# All three items already mean higher = worse, so nothing is reverse coded.
# I log maternal mortality before z-scoring. A country needs all three items.
health_vars <- c("adolescent_birth_rate_z", "maternal_mortality_log_z", "communicable_deaths_share_z")

health_scores <- health_items %>%
  mutate(adolescent_birth_rate_z     = as.numeric(scale(adolescent_birth_rate)),
         maternal_mortality_log_z    = as.numeric(scale(log(maternal_mortality_ratio))),
         communicable_deaths_share_z = as.numeric(scale(communicable_deaths_share))) %>%
  mutate(Health = rowMeans(across(all_of(health_vars)), na.rm = FALSE),
         Country = countrycode(iso3, "iso3c", "country.name"))

sum(!is.na(health_scores$Health))   # countries with a Health score
summary(health_scores$Health)


round(cor(health_scores[health_vars], use = "complete.obs"), 3)

health_alpha <- psych::alpha(health_scores[health_vars])
health_alpha$total[c("raw_alpha", "std.alpha")]
health_alpha$alpha.drop[, c("raw_alpha", "std.alpha")]



# best outcomes for women (lowest scores)
health_scores %>% filter(!is.na(Health)) %>% arrange(Health) %>%
  select(Country, Health) %>% head(5)

# worst outcomes for women (highest scores)
health_scores %>% filter(!is.na(Health)) %>% arrange(desc(Health)) %>%
  select(Country, Health) %>% head(5)

write.csv(health_scores,
          file.path(health_folder, "health_composite.csv"),
          row.names = FALSE)

# check the file saved
file.exists(file.path(health_folder, "health_composite.csv"))
