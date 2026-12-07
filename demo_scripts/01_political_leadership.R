# demo_scripts/01_political_leadership.R
# Step 1: I build the Political Leadership index from the fake data.

library(here)

main_path        <- here()
fake_data_folder <- file.path(main_path, "fake_data")
source(file.path(main_path, "demo_scripts", "functions.R"))

political_leadership_questions <- c(
  "men_are_better_political_leaders",
  "men_make_better_executives"
)

political_leadership_scores <- political_leadership_questions %>%
  map(read_item) %>%
  reduce(full_join, by = "Country")

political_leadership_scores$Political_Leadership <- build_index(
  political_leadership_scores,
  items     = political_leadership_questions,
  min_items = 2
)
