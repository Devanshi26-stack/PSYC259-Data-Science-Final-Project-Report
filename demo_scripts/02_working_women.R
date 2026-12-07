# demo_scripts/02_working_women.R
# Step 2: I build the Working Women index from the fake data.

library(here)

main_path        <- here()
fake_data_folder <- file.path(main_path, "fake_data")
source(file.path(main_path, "demo_scripts", "functions.R"))

working_women_questions <- c(
  "preschool_child_suffers",
  "gender_equality_jobs",
  "problem_wife_earns_more"
)

working_women_scores <- working_women_questions %>%
  map(read_item) %>%
  reduce(full_join, by = "Country")

working_women_scores$Working_Women <- build_index(
  working_women_scores,
  items         = working_women_questions,
  reverse_items = "gender_equality_jobs",
  min_items     = 2
)
