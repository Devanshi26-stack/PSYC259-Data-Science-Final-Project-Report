# demo_scripts/functions.R
# My shared functions. Each script loads this file, so every function
# is written once.

library(dplyr)
library(purrr)
library(readxl)

# I read one question's file and name its score column after the question.
read_item <- function(item_name) {
  item <- read_excel(file.path(fake_data_folder, paste0(item_name, ".xlsx")))
  names(item)[2] <- item_name
  item
}

# I z-score every question, flip the reversed ones, and average them,
# but only for countries that answered at least min_items questions.
build_index <- function(item_data, items, reverse_items = character(0), min_items) {
  z_scores <- scale(item_data[items])
  z_scores[, reverse_items] <- -z_scores[, reverse_items]
  n_items_available <- rowSums(!is.na(z_scores))
  index_score <- rowMeans(z_scores, na.rm = TRUE)
  index_score[n_items_available < min_items] <- NA
  index_score
}
