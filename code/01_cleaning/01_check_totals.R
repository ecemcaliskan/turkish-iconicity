# Checks the output of the six cleaning scripts.
# Run from the repo's top folder after 01_clean_Block*.R.
library(readxl); library(dplyr)

f <- file.path("data/processed/01_cleaning",
               c("block1_clean.xlsx", "block1_2_clean.xlsx", "Block2_clean.xlsx",
                 "Block2_2_clean.xlsx", "Block3_clean.xlsx", "Block3_2_clean.xlsx"))
all <- bind_rows(lapply(f, function(x) read_xlsx(x) %>%
  mutate(rating = suppressWarnings(as.numeric(rating)),
         participant_code = as.character(participant_code))))

cat("rows:", nrow(all), "(expected 43,486)\n")
cat("valid ratings:", sum(!is.na(all$rating)), "(expected 37,739)\n")
cat("words:", n_distinct(all$word), "(expected 897)\n")
cat("sessions:", n_distinct(all$participant), "\n")
cat("non-pseudonymised codes:",
    sum(!is.na(all$participant_code) & !grepl("^P\\d{3}$", all$participant_code)), "(expected 0)\n")
