# =============================================================================
# Step 04b: item-level data file (one row per word)
# Run from the repo top folder, after step 04.
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials")
# Output: data/shared/item_level.csv  and  data/shared/item_level.xlsx
#
# Columns
#   word, block, english translation, word class, Frequency, Frequency per million, Zipf
#   human_n            number of valid human ratings (1-11)
#   human_M, human_SD, human_median   human iconicity ratings
#   LLM columns        one per model x measure, as in data/processed/llm_ratings.xlsx
#                      (sheet all_ratings_analyse_ready): mean of the ordered and random
#                      pass; bipolar iconicity converted to 1-11
# No participant information is included.
# =============================================================================

for (p in c("readxl", "dplyr", "stringr", "stringi", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringr); library(stringi); library(writexl)

in_file  <- "data/processed/trial_level_full.xlsx"
out_csv  <- "data/shared/item_level.csv"
out_xlsx <- "data/shared/item_level.xlsx"

to_num <- function(x) if (is.numeric(x)) x else suppressWarnings(as.numeric(str_replace_all(as.character(x), ",", ".")))

trials <- read_excel(in_file, sheet = "trials", na = c(""), guess_max = 50000) %>%
  mutate(rating = to_num(rating),
         word_key = stri_trans_tolower(stri_trans_nfc(str_squish(as.character(word))), locale = "tr_TR"))

# word information and LLM columns (constant within a word)
word_cols <- intersect(c("block", "english translations", "Word class",
                         "Frequency", "Frequency per million", "Zipf value"), names(trials))
llm_cols  <- grep("^(gemma431|qwen35|gemma327|qwen330|llama|gpt4omini)", names(trials), value = TRUE)
cat("Word columns:", paste(word_cols, collapse = ", "), "\n")
cat("LLM columns:", length(llm_cols), "\n")

info <- trials %>%
  group_by(word_key) %>%
  summarise(word = first(word),
            across(all_of(word_cols), ~ first(.x)),
            across(all_of(llm_cols), ~ first(to_num(.x))),
            .groups = "drop")

human <- trials %>%
  filter(!is.na(rating), rating >= 1, rating <= 11) %>%
  group_by(word_key) %>%
  summarise(human_n = n(), human_M = round(mean(rating), 4),
            human_SD = round(sd(rating), 4), human_median = median(rating), .groups = "drop")

item <- info %>%
  left_join(human, by = "word_key") %>%
  select(word, all_of(word_cols), human_n, human_M, human_SD, human_median, all_of(llm_cols)) %>%
  rename(any_of(c(english_translation = "english translations", word_class = "Word class",
                  Zipf = "Zipf value"))) %>%
  arrange(word)

# checks
cat("\nWords:", nrow(item), "(expected 897)\n")
cat("Ratings:", sum(item$human_n, na.rm = TRUE), "(expected 37,739)\n")
cat("Words without human ratings:", sum(is.na(item$human_n)), "\n")
cat("Fewest ratings per word:", min(item$human_n, na.rm = TRUE), "\n")

dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
write.csv(item, out_csv, row.names = FALSE, fileEncoding = "UTF-8", na = "")
write_xlsx(item, out_xlsx)
cat("Saved", out_csv, "and", out_xlsx, "\n")
