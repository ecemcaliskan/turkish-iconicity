# Step 05a: descriptives (run from the repo top folder, after step 04)
# Input : data/processed/trial_level_full.xlsx
# Output: output/descriptives/
# =========================================================
# DESCRIPTIVES: DEMOGRAPHICS + RATINGS + FREQUENCY + LLM RATINGS
# Dataset: trial_level_full.xlsx (sheet "trials"), made by swap_llm_in_trial_data.R
#
# person_id rule:
#  - if participant_code exists -> CODE:<code>
#  - else -> SESSION:<participant>
#
# frequency:
#  - Zipf = "Zipf value" (already log-scaled Zipf; do NOT log10 again).
#    If the file still has "Zipf value.x", that one is used.
# =========================================================

library(readxl)
library(dplyr)
library(stringr)
library(stringi)
library(tidyr)

# ---------- 0) Load ----------
dat <- read_excel("data/processed/trial_level_full.xlsx", sheet = "trials", na = c(""), guess_max = 50000)

# ---------- 1) Helpers ----------
to_num <- function(x) if (is.numeric(x)) x else as.numeric(str_replace_all(as.character(x), ",", "."))
clean_code <- function(x) na_if(str_trim(as.character(x)), "")
first_nonmissing <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) return(NA); x[1] }
fmt2 <- function(x) sprintf("%.2f", x)
fmt0 <- function(x) ifelse(abs(x - round(x)) < 1e-9, sprintf("%.0f", x), sprintf("%.1f", x))  # medians can be .5
word_key <- function(x) stri_trans_tolower(stri_trans_nfc(str_squish(as.character(x))), locale = "tr_TR")

zipf_col <- intersect(c("Zipf value", "Zipf value.x", "Zipf"), names(dat))[1]
if (is.na(zipf_col)) stop("No Zipf column found.")

# new LLM columns (everything added by swap_llm_in_trial_data.R)
llm_cols <- names(dat)[str_detect(names(dat), "^(gemma|qwen|llama|gpt)") &
                       str_detect(names(dat), "_(mean|converted)$")]
PRIMARY <- c("gemma431", "qwen35")

# ---------- 2) Clean + IDs ----------
dat <- dat %>%
  mutate(
    rating  = to_num(rating),
    age     = to_num(age),
    gender  = to_num(gender),
    word    = stri_trans_nfc(str_squish(as.character(word))),
    wkey    = word_key(word),

    code    = clean_code(participant_code),
    session = as.character(participant),
    person_id = factor(ifelse(!is.na(code), paste0("CODE:", code), paste0("SESSION:", session))),

    lexical_category = tolower(as.character(`Word class`)),
    lexical_category = case_when(
      str_detect(lexical_category, "ono")  ~ "onomatopoeia",
      str_detect(lexical_category, "adj")  ~ "adjective",
      str_detect(lexical_category, "adv")  ~ "adverb",
      str_detect(lexical_category, "noun") ~ "noun",
      str_detect(lexical_category, "verb") ~ "verb",
      TRUE ~ NA_character_
    ) %>% factor(),

    Zipf = to_num(.data[[zipf_col]])
  ) %>%
  mutate(across(all_of(llm_cols), to_num))

# ---------- 3) Analytic trials ----------
dat_analytic <- dat %>% filter(!is.na(rating), rating >= 1, rating <= 11)

# ---------- 4) Participant N sanity checks ----------
counts_all <- dat %>% summarise(
  rows = n(), unique_sessions = n_distinct(session), unique_codes = n_distinct(code, na.rm = TRUE),
  unique_person_ids = n_distinct(person_id), n_rows_missing_code = sum(is.na(code)))

counts_valid <- dat_analytic %>% summarise(
  rows_valid = n(), unique_sessions_valid = n_distinct(session),
  unique_codes_valid = n_distinct(code, na.rm = TRUE), unique_person_ids_valid = n_distinct(person_id),
  n_rows_missing_code_valid = sum(is.na(code)))

no_code_people <- dat_analytic %>% filter(is.na(code)) %>% summarise(n_no_code_people = n_distinct(person_id))

code_shared_by_sessions <- dat_analytic %>%
  filter(!is.na(code)) %>% distinct(code, session) %>%
  count(code, name = "n_sessions") %>% filter(n_sessions > 1) %>% arrange(desc(n_sessions))

# words that differ only in case/spacing (would be counted twice)
spelling_variants <- dat_analytic %>% distinct(wkey, word) %>% group_by(wkey) %>%
  filter(n() > 1) %>% summarise(variants = paste(word, collapse = " | "), .groups = "drop")

# ---------- 5) Demographics (one row per person_id) ----------
demo <- dat_analytic %>%
  group_by(person_id) %>%
  summarise(age = first_nonmissing(age), gender = first_nonmissing(gender),
            has_code = any(!is.na(code)), .groups = "drop") %>%
  mutate(
    gender_detail = case_when(gender == 1 ~ "female", gender == 2 ~ "male",
                              gender == 3 ~ "other / prefer not to say", is.na(gender) ~ "missing",
                              TRUE ~ paste0("other code: ", gender)),
    gender_report = case_when(gender == 1 ~ "female", gender == 2 ~ "male",
                              TRUE ~ "not reported (female/male)"))

demo_summary <- demo %>% summarise(
  N_participants = n(), N_coded = sum(has_code), N_no_code = sum(!has_code), N_age = sum(!is.na(age)),
  Mage = mean(age, na.rm = TRUE), SDage = sd(age, na.rm = TRUE),
  min_age = min(age, na.rm = TRUE), max_age = max(age, na.rm = TRUE))

gender_counts_report <- demo %>% count(gender_report, sort = TRUE) %>% mutate(pct = 100 * n / sum(n))
gender_counts_detail <- demo %>% count(gender_detail, sort = TRUE) %>% mutate(pct = 100 * n / sum(n))

# ---------- 6) Trial-level descriptives ----------
trial_summary <- dat_analytic %>% summarise(
  n_trials = n(), n_words = n_distinct(wkey),
  rating_M = mean(rating), rating_SD = sd(rating), rating_median = median(rating),
  rating_IQR = IQR(rating), rating_min = min(rating), rating_max = max(rating))

per_person <- dat_analytic %>% count(person_id, name = "n_ratings")
per_word   <- dat_analytic %>% group_by(wkey) %>% summarise(word = first(word), n_ratings = n(), .groups = "drop") %>% select(-wkey)

five_num <- function(d) d %>% summarise(
  min = min(n_ratings), q1 = as.numeric(quantile(n_ratings, .25)), median = median(n_ratings),
  mean = mean(n_ratings), q3 = as.numeric(quantile(n_ratings, .75)), max = max(n_ratings))
per_person_summary <- five_num(per_person)
per_word_summary   <- five_num(per_word)

by_category <- dat_analytic %>%
  filter(!is.na(lexical_category)) %>%
  group_by(lexical_category) %>%
  summarise(n_trials = n(), n_words = n_distinct(wkey),
            rating_M = mean(rating), rating_SD = sd(rating), rating_median = median(rating),
            rating_IQR = IQR(rating), rating_min = min(rating), rating_max = max(rating), .groups = "drop") %>%
  arrange(desc(n_trials))

# one row per word: human mean + Zipf + all LLM ratings (also useful for RQ1)
word_level <- dat_analytic %>%
  group_by(wkey) %>%
  summarise(word = first(word),
            lexical_category = first_nonmissing(lexical_category),
            mean_rating = mean(rating), sd_rating = sd(rating), n_ratings = n(),
            Zipf = first_nonmissing(Zipf),
            across(all_of(llm_cols), first_nonmissing),
            .groups = "drop") %>%
  select(-wkey)

zipf_desc <- word_level %>% summarise(
  n_words = n(), Zipf_M = mean(Zipf, na.rm = TRUE), Zipf_SD = sd(Zipf, na.rm = TRUE),
  Zipf_Median = median(Zipf, na.rm = TRUE), Zipf_IQR = IQR(Zipf, na.rm = TRUE),
  Zipf_Min = min(Zipf, na.rm = TRUE), Zipf_Max = max(Zipf, na.rm = TRUE), Zipf_NA_words = sum(is.na(Zipf)))

# ---------- 7) Rating ratios + 95% same-rating ----------
rating_ratio_long <- dat_analytic %>%
  count(person_id, rating, name = "n") %>%
  group_by(person_id) %>% mutate(n_total = sum(n), pct = 100 * n / n_total) %>% ungroup() %>%
  arrange(person_id, rating)

rating_ratio_wide <- rating_ratio_long %>%
  mutate(rating = as.integer(rating)) %>% select(person_id, rating, pct) %>%
  pivot_wider(names_from = rating, values_from = pct, names_prefix = "pct_", values_fill = 0, names_sort = TRUE) %>%
  arrange(person_id)

modal_summary <- rating_ratio_long %>%
  group_by(person_id) %>% slice_max(order_by = n, n = 1, with_ties = FALSE) %>% ungroup() %>%
  transmute(person_id, n_total, modal_rating = rating, modal_n = n, modal_pct = pct) %>%
  arrange(desc(modal_pct), desc(n_total))

low_engagement_95 <- modal_summary %>% filter(modal_pct >= 95)

# ---------- 8) QC: Zipf missing ----------
zipf_missing_trials <- dat_analytic %>% summarise(
  n_trials_total = n(), n_trials_zipf_missing = sum(is.na(Zipf)), pct_trials_zipf_missing = 100 * mean(is.na(Zipf)))
zipf_missing_words <- dat_analytic %>% filter(is.na(Zipf)) %>% count(word, name = "n_trials_missing_zipf") %>%
  arrange(desc(n_trials_missing_zipf))

# ---------- 9) LLM rating descriptives (word level) ----------
llm_desc <- word_level %>%
  select(all_of(llm_cols)) %>%
  pivot_longer(everything(), names_to = "column", values_to = "value") %>%
  group_by(column) %>%
  summarise(n_words = sum(!is.na(value)), n_missing = sum(is.na(value)),
            M = mean(value, na.rm = TRUE), SD = sd(value, na.rm = TRUE),
            Median = median(value, na.rm = TRUE), Min = min(value, na.rm = TRUE), Max = max(value, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(model    = str_extract(column, "^[a-z0-9]+"),
         model    = recode(model, gemma431b = "gemma431", gemma327b = "gemma327"),
         measure  = case_when(str_detect(column, "img") ~ "imageability",
                              str_detect(column, "aoa") ~ "AoA",
                              str_detect(column, "bipolar") ~ "iconicity (bipolar, converted)",
                              TRUE ~ "iconicity (1-11)"),
         role     = ifelse(model %in% PRIMARY, "primary", "appendix")) %>%
  arrange(measure, desc(role == "primary"), model)

human_desc <- word_level %>% summarise(
  column = "human iconicity (word mean)", n_words = sum(!is.na(mean_rating)), n_missing = sum(is.na(mean_rating)),
  M = mean(mean_rating), SD = sd(mean_rating), Median = median(mean_rating),
  Min = min(mean_rating), Max = max(mean_rating)) %>%
  mutate(model = "human", measure = "iconicity (1-11)", role = "human")

table3_llm <- bind_rows(human_desc, llm_desc) %>%
  transmute(Measure = measure, Rater = model, Role = role, `Words (n)` = n_words, Missing = n_missing,
            `M (SD)` = paste0(fmt2(M), " (", fmt2(SD), ")"), Median = fmt2(Median),
            Range = paste0(fmt2(Min), "–", fmt2(Max)))

# ---------- 10) TABLES ----------
t1_age <- demo %>%
  summarise(N = n(), Mage = mean(age, na.rm = TRUE), SDage = sd(age, na.rm = TRUE),
            Min = min(age, na.rm = TRUE), Max = max(age, na.rm = TRUE)) %>%
  transmute(`N participants` = N,
            `Age, M (SD), range` = paste0(fmt2(Mage), " (", fmt2(SDage), "), ", fmt0(Min), "–", fmt0(Max)))

t1_rpp <- per_person %>%
  summarise(Median = median(n_ratings), IQR = IQR(n_ratings), Min = min(n_ratings), Max = max(n_ratings)) %>%
  transmute(`Ratings per participant, median [IQR], range` =
              paste0(fmt0(Median), " [", fmt0(IQR), "], ", fmt0(Min), "–", fmt0(Max)))

table1_summary <- bind_cols(t1_age, t1_rpp)
t1_gender_report <- gender_counts_report %>%
  transmute(`Gender category` = gender_report, `n (%)` = paste0(n, " (", fmt2(pct), "%)"))

t2_overall <- trial_summary %>%
  transmute(`Valid trials (ratings)` = n_trials, `Unique words` = n_words,
            `Rating, M (SD)` = paste0(fmt2(rating_M), " (", fmt2(rating_SD), ")"),
            `Rating, median [IQR]` = paste0(fmt0(rating_median), " [", fmt0(rating_IQR), "]"),
            `Rating range` = paste0(fmt0(rating_min), "–", fmt0(rating_max)),
            `Zipf, M (SD)` = paste0(fmt2(zipf_desc$Zipf_M), " (", fmt2(zipf_desc$Zipf_SD), ")"),
            `Zipf range` = paste0(fmt2(zipf_desc$Zipf_Min), "–", fmt2(zipf_desc$Zipf_Max)))

t2_coverage <- bind_rows(
  per_person %>% summarise(Metric = "Ratings per participant", Median = median(n_ratings), IQR = IQR(n_ratings),
                           Min = min(n_ratings), Max = max(n_ratings)),
  per_word %>% summarise(Metric = "Ratings per word", Median = median(n_ratings), IQR = IQR(n_ratings),
                         Min = min(n_ratings), Max = max(n_ratings))) %>%
  transmute(Metric, `Median [IQR], range` = paste0(fmt0(Median), " [", fmt0(IQR), "], ", fmt0(Min), "–", fmt0(Max)))

table2_by_category <- by_category %>%
  transmute(Category = lexical_category, `Words (n)` = n_words, `Trials (n)` = n_trials,
            `Rating, M (SD)` = paste0(fmt2(rating_M), " (", fmt2(rating_SD), ")"),
            `Rating, median [IQR]` = paste0(fmt0(rating_median), " [", fmt0(rating_IQR), "]"),
            `Rating range` = paste0(fmt0(rating_min), "–", fmt0(rating_max)))

# ---------- 11) PRINT KEY OUTPUTS ----------
cat("\nZipf column used:", zipf_col, "\nLLM columns found:", length(llm_cols), "\n")
print(counts_all); print(counts_valid); print(no_code_people); print(head(code_shared_by_sessions, 20))
if (nrow(spelling_variants)) { cat("\nWords spelled more than one way:\n"); print(spelling_variants) }
print(demo_summary); print(gender_counts_report); print(gender_counts_detail)
print(trial_summary); print(per_person_summary); print(per_word_summary)
print(zipf_desc); print(zipf_missing_trials); print(zipf_missing_words)
print(table2_by_category)
print(low_engagement_95)
print(as.data.frame(table3_llm), row.names = FALSE)

# ---------- 12) SAVE OUTPUTS ----------
out <- "output/descriptives"; dir.create(out, recursive = TRUE, showWarnings = FALSE)
w <- function(d, f) write.csv(d, file.path(out, f), row.names = FALSE, fileEncoding = "UTF-8")
w(demo, "demo_one_row_per_person.csv")
w(gender_counts_report, "gender_counts_report.csv")
w(gender_counts_detail, "gender_counts_detail_QC.csv")
w(trial_summary, "trial_summary.csv")
w(per_person, "ratings_per_person.csv")
w(per_word, "ratings_per_word.csv")
w(by_category, "descriptives_by_category.csv")
w(word_level, "word_level_with_llm.csv")
w(zipf_desc, "zipf_desc.csv")
w(zipf_missing_words, "zipf_missing_words.csv")
w(rating_ratio_long, "participant_rating_percent_long.csv")
w(rating_ratio_wide, "participant_rating_percent_wide.csv")
w(modal_summary, "participant_modal_rating.csv")
w(low_engagement_95, "participants_flagged_same_rating_95pct.csv")
w(llm_desc, "llm_rating_descriptives.csv")
w(table1_summary, "TABLE1_participants_summary.csv")
w(t1_gender_report, "TABLE1_gender_counts.csv")
w(t2_overall, "TABLE2A_overall_ratings_and_zipf.csv")
w(t2_coverage, "TABLE2A_coverage.csv")
w(table2_by_category, "TABLE2B_by_lexical_category.csv")
w(table3_llm, "TABLE3_human_and_llm_rating_descriptives.csv")
cat("\nAll outputs saved in folder:", out, "\n")
