## Input: data/raw/blocks_pseudonymised/block1_2.xlsx  (made by 00_pseudonymise_blocks.R)
## Output: data/processed/01_cleaning/  (run from the repo's top folder)
## Test/pilot sessions have a participant_code starting with TEST.
## --------------------------------------------------
## 0. Packages
## --------------------------------------------------
library(tidyverse)
library(readxl)
library(stringr)
library(readr)     # parse_number
library(writexl)

## --------------------------------------------------
## 1. Load raw Block1_2 data
## --------------------------------------------------
block <- read_xlsx("data/raw/blocks_pseudonymised/block1_2.xlsx")

## --------------------------------------------------
## 2. Define the 150 words for Block1_2 (from survey.txt)
## --------------------------------------------------
words <- c(
  # Page 1 (1–50)
  "amblem","blöf","taburcu","tüyo","site","piliç","düt","fırlattı","boş","düzgün",
  "savmacılık","kâbus","istiklal","yepyeni","oluk","koptu","kasıtlı","masa","tartım","vida",
  "ağaç","fısıltı","tavan","defol","domuz","takviye","yuvarlak","yastık","tuğ","judo",
  "pürüzsüz","hıçkırık","bayılıyorum","zam","çorap","sabır","erkek","düpedüz","rahibe","üstat",
  "taç","zıpzıp","eylem","kelebek","bariz","yazık","çırpı","içme","tekme","broş",
  # Page 2 (51–100)
  "aşağı","mal","zevkli","temas","ateş","ak","halat","gasp","kale","zoka",
  "ak","tanıştık","esir","incelemek","tıkırtı","sır","atak","şebeke","cadı","paye",
  "lastik","kuzen","vıcık","sıkıntılı","giyecek","teki","kabuğu","dansçı","üzgün","saat",
  "ıslak","inkar","tanecik","eşek","ileri","şanslı","seçim","tekbir","dostluk","muştu",
  "akrep","filolog","ödül","kalamata","hücre","hoşçakal","badminton","iğrenç","dâhi","mızrak",
  # Page 3 (101–150)
  "lokum","vasi","bomba","mâni","solo","minik","kulak","tez","topluluk","uzun",
  "kurtçuk","model","turşu","buz","karınca","cıva","sergi","açık","birazcık","kımılda",
  "şövalye","sürpriz","sarımsak","şak","para","aft","şut","göç","dörtgen","konsorsiyum",
  "tekne","geyik","fıçı","acı","kreş","beka","feda","namuslu","sert","kıvırcık",
  "saklanma","berrak","düz","koku","indirmek","yuva","çağır","net","aziz","kısa"
)
stopifnot(length(words) == 150)

## --------------------------------------------------
## 3. Wide → Long, map each rating to word
## --------------------------------------------------
rating_cols <- grep("^new_question2_p[123]_\\d+$", names(block), value = TRUE)
stopifnot(length(rating_cols) > 0)

long <- block %>%
  pivot_longer(
    cols      = all_of(rating_cols),
    names_to  = "item_name",
    values_to = "rating_raw"
  ) %>%
  mutate(
    page  = str_match(item_name, "p([123])")[, 2] %>% as.integer(),
    index = str_extract(item_name, "\\d+$") %>% as.integer(),
    global_index = (page - 1L) * 50L + index,
    word  = words[global_index]
  ) %>%
  filter(!is.na(word))

## --------------------------------------------------
## 4. Convert ratings FIRST (critical bug fix)
##    Every blank/"NA"/junk => NO ANSWER (NA)
## --------------------------------------------------
long <- long %>%
  mutate(
    rating = as.character(rating_raw),
    rating = str_trim(rating),
    rating = na_if(rating, ""),
    rating = na_if(rating, "NA"),
    rating = parse_number(rating)  # robust numeric conversion
  ) %>%
  select(-rating_raw)

## --------------------------------------------------
## 5. Remove all 'dostluk' ratings (word removed entirely)
## --------------------------------------------------
long <- long %>% filter(word != "dostluk")

## --------------------------------------------------
## 6. Handle duplicate word ratings within a participant:
##    If the same participant has the same word more than once (e.g., "ak"),
##    keep ONLY the FIRST occurrence (earliest in the task).
## --------------------------------------------------
long <- long %>%
  arrange(participant, global_index) %>%
  group_by(participant, word) %>%
  slice(1) %>%
  ungroup()

## --------------------------------------------------
## 7. Per-session stats BEFORE duplicate-code removal (on CLEAN ratings)
## --------------------------------------------------
stats_full <- long %>%
  group_by(participant, age, gender, gender_other, participant_code) %>%
  summarise(
    n_rated = sum(!is.na(rating)),
    prop_same = if_else(
      n_rated == 0,
      NA_real_,
      {
        tab <- table(rating[!is.na(rating)])
        max(tab) / n_rated
      }
    ),
    TIME_end = first(TIME_end),
    .groups = "drop"
  )

## --------------------------------------------------
## 8. Duplicate participant_code resolution
##    - missing participant_code is fine (no dedup)
##    - for non-NA codes: keep higher n_rated; tie -> latest TIME_end
## --------------------------------------------------
dup <- stats_full %>%
  filter(!is.na(participant_code)) %>%
  mutate(
    code = tolower(str_trim(as.character(participant_code))),
    TIME_end_chr = as.character(TIME_end)
  ) %>%
  group_by(code) %>%
  arrange(desc(n_rated), desc(TIME_end_chr)) %>%
  mutate(rank = row_number(), kept = rank == 1) %>%
  ungroup()

participants_keep_dup <- dup %>%
  filter(kept) %>%
  pull(participant)

duplicate_resolution_table <- dup %>%
  select(participant, participant_code, n_rated, prop_same, TIME_end, rank, kept)

duplicate_excluded <- dup %>%
  filter(!kept) %>%
  mutate(exclude_reason = "duplicate_code", duplicate_code = TRUE) %>%
  select(
    participant, participant_code, age, gender, n_rated, prop_same,
    exclude_reason, duplicate_code, rank, TIME_end
  )

long_dedup <- long %>%
  filter(is.na(participant_code) | participant %in% participants_keep_dup)

## --------------------------------------------------
## 9. Participant stats AFTER dedup (still on CLEAN ratings)
## --------------------------------------------------
stats <- long_dedup %>%
  group_by(participant, age, gender, gender_other, participant_code) %>%
  summarise(
    n_rated = sum(!is.na(rating)),
    prop_same = if_else(
      n_rated == 0,
      NA_real_,
      {
        tab <- table(rating[!is.na(rating)])
        max(tab) / n_rated
      }
    ),
    TIME_end = first(TIME_end),
    .groups = "drop"
  )

## --------------------------------------------------
## 10. Apply EXCLUSION RULES (intended definitions)
##  - under 20 rated (numeric, non-NA)
##  - age < 18 (only if age exists)
##  - bad codes: a TEST pseudocode (set in step 00)
##  - straightlining: >= .95 of RATED items only
##  (Missing participant_code allowed.)
## --------------------------------------------------
rules_excl <- stats %>%
  mutate(
    excl_under20  = n_rated < 20,
    excl_under18  = !is.na(age) & age < 18,
    excl_badcode  = !is.na(participant_code) &
      str_detect(
        tolower(as.character(participant_code)),
        "^test"
      ),
    excl_straight = !is.na(prop_same) & prop_same >= 0.95
  ) %>%
  mutate(any_excl = excl_under20 | excl_under18 | excl_badcode | excl_straight) %>%
  rowwise() %>%
  mutate(
    exclude_reason = paste(
      c(
        if (excl_under20)  "under_20_ratings",
        if (excl_under18)  "under_18",
        if (excl_badcode)  "bad_participant_code",
        if (excl_straight) "straightlining"
      ),
      collapse = ", "
    )
  ) %>%
  ungroup()

rules_excl_table <- rules_excl %>%
  filter(any_excl) %>%
  mutate(duplicate_code = FALSE, rank = NA_integer_) %>%
  select(
    participant, participant_code, age, gender, n_rated, prop_same,
    exclude_reason, duplicate_code, rank, TIME_end
  )

participants_drop_rules <- rules_excl %>%
  filter(any_excl) %>%
  pull(participant)

excluded_participants_all <- bind_rows(rules_excl_table, duplicate_excluded)

## --------------------------------------------------
## 11. Remove participants by rules
## --------------------------------------------------
long_after_excl <- long_dedup %>%
  filter(!participant %in% participants_drop_rules)

## --------------------------------------------------
## 12. Item-level exclusion: words rated < 30 times (numeric-only)
## --------------------------------------------------
word_counts <- long_after_excl %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop")

word_excluded <- word_counts %>%
  filter(n_ratings < 30)

words_drop <- word_excluded$word

## --------------------------------------------------
## 13. Final clean dataset for LME
## --------------------------------------------------
block_clean <- long_after_excl %>%
  filter(!word %in% words_drop) %>%
  select(participant, age, gender, gender_other, participant_code, word, rating)

## --------------------------------------------------
## 14. Word summary (must match counts)
## --------------------------------------------------
word_summary <- block_clean %>%
  group_by(word) %>%
  summarise(
    n_ratings   = sum(!is.na(rating)),
    mean_rating = mean(rating, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(word)

## --------------------------------------------------
## 15. Sanity checks (stop if anything invalid slips in)
## --------------------------------------------------
check_under20 <- block_clean %>%
  group_by(participant) %>%
  summarise(n_rated = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_rated < 20)
stopifnot(nrow(check_under20) == 0)

check_straight <- block_clean %>%
  filter(!is.na(rating)) %>%
  group_by(participant) %>%
  summarise(
    n_rated = n(),
    prop_same = max(table(rating)) / n_rated,
    .groups = "drop"
  ) %>%
  filter(prop_same >= 0.95)
stopifnot(nrow(check_straight) == 0)

check_words <- block_clean %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_ratings < 30)
stopifnot(nrow(check_words) == 0)

stopifnot(!("dostluk" %in% block_clean$word))

## --------------------------------------------------
## 16. Write outputs
## --------------------------------------------------
dir.create("data/processed/01_cleaning", recursive = TRUE, showWarnings = FALSE)
write_xlsx(block_clean,               "data/processed/01_cleaning/block1_2_clean.xlsx")
write_xlsx(excluded_participants_all, "data/processed/01_cleaning/block1_2_excluded_participants_all.xlsx")
write_xlsx(word_excluded,             "data/processed/01_cleaning/block1_2_excluded_words.xlsx")
write_xlsx(word_summary,              "data/processed/01_cleaning/block1_2_word_summary.xlsx")
write_xlsx(duplicate_resolution_table,"data/processed/01_cleaning/block1_2_duplicate_resolution_table.xlsx")
