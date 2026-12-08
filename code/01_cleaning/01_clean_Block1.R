## Input: data/raw/blocks_pseudonymised/block1.xlsx  (made by 00_pseudonymise_blocks.R)
## Output: data/processed/01_cleaning/  (run from the repo's top folder)
## Test/pilot sessions have a participant_code starting with TEST.
## ==================================================
## Block 1 – FINAL CLEANING SCRIPT (BUG-FIXED)
## ==================================================

## --------------------------------------------------
## 0. Packages
## --------------------------------------------------
library(tidyverse)
library(readxl)
library(stringr)
library(writexl)
library(readr)    # parse_number

## --------------------------------------------------
## 1. Load raw Block 1 data (all sessions)
## --------------------------------------------------
block1 <- read_xlsx("data/raw/blocks_pseudonymised/block1.xlsx")

## --------------------------------------------------
## 2. Define the 150 words in the correct order
## --------------------------------------------------
words <- c(
  "beğendin","koruyucu","sos","bezelye","sevk","baba","kıtır","eko","resmî",
  "kalın","aptalca","yarı","nöbet","güm","bölme","klan","zihin","suç","enayi",
  "kül","zımbırtı","çorba","merhametli","medya","berbat","deney","diken",
  "şikayet","umursamaz","esna","çoban","sünger","kesik","köprüye","kütle",
  "sema","haşır","suni","akışkan","ağa","deve","kask","öksürük","boru","olumlu",
  "biçilmiş","gök","çıkış","kumru","bor",
  "çizgi","santral","öpücük","pisi","umut","şimşek","diploma","tahsisat",
  "bakla","şaman","kaktüs","bar","soğuk","kafesi","göbek","şişko","yıldız",
  "kurmak","kafa","uzak","kilo","muamele","ilk","hin","koca","kel","küçük",
  "yaramaz","taş","kes","hayal","modül","altın","ısrar","zencefil","derin",
  "bant","hemen","argo","gündüz","kare","üst","bulut","amir","havza","dikkatli",
  "bayrak","kalabalık","alay","devrim",
  "karpuz","vur","telaffuz","koştum","kalp","vızır","örgü","kasa","ayak",
  "cila","zeki","pek","çatlamış","saygın","kahkaha","kova","kıtlık","muck",
  "göz","sol","paramparça","istifa","zurnacı","yendi","buhar","baloncuk",
  "duymak","yakarım","onay","sinsice","homurdanıyor","azamet","ada","cazip",
  "ebat","yönetmelik","müzik","başarılı","çıngırak","kıvrık","ideal","guru",
  "şeytan","iki","şipşak","ışık","içten","inanılmazlı","repo","cilt"
)
stopifnot(length(words) == 150)

## --------------------------------------------------
## 3. Wide → Long and map each rating to its word
## --------------------------------------------------
rating_cols <- grep("^new_question2_p[123]_\\d+$", names(block1), value = TRUE)
stopifnot(length(rating_cols) > 0)

long_raw <- block1 %>%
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
## 4. Clean ratings EARLY:
##    Treat blanks/"NA"/non-numeric as NO ANSWER (NA),
##    and parse numeric.
## --------------------------------------------------
long <- long_raw %>%
  mutate(
    rating = as.character(rating_raw),
    rating = str_trim(rating),
    rating = na_if(rating, ""),
    rating = na_if(rating, "NA"),
    rating = parse_number(rating)   # anything non-numeric -> NA
  ) %>%
  select(-rating_raw)

## --------------------------------------------------
## 5. Manual item exclusion for this block:
##    Remove "inanılmazlı" entirely (all its rows)
## --------------------------------------------------
long <- long %>%
  filter(word != "inanılmazlı")

## --------------------------------------------------
## 6. Participant-session stats on CLEAN ratings
##    (used for dedup AND exclusions)
## --------------------------------------------------
participant_stats_full <- long %>%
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
## 7. Resolve duplicate participant_code (CLEAN logic)
##    Rule:
##      - if same code used >1 time:
##          keep session with MORE n_rated
##          if tie: keep session with LATEST TIME_end
##      - NA participant_code: no dedup (keep all)
## --------------------------------------------------
dup_resolution <- participant_stats_full %>%
  filter(!is.na(participant_code)) %>%
  mutate(
    participant_code_chr = as.character(participant_code),
    TIME_end_chr = as.character(TIME_end)
  ) %>%
  group_by(participant_code_chr) %>%
  arrange(desc(n_rated), desc(TIME_end_chr)) %>%
  mutate(
    rank_within_code = row_number(),
    kept = (rank_within_code == 1)
  ) %>%
  ungroup()

participants_to_keep_dup <- dup_resolution %>%
  filter(kept) %>%
  pull(participant)

duplicate_sessions_dropped <- dup_resolution %>%
  filter(!kept) %>%
  mutate(
    exclude_reason = "duplicate_code",
    duplicate_code = TRUE
  )

duplicate_resolution_table <- dup_resolution %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end, rank_within_code, kept
  )

## Apply dedup to long:
long_dedup <- long %>%
  filter(is.na(participant_code) | participant %in% participants_to_keep_dup)

## --------------------------------------------------
## 8. Recompute participant stats AFTER dedup (still CLEAN)
## --------------------------------------------------
participant_stats <- long_dedup %>%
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
## 9. Apply exclusion rules (INTENDED definition)
##    - under 20 RATED items (numeric, non-NA)
##    - age < 18 (only if age is not NA)
##    - bad participant_code contains a TEST pseudocode (set in step 00)
##    - straightlining: prop_same >= .95 of RATED items only
##    NOTE: missing participant_code is allowed; do NOT exclude for that.
## --------------------------------------------------
participant_exclusions_rules <- participant_stats %>%
  mutate(
    excl_under20  = n_rated < 20,
    excl_under18  = !is.na(age) & age < 18,
    excl_badcode  = !is.na(participant_code) &
      str_detect(tolower(as.character(participant_code)),
                 "^test"),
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

excluded_by_rules <- participant_exclusions_rules %>%
  filter(any_excl) %>%
  mutate(
    duplicate_code   = FALSE,
    rank_within_code = NA_integer_
  ) %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end,
    exclude_reason, duplicate_code, rank_within_code
  )

duplicate_excluded <- duplicate_sessions_dropped %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end,
    exclude_reason, duplicate_code, rank_within_code
  )

excluded_participants_all <- bind_rows(excluded_by_rules, duplicate_excluded)

participants_to_drop_rules <- excluded_by_rules$participant

## Apply participant exclusion:
long_after_participant_excl <- long_dedup %>%
  filter(!participant %in% participants_to_drop_rules)

## --------------------------------------------------
## 10. Item-level exclusion: remove words with < 30 RATED responses
##     (numeric ratings only, after participant exclusion)
## --------------------------------------------------
word_counts <- long_after_participant_excl %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop")

word_exclusions <- word_counts %>%
  filter(n_ratings < 30)

words_to_drop <- word_exclusions$word

## --------------------------------------------------
## 11. Final clean data for lme4
## --------------------------------------------------
block1_clean <- long_after_participant_excl %>%
  filter(!word %in% words_to_drop) %>%
  select(
    participant, age, gender, gender_other,
    participant_code, word, rating
  )

## --------------------------------------------------
## 12. Word summary (kept words)
## --------------------------------------------------
word_summary <- block1_clean %>%
  group_by(word) %>%
  summarise(
    n_ratings   = sum(!is.na(rating)),
    mean_rating = mean(rating, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(word)

## --------------------------------------------------
## 13. SANITY CHECKS (stop if anything invalid remains)
## --------------------------------------------------

## A) No participant with <20 rated items remains
check_under20 <- block1_clean %>%
  group_by(participant) %>%
  summarise(n_rated = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_rated < 20)

stopifnot(nrow(check_under20) == 0)

## B) No straightliner (>=.95) remains (based on rated items only)
check_straight <- block1_clean %>%
  filter(!is.na(rating)) %>%
  group_by(participant) %>%
  summarise(
    n_rated = n(),
    prop_same = max(table(rating)) / n_rated,
    .groups = "drop"
  ) %>%
  filter(prop_same >= 0.95)

stopifnot(nrow(check_straight) == 0)

## C) No kept word has <30 ratings
check_words <- block1_clean %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_ratings < 30)

stopifnot(nrow(check_words) == 0)

## --------------------------------------------------
## 14. Write outputs
## --------------------------------------------------
dir.create("data/processed/01_cleaning", recursive = TRUE, showWarnings = FALSE)
write_xlsx(block1_clean,               "data/processed/01_cleaning/block1_clean.xlsx")
write_xlsx(excluded_participants_all,  "data/processed/01_cleaning/block1_excluded_participants_all.xlsx")
write_xlsx(word_exclusions,            "data/processed/01_cleaning/block1_excluded_words.xlsx")
write_xlsx(word_summary,               "data/processed/01_cleaning/block1_word_summary.xlsx")
write_xlsx(duplicate_resolution_table, "data/processed/01_cleaning/block1_duplicate_resolution_table.xlsx")

## Example model:
## library(lme4)
## m <- lmer(rating ~ 1 + (1 | participant) + (1 | word), data = block1_clean)
## summary(m)
