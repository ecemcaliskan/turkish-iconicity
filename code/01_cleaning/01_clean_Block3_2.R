## Input: data/raw/blocks_pseudonymised/Block3_2.xlsx  (made by 00_pseudonymise_blocks.R)
## Output: data/processed/01_cleaning/  (run from the repo's top folder)
## Test/pilot sessions have a participant_code starting with TEST.
## ==================================================
## Block 3-2 (p4, p5, p6) – BUG-FIXED CLEANING SCRIPT
## ==================================================

## --------------------------------------------------
## 0. Packages
## --------------------------------------------------
library(tidyverse)
library(readxl)
library(stringr)
library(writexl)
library(readr)   # parse_number

## --------------------------------------------------
## 1. Load raw Block3_2 data
## --------------------------------------------------
block <- read_xlsx("data/raw/blocks_pseudonymised/Block3_2.xlsx")

## --------------------------------------------------
## 2. Define the 150 words for Block3_2 (p4, p5, p6)
## --------------------------------------------------
words <- c(
  # Page 1 (1–50)  new_question3_p4
  "homojenlik","ısı","ıstakoz","ülkü","iris","kabile","kapitalizm","vaşak","karşılık","kazak",
  "kıskaç","kıyak","kilit","koşum","köşk","kuğu","madenci","mandıra","mantar","masumiyet",
  "merdiven","meşrubat","motor","muhtaç","nota","olanak","vazo","otobüs","önerge","parmak",
  "pencere","post","sarkaçlı","vücut","sefa","sel","sıhhat","sıpa","sirk","sözcük",
  "sucu","şaheser","şaka","şapka","şike","şive","tabu","takoz","tane","tanı",
  
  # Page 2 (51–100) new_question3_p5
  "tatlı","zebra","tavuk","tere","tıkaç","topaç","tur","yalı","tuzluk","tüfek",
  "yelek","uçuk","uyuz","deli","depo","bulgur","heykel","sağlıklı","abaküs","yakın",
  "açlık","adres","ağız","altı","mantıksız","armağan","aşık","başa","belki","beslenme",
  "bisküvi","cumhuriyet","büyükelçi","insanım","dağ","davul","denizci","devlet","dinlen","dizi",
  "eğil","gazete","giysi","görevin","hamilelik","hassas","hayran","siper","ilaç","iletişim",
  
  # Page 3 (101–150) new_question3_p6
  "isim","izin","keşif","dedikodu","hasır","alçak","konuşan","sahtekar","küresel","kütüphane",
  "maden","hatalı","mayın","mikrofon","mutsuz","mum","olmak","kıl","ölümcül","reklam",
  "tipik","rutin","palyaço","sığır","silah","sohbet","sözlü","şair","takas","sulamak",
  "tilki","tiyatro","tütün","çapraz","gençlik","yakıt","yaklaş","yolcu","çöl","yüzyıl",
  "zararsız","zevk","güvence","imparator","ruhsal","sosyal","filo","un","şehir","çiftlik"
)
stopifnot(length(words) == 150)

## --------------------------------------------------
## 3. Wide → Long (rating cols: new_question3_p4_*, p5_*, p6_*)
## --------------------------------------------------
rating_cols <- grep("^new_question3_p[456]_\\d+$", names(block), value = TRUE)
stopifnot(length(rating_cols) > 0)

long_raw <- block %>%
  pivot_longer(
    cols      = all_of(rating_cols),
    names_to  = "item_name",
    values_to = "rating_raw"
  ) %>%
  mutate(
    page  = str_match(item_name, "p([456])")[, 2] %>% as.integer(),
    index = str_extract(item_name, "\\d+$") %>% as.integer(),
    page_norm = case_when(
      page == 4 ~ 1L,
      page == 5 ~ 2L,
      page == 6 ~ 3L,
      TRUE ~ NA_integer_
    ),
    global_index = (page_norm - 1L) * 50L + index,
    word  = words[global_index]
  ) %>%
  filter(!is.na(word))

## --------------------------------------------------
## 4. CRITICAL FIX: Clean rating FIRST (blank/NA => no answer) + numeric
## --------------------------------------------------
long <- long_raw %>%
  mutate(
    rating_chr = str_trim(as.character(rating_raw)),
    rating_chr = na_if(rating_chr, ""),
    rating_chr = na_if(rating_chr, "NA"),
    rating     = parse_number(rating_chr)   # numeric rating, NA = no answer
  ) %>%
  select(-rating_raw, -rating_chr)

## --------------------------------------------------
## 5. Per-session stats BEFORE dedup (MUST use numeric rating)
##    - n_rated counts ONLY non-missing numeric ratings
##    - prop_same = max frequency / n_rated (ONLY rated items)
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
        as.numeric(max(tab) / n_rated)
      }
    ),
    TIME_end = first(TIME_end),
    .groups = "drop"
  )

## --------------------------------------------------
## 6. Resolve duplicate participant_code
##    Rule:
##      keep session with more n_rated
##      if tie -> later TIME_end
##    Missing participant_code: no dedup (keep)
## --------------------------------------------------
dup_resolution <- participant_stats_full %>%
  mutate(
    participant_code_norm = tolower(str_trim(as.character(participant_code))),
    participant_code_norm = na_if(participant_code_norm, "")
  ) %>%
  filter(!is.na(participant_code_norm)) %>%
  mutate(
    TIME_end_posix = suppressWarnings(as.POSIXct(as.character(TIME_end), tz = "Europe/Berlin")),
    TIME_end_chr   = as.character(TIME_end)
  ) %>%
  group_by(participant_code_norm) %>%
  arrange(desc(n_rated), desc(TIME_end_posix), desc(TIME_end_chr)) %>%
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
    participant,
    participant_code,
    participant_code_norm,
    age, gender,
    n_rated, prop_same,
    TIME_end,
    rank_within_code,
    kept
  )

## Apply deduplication to long data
long_dedup <- long %>%
  mutate(
    participant_code_norm = tolower(str_trim(as.character(participant_code))),
    participant_code_norm = na_if(participant_code_norm, "")
  ) %>%
  filter(
    is.na(participant_code_norm) | participant %in% participants_to_keep_dup
  ) %>%
  select(-participant_code_norm)

## --------------------------------------------------
## 7. Participant-level stats AFTER dedup (rules computed here)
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
        as.numeric(max(tab) / n_rated)
      }
    ),
    .groups = "drop"
  )

## --------------------------------------------------
## 8. Apply exclusion rules (your intended definition)
##    - <20 rated items
##    - age <18 (only if age is present)
##    - bad participant_code contains a TEST pseudocode (set in step 00)
##    - straightlining >= .95 of RATED responses
##    Missing participant_code is allowed (NOT excluded).
## --------------------------------------------------
participant_exclusions_rules <- participant_stats %>%
  mutate(
    participant_code_norm = tolower(str_trim(as.character(participant_code))),
    participant_code_norm = na_if(participant_code_norm, ""),
    age_num = suppressWarnings(as.numeric(age)),
    
    excl_under20  = n_rated < 20,
    excl_under18  = !is.na(age_num) & age_num < 18,
    excl_badcode  = !is.na(participant_code_norm) &
      str_detect(participant_code_norm, "^test"),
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
    duplicate_code = FALSE,
    rank_within_code = NA_integer_
  ) %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same,
    exclude_reason, duplicate_code, rank_within_code
  )

duplicate_excluded <- duplicate_sessions_dropped %>%
  transmute(
    participant, participant_code, age, gender,
    n_rated, prop_same,
    exclude_reason, duplicate_code, rank_within_code
  )

excluded_participants_all <- bind_rows(excluded_by_rules, duplicate_excluded)
participants_to_drop_rules <- excluded_by_rules$participant

## --------------------------------------------------
## 9. Apply participant exclusion (rules)
## --------------------------------------------------
long_after_participant_excl <- long_dedup %>%
  filter(!participant %in% participants_to_drop_rules)

## --------------------------------------------------
## 10. Item-level exclusion: words rated < 30 times
##     (based on numeric ratings AFTER participant exclusion)
## --------------------------------------------------
word_counts <- long_after_participant_excl %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop")

word_exclusions <- word_counts %>%
  filter(n_ratings < 30)

words_to_drop <- word_exclusions$word

## --------------------------------------------------
## 11. Final clean dataset for lme4
## --------------------------------------------------
block_clean <- long_after_participant_excl %>%
  filter(!word %in% words_to_drop) %>%
  select(participant, age, gender, gender_other, participant_code, word, rating)

## --------------------------------------------------
## 12. Word summary (must reflect FINAL dataset)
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
## 13. HARD sanity checks (stop if any bug remains)
## --------------------------------------------------
# A) no participant with <20 rated items remains
check_under20 <- block_clean %>%
  group_by(participant) %>%
  summarise(n_rated = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_rated < 20)
stopifnot(nrow(check_under20) == 0)

# B) no straightliner remains (>=.95 on rated items only)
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

# C) no kept word has <30 ratings
check_words <- block_clean %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_ratings < 30)
stopifnot(nrow(check_words) == 0)

## --------------------------------------------------
## 14. Write outputs
## --------------------------------------------------
dir.create("data/processed/01_cleaning", recursive = TRUE, showWarnings = FALSE)
write_xlsx(block_clean,               "data/processed/01_cleaning/Block3_2_clean.xlsx")
write_xlsx(excluded_participants_all, "data/processed/01_cleaning/Block3_2_excluded_participants_all.xlsx")
write_xlsx(word_exclusions,           "data/processed/01_cleaning/Block3_2_excluded_words.xlsx")
write_xlsx(word_summary,              "data/processed/01_cleaning/Block3_2_word_summary.xlsx")
write_xlsx(duplicate_resolution_table,"data/processed/01_cleaning/Block3_2_duplicate_resolution_table.xlsx")

## Example LMM:
## library(lme4)
## m <- lmer(rating ~ 1 + (1 | participant) + (1 | word), data = block_clean)
## summary(m)
