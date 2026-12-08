## Input: data/raw/blocks_pseudonymised/Block3.xlsx  (made by 00_pseudonymise_blocks.R)
## Output: data/processed/01_cleaning/  (run from the repo's top folder)
## Test/pilot sessions have a participant_code starting with TEST.
## ==================================================
## Block 3 – FINAL CLEANING SCRIPT (BUG-FIXED)
## ==================================================

## --------------------------------------------------
## 0. Packages
## --------------------------------------------------
library(tidyverse)
library(readxl)
library(stringr)
library(readr)     # parse_number
library(writexl)

## --------------------------------------------------
## 1. Load raw Block 3 data
## --------------------------------------------------
block <- read_xlsx("data/raw/blocks_pseudonymised/Block3.xlsx")

## --------------------------------------------------
## 2. Define the 150 words for Block3 (from survey.txt)
## --------------------------------------------------
words <- c(
  # Page 1 (1–50)
  "cik","çığlık","çiçek","kelime","kırık","patlak","patlama","pır","tıklım","yavaş",
  "zıpkın","aç","annemin","arada","bağırma","balon","bangır","biri","biricik","bir",
  "boncuk","boyunca","buçuk","cam","cıvıl","cici","cüce","çağlar","çağlayan","çarpışmaya",
  "çatışma","çınlıyor","çın","çırpıda","çırpınan","çirkin","dua","dede","dışı","geçen",
  "eyvah","geçmiş","geriye","gezmek","gıcır","göl","güçlü","gümbürtü","güzelsin","hal",
  
  # Page 2 (51–100)
  "hart","hav","ilginç","ince","kabarcık","kapalı","karşıya","kılıç","kıvrılıp","komik",
  "korku","kurt","renk","makas","muhteşem","nefes","ön","parça","parıltısı","parlak",
  "patladı","patlatmak","pembe","pırıl","pırıltı","pis","pofuduk","sahte","ses","sessizlik",
  "sıcak","sıfır","sık","şişman","tehlikeli","temiz","tıkılıp","tıkır","tıkmak","tırnak",
  "tomurcuk","topu","toz","allah","tükürük","uçak","tuzak","uçurumdan","uçuşu","vahim",
  
  # Page 3 (101–150)
  "vahşet","vahşice","vız","yanak","yukarı","yumuşak","yüce","zıkkım","zıpla","zil",
  "zirve","müthiş","adaptasyon","usul","ajan","amaç","anahtar","uzam","ayı","ayna",
  "bacak","baharat","bariyer","basımcılık","blok","boşaltım","burç","burun","çeşme","çilek",
  "dadı","dalgınlık","darı","dem","dikkatsizlik","dolaşım","dondurucu","dram","eğitmenlik","enkaz",
  "evrak","fener","fiş","gaddarlık","gen","gevşeklik","görkem","gözlük","hain","hendek"
)
stopifnot(length(words) == 150)

## --------------------------------------------------
## 3. Wide → Long  (rating cols: new_question3_p1_*, p2_*, p3_*)
## --------------------------------------------------
rating_cols <- grep("^new_question3_p[123]_\\d+$", names(block), value = TRUE)
stopifnot(length(rating_cols) > 0)

long_raw <- block %>%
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
## 4. CRITICAL FIX: convert ratings FIRST
##    blank/"NA"/junk => NO ANSWER (NA)
## --------------------------------------------------
long <- long_raw %>%
  mutate(
    rating = as.character(rating_raw),
    rating = str_trim(rating),
    rating = na_if(rating, ""),
    rating = na_if(rating, "NA"),
    rating = parse_number(rating)
  ) %>%
  select(-rating_raw)

## --------------------------------------------------
## 5. Safety: if any participant-word appears twice, keep FIRST
## --------------------------------------------------
long <- long %>%
  arrange(participant, global_index) %>%
  group_by(participant, word) %>%
  slice(1) %>%
  ungroup()

## --------------------------------------------------
## 6. Per-session stats BEFORE dedup (numeric ratings only)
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
## 7. Resolve duplicate participant_code
##    Keep: more rated; tie -> later TIME_end
##    Missing participant_code: keep (no dedup)
## --------------------------------------------------
dup_resolution <- participant_stats_full %>%
  filter(!is.na(participant_code)) %>%
  mutate(
    code = tolower(str_trim(as.character(participant_code))),
    TIME_end_chr = as.character(TIME_end)
  ) %>%
  group_by(code) %>%
  arrange(desc(n_rated), desc(TIME_end_chr)) %>%
  mutate(rank_within_code = row_number(),
         kept = (rank_within_code == 1)) %>%
  ungroup()

participants_to_keep_dup <- dup_resolution %>%
  filter(kept) %>%
  pull(participant)

duplicate_resolution_table <- dup_resolution %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end, rank_within_code, kept
  )

duplicate_excluded <- dup_resolution %>%
  filter(!kept) %>%
  mutate(exclude_reason = "duplicate_code", duplicate_code = TRUE) %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end, exclude_reason, duplicate_code, rank_within_code
  )

long_dedup <- long %>%
  filter(is.na(participant_code) | participant %in% participants_to_keep_dup)

## --------------------------------------------------
## 8. Participant stats AFTER dedup (for rule exclusions)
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
## 9. Apply exclusion rules (your intended definition)
##  - <20 rated numeric items
##  - age <18 (only if age exists; missing age stays)
##  - bad participant_code contains a TEST pseudocode (set in step 00)
##  - straightlining: >= .95 of the RATED numeric items
##  Missing participant_code is allowed (do not exclude)
## --------------------------------------------------
rules_excl <- participant_stats %>%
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

excluded_by_rules <- rules_excl %>%
  filter(any_excl) %>%
  mutate(duplicate_code = FALSE, rank_within_code = NA_integer_) %>%
  select(
    participant, participant_code, age, gender,
    n_rated, prop_same, TIME_end,
    exclude_reason, duplicate_code, rank_within_code
  )

participants_to_drop_rules <- excluded_by_rules$participant

excluded_participants_all <- bind_rows(excluded_by_rules, duplicate_excluded)

## --------------------------------------------------
## 10. Remove excluded participants (rules)
## --------------------------------------------------
long_after_excl <- long_dedup %>%
  filter(!participant %in% participants_to_drop_rules)

## --------------------------------------------------
## 11. Word exclusion: drop words with <30 numeric ratings
## --------------------------------------------------
word_counts <- long_after_excl %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop")

word_exclusions <- word_counts %>% filter(n_ratings < 30)
words_to_drop <- word_exclusions$word

## --------------------------------------------------
## 12. Final clean dataset for LME
## --------------------------------------------------
block3_clean <- long_after_excl %>%
  filter(!word %in% words_to_drop) %>%
  select(
    participant, age, gender, gender_other,
    participant_code, word, rating
  )

## --------------------------------------------------
## 13. Word summary (kept words)
## --------------------------------------------------
word_summary <- block3_clean %>%
  group_by(word) %>%
  summarise(
    n_ratings   = sum(!is.na(rating)),
    mean_rating = mean(rating, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(word)

## --------------------------------------------------
## 14. Sanity checks (stop if any bug remains)
## --------------------------------------------------
# A) nobody with <20 rated items should remain
check_under20 <- block3_clean %>%
  group_by(participant) %>%
  summarise(n_rated = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_rated < 20)
stopifnot(nrow(check_under20) == 0)

# B) no straightliner remains (>=.95 on rated items only)
check_straight <- block3_clean %>%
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
check_words <- block3_clean %>%
  group_by(word) %>%
  summarise(n_ratings = sum(!is.na(rating)), .groups = "drop") %>%
  filter(n_ratings < 30)
stopifnot(nrow(check_words) == 0)

## --------------------------------------------------
## 15. Write outputs
## --------------------------------------------------
dir.create("data/processed/01_cleaning", recursive = TRUE, showWarnings = FALSE)
write_xlsx(block3_clean,              "data/processed/01_cleaning/Block3_clean.xlsx")
write_xlsx(excluded_participants_all, "data/processed/01_cleaning/Block3_excluded_participants_all.xlsx")
write_xlsx(word_exclusions,           "data/processed/01_cleaning/Block3_excluded_words.xlsx")
write_xlsx(word_summary,              "data/processed/01_cleaning/Block3_word_summary.xlsx")
write_xlsx(duplicate_resolution_table,"data/processed/01_cleaning/Block3_duplicate_resolution_table.xlsx")

## Example model:
## library(lme4)
## m <- lmer(rating ~ 1 + (1 | participant) + (1 | word), data = block3_clean)
## summary(m)
