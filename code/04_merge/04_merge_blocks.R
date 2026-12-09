# =============================================================================
# 04_merge_blocks.R
# Merge the six block files into ONE trial-level dataset and add the LLM ratings.
#
# Run from the repo's top folder, after:
#   01  code/01_cleaning/                -> data/processed/01_cleaning/
#   02  code/02_frequency/ (02a, 02b, 02c) -> data/processed/02_frequency/ (Fixed_ = patched in 02c)
#   03  code/03_llm_ratings/parse_llm_outputs.R -> data/processed/llm_ratings.xlsx
#
# What it does
#   1) stacks the six blocks (the Fixed_ version where one exists)
#   2) frequency: keeps the values from steps 02/04 unchanged; if a block still has
#      duplicate .x/.y copies, keeps one (Zipf must lie in 0-10, as in step 03)
#   3) word class: applies the TDK-based corrections listed below (only if needed)
#   4) removes the old LLM columns and stale helper columns (n_ratings)
#   5) adds the LLM ratings (all models) by word, from the ratings file
#   6) checks the result and, if a reference file is given, compares with it
#
# Output: data/processed/trial_level_full.xlsx  (sheets: trials, checks, problems)
# =============================================================================

for (p in c("readxl", "dplyr", "stringr", "stringi", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringr); library(stringi); library(writexl)

# ---- settings -----------------------------------------------------------------
block_files <- c(                    # Fixed_ = frequency patched by hand in step 02c
  "data/processed/02_frequency/Fixed_block1_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Fixed_block1_2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Fixed_Block2_2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block3_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Fixed_Block3_2_clean_with_freq_and_ALL_llm.xlsx"
)
path_llm  <- "data/processed/llm_ratings.xlsx"     # made by parse_llm_outputs.R from the raw outputs
sheet_llm <- "all_ratings_analyse_ready"
out_file  <- "data/processed/trial_level_full.xlsx"

# Optional: the file used for the analyses so far. If it exists, the result is
# compared with it word by word (ratings, Zipf, word class). Set to NA to skip.
reference_file <- "data/input/all merged gpt gemma fixed.xlsx"   # old merged file, kept local (.gitignore)

# Word-class corrections (TDK Güncel Türkçe Sözlük; see Method, Stimuli)
#   hoşt, pisi, zıpzıp : listed as nouns (isim) in TDK
#   defol, hoşçakal    : no part-of-speech label in TDK; fixed exclamations -> interjection
word_class_fixes <- c(
  "hoşt"     = "noun",
  "pisi"     = "noun",
  "zıpzıp"   = "noun",
  "defol"    = "Onomatopoeia / interjection",
  "hoşçakal" = "Onomatopoeia / interjection"
)

key_fixes <- c("??laç" = "ilaç")       # encoding error seen in the word lists

# ---- helpers ------------------------------------------------------------------
WORD_CANDIDATES <- c("word", "Word", "kelime", "Kelime", "WORD", "w", "token", "Token")
guess_col <- function(df, candidates, what) {
  hit <- intersect(candidates, names(df))
  if (length(hit)) return(hit[1])
  stop(what, " column not found. Columns are: ", paste(names(df), collapse = ", "))
}
make_key <- function(x) {             # Turkish-safe matching key
  x <- stri_trans_nfc(str_squish(as.character(x)))
  x <- ifelse(x %in% names(key_fixes), key_fixes[x], x)
  stri_trans_tolower(x, locale = "tr_TR")
}
to_num <- function(x) {               # same logic as step 02 (decimal-safe)
  if (is.numeric(x)) return(x)
  x <- str_trim(as.character(x)); x[x == ""] <- NA
  x <- str_replace_all(x, "[^0-9,\\.\\-]", "")
  both <- str_detect(x, ",") & str_detect(x, "\\.")
  x[both] <- str_replace_all(x[both], ",", "")
  suppressWarnings(as.numeric(str_replace_all(x, ",", ".")))
}
collapse_dup <- function(df, base) {  # same rule as pick_best_col() in step 03
  cands <- intersect(c(base, paste0(base, c(".x", ".y"))), names(df))
  if (!length(cands)) return(NULL)
  out <- to_num(df[[cands[1]]])
  for (cn in cands[-1]) {
    v <- to_num(df[[cn]])
    if (base == "Zipf value") {
      out <- ifelse(is.na(out), v, out)
      out <- ifelse(!is.na(v) & v >= 0 & v <= 10, v, out)
    } else out <- coalesce(out, v)
  }
  out
}
FREQ_BASES  <- c("Frequency", "Frequency per million", "Zipf value")
is_freq_col <- function(n) str_detect(n, "^(Frequency|Frequency per million|Zipf value)(\\.x|\\.y)?$")
is_old_llm  <- function(n) str_detect(n, regex("^(gpt|gemma|qwen|llama|llm)", ignore_case = TRUE)) |
                           str_detect(n, "_best$")
STALE_COLS  <- c("n_ratings", "mean_rating_icon", "mean_rating", "human_iconicity")  # recomputed in later scripts

# ---- 1) stack the blocks -------------------------------------------------------
trials <- lapply(block_files, function(f) {
  if (!file.exists(f)) stop("File not found: ", f)
  d <- as.data.frame(read_xlsx(f, na = c(""), guess_max = 20000))      # "nan" stays a word
  d <- d %>% rename(word = all_of(guess_col(d, WORD_CANDIDATES, "Word")))

  freq <- lapply(FREQ_BASES, function(b) collapse_dup(d, b)); names(freq) <- FREQ_BASES
  freq <- freq[!sapply(freq, is.null)]
  drop <- names(d)[is_old_llm(names(d)) | is_freq_col(names(d)) | names(d) %in% STALE_COLS]
  d <- d %>% select(-any_of(drop))
  for (b in names(freq)) d[[b]] <- freq[[b]]

  cat(f, ":", nrow(d), "rows\n")
  d %>% mutate(across(everything(), as.character))
}) %>% bind_rows()

trials <- trials %>%
  mutate(across(-c(word), ~ type.convert(.x, as.is = TRUE, na.strings = "")),
         word = stri_trans_nfc(str_squish(word)),
         word_key = make_key(word))
if ("block" %in% names(trials)) trials$block <- sub("\\.0$", "", as.character(trials$block))  # "1.0" -> "1"

# ---- 2) word-class corrections ---------------------------------------------------
wc_col <- intersect(c("Word class", "word_class", "Word Class"), names(trials))[1]
if (is.na(wc_col)) stop("No word-class column found.")
fix_keys <- make_key(names(word_class_fixes))
wc_changes <- trials %>%
  filter(word_key %in% fix_keys) %>%
  distinct(word_key, old = .data[[wc_col]]) %>%
  mutate(new = unname(word_class_fixes[match(word_key, fix_keys)])) %>%
  filter(is.na(old) | old != new)
for (i in seq_along(fix_keys)) {
  trials[[wc_col]][trials$word_key == fix_keys[i]] <- unname(word_class_fixes[i])
}
cat("\nWord-class corrections applied:", if (nrow(wc_changes)) nrow(wc_changes) else "none (already correct)", "\n")
if (nrow(wc_changes)) print(as.data.frame(wc_changes), row.names = FALSE)

# ---- 3) add LLM ratings ----------------------------------------------------------
llm <- as.data.frame(read_xlsx(path_llm, sheet = sheet_llm, na = c("", "NA"), guess_max = 5000))
llm_word <- guess_col(llm, WORD_CANDIDATES, "Word (LLM file)")
llm <- llm %>%
  mutate(word_key = make_key(.data[[llm_word]])) %>%
  select(-all_of(llm_word), -any_of("human_iconicity")) %>%   # human means are computed from the trials
  distinct(word_key, .keep_all = TRUE)
llm_cols <- setdiff(names(llm), "word_key")
llm[llm_cols] <- lapply(llm[llm_cols], to_num)
clash <- intersect(llm_cols, names(trials))
if (length(clash)) stop("Columns exist in both files: ", paste(clash, collapse = ", "))

n0 <- nrow(trials)
full <- trials %>% left_join(llm, by = "word_key")
if (nrow(full) != n0) stop("Join changed the number of rows (", n0, " -> ", nrow(full), ").")

# ---- 4) checks -------------------------------------------------------------------
cat_of <- function(x) {
  x <- tolower(as.character(x))
  case_when(str_detect(x, "ono") ~ "onomatopoeia", str_detect(x, "adj") ~ "adjective",
            str_detect(x, "adv") ~ "adverb", str_detect(x, "noun") ~ "noun",
            str_detect(x, "verb") ~ "verb", TRUE ~ NA_character_)
}
valid <- full %>% mutate(r = suppressWarnings(as.numeric(rating))) %>% filter(!is.na(r), r >= 1, r <= 11)
pcol <- intersect(c("participant_code", "participant"), names(full))
person <- if ("participant_code" %in% names(valid)) {
  ifelse(is.na(valid$participant_code) | trimws(valid$participant_code) == "",
         paste0("SESSION:", valid$participant), paste0("CODE:", valid$participant_code))
} else valid[[pcol[1]]]
cats <- valid %>% distinct(word_key, .keep_all = TRUE) %>% count(category = cat_of(.data[[wc_col]]))

checks <- tibble::tribble(~check, ~value,
  "rows (all trials)", format(nrow(full), big.mark = ","),
  "valid trials (rating 1-11)", format(nrow(valid), big.mark = ","),
  "unique words", as.character(n_distinct(valid$word_key)),
  "unique participants (code, else session)", as.character(n_distinct(person)),
  "words without Zipf", paste(unique(valid$word[is.na(valid$`Zipf value`)]), collapse = ", "),
  "words without any LLM rating", as.character(sum(tapply(rowSums(!is.na(valid[llm_cols])) == 0, valid$word_key, any))),
  "word classes", paste(paste0(cats$category, " ", cats$n), collapse = " | "),
  "expected (paper)", "37,739 valid trials | 897 words | 239 participants | Zipf missing: basımcılık | noun 617, adjective 191, verb 47, onomatopoeia 30, adverb 12")

problems <- bind_rows(
  valid %>% filter(is.na(`Zipf value`)) %>% distinct(word) %>% mutate(problem = "no Zipf value"),
  valid %>% filter(if_all(all_of(llm_cols), is.na)) %>% distinct(word) %>% mutate(problem = "no LLM rating"),
  tibble(word = setdiff(llm$word_key, valid$word_key), problem = "in LLM file but not in trial data"))

# ---- 5) optional comparison with the reference file ------------------------------
if (!is.na(reference_file) && file.exists(reference_file)) {
  ref <- as.data.frame(read_xlsx(reference_file, na = c(""), guess_max = 50000))
  ref <- ref %>% rename(word = all_of(guess_col(ref, WORD_CANDIDATES, "Word (reference)"))) %>%
    mutate(word_key = make_key(word), r = suppressWarnings(as.numeric(rating))) %>%
    filter(!is.na(r), r >= 1, r <= 11)
  ref_wc <- intersect(c("Word class", "word_class"), names(ref))[1]
  ref_z  <- intersect(c("Zipf value", "Zipf value.x"), names(ref))[1]
  summ <- function(d, wc, z) d %>% group_by(word_key) %>%
    summarise(n = n(), ratings = paste(sort(r), collapse = ","),
              cat = cat_of(first(.data[[wc]])), zipf = round(to_num(first(.data[[z]])), 4), .groups = "drop")
  a <- summ(valid, wc_col, "Zipf value"); b <- summ(ref, ref_wc, ref_z)
  cmp <- full_join(a, b, by = "word_key", suffix = c("_new", "_ref"))
  diff_rows <- cmp %>% filter(is.na(n_new) | is.na(n_ref) | ratings_new != ratings_ref |
                              cat_new != cat_ref | (zipf_new != zipf_ref) %in% TRUE |
                              is.na(zipf_new) != is.na(zipf_ref))
  checks <- bind_rows(checks, tibble(check = "words differing from reference file (ratings, word class, Zipf)",
                                     value = as.character(nrow(diff_rows))))
  if (nrow(diff_rows)) problems <- bind_rows(problems,
    diff_rows %>% transmute(word = word_key, problem = "differs from reference file"))
}

# ---- 6) save -----------------------------------------------------------------------
full_out <- full %>% select(-word_key) %>% relocate(word)
write_xlsx(list(trials = full_out, checks = checks, problems = problems), out_file)

cat("\n=== CHECKS ===\n"); print(as.data.frame(checks), row.names = FALSE)
if (nrow(problems)) { cat("\n=== PROBLEMS ===\n"); print(as.data.frame(problems), row.names = FALSE) }
cat("\nSaved", out_file, "\n")
