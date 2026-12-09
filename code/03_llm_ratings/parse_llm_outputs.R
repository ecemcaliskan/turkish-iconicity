# =============================================================================
# parse_llm_outputs.R
# Raw LLM outputs  ->  word-level LLM ratings (ordered, random, mean)
#
# Replaces the hand-copied table. Reads every raw output in data/raw/LLM, takes one
# rating per word and pass, computes the means, and compares the result cell by cell
# with the hand-made file.
#
# Rules (applied the same way to every model):
#   1. A rating counts only if the word the model wrote back matches the target word
#      (after Unicode/case normalisation). Misspelled echoes (e.g. "vekıl", "bucuk",
#      "capaz") are not counted.
#   2. If a word was rated more than once in a pass (e.g. "ak", listed twice in block
#      1_2), the first rating is used. Exception: "ilaç" reached some models garbled as
#      "??laç" (encoding error in the word list); where it was re-submitted correctly,
#      the correctly spelled rating is used, otherwise the "??laç" rating is kept.
#   3. Words that are not stimuli (e.g. "dostluk", "inanılmazlı", removed during
#      cleaning) are ignored.
#   4. Ratings outside the scale are not counted.
#   5. GPT-4o mini batch files: a rating counts only if the word belongs to the block
#      of the batch file (the randomized block-1_2 batches contained "un" and "da"
#      instead of "uzun" and "vida").
#   6. Means: average of the valid passes (one valid pass -> that rating; none -> NA).
#      Bipolar converted = bipolar mean + 6  (-5..+5 -> 1..11).
#
# Input : data/raw/LLM/...                    raw outputs (see `runs` below)
#         data/input/stimuli.xlsx             word, block
#         data/input/all model ratings.xlsx   (hand-made table, only for the comparison)
# Output: data/processed/llm_ratings.xlsx
#           all_ratings               ordered / random / mean per model and task
#           all_ratings_analyse_ready means and converted bipolar (same names as before)
#           run_log                   per run: ratings read, kept, dropped and why
#           dropped                   every rating that was not counted, with the reason
#           comparison                every cell that differs from the hand-made file
# =============================================================================

for (p in c("readxl", "writexl", "dplyr", "tidyr", "stringr", "stringi", "jsonlite")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(writexl); library(dplyr); library(stringr); library(stringi); library(jsonlite)

# ---- settings (paths relative to the project folder) --------------------------
llm_dir        <- "data/raw/LLM"
stimuli_file   <- "data/input/stimuli.xlsx"
reference_file <- "data/input/all model ratings.xlsx"   # hand-made table; NA to skip the comparison
reference_sheet <- "all_ratings"
out_file       <- "data/processed/llm_ratings.xlsx"

key_fixes <- c("??laç" = "ilaç")
SCALE <- list(img = c(1, 7), aoa = c(1, 19), iconicity = c(1, 11), iconicity_bipolar = c(-5, 5))

# ---- helpers ------------------------------------------------------------------------
wkey <- function(x) {                       # matching key for words
  x <- stri_trans_nfc(str_squish(as.character(x)))
  x <- ifelse(x %in% names(key_fixes), key_fixes[x], x)
  x <- stri_trans_tolower(x, locale = "tr_TR")
  str_remove_all(x, "̇")               # stray combining dot ("i̇laç" -> "ilaç")
}
num <- function(x) suppressWarnings(as.numeric(str_replace(str_trim(as.character(x)), "^\\+", "")))
P_WORD_KEY <- '\\{\\s*"Word"\\s*:\\s*"([^"]*)"\\s*,\\s*"[^"]+"\\s*:\\s*"?([+-]?[0-9]+(?:\\.[0-9]+)?)"?\\s*\\}'
P_PAIR     <- '"([^"]+)"\\s*:\\s*"?([+-]?[0-9]+(?:\\.[0-9]+)?)"?'

# A. Chat AI transcript (.txt): SYSTEM/USER/ASSISTANT turns; ratings are read from the
#    ASSISTANT turns only, after any <think> ... </think> part.
read_chatai <- function(path) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  role_at <- str_match(lines, "^(SYSTEM|USER|ASSISTANT):")[, 2]
  turn_id <- cumsum(!is.na(role_at))
  roles <- role_at[!is.na(role_at)]
  out <- list()
  for (t in seq_along(roles)) {
    if (roles[t] != "ASSISTANT") next
    txt <- paste(lines[turn_id == t], collapse = "\n")
    if (str_detect(txt, fixed("</think>"))) txt <- sub("(?s).*</think>", "", txt, perl = TRUE)
    m <- str_match_all(txt, P_WORD_KEY)[[1]]                 # {"Word": "x", "AoA": 3}
    if (!nrow(m)) m <- str_match_all(txt, P_PAIR)[[1]]       # {"x": 3, "y": 5}
    if (nrow(m)) out[[length(out) + 1]] <- data.frame(target = m[, 2], returned = m[, 2],
                                                      rating = num(m[, 3]), turn = t)
  }
  bind_rows(out)
}

# B. rate_words_api.py output (.xlsx, sheet "results")
read_script_xlsx <- function(path) {
  d <- read_xlsx(path, sheet = "results", col_types = "text", na = c(""))
  data.frame(target = d$input_word, returned = d$returned_word, rating = num(d$rating), turn = 1)
}

# C. OpenRouter script output (.csv: Word, iconicity level, raw_response); failed
#    attempts are written as "ERROR" and retried later, so a word can appear twice.
read_openrouter_csv <- function(path) {
  d <- read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM", check.names = FALSE)
  ret <- str_match(d$raw_response, '"Word"\\s*:\\s*"([^"]*)"')[, 2]
  data.frame(target = d$Word, returned = ifelse(is.na(ret), d$Word, ret),
             rating = num(d[["iconicity level"]]), turn = 1)
}

# D. OpenAI Batch API output (.jsonl); the target word is the end of custom_id.
BATCH_BLOCK <- c("1" = "1", "1.1" = "1", "1_1" = "1", "1_2" = "1_2", "1.2" = "1_2",
                 "2_1" = "2", "2.1" = "2", "2_2" = "2_2", "2.2" = "2_2",
                 "3_3" = "3", "3.3" = "3", "3_4" = "3_2", "3.4" = "3_2")
batch_block <- function(file) {
  b <- basename(file)
  lab <- str_match(b, "([123][._][1234])")[, 2]
  if (is.na(lab)) lab <- str_match(b, "^([123])_")[, 2]
  unname(BATCH_BLOCK[lab])
}
read_gpt_batch <- function(paths) {
  bind_rows(lapply(paths, function(p) {
    ls <- readLines(p, encoding = "UTF-8", warn = FALSE); ls <- ls[nzchar(ls)]
    bind_rows(lapply(ls, function(l) {
      d <- fromJSON(l, simplifyVector = FALSE)
      content <- d$response$body$choices[[1]]$message$content
      if (is.null(content)) content <- ""
      data.frame(target = sub(".*_", "", d$custom_id),
                 returned = str_match(content, '"Word"\\s*:\\s*"([^"]*)"')[, 2],
                 rating = num(str_match(content, '"(?:AoA|Imageability)"\\s*:\\s*"?([0-9]+)')[, 2]),
                 turn = 1, file_block = batch_block(p))
    }))
  }))
}

# ---- which file is which run ---------------------------------------------------------
# column = name in the ratings table (kept identical to the hand-made file)
L <- function(...) file.path(llm_dir, ...)
G  <- "gemma4_31b_instruct";  Q5 <- "Qwen3.5_397B_A17B";  Q3 <- "Qwen3_30B_A3B_instruct_2507"
G3 <- "gemma3_27b_instruct";  LL <- "Llama-3.3-70B-instruct-turbo"; GP <- "gpt_4o_mini"
runs <- tibble::tribble(
  ~column,                               ~task,               ~format,     ~path,
  # Gemma 4 31B (Chat AI)
  "gemma431_aoa_ordered",                "aoa",               "chatai",    L(G, "aoa", paste0(G, "_aoa_ordered_output"), "gemma431_aoa_ordered_output.txt"),
  "gemma431_aoa_random",                 "aoa",               "chatai",    L(G, "aoa", paste0(G, "_aoa_random_output"), "gemma431_aoa_random_output.txt"),
  "gemma431b_img_ordered",               "img",               "chatai",    L(G, "imageability", paste0(G, "_img_ordered_output"), "gemma431_img_ordered_output.txt"),
  "gemma431b_img_random",                "img",               "chatai",    L(G, "imageability", paste0(G, "_img_random_output"), "gemma431_img_random_output.txt"),
  "gemma431b_iconicity_ordered",         "iconicity",         "chatai",    L(G, "iconicity", paste0(G, "_icon_normal"), paste0(G, "_icon_normal_ordered_output"), "gemma431b_iconicity_normal_ordered_output.txt"),
  "gemma431b_icon_normal_random",        "iconicity",         "chatai",    L(G, "iconicity", paste0(G, "_icon_normal"), paste0(G, "_icon_normal_random_output"), "gemma431b_iconicity_normal_random_output.txt"),
  "gemma431b_iconicity_bipolar_ordered", "iconicity_bipolar", "chatai",    L(G, "iconicity", paste0(G, "_icon_bipolar"), paste0(G, "_icon_bipolar_ordered_output"), "gemma431b_iconicity_bipolar_ordered_output.txt"),
  "gemma431b_iconicity_bipolar_random",  "iconicity_bipolar", "chatai",    L(G, "iconicity", paste0(G, "_icon_bipolar"), paste0(G, "_icon_bipolar_random_output"), "gemma431b_iconicity_bipolar_random_output.txt"),
  # Qwen 3.5 397B (Chat AI; bipolar via OpenRouter)
  "qwen35_aoa_ordered",                  "aoa",               "chatai",    L(Q5, "aoa", paste0(Q5, "_aoa_ordered_output"), "qwen35_aoa_ordered.txt"),
  "qwen35_aoa_random",                   "aoa",               "chatai",    L(Q5, "aoa", paste0(Q5, "_aoa_random_output"), "qwen35_aoa_random.txt"),
  "qwen35_img_ordered",                  "img",               "chatai",    L(Q5, "imageability", paste0(Q5, "_img_ordered_output"), "qwen35_img_ordered_output.txt"),
  "qwen35_img_random",                   "img",               "chatai",    L(Q5, "imageability", paste0(Q5, "_img_random_output"), "qwen35_img_random_output.txt"),
  "qwen35_iconicity_ordered",            "iconicity",         "chatai",    L(Q5, "iconicity", paste0(Q5, "_icon_normal"), paste0(Q5, "_icon_normal_ordered_output"), "qwen35_iconicity_normal_ordered_output.txt"),
  "qwen35_iconicity_random",             "iconicity",         "chatai",    L(Q5, "iconicity", paste0(Q5, "_icon_normal"), paste0(Q5, "_icon_normal_random_output"), "qwen35_iconicity_normal_random_output.txt"),
  "qwen35_iconicity_bipolar_ordered",    "iconicity_bipolar", "openrouter", L(Q5, "iconicity", paste0(Q5, "_icon_bipolar"), paste0(Q5, "_icon_bipolar_ordered_output"), "iconicity_results_qwen35_bipolar.csv"),
  "qwen35_iconicity_bipolar_random",     "iconicity_bipolar", "openrouter", L(Q5, "iconicity", paste0(Q5, "_icon_bipolar"), paste0(Q5, "_icon_bipolar_random_output"), "iconicity_results_qwen35_bipolar_random.csv"),
  # Qwen 3 30B (Chat AI; bipolar via OpenRouter)
  "qwen330_aoa_ordered",                 "aoa",               "chatai",    L(Q3, "aoa", paste0(Q3, "_aoa_ordered_output"), "qwen330b_aoa_ordered.txt"),
  "qwen330_aoa_random",                  "aoa",               "chatai",    L(Q3, "aoa", paste0(Q3, "_aoa_random_output"), "qwen330b_aoa_random.txt"),
  "qwen330_img_ordered",                 "img",               "chatai",    L(Q3, "imageability", paste0(Q3, "_img_ordered_output"), "qwen330_img_ordered_output.txt"),
  "qwen330_img_random",                  "img",               "chatai",    L(Q3, "imageability", paste0(Q3, "_img_random_output"), "qwen330_img_random_output.txt"),
  "qwen330_iconicity_ordered",           "iconicity",         "chatai",    L(Q3, "iconicity", paste0(Q3, "_icon_normal"), paste0(Q3, "_icon_normal_ordered_output"), "qwen330_iconicity_ordered_output.txt"),
  "qwen330_iconicity_random",            "iconicity",         "chatai",    L(Q3, "iconicity", paste0(Q3, "_icon_normal"), paste0(Q3, "_icon_normal_random_output"), "qwen330_iconicity_normal_random_output.txt"),
  "qwen330_iconicity_bipolar_ordered",   "iconicity_bipolar", "openrouter", L(Q3, "iconicity", paste0(Q3, "_icon_bipolar"), paste0(Q3, "_icon_bipolar_ordered_output"), "iconicity_results_qwen330_bipolar.csv"),
  "qwen330_iconicity_bipolar_random",    "iconicity_bipolar", "openrouter", L(Q3, "iconicity", paste0(Q3, "_icon_bipolar"), paste0(Q3, "_icon_bipolar_random_output"), "iconicity_results_qwen330_bipolar_random.csv"),
  # Gemma 3 27B (Chat AI; bipolar via OpenRouter)
  "gemma327_aoa_ordered",                "aoa",               "chatai",    L(G3, "aoa", paste0(G3, "_aoa_ordered_output"), "gemma327_aoa_ordered_output.txt"),
  "gemma327_aoa_random",                 "aoa",               "chatai",    L(G3, "aoa", paste0(G3, "_aoa_random_output"), "gemma327_aoa_random_output.txt"),
  "gemma327_img_ordered",                "img",               "chatai",    L(G3, "imageability", paste0(G3, "_img_ordered_output"), "gemma img main output.txt"),
  "gemma327_img_random",                 "img",               "chatai",    L(G3, "imageability", paste0(G3, "_img_random_output"), "gemma img rand output.txt"),
  "gemma327_iconicity_ordered",          "iconicity",         "chatai",    L(G3, "iconicity", paste0(G3, "_icon_normal"), paste0(G3, "_icon_normal_ordered_output"), "gemma iconicity main output.txt"),
  "gemma327_iconicity_random",           "iconicity",         "chatai",    L(G3, "iconicity", paste0(G3, "_icon_normal"), paste0(G3, "_icon_normal_random_output"), "gemma iconicity rand output.txt"),
  "gemma327_iconicity_bipolar_ordered",  "iconicity_bipolar", "openrouter", L(G3, "iconicity", paste0(G3, "_icon_bipolar"), paste0(G3, "_icon_bipolar_ordered_output"), "iconicity_results_gemma327b_bipolar.csv"),
  "gemma327_iconicity_bipolar_random",   "iconicity_bipolar", "openrouter", L(G3, "iconicity", paste0(G3, "_icon_bipolar"), paste0(G3, "_icon_bipolar_random_output"), "gemma327b_bipolar_random.csv"),
  # Llama 3.3 70B (DeepInfra, rate_words_api.py)
  "llama_aoa_ordered",                   "aoa",               "xlsx",      L(LL, "aoa", paste0(LL, "_aoa_ordered_output"), "aoa_llama3.3-70b_full_ordered.xlsx"),
  "llama_aoa_random",                    "aoa",               "xlsx",      L(LL, "aoa", paste0(LL, "_aoa_random_output"), "aoa_llama3.3-70b_full_random.xlsx"),
  "llama_img_ordered",                   "img",               "xlsx",      L(LL, "imageability", paste0(LL, "_img_ordered_output"), "imageability_llama3.3-70b_full_ordered.xlsx"),
  "llama_img_random",                    "img",               "xlsx",      L(LL, "imageability", paste0(LL, "_img_random_output"), "imageability_llama3.3-70b_full_random.xlsx"),
  "llama_iconicity_ordered",             "iconicity",         "xlsx",      L(LL, "iconicity", paste0(LL, "_icon_normal_output"), paste0(LL, "_icon_normal_ordered_output"), "iconicity_llama3.3-70b_full_ordered.xlsx"),
  "llama_iconicity_random",              "iconicity",         "xlsx",      L(LL, "iconicity", paste0(LL, "_icon_normal_output"), paste0(LL, "_icon_normal_random_output"), "iconicity_llama3.3-70b_normal_random.xlsx"),
  "llama_iconicity_bipolar_ordered",     "iconicity_bipolar", "xlsx",      L(LL, "iconicity", paste0(LL, "_icon_bipolar_output"), paste0(LL, "_icon_bipolar_ordered_output"), "iconicity_pm5_llama3.3-70b_bipolar_ordered.xlsx"),
  "llama_iconicity_bipolar_random",      "iconicity_bipolar", "xlsx",      L(LL, "iconicity", paste0(LL, "_icon_bipolar_output"), paste0(LL, "_icon_bipolar_random_output"), "iconicity_llama3.3-70b_bipolar_random.xlsx"),
  # GPT-4o mini (AoA + imageability: OpenAI Batch API; iconicity: rate_words_api.py)
  "gpt4omini_aoa_ordered",               "aoa",               "gptbatch",  L(GP, "aoa", "GPT-AoA_Output_main"),
  "gpt4omini_aoa_random",                "aoa",               "gptbatch",  L(GP, "aoa", "GPT-AoA_Output_rand"),
  "gpt4omini_img_ordered",               "img",               "gptbatch",  L(GP, "imageability", "RAW_gpt_4o_mini_img_ordered_output"),
  "gpt4omini_img_random",                "img",               "gptbatch",  L(GP, "imageability", "RAW_gpt_4o_mini_img_random_output"),
  "gpt4omini_iconicity_ordered",         "iconicity",         "xlsx",      L(GP, "iconicity", "gpt_4o_mini_icon_normal", "gpt_4o_mini_icon_normal_ordered_output", "iconicity_gpt-4o-mini_full_ordered.xlsx"),
  "gpt4omini_iconicity_random",          "iconicity",         "xlsx",      L(GP, "iconicity", "gpt_4o_mini_icon_normal", "gpt_4o_mini_icon_normal_random_output", "iconicity_gpt-4o-mini_full_random.xlsx"),
  "gpt4omini_iconicity_bipolar_ordered", "iconicity_bipolar", "xlsx",      L(GP, "iconicity", "gpt_4o_mini_icon_bipolar", "gpt_4o_mini_icon_bipolar_ordered_output", "iconicity_pm5_gpt-4o-mini_full_ordered.xlsx"),
  "gpt4omini_iconicity_bipolar_random",  "iconicity_bipolar", "xlsx",      L(GP, "iconicity", "gpt_4o_mini_icon_bipolar", "gpt_4o_mini_icon_bipolar_random_output", "iconicity_pm5_gpt-4o-mini_full_random.xlsx")
)

missing_files <- runs$path[!file.exists(runs$path)]
if (length(missing_files)) stop("Not found:\n  ", paste(missing_files, collapse = "\n  "))

# ---- stimuli -------------------------------------------------------------------------
stim <- read_xlsx(stimuli_file, col_types = "text", na = c(""))
names(stim)[tolower(names(stim)) == "word"] <- "word"
if (!"block" %in% names(stim)) message("stimuli.xlsx has no 'block' column: rule 5 (GPT batch blocks) is skipped.")
stim <- stim %>% mutate(k = wkey(word)) %>% distinct(k, .keep_all = TRUE)
if ("block" %in% names(stim)) stim$block <- sub("\\.0$", "", as.character(stim$block))

# ---- read every run ------------------------------------------------------------------
all_dropped <- list(); log <- list(); pass_values <- list()
for (i in seq_len(nrow(runs))) {
  r <- runs[i, ]
  raw <- switch(r$format,
                chatai     = read_chatai(r$path),
                xlsx       = read_script_xlsx(r$path),
                openrouter = read_openrouter_csv(r$path),
                gptbatch   = read_gpt_batch(list.files(r$path, pattern = "\\.jsonl$", full.names = TRUE)))
  rng <- SCALE[[r$task]]
  if (!"file_block" %in% names(raw)) raw$file_block <- NA_character_
  raw <- raw %>% mutate(k = wkey(target), k_ret = wkey(returned), row = row_number())
  stim_block <- if ("block" %in% names(stim)) stim$block[match(raw$k, stim$k)] else NA_character_
  raw <- raw %>% mutate(
    reason = case_when(
      is.na(rating)                                    ~ "no valid rating",
      !(k %in% stim$k)                                 ~ "not a stimulus word",
      !is.na(returned) & k_ret != k                    ~ paste0("model wrote '", returned, "'"),
      rating < rng[1] | rating > rng[2]                ~ "outside the scale",
      !is.na(file_block) & !is.na(stim_block) & file_block != stim_block ~ "word not in this batch's block",
      TRUE ~ NA_character_))
  valid <- raw %>% filter(is.na(reason)) %>%
    mutate(garbled = stri_trans_nfc(str_squish(target)) %in% names(key_fixes)) %>%
    arrange(garbled, row)                                         # correct spelling first
  dups  <- valid %>% filter(duplicated(k))
  kept  <- valid %>% filter(!duplicated(k))                       # rule 2: first rating
  dropped <- bind_rows(raw %>% filter(!is.na(reason)),
                       dups %>% mutate(reason = "repeated rating (first one used)")) %>%
    transmute(column = r$column, word = target, returned, rating, reason)
  all_dropped[[i]] <- dropped
  pass_values[[r$column]] <- setNames(kept$rating, kept$k)
  log[[i]] <- data.frame(column = r$column, format = r$format, ratings_read = nrow(raw),
                         kept = nrow(kept), dropped = nrow(dropped),
                         stimuli_without_rating = sum(!(stim$k %in% kept$k)))
  cat(sprintf("%-38s %-10s read %4d | kept %4d | dropped %3d\n", r$column, r$format,
              nrow(raw), nrow(kept), nrow(dropped)))
}
run_log <- bind_rows(log); dropped_all <- bind_rows(all_dropped)

# ---- build the tables -----------------------------------------------------------------
tab <- data.frame(word = stim$word, k = stim$k, stringsAsFactors = FALSE)
for (cl in runs$column) tab[[cl]] <- unname(pass_values[[cl]][tab$k])

pairs <- runs %>%
  mutate(base = sub("_(ordered|random)$", "", column), order = str_extract(column, "(ordered|random)$")) %>%
  mutate(base = ifelse(column == "gemma431b_icon_normal_random", "gemma431b_iconicity", base)) %>%
  select(base, task, order, column) %>%
  tidyr::pivot_wider(names_from = order, values_from = column)

analyse <- data.frame(word = tab$word, stringsAsFactors = FALSE)
for (j in seq_len(nrow(pairs))) {
  b <- pairs$base[j]
  m <- rowMeans(cbind(tab[[pairs$ordered[j]]], tab[[pairs$random[j]]]), na.rm = TRUE)
  m[is.nan(m)] <- NA
  tab[[paste0(b, "_mean")]] <- m
  if (pairs$task[j] != "iconicity_bipolar") analyse[[paste0(b, "_mean")]] <- m   # bipolar: only the converted mean
  if (pairs$task[j] == "iconicity_bipolar") {
    conv <- if (b == "gemma327_iconicity_bipolar") "gemma327b_iconicity_bipolar_converted" else paste0(b, "_converted")
    tab[[conv]] <- m + 6
    analyse[[conv]] <- m + 6
  }
}

# ---- comparison with the hand-made file -------------------------------------------------
comparison <- data.frame(column = character(), word = character(), hand_made = numeric(), from_raw = numeric())
if (!is.na(reference_file) && !file.exists(reference_file)) {
  message("\nReference file not found, comparison skipped: ", reference_file)
}
if (!is.na(reference_file) && file.exists(reference_file)) {
  ref <- as.data.frame(read_xlsx(reference_file, sheet = reference_sheet, na = c("", "NA"), guess_max = 5000))
  ref$k <- wkey(ref$word)
  common <- intersect(setdiff(names(tab), c("word", "k")), names(ref))
  for (cl in common) {
    a <- tab[[cl]][match(ref$k, tab$k)]
    b <- num(ref[[cl]])
    differ <- !((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < 1e-9))
    if (any(differ)) comparison <- bind_rows(comparison,
      data.frame(column = cl, word = ref$word[differ], hand_made = b[differ], from_raw = a[differ]))
  }
  cat("\n=== Comparison with", reference_file, "===\n")
  cat("columns compared:", length(common), "| cells that differ:", nrow(comparison), "\n")
  if (nrow(comparison)) print(comparison, row.names = FALSE)
  not_in_ref <- setdiff(tab$k, ref$k)
  if (length(not_in_ref)) cat("\nWords in stimuli.xlsx but not in the hand-made file:", paste(not_in_ref, collapse = ", "), "\n")
}

# ---- save ------------------------------------------------------------------------------
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
write_xlsx(list(all_ratings = tab %>% select(-k), all_ratings_analyse_ready = analyse,
                run_log = run_log, dropped = dropped_all, comparison = comparison), out_file)
cat("\nDropped ratings by reason:\n"); print(table(dropped_all$reason))
cat("\nSaved", out_file, "\n")
