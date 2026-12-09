## Step 02a (run from the repo's top folder)
## Input : data/processed/01_cleaning/*_clean.xlsx, data/input/SON CORPUS.csv
## Output: data/processed/02_frequency/
## =========================================================
## Batch join: Frequency (decimal-safe) + ALL LLM columns
## For 6 cleaned blocks -> separate outputs + separate missing reports
## Frequency source: /mnt/data/SON CORPUS.csv
## LLM source: all words_img_aoa_icon_llms.xlsx
## =========================================================

library(readxl)
library(readr)
library(dplyr)
library(stringr)
library(stringi)
library(writexl)
library(tools)

## --------------------------------------------------
## 1) File paths
## --------------------------------------------------
block_files <- c(
  "data/processed/01_cleaning/block1_clean.xlsx",
  "data/processed/01_cleaning/block1_2_clean.xlsx",
  "data/processed/01_cleaning/Block2_clean.xlsx",
  "data/processed/01_cleaning/Block2_2_clean.xlsx",
  "data/processed/01_cleaning/Block3_clean.xlsx",
  "data/processed/01_cleaning/Block3_2_clean.xlsx"
)

path_freq <- "data/input/SON CORPUS.csv"
path_llm  <- "data/input/stimuli.xlsx"   # word, block, translation, word class + frequency columns (no LLM ratings);
                                                    # used to repair broken Zipf values (see 02b and step 05)

## --------------------------------------------------
## 2) Helper: guess likely "word" column
## --------------------------------------------------
guess_word_col <- function(df) {
  nms <- names(df)
  candidates <- c("word","Word","kelime","Kelime","WORD","w","token","Token")
  hit <- intersect(candidates, nms)
  if (length(hit) > 0) return(hit[1])
  stop("Word column not found. Columns are: ", paste(nms, collapse = ", "))
}

## --------------------------------------------------
## 3) Helper: decimal-safe numeric conversion
##    - preserves decimals for both 1.23 and 1,23
## --------------------------------------------------
to_numeric_decimal_safe <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- str_trim(x)
  x[x == ""] <- NA_character_
  
  x <- str_replace_all(x, "[^0-9,\\.\\-]", "")
  
  has_comma <- str_detect(x, ",")
  has_dot   <- str_detect(x, "\\.")
  x[has_comma & !has_dot] <- str_replace_all(x[has_comma & !has_dot], ",", ".")
  x[has_comma & has_dot]  <- str_replace_all(x[has_comma & has_dot], ",", "")
  
  suppressWarnings(as.numeric(x))
}

## --------------------------------------------------
## 4) Load frequency + llm once
## --------------------------------------------------
freq_raw <- readr::read_csv(
  path_freq,
  show_col_types = FALSE,
  locale = locale(encoding = "UTF-8")
)

llm_raw <- read_xlsx(path_llm)

freq_word_col <- guess_word_col(freq_raw)
llm_word_col  <- guess_word_col(llm_raw)

## Standardize key
freq_clean <- freq_raw %>%
  mutate(
    word_key = stringi::stri_trans_tolower(str_squish(.data[[freq_word_col]]), locale = "tr_TR")
  )

llm_clean <- llm_raw %>%
  mutate(
    word_key = stringi::stri_trans_tolower(str_squish(.data[[llm_word_col]]), locale = "tr_TR")
  )

## --------------------------------------------------
## 5) Frequency columns (decimal-safe)
##    If your file uses different names, add them here.
## --------------------------------------------------
freq_cols_wanted <- c("Frequency", "Frequency per million", "Zipf value")

freq_cols_exist <- intersect(freq_cols_wanted, names(freq_clean))
if (length(freq_cols_exist) == 0) {
  stop("None of the desired frequency columns were found. Available columns: ",
       paste(names(freq_clean), collapse = ", "))
}

freq_join <- freq_clean %>%
  select(word_key, any_of(freq_cols_exist)) %>%
  mutate(across(all_of(freq_cols_exist), to_numeric_decimal_safe)) %>%
  distinct(word_key, .keep_all = TRUE)

## --------------------------------------------------
## 6) LLM columns: TAKE ALL (except word_key)
## --------------------------------------------------
llm_cols_all <- setdiff(names(llm_clean), c("word_key", llm_word_col))

if (length(llm_cols_all) == 0) {
  stop("No LLM columns found to join (after excluding word columns). Columns in llm file: ",
       paste(names(llm_clean), collapse = ", "))
}

llm_join <- llm_clean %>%
  select(word_key, all_of(llm_cols_all)) %>%
  distinct(word_key, .keep_all = TRUE)

## --------------------------------------------------
## 7) Loop over blocks and write separate outputs
## --------------------------------------------------
dir.create("data/processed/02_frequency", recursive = TRUE, showWarnings = FALSE)

for (bf in block_files) {
  
  cat("\n=============================\n")
  cat("Processing:", bf, "\n")
  
  block <- read_xlsx(bf)
  block_word_col <- guess_word_col(block)
  
  block_clean <- block %>%
    mutate(
      word_key = stringi::stri_trans_tolower(str_squish(.data[[block_word_col]]), locale = "tr_TR")
    )
  
  ## Drop any columns that would duplicate incoming columns
  cols_to_drop <- intersect(c(freq_cols_exist, llm_cols_all), names(block_clean))
  if (length(cols_to_drop) > 0) {
    block_clean <- block_clean %>% select(-all_of(cols_to_drop))
  }
  
  out <- block_clean %>%
    left_join(freq_join, by = "word_key") %>%
    left_join(llm_join,  by = "word_key") %>%
    select(-word_key)
  
  ## Diagnostics
  cat("Rows in block:", nrow(block), "\n")
  cat("Rows after join:", nrow(out), "\n")
  
  ## Missing reports
  missing_freq_rows <- out %>%
    filter(if_any(any_of(freq_cols_exist), is.na)) %>%
    select(all_of(block_word_col), any_of(freq_cols_exist))
  
  missing_llm_rows <- out %>%
    filter(if_any(any_of(llm_cols_all), is.na)) %>%
    select(all_of(block_word_col), any_of(llm_cols_all))
  
  missing_any_rows <- out %>%
    filter(if_any(any_of(c(freq_cols_exist, llm_cols_all)), is.na)) %>%
    select(all_of(block_word_col), any_of(c(freq_cols_exist, llm_cols_all)))
  
  missing_freq_words <- missing_freq_rows %>% distinct(.data[[block_word_col]])
  missing_llm_words  <- missing_llm_rows  %>% distinct(.data[[block_word_col]])
  missing_any_words  <- missing_any_rows  %>% distinct(.data[[block_word_col]])
  
  cat("Missing freq rows:", nrow(missing_freq_rows), "\n")
  cat("Missing LLM rows:", nrow(missing_llm_rows), "\n")
  cat("Missing any rows:", nrow(missing_any_rows), "\n")
  
  ## Output names
  base <- file_path_sans_ext(basename(bf))
  out_path     <- paste0("data/processed/02_frequency/", base, "_with_freq_and_ALL_llm.xlsx")
  missing_path <- paste0("data/processed/02_frequency/", base, "_missing_reports.xlsx")
  
  write_xlsx(out, out_path)
  write_xlsx(
    list(
      missing_freq_rows  = missing_freq_rows,
      missing_llm_rows   = missing_llm_rows,
      missing_any_rows   = missing_any_rows,
      missing_freq_words = missing_freq_words,
      missing_llm_words  = missing_llm_words,
      missing_any_words  = missing_any_words
    ),
    path = missing_path
  )
  
  cat("Saved:", out_path, "\n")
  cat("Saved missing report:", missing_path, "\n")
}

cat("\nDONE. Working directory:\n")
print(getwd())
