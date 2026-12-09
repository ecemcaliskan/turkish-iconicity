## Step 02b: report words with missing frequency (run from the repo's top folder)
## Input/output: data/processed/02_frequency/
library(readxl)
library(dplyr)
library(stringr)
library(writexl)
library(tools)

# Enriched dosyaların (senin elinde olan) listesi:
enriched_files <- c(
  "data/processed/02_frequency/block1_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/block1_2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block2_2_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block3_clean_with_freq_and_ALL_llm.xlsx",
  "data/processed/02_frequency/Block3_2_clean_with_freq_and_ALL_llm.xlsx"
)

guess_word_col <- function(df) {
  nms <- names(df)
  candidates <- c("word","Word","kelime","Kelime","WORD","w","token","Token")
  hit <- intersect(candidates, nms)
  if (length(hit) > 0) return(hit[1])
  stop("Word column not found. Columns are: ", paste(nms, collapse = ", "))
}

# base kolon adları
freq_base <- c("Frequency", "Frequency per million", "Zipf value")

# x/y gibi suffix'leri birleştirip "en doğru" olanı seçen helper
pick_best_col <- function(df, base_name) {
  candidates <- intersect(c(base_name, paste0(base_name, c(".x", ".y"))), names(df))
  if (length(candidates) == 0) return(NULL)
  
  # Zipf için: 0-10 aralığında olanı tercih et (30393 gibi bozukları ele)
  if (base_name == "Zipf value") {
    x <- df[[candidates[1]]]
    out <- x
    
    for (cn in candidates) {
      v <- df[[cn]]
      # out NA ise doldur
      out <- ifelse(is.na(out), v, out)
      # out mevcut ama mantıksızsa (0-10 değilse) ve alternatif mantıklıysa alternatifle değiştir
      out <- ifelse(!is.na(v) & v >= 0 & v <= 10, v, out)
    }
    return(out)
  }
  
  # diğer frequency kolonlarında: sırayla coalesce
  out <- df[[candidates[1]]]
  if (length(candidates) > 1) {
    for (cn in candidates[-1]) out <- dplyr::coalesce(out, df[[cn]])
  }
  out
}

for (f in enriched_files) {
  
  df <- read_xlsx(f)
  word_col <- guess_word_col(df)
  
  # LLM kolonlarını net seç (sadece gerçek llm)
  llm_cols <- names(df)[str_detect(names(df), "^(gpt|gemma)_")]
  
  # "best" freq kolonlarını oluştur (x/y birleşmiş)
  df2 <- df %>%
    mutate(
      Frequency_best = pick_best_col(df, "Frequency"),
      FPM_best       = pick_best_col(df, "Frequency per million"),
      Zipf_best      = pick_best_col(df, "Zipf value")
    )
  
  # Missing kriteri: best frekanslardan biri NA veya LLM'lerden biri NA
  missing_rows <- df2 %>%
    filter(
      is.na(Frequency_best) | is.na(FPM_best) | is.na(Zipf_best) |
        if_any(any_of(llm_cols), is.na)
    ) %>%
    select(
      all_of(word_col),
      Frequency_best, FPM_best, Zipf_best,
      any_of(llm_cols)
    )
  
  out_name <- paste0("data/processed/02_frequency/", file_path_sans_ext(basename(f)), "_MISSING_FIXED.xlsx")
  write_xlsx(list(missing_rows = missing_rows), out_name)
  
  cat("Saved:", out_name, " | missing rows:", nrow(missing_rows), "\n")
}
