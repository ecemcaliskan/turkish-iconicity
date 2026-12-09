## Step 02c: fill in frequency for 7 words missing from the corpus (run from the repo's top folder)
## Input/output: data/processed/02_frequency/
library(readxl)
library(dplyr)
library(stringr)
library(stringi)
library(writexl)
library(tools)

guess_word_col <- function(df) {
  nms <- names(df)
  candidates <- c("word","Word","kelime","Kelime","WORD","w","token","Token")
  hit <- intersect(candidates, nms)
  if (length(hit) > 0) return(hit[1])
  stop("Word column not found. Columns are: ", paste(nms, collapse = ", "))
}

# --- Manuel değerler: (COUNT, FPM, ZIPF) ---
manual_map <- tibble::tribble(
  ~file,                                   ~word,        ~count, ~fpm,    ~zipf,
  "block1_clean_with_freq_and_ALL_llm.xlsx","esna",            6,  0.0061, 0.7853,
  
  "block1_2_clean_with_freq_and_ALL_llm.xlsx","savmacılık",    2,  0.0020, 0.3010,
  
  "Block2_2_clean_with_freq_and_ALL_llm.xlsx","kaşan",         6,  0.0061, 0.7853,
  "Block2_2_clean_with_freq_and_ALL_llm.xlsx","müktesebat",    2,  0.0020, 0.3010,
  "Block2_2_clean_with_freq_and_ALL_llm.xlsx","sığa",          4,  0.0040, 0.6021,
  "Block2_2_clean_with_freq_and_ALL_llm.xlsx","eten",          6,  0.0061, 0.7853,
  
  "Block3_2_clean_with_freq_and_ALL_llm.xlsx","homojenlik",    6,  0.0061, 0.7853
) %>%
  mutate(
    word_key = stringi::stri_trans_tolower(str_squish(word), locale = "tr_TR"),
    count = as.numeric(count),
    fpm   = as.numeric(fpm),
    zipf  = as.numeric(zipf)
  ) %>%
  select(file, word_key, count, fpm, zipf)

files_to_patch <- unique(manual_map$file)

# prefix ile kolon yakala (.x/.y dahil)
cols_by_prefix <- function(df, prefix) {
  names(df)[str_detect(names(df), paste0("^", stringr::fixed(prefix)))]
}

for (fp in files_to_patch) {
  
  cat("\n--- Patching:", fp, "\n")
  
  df <- read_xlsx(file.path("data/processed/02_frequency", fp))
  word_col <- guess_word_col(df)
  
  man <- manual_map %>% filter(file == fp)
  
  df2 <- df %>%
    mutate(
      word_key = stringi::stri_trans_tolower(str_squish(.data[[word_col]]), locale = "tr_TR")
    ) %>%
    left_join(man, by = "word_key")
  
  is_manual <- !is.na(df2$count) | !is.na(df2$fpm) | !is.na(df2$zipf)
  
  # hedef kolonlar
  fpm_cols  <- cols_by_prefix(df2, "Frequency per million")  # Frequency per million.x / .y
  zipf_cols <- cols_by_prefix(df2, "Zipf value")             # Zipf value.x / .y
  
  # Frequency kolonları: "Frequency" ile başlayıp "Frequency per million" olmayanlar
  freq_cols_all <- cols_by_prefix(df2, "Frequency")
  freq_cols     <- setdiff(freq_cols_all, fpm_cols)
  
  # 1) Frequency.x/.y -> COUNT
  for (cn in freq_cols) df2[[cn]] <- dplyr::if_else(is_manual, df2$count, df2[[cn]])
  
  # 2) Frequency per million.x/.y -> FPM (ondalık)
  for (cn in fpm_cols)  df2[[cn]] <- dplyr::if_else(is_manual, df2$fpm,   df2[[cn]])
  
  # 3) Zipf value.x/.y -> ZIPF
  for (cn in zipf_cols) df2[[cn]] <- dplyr::if_else(is_manual, df2$zipf,  df2[[cn]])
  
  df_out <- df2 %>% select(-word_key, -count, -fpm, -zipf)
  
  out_name <- file.path("data/processed/02_frequency", paste0("Fixed_", basename(fp)))
  write_xlsx(df_out, out_name)
  
  cat("Saved:", out_name, "\n")
}
