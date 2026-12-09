# =============================================================================
# APPENDIX F: Table F1 (cross-order consistency) and Table F2 (iconicity instructions)
#
# Input : data/processed/llm_ratings.xlsx (step 03); run from the repo top folder
#           sheet "all_ratings"               -> ordered / random columns (Table F1)
#           sheet "all_ratings_analyse_ready" -> 1-11 and converted bipolar means (Table F2)
# Output: output/appendix_F/appendix_F_tables.xlsx  (sheets F1_formatted, F2_formatted, F1_raw, F2_raw)
#
# Table F1: per model x measure -> N complete cases, NA per pass, Pearson r,
#           ICC(A,1) (McGraw & Wong, 1996), mean and SD of (ordered - random).
# Table F2: per model -> agreement between the two iconicity instructions
#           (1-11 vs. bipolar converted to 1-11): Pearson r and Spearman rho.
# =============================================================================

for (p in c("readxl", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(writexl)

path <- "data/processed/llm_ratings.xlsx"   # made by step 03 (parse_llm_outputs.R)

# ---- helpers -----------------------------------------------------------------
# text cells such as "NA" or "error" become NA; comma decimals are handled
to_num <- function(x) {
  if (is.numeric(x)) return(x)
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

icc_a1 <- function(x, y) {   # two-way, absolute agreement, single rating
  m <- cbind(x, y); n <- nrow(m); k <- 2
  gm  <- mean(m)
  msr <- k * sum((rowMeans(m) - gm)^2) / (n - 1)
  msc <- n * sum((colMeans(m) - gm)^2) / (k - 1)
  sse <- sum((m - outer(rowMeans(m), rep(1, k)) - outer(rep(1, n), colMeans(m)) + gm)^2)
  mse <- sse / ((n - 1) * (k - 1))
  (msr - mse) / (msr + (k - 1) * mse + k * (msc - mse) / n)
}

f3 <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.3f", x))     # .972 / -.012
f2 <- function(x) sprintf("%.2f", x)

# ---- models and column names --------------------------------------------------
models <- data.frame(
  label = c("Gemma 4 31B", "Qwen 3.5 397B", "Gemma 3 27B", "Qwen 3 30B", "Llama 3.3 70B", "GPT-4o mini"),
  stringsAsFactors = FALSE)

# ordered / random column pairs (sheet "all_ratings"); edit here if a name changes
pairs <- read.table(header = TRUE, stringsAsFactors = FALSE, sep = "|", strip.white = TRUE, text = "
model         | measure             | ordered                              | random
Gemma 4 31B   | AoA                 | gemma431_aoa_ordered                 | gemma431_aoa_random
Gemma 4 31B   | Imageability        | gemma431b_img_ordered                | gemma431b_img_random
Gemma 4 31B   | Iconicity (1-11)    | gemma431b_iconicity_ordered          | gemma431b_icon_normal_random
Gemma 4 31B   | Iconicity (bipolar) | gemma431b_iconicity_bipolar_ordered  | gemma431b_iconicity_bipolar_random
Qwen 3.5 397B | AoA                 | qwen35_aoa_ordered                   | qwen35_aoa_random
Qwen 3.5 397B | Imageability        | qwen35_img_ordered                   | qwen35_img_random
Qwen 3.5 397B | Iconicity (1-11)    | qwen35_iconicity_ordered             | qwen35_iconicity_random
Qwen 3.5 397B | Iconicity (bipolar) | qwen35_iconicity_bipolar_ordered     | qwen35_iconicity_bipolar_random
Gemma 3 27B   | AoA                 | gemma327_aoa_ordered                 | gemma327_aoa_random
Gemma 3 27B   | Imageability        | gemma327_img_ordered                 | gemma327_img_random
Gemma 3 27B   | Iconicity (1-11)    | gemma327_iconicity_ordered           | gemma327_iconicity_random
Gemma 3 27B   | Iconicity (bipolar) | gemma327_iconicity_bipolar_ordered   | gemma327_iconicity_bipolar_random
Qwen 3 30B    | AoA                 | qwen330_aoa_ordered                  | qwen330_aoa_random
Qwen 3 30B    | Imageability        | qwen330_img_ordered                  | qwen330_img_random
Qwen 3 30B    | Iconicity (1-11)    | qwen330_iconicity_ordered            | qwen330_iconicity_random
Qwen 3 30B    | Iconicity (bipolar) | qwen330_iconicity_bipolar_ordered    | qwen330_iconicity_bipolar_random
Llama 3.3 70B | AoA                 | llama_aoa_ordered                    | llama_aoa_random
Llama 3.3 70B | Imageability        | llama_img_ordered                    | llama_img_random
Llama 3.3 70B | Iconicity (1-11)    | llama_iconicity_ordered              | llama_iconicity_random
Llama 3.3 70B | Iconicity (bipolar) | llama_iconicity_bipolar_ordered      | llama_iconicity_bipolar_random
GPT-4o mini   | AoA                 | gpt4omini_aoa_ordered                | gpt4omini_aoa_random
GPT-4o mini   | Imageability        | gpt4omini_img_ordered                | gpt4omini_img_random
GPT-4o mini   | Iconicity (1-11)    | gpt4omini_iconicity_ordered          | gpt4omini_iconicity_random
GPT-4o mini   | Iconicity (bipolar) | gpt4omini_iconicity_bipolar_ordered  | gpt4omini_iconicity_bipolar_random
")

# 1-11 mean and converted bipolar mean (sheet "all_ratings_analyse_ready")
scales <- read.table(header = TRUE, stringsAsFactors = FALSE, sep = "|", strip.white = TRUE, text = "
model         | normal                     | bipolar
Gemma 4 31B   | gemma431b_iconicity_mean   | gemma431b_iconicity_bipolar_converted
Qwen 3.5 397B | qwen35_iconicity_mean      | qwen35_iconicity_bipolar_converted
Gemma 3 27B   | gemma327_iconicity_mean    | gemma327b_iconicity_bipolar_converted
Qwen 3 30B    | qwen330_iconicity_mean     | qwen330_iconicity_bipolar_converted
Llama 3.3 70B | llama_iconicity_mean       | llama_iconicity_bipolar_converted
GPT-4o mini   | gpt4omini_iconicity_mean   | gpt4omini_iconicity_bipolar_converted
")

# ---- Table F1 -----------------------------------------------------------------
raw <- as.data.frame(read_xlsx(path, sheet = "all_ratings", na = c("", "NA"), guess_max = 5000))
miss <- setdiff(c(pairs$ordered, pairs$random), names(raw))
if (length(miss)) stop("Columns not found in sheet all_ratings: ", paste(miss, collapse = ", "))

F1 <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
  o <- to_num(raw[[pairs$ordered[i]]]); r <- to_num(raw[[pairs$random[i]]])
  ok <- !is.na(o) & !is.na(r); d <- o[ok] - r[ok]
  data.frame(model = pairs$model[i], measure = pairs$measure[i],
             n = sum(ok), ord_na = sum(is.na(o)), rand_na = sum(is.na(r)),
             pearson_r = cor(o[ok], r[ok]), icc_a1 = icc_a1(o[ok], r[ok]),
             delta_m = mean(d), delta_sd = sd(d), stringsAsFactors = FALSE)
}))

F1_fmt <- data.frame(
  Model = ifelse(duplicated(F1$model), "", F1$model), Measure = F1$measure,
  N = F1$n, `Ord. NA` = F1$ord_na, `Rand. NA` = F1$rand_na,
  r = f3(F1$pearson_r), `ICC(A,1)` = f3(F1$icc_a1),
  `ΔM` = sub("^-", "−", sub("^-0\\.00$", "0.00", f2(F1$delta_m))), `SDΔ` = f2(F1$delta_sd),
  check.names = FALSE, stringsAsFactors = FALSE)

# ---- Table F2 -----------------------------------------------------------------
wl <- as.data.frame(read_xlsx(path, sheet = "all_ratings_analyse_ready", na = c("", "NA"), guess_max = 5000))
miss <- setdiff(c(scales$normal, scales$bipolar), names(wl))
if (length(miss)) stop("Columns not found in sheet all_ratings_analyse_ready: ", paste(miss, collapse = ", "))

F2 <- do.call(rbind, lapply(seq_len(nrow(scales)), function(i) {
  a <- to_num(wl[[scales$normal[i]]]); b <- to_num(wl[[scales$bipolar[i]]])
  ok <- !is.na(a) & !is.na(b)
  data.frame(model = scales$model[i], n = sum(ok),
             pearson_r = cor(a[ok], b[ok]),
             spearman_rho = cor(a[ok], b[ok], method = "spearman"),
             stringsAsFactors = FALSE)
}))

F2_fmt <- data.frame(
  Model = F2$model, N = F2$n, r = f3(F2$pearson_r), `ρ` = f3(F2$spearman_rho),
  check.names = FALSE, stringsAsFactors = FALSE)

# ---- save + print --------------------------------------------------------------
dir.create("output/appendix_F", recursive = TRUE, showWarnings = FALSE)
write_xlsx(list(F1_formatted = F1_fmt, F2_formatted = F2_fmt, F1_raw = F1, F2_raw = F2),
           "output/appendix_F/appendix_F_tables.xlsx")
cat("\n=== Table F1 ===\n"); print(F1_fmt, row.names = FALSE)
cat("\n=== Table F2 ===\n"); print(F2_fmt, row.names = FALSE)
cat("\nSaved output/appendix_F/appendix_F_tables.xlsx\n")
