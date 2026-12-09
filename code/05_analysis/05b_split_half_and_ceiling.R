# =============================================================================
# Split-half reliability of human iconicity + noise ceiling + ceiling-normalized
# human-LLM correlations (new models)
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials"; made by step 04)
# Output: output/split_half/split_half_and_ceiling.xlsx  (sheets: reliability, ceiling_normalized)
#
# The split-half function is the same as in the earlier script (5,000 random splits,
# Spearman, Spearman-Brown, ceiling = sqrt(r_SB), percentile CIs). Because the rows of
# the new trial file may be in a different order, the estimates can differ from the
# old ones in the third decimal even with the same seed.
#
# New: the Spearman correlations with the human word means and their BCa bootstrap
# CIs are computed here (no more hard-coded values), for every model column listed.
# =============================================================================

for (p in c("readxl", "dplyr", "tidyr", "stringi", "boot", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringi); library(boot); library(writexl)

trials <- read_excel("data/processed/trial_level_full.xlsx", sheet = "trials", na = c(""), guess_max = 50000)

# Turkish-safe word key, so "Ilık"/"ılık" or stray spaces are one word
trials <- trials %>%
  mutate(word = stri_trans_tolower(stri_trans_nfc(trimws(as.character(word))), locale = "tr_TR"),
         rating = suppressWarnings(as.numeric(rating))) %>%
  filter(!is.na(rating), rating >= 1, rating <= 11)

# sanity check: should be 37,739 trials and 897 words
print(trials %>% summarise(n_rows = n(), n_words = n_distinct(word),
                           mean_trials_per_word = n() / n_distinct(word)))

# ---- 1) split-half reliability (unchanged function) ---------------------------
split_half_reliability <- function(df_trials, word_col = "word", rating_col = "rating",
                                   B = 2000, method = "spearman", seed = 123) {
  set.seed(seed)
  w <- rlang::sym(word_col); r <- rlang::sym(rating_col)
  dat <- df_trials %>%
    select(!!w, !!r) %>%
    filter(!is.na(!!w), !is.na(!!r)) %>%
    mutate(word = as.character(!!w), rating = as.numeric(!!r)) %>%
    select(word, rating)

  r_half <- numeric(B)
  for (b in seq_len(B)) {
    tmp <- dat %>%
      group_by(word) %>%
      mutate(split = sample(rep(c("A", "B"), length.out = n()))) %>%
      ungroup()
    means <- tmp %>%
      group_by(word, split) %>%
      summarise(m = mean(rating), .groups = "drop") %>%
      tidyr::pivot_wider(names_from = split, values_from = m) %>%
      filter(complete.cases(A, B))
    r_half[b] <- suppressWarnings(cor(means$A, means$B, method = method))
    if (b %% 500 == 0) cat("split", b, "of", B, "\n")
  }
  r_sb <- (2 * r_half) / (1 + r_half)
  ceiling <- sqrt(r_sb)
  list(method = method, B = B,
       r_half_mean = mean(r_half, na.rm = TRUE),
       r_sb_mean = mean(r_sb, na.rm = TRUE),
       r_sb_ci = quantile(r_sb, probs = c(.025, .975), na.rm = TRUE),
       ceiling_mean = mean(ceiling, na.rm = TRUE),
       ceiling_ci = quantile(ceiling, probs = c(.025, .975), na.rm = TRUE))
}

rel <- split_half_reliability(trials, B = 5000, method = "spearman")   # takes a few minutes
print(rel)

# ---- 2) word-level human means + model ratings ---------------------------------
# primary models first; the rest are for Appendix H
model_cols <- c(
  "Gemma 4 31B (1-11)"      = "gemma431b_iconicity_mean",
  "Gemma 4 31B (bipolar)"   = "gemma431b_iconicity_bipolar_converted",
  "Qwen 3.5 397B (1-11)"    = "qwen35_iconicity_mean",
  "Qwen 3.5 397B (bipolar)" = "qwen35_iconicity_bipolar_converted",
  "Gemma 3 27B (1-11)"      = "gemma327_iconicity_mean",
  "Gemma 3 27B (bipolar)"   = "gemma327b_iconicity_bipolar_converted",
  "Qwen 3 30B (1-11)"       = "qwen330_iconicity_mean",
  "Qwen 3 30B (bipolar)"    = "qwen330_iconicity_bipolar_converted",
  "Llama 3.3 70B (1-11)"    = "llama_iconicity_mean",
  "Llama 3.3 70B (bipolar)" = "llama_iconicity_bipolar_converted",
  "GPT-4o mini (1-11)"      = "gpt4omini_iconicity_mean",
  "GPT-4o mini (bipolar)"   = "gpt4omini_iconicity_bipolar_converted"
)
miss <- setdiff(model_cols, names(trials))
if (length(miss)) stop("Columns not found in trial file: ", paste(miss, collapse = ", "))

words <- trials %>%
  group_by(word) %>%
  summarise(human = mean(rating),
            across(all_of(unname(model_cols)), ~ first(suppressWarnings(as.numeric(.x)))),
            .groups = "drop")

# ---- 3) Spearman rho + BCa bootstrap CI, ceiling-normalized ---------------------
ratio_ci <- function(num_ci, denom_ci) {      # conservative: low/high-ceiling, high/low-ceiling
  c(low = num_ci[1] / denom_ci[2], high = num_ci[2] / denom_ci[1])
}
ceil_ci <- as.numeric(rel$ceiling_ci)

res <- lapply(names(model_cols), function(lbl) {
  d <- words %>% select(human, m = all_of(model_cols[[lbl]])) %>% filter(!is.na(human), !is.na(m))
  rho <- cor(d$human, d$m, method = "spearman")
  set.seed(2026)
  bt <- boot(d, function(x, i) cor(x$human[i], x$m[i], method = "spearman"), R = 10000)
  ci <- boot.ci(bt, type = "bca")$bca[4:5]
  rci <- ratio_ci(ci, ceil_ci)
  data.frame(model = lbl, n = nrow(d), rho = rho, rho_ci_low = ci[1], rho_ci_high = ci[2],
             ratio = rho / rel$ceiling_mean, ratio_ci_low = rci[["low"]], ratio_ci_high = rci[["high"]],
             pct = 100 * rho / rel$ceiling_mean, pct_ci_low = 100 * rci[["low"]], pct_ci_high = 100 * rci[["high"]],
             stringsAsFactors = FALSE)
})
out <- do.call(rbind, res)

rel_tab <- data.frame(
  statistic = c("rho half-sample (mean)", "r_SB (mean)", "r_SB 95% CI low", "r_SB 95% CI high",
                "ceiling sqrt(r_SB) (mean)", "ceiling 95% CI low", "ceiling 95% CI high", "splits"),
  value = c(rel$r_half_mean, rel$r_sb_mean, rel$r_sb_ci[1], rel$r_sb_ci[2],
            rel$ceiling_mean, rel$ceiling_ci[1], rel$ceiling_ci[2], rel$B))

out_fmt <- out %>% mutate(across(c(rho, rho_ci_low, rho_ci_high, ratio, ratio_ci_low, ratio_ci_high), ~ round(.x, 3)),
                          across(starts_with("pct"), ~ round(.x, 1)))

cat("\n=== Reliability ===\n"); print(rel_tab, row.names = FALSE)
cat("\n=== Ceiling-normalized Spearman correlations ===\n"); print(out_fmt, row.names = FALSE)
dir.create("output/split_half", recursive = TRUE, showWarnings = FALSE)
write_xlsx(list(reliability = rel_tab, ceiling_normalized = out_fmt), "output/split_half/split_half_and_ceiling.xlsx")
cat("\nSaved output/split_half/split_half_and_ceiling.xlsx\n")
