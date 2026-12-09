# =============================================================================
# Step 05g: item-level regression (robustness check for RQ2: does aggregating
# over participants change the conclusions of the trial-level model in 05e?)
# (based on the earlier item_level_regression.R; run from the repo top folder)
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials")
# Output: output/rq2_item_level/item_level_regression_<covariates>.xlsx
#
# Model (OLS, one row per word, as before):
#   human mean iconicity ~ word class + Zipf + AoA + imageability
# Reports: coefficients with 95% CI, VIF, partial R2 per term (manual, as before),
#          AoA-imageability correlation.
# Covariates: Gemma 4 (as in the main RQ2 model) and Qwen3.5 (robustness check).
# Predictors are z-scored across words; noun is the reference class.
# =============================================================================

for (p in c("readxl", "dplyr", "stringr", "stringi", "car", "broom", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringr); library(stringi); library(car); library(broom); library(writexl)

in_file <- "data/processed/trial_level_full.xlsx"
out_dir <- "output/rq2_item_level"
covariate_sets <- list(
  gemma4_covariates = c("gemma431_aoa_mean", "gemma431b_img_mean"),   # as in the main RQ2 model
  qwen35_covariates = c("qwen35_aoa_mean",   "qwen35_img_mean")       # robustness check
)

to_num <- function(x) if (is.numeric(x)) x else suppressWarnings(as.numeric(str_replace_all(as.character(x), ",", ".")))
cat_of <- function(x) {
  x <- tolower(as.character(x))
  case_when(str_detect(x, "ono") ~ "onomatopoeia", str_detect(x, "adj") ~ "adjective",
            str_detect(x, "adv") ~ "adverb", str_detect(x, "noun") ~ "noun",
            str_detect(x, "verb") ~ "verb", TRUE ~ NA_character_)
}

# partial R2 per term = (SSE_reduced - SSE_full) / SSE_reduced  (same as the earlier script)
partial_r2 <- function(m) {
  dat <- m$model; resp <- all.vars(formula(m))[1]
  terms_full <- attr(terms(m), "term.labels"); sse_full <- sum(resid(m)^2)
  bind_rows(lapply(terms_full, function(t) {
    m_red <- lm(reformulate(setdiff(terms_full, t), response = resp), data = dat)
    sse_red <- sum(resid(m_red)^2)
    data.frame(term = t, partial_R2 = (sse_red - sse_full) / sse_red)
  })) %>% arrange(desc(partial_R2))
}

trials <- read_excel(in_file, sheet = "trials", na = c(""), guess_max = 50000) %>%
  mutate(rating = to_num(rating),
         word_key = stri_trans_tolower(stri_trans_nfc(str_squish(as.character(word))), locale = "tr_TR"))

words <- trials %>%
  group_by(word_key) %>%
  summarise(WordClass = first(cat_of(`Word class`)), Zipf = first(to_num(`Zipf value`)),
            across(all_of(unname(unlist(covariate_sets))), ~ first(to_num(.x))), .groups = "drop") %>%
  left_join(trials %>% filter(!is.na(rating), rating >= 1, rating <= 11) %>%
              group_by(word_key) %>% summarise(human = mean(rating), .groups = "drop"), by = "word_key") %>%
  mutate(WordClass = factor(WordClass, levels = c("noun", "verb", "adjective", "adverb", "onomatopoeia")))

run_item <- function(label, aoa_col, img_col) {
  cat("\n=====================================================\n",
      "Item-level regression | covariates:", label, "(", aoa_col, "+", img_col, ")\n",
      "=====================================================\n")
  d <- words %>%
    transmute(word_key, WordClass, human, Zipf, AoA = .data[[aoa_col]], Img = .data[[img_col]]) %>%
    filter(complete.cases(.)) %>%
    mutate(Zipf_z = as.numeric(scale(Zipf)), AoA_z = as.numeric(scale(AoA)), Img_z = as.numeric(scale(Img)))
  cat("Words:", nrow(d), "| excluded:", paste(setdiff(words$word_key, d$word_key), collapse = ", "), "\n")
  cat("AoA-imageability correlation: r =", round(cor(d$AoA_z, d$Img_z), 3), "\n")

  m <- lm(human ~ WordClass + Zipf_z + AoA_z + Img_z, data = d)
  s <- summary(m)
  fit <- data.frame(n = nrow(d), R2 = s$r.squared, adj_R2 = s$adj.r.squared,
                    F = s$fstatistic[[1]], df1 = s$fstatistic[[2]], df2 = s$fstatistic[[3]],
                    p = pf(s$fstatistic[[1]], s$fstatistic[[2]], s$fstatistic[[3]], lower.tail = FALSE))
  coefs <- broom::tidy(m, conf.int = TRUE)
  vif   <- as.data.frame(car::vif(m)); vif <- cbind(term = rownames(vif), vif); rownames(vif) <- NULL
  pr2   <- partial_r2(m)
  wc    <- as.data.frame(car::Anova(m, type = 2)); wc <- cbind(term = rownames(wc), wc); rownames(wc) <- NULL

  cat("\n--- Model fit ---\n"); print(fit, digits = 3)
  cat("\n--- Coefficients ---\n"); print(as.data.frame(coefs), digits = 3)
  cat("\n--- Type II tests ---\n"); print(wc, digits = 3)
  cat("\n--- VIF ---\n"); print(vif, digits = 3)
  cat("\n--- Partial R2 ---\n"); print(pr2, digits = 3)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(out_dir, paste0("item_level_regression_", label, ".xlsx"))
  write_xlsx(list(fit = fit, coefficients = coefs, type2_tests = wc, vif = vif, partial_r2 = pr2), out)
  cat("\nSaved", out, "\n")
}

for (nm in names(covariate_sets)) run_item(nm, covariate_sets[[nm]][1], covariate_sets[[nm]][2])
