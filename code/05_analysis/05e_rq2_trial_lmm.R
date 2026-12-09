# =============================================================================
# Step 05e: RQ2 - trial-level linear mixed model of human iconicity ratings
# (based on the earlier Trial_level_mixed.R; run from the repo top folder)
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials")
# Output: output/rq2/rq2_trial_lmm_<covariates>.xlsx
#
# Model sequence (fitted with ML, as before):
#   m0: rating ~ 1                                          + (1 | person) + (1 | word)
#   m1: rating ~ word class + Zipf + AoA + imageability     + (1 | person) + (1 | word)
#   m2: m1 + random Zipf slope by person                    (1 + Zipf | person)
# The final model (m2 if it improves on m1 and is not singular, else m1) is refitted
# with REML. Fixed effects: Satterthwaite df (lmerTest). Word-class comparisons:
# estimated marginal means, omnibus test, all pairwise comparisons with Tukey.
#
# Changes from the earlier script (agreed):
#   - person = participant code, else session (the same 238 people as in the descriptives)
#   - covariates: Gemma 4 AoA/imageability (main analysis); Qwen3.5 (robustness check)
#   - Zipf, AoA and imageability are z-scored across words (one value per word)
# =============================================================================

for (p in c("readxl", "dplyr", "stringr", "stringi", "lme4", "lmerTest", "emmeans", "performance", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringr); library(stringi)
library(lme4); library(lmerTest); library(emmeans); library(writexl)

# ---- settings -----------------------------------------------------------------
in_file <- "data/processed/trial_level_full.xlsx"
out_dir <- "output/rq2"
covariate_sets <- list(                       # name = c(AoA column, imageability column)
  gemma4_covariates = c("gemma431_aoa_mean", "gemma431b_img_mean"),   # main analysis
  qwen35_covariates = c("qwen35_aoa_mean",   "qwen35_img_mean")      # robustness check
)
emm_options(lmer.df = "satterthwaite", lmerTest.limit = 1e5)   # Satterthwaite df also for EMMs

# ---- data -----------------------------------------------------------------------
to_num <- function(x) if (is.numeric(x)) x else suppressWarnings(as.numeric(str_replace_all(as.character(x), ",", ".")))
cat_of <- function(x) {
  x <- tolower(as.character(x))
  case_when(str_detect(x, "ono") ~ "onomatopoeia", str_detect(x, "adj") ~ "adjective",
            str_detect(x, "adv") ~ "adverb", str_detect(x, "noun") ~ "noun",
            str_detect(x, "verb") ~ "verb", TRUE ~ NA_character_)
}

trials <- read_excel(in_file, sheet = "trials", na = c(""), guess_max = 50000)
need <- unique(c("rating", "word", "Word class", "Zipf value", "participant", "participant_code", unlist(covariate_sets)))
miss <- setdiff(need, names(trials))
if (length(miss)) stop("Columns not found: ", paste(miss, collapse = ", "),
                       "\nAoA/img columns in the file: ",
                       paste(grep("(aoa|img).*mean", names(trials), value = TRUE), collapse = ", "))

trials <- trials %>%
  mutate(rating = to_num(rating),
         word_key = stri_trans_tolower(stri_trans_nfc(str_squish(as.character(word))), locale = "tr_TR"),
         code = na_if(str_trim(as.character(participant_code)), ""),
         person = factor(ifelse(!is.na(code), paste0("CODE:", code), paste0("SESSION:", participant))),
         WordClass = factor(cat_of(`Word class`),
                            levels = c("noun", "verb", "adjective", "adverb", "onomatopoeia"))) %>%
  filter(!is.na(rating), rating >= 1, rating <= 11)

# ---- one run per covariate set ----------------------------------------------
run_rq2 <- function(label, aoa_col, img_col) {
  cat("\n=====================================================\n",
      "RQ2 trial-level LMM | covariates:", label, "(", aoa_col, "+", img_col, ")\n",
      "=====================================================\n")

  # covariates: one value per word, z-scored across words
  words <- trials %>%
    group_by(word_key) %>%
    summarise(Zipf = first(to_num(`Zipf value`)), AoA = first(to_num(.data[[aoa_col]])),
              Img = first(to_num(.data[[img_col]])), .groups = "drop") %>%
    filter(!is.na(Zipf), !is.na(AoA), !is.na(Img)) %>%
    mutate(Zipf_z = as.numeric(scale(Zipf)), AoA_z = as.numeric(scale(AoA)), Img_z = as.numeric(scale(Img)))

  d <- trials %>%
    inner_join(words %>% select(word_key, Zipf_z, AoA_z, Img_z), by = "word_key") %>%
    filter(!is.na(WordClass)) %>%
    mutate(word = factor(word_key))

  excluded <- setdiff(unique(trials$word_key), unique(d$word_key))
  cat("Trials:", nrow(d), "| people:", nlevels(droplevels(d$person)), "| words:", nlevels(d$word),
      "| words excluded (missing covariate):", if (length(excluded)) paste(excluded, collapse = ", ") else "none", "\n")
  cat("AoA-imageability correlation across words: r =", round(cor(words$AoA_z, words$Img_z), 3), "\n")

  ctrl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  m0 <- lme4::lmer(rating ~ 1 + (1 | person) + (1 | word), data = d, REML = FALSE, control = ctrl)
  m1 <- lme4::lmer(rating ~ WordClass + Zipf_z + AoA_z + Img_z + (1 | person) + (1 | word),
                   data = d, REML = FALSE, control = ctrl)
  m2 <- lme4::lmer(rating ~ WordClass + Zipf_z + AoA_z + Img_z + (1 + Zipf_z | person) + (1 | word),
                   data = d, REML = FALSE, control = ctrl)

  cmp <- as.data.frame(anova(m0, m1, m2))
  cmp <- cbind(model = rownames(cmp), cmp); rownames(cmp) <- NULL
  cat("\n--- Model comparison (ML) ---\n"); print(cmp)
  cat("Singular fit: m1 =", isSingular(m1), "| m2 =", isSingular(m2), "\n")

  use_m2 <- isTRUE(cmp$`Pr(>Chisq)`[cmp$model == "m2"] < .05) && !isSingular(m2)
  final_formula <- formula(if (use_m2) m2 else m1)
  cat("Final model:", if (use_m2) "m2 (with Zipf slope by person)" else "m1", "\n")

  final <- lmerTest::lmer(final_formula, data = d, REML = TRUE, control = ctrl)

  fe <- as.data.frame(coef(summary(final)))
  fe <- cbind(term = rownames(fe), fe); rownames(fe) <- NULL
  ci <- confint(final, method = "Wald", parm = "beta_")
  fe$CI_low <- ci[fe$term, 1]; fe$CI_high <- ci[fe$term, 2]
  cat("\n--- Fixed effects (REML, Satterthwaite df) ---\n"); print(fe, digits = 3)

  re <- as.data.frame(VarCorr(final))
  cat("\n--- Random effects ---\n"); print(re, digits = 3)

  r2_raw <- performance::r2_nakagawa(final)
  r2 <- data.frame(R2_marginal = unname(r2_raw$R2_marginal), R2_conditional = unname(r2_raw$R2_conditional))
  cat("\n--- R2 (Nakagawa) ---\n"); print(r2)

  emm   <- emmeans(final, ~ WordClass)
  omni  <- as.data.frame(joint_tests(final))
  pw    <- as.data.frame(summary(pairs(emm, adjust = "tukey"), infer = TRUE))
  cat("\n--- Omnibus tests ---\n"); print(omni)
  cat("\n--- Estimated marginal means: word class ---\n"); print(as.data.frame(emm), digits = 3)
  cat("\n--- Pairwise word-class comparisons (Tukey) ---\n"); print(pw, digits = 3)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(out_dir, paste0("rq2_trial_lmm_", label, ".xlsx"))
  write_xlsx(list(
    info = data.frame(item = c("covariates", "final model", "trials", "people", "words", "words excluded"),
                      value = c(paste(aoa_col, img_col, sep = " + "), deparse(final_formula, width.cutoff = 500),
                                nrow(d), nlevels(droplevels(d$person)), nlevels(d$word),
                                if (length(excluded)) paste(excluded, collapse = ", ") else "none")),
    model_comparison = cmp, fixed_effects = fe, random_effects = re, r2_nakagawa = r2,
    omnibus = omni, emmeans_wordclass = as.data.frame(emm), pairwise_tukey = pw), out)
  cat("\nSaved", out, "\n")
  invisible(final)
}

for (nm in names(covariate_sets)) run_rq2(nm, covariate_sets[[nm]][1], covariate_sets[[nm]][2])
