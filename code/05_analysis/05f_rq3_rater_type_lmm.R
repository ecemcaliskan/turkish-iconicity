# =============================================================================
# Step 05f: RQ3 - word-level mixed models, human vs LLM iconicity (rater type)
# (based on the earlier Difference_score_model.R / rater_type_mixed_*.R;
#  run from the repo top folder)
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials")
# Output: output/rq3/rq3_<run>.xlsx   one file per run
#         output/rq3/rq3_summary.xlsx planned contrasts and slope differences, all runs
#
# Data: one row per word and rater (human mean, LLM rating) -> 2 rows per word.
# Model (as before):
#   iconicity ~ Zipf + rater * word class + rater * AoA + rater * imageability + (1 | word)
#   REML; Satterthwaite df (lmerTest), as in step 05e.
# Planned contrasts: LLM - human within each word class, Holm across the 5 contrasts.
# Slopes of AoA and imageability per rater, and their difference (rater interaction).
#
# Runs (agreed design: main analyses pair a model's iconicity with the OTHER
# model's AoA/imageability; same-model covariates are a robustness check):
#   main        Gemma 4 (1-11)      + Qwen3.5 covariates
#   main        Qwen3.5 (1-11)      + Gemma 4 covariates
#   main        Qwen3.5 (bipolar)   + Gemma 4 covariates
#   robustness  the same three with same-model covariates
#   robustness  Gemma 3, Qwen3 30B, Llama 3.3, GPT-4o mini (1-11) + Gemma 4 covariates
# =============================================================================

for (p in c("readxl", "dplyr", "tidyr", "stringr", "stringi", "lme4", "lmerTest", "emmeans", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(tidyr); library(stringr); library(stringi)
library(lme4); library(lmerTest); library(emmeans); library(writexl)

# ---- settings -----------------------------------------------------------------
in_file <- "data/processed/trial_level_full.xlsx"
out_dir <- "output/rq3"
emm_options(lmer.df = "satterthwaite", lmerTest.limit = 1e5)

cov <- list(gemma4 = c(aoa = "gemma431_aoa_mean", img = "gemma431b_img_mean"),
            qwen35 = c(aoa = "qwen35_aoa_mean",   img = "qwen35_img_mean"))

runs <- read.table(header = TRUE, sep = "|", strip.white = TRUE, stringsAsFactors = FALSE, text = "
run                          | role       | llm_label          | llm_col                            | covariates
gemma4_icon_qwen35_cov       | main       | Gemma 4 (1-11)     | gemma431b_iconicity_mean           | qwen35
qwen35_icon_gemma4_cov       | main       | Qwen3.5 (1-11)     | qwen35_iconicity_mean              | gemma4
qwen35bip_icon_gemma4_cov    | main       | Qwen3.5 (bipolar)  | qwen35_iconicity_bipolar_converted | gemma4
gemma4_icon_gemma4_cov       | robustness | Gemma 4 (1-11)     | gemma431b_iconicity_mean           | gemma4
qwen35_icon_qwen35_cov       | robustness | Qwen3.5 (1-11)     | qwen35_iconicity_mean              | qwen35
qwen35bip_icon_qwen35_cov    | robustness | Qwen3.5 (bipolar)  | qwen35_iconicity_bipolar_converted | qwen35
gemma3_icon_gemma4_cov       | robustness | Gemma 3 27B (1-11) | gemma327_iconicity_mean            | gemma4
qwen330_icon_gemma4_cov      | robustness | Qwen3 30B (1-11)   | qwen330_iconicity_mean             | gemma4
llama_icon_gemma4_cov        | robustness | Llama 3.3 70B (1-11) | llama_iconicity_mean             | gemma4
gpt4omini_icon_gemma4_cov    | robustness | GPT-4o mini (1-11) | gpt4omini_iconicity_mean           | gemma4
")

# ---- data: one row per word -----------------------------------------------------
to_num <- function(x) if (is.numeric(x)) x else suppressWarnings(as.numeric(str_replace_all(as.character(x), ",", ".")))
cat_of <- function(x) {
  x <- tolower(as.character(x))
  case_when(str_detect(x, "ono") ~ "onomatopoeia", str_detect(x, "adj") ~ "adjective",
            str_detect(x, "adv") ~ "adverb", str_detect(x, "noun") ~ "noun",
            str_detect(x, "verb") ~ "verb", TRUE ~ NA_character_)
}

trials <- read_excel(in_file, sheet = "trials", na = c(""), guess_max = 50000)
need <- unique(c("rating", "word", "Word class", "Zipf value", runs$llm_col, unlist(cov)))
miss <- setdiff(need, names(trials))
if (length(miss)) stop("Columns not found: ", paste(miss, collapse = ", "))

trials <- trials %>%
  mutate(rating = to_num(rating),
         word_key = stri_trans_tolower(stri_trans_nfc(str_squish(as.character(word))), locale = "tr_TR"))

words <- trials %>%
  group_by(word_key) %>%
  summarise(word = first(word),
            WordClass = first(cat_of(`Word class`)),
            Zipf = first(to_num(`Zipf value`)),
            across(all_of(unique(c(runs$llm_col, unlist(cov)))), ~ first(to_num(.x))),
            .groups = "drop") %>%
  left_join(trials %>% filter(!is.na(rating), rating >= 1, rating <= 11) %>%
              group_by(word_key) %>% summarise(human = mean(rating), .groups = "drop"),
            by = "word_key") %>%
  mutate(WordClass = factor(WordClass, levels = c("noun", "verb", "adjective", "adverb", "onomatopoeia")))
cat("Words:", nrow(words), "\n")

# ---- one run --------------------------------------------------------------------
run_rq3 <- function(r) {
  aoa_col <- cov[[r$covariates]][["aoa"]]; img_col <- cov[[r$covariates]][["img"]]
  cat("\n=====================================================\n",
      "RQ3", r$role, "|", r$llm_label, "| covariates:", r$covariates, "(", aoa_col, "+", img_col, ")\n",
      "=====================================================\n")

  wide <- words %>%
    transmute(word_key, WordClass, Zipf, AoA = .data[[aoa_col]], Img = .data[[img_col]],
              human, llm = .data[[r$llm_col]]) %>%
    filter(complete.cases(.)) %>%
    mutate(Zipf_z = as.numeric(scale(Zipf)), AoA_z = as.numeric(scale(AoA)), Img_z = as.numeric(scale(Img)))
  excluded <- setdiff(words$word_key, wide$word_key)

  long <- wide %>%
    pivot_longer(c(human, llm), names_to = "rater", values_to = "iconicity") %>%
    mutate(rater = factor(rater, levels = c("human", "llm")), word = factor(word_key))
  cat("Words:", nrow(wide), "| rows:", nrow(long),
      "| words excluded (missing value):", if (length(excluded)) paste(excluded, collapse = ", ") else "none", "\n")

  m <- lmerTest::lmer(iconicity ~ Zipf_z + rater * WordClass + rater * AoA_z + rater * Img_z + (1 | word),
                      data = long, REML = TRUE)
  if (isSingular(m)) cat("WARNING: singular fit\n")

  fe <- as.data.frame(coef(summary(m))); fe <- cbind(term = rownames(fe), fe); rownames(fe) <- NULL
  ci <- confint(m, method = "Wald", parm = "beta_"); fe$CI_low <- ci[fe$term, 1]; fe$CI_high <- ci[fe$term, 2]
  omni <- as.data.frame(joint_tests(m))

  emm   <- emmeans(m, ~ rater | WordClass, at = list(AoA_z = 0, Img_z = 0, Zipf_z = 0))
  contr <- as.data.frame(summary(contrast(emm, method = list("llm - human" = c(-1, 1))),
                                 infer = TRUE, adjust = "none"))
  contr$p_holm <- p.adjust(contr$p.value, method = "holm")
  means <- as.data.frame(emmeans(m, ~ rater * WordClass, at = list(AoA_z = 0, Img_z = 0, Zipf_z = 0)))

  slopes <- bind_rows(
    as.data.frame(summary(emtrends(m, ~ rater, var = "AoA_z"), infer = TRUE)) %>% rename(slope = AoA_z.trend) %>% mutate(predictor = "AoA"),
    as.data.frame(summary(emtrends(m, ~ rater, var = "Img_z"), infer = TRUE)) %>% rename(slope = Img_z.trend) %>% mutate(predictor = "Imageability"))
  slope_diff <- fe %>% filter(term %in% c("raterllm:AoA_z", "raterllm:Img_z"))

  cat("\n--- Omnibus tests ---\n"); print(omni)
  cat("\n--- LLM - human within word class (Holm) ---\n"); print(contr, digits = 3)
  cat("\n--- Slopes per rater ---\n"); print(slopes, digits = 3)
  cat("\n--- Slope differences (LLM - human) ---\n"); print(slope_diff, digits = 3)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write_xlsx(list(
    info = data.frame(item = c("role", "LLM", "LLM column", "covariates", "words", "words excluded", "singular"),
                      value = c(r$role, r$llm_label, r$llm_col, paste(aoa_col, img_col, sep = " + "), nrow(wide),
                                if (length(excluded)) paste(excluded, collapse = ", ") else "none", isSingular(m))),
    fixed_effects = fe, omnibus = omni, contrasts_llm_minus_human = contr,
    emmeans_rater_by_class = means, slopes = slopes), file.path(out_dir, paste0("rq3_", r$run, ".xlsx")))

  list(contrasts = contr %>% transmute(run = r$run, role = r$role, llm = r$llm_label, covariates = r$covariates,
                                       WordClass, estimate, SE, df, t.ratio, p_holm, lower.CL, upper.CL),
       slopes = slope_diff %>% transmute(run = r$run, role = r$role, llm = r$llm_label, covariates = r$covariates,
                                         term, estimate = Estimate, SE = `Std. Error`, df, t = `t value`, p = `Pr(>|t|)`))
}

res <- lapply(seq_len(nrow(runs)), function(i) run_rq3(runs[i, ]))
write_xlsx(list(contrasts = bind_rows(lapply(res, `[[`, "contrasts")),
                slope_differences = bind_rows(lapply(res, `[[`, "slopes"))),
           file.path(out_dir, "rq3_summary.xlsx"))
cat("\nSaved", nrow(runs), "run files and", file.path(out_dir, "rq3_summary.xlsx"), "\n")
