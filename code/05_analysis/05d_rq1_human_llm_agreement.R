# =============================================================================
# RQ1: Human-LLM agreement on iconicity (word level), all models, both instructions
#
# Input : data/processed/trial_level_full.xlsx (sheet "trials"); run from the repo top folder
# Output: output/rq1/rq1_human_llm_agreement.xlsx
#   correlations  : N, Pearson r [95% CI], t(df), p; Spearman rho [BCa 95% CI], p
#   distribution  : % of words at the model's most frequent rating, number of distinct values
#   paired        : mean difference (LLM - human) [95% CI], t(df), p, d_z; Wilcoxon V, p
#
# Spearman BCa CIs use the same seed and resamples as split_half_and_ceiling.R,
# so the two scripts give identical rho CIs.
# =============================================================================

for (p in c("readxl", "dplyr", "stringi", "boot", "writexl")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(readxl); library(dplyr); library(stringi); library(boot); library(writexl)

INCLUDE_KENDALL <- FALSE   # TRUE adds Kendall's tau with BCa CI (as in the earlier script)

trials <- read_excel("data/processed/trial_level_full.xlsx", sheet = "trials", na = c(""), guess_max = 50000) %>%
  mutate(word = stri_trans_tolower(stri_trans_nfc(trimws(as.character(word))), locale = "tr_TR"),
         rating = suppressWarnings(as.numeric(rating))) %>%
  filter(!is.na(rating), rating >= 1, rating <= 11)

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

# BCa CI; falls back to percentile if BCa cannot be computed (as in the earlier script)
boot_ci <- function(bt) {
  ci <- tryCatch(boot.ci(bt, type = "bca")$bca[4:5], error = function(e) NULL)
  if (is.null(ci)) ci <- boot.ci(bt, type = "perc")$percent[4:5]
  ci
}

res <- lapply(names(model_cols), function(lbl) {
  d <- words %>% select(human, m = all_of(model_cols[[lbl]])) %>% filter(!is.na(human), !is.na(m))
  n <- nrow(d)

  # correlations
  pr <- cor.test(d$m, d$human, method = "pearson")
  sp <- suppressWarnings(cor.test(d$m, d$human, method = "spearman", exact = FALSE))
  set.seed(2026)
  bt <- boot(d, function(x, i) cor(x$human[i], x$m[i], method = "spearman"), R = 10000)
  sci <- boot_ci(bt)

  kd <- NULL
  if (INCLUDE_KENDALL) {
    kt <- suppressWarnings(cor.test(d$m, d$human, method = "kendall", exact = FALSE))
    set.seed(2026)
    kb <- boot(d, function(x, i) cor(x$human[i], x$m[i], method = "kendall"), R = 10000)
    kd <- data.frame(kendall_tau = unname(kt$estimate), tau_ci_low = boot_ci(kb)[1],
                     tau_ci_high = boot_ci(kb)[2], tau_p = kt$p.value)
  }

  # distribution of the model ratings (word-level means; half values come from averaging passes)
  tab <- table(d$m)

  # paired comparison LLM - human
  diff <- d$m - d$human
  tt <- t.test(d$m, d$human, paired = TRUE)
  wx <- suppressWarnings(wilcox.test(d$m, d$human, paired = TRUE, exact = FALSE))

  row <- data.frame(
    model = lbl, n = n,
    mean_human = mean(d$human), mean_llm = mean(d$m),
    pearson_r = unname(pr$estimate), r_ci_low = pr$conf.int[1], r_ci_high = pr$conf.int[2],
    r_t = unname(pr$statistic), r_df = unname(pr$parameter), r_p = pr$p.value,
    spearman_rho = unname(sp$estimate), rho_ci_low = sci[1], rho_ci_high = sci[2], rho_p = sp$p.value,
    modal_value = as.numeric(names(tab)[which.max(tab)]),
    pct_at_modal = 100 * max(tab) / n, n_distinct_values = length(tab),
    mean_diff = mean(diff), diff_ci_low = tt$conf.int[1], diff_ci_high = tt$conf.int[2],
    t = unname(tt$statistic), t_df = unname(tt$parameter), t_p = tt$p.value,
    sd_diff = sd(diff), d_z = mean(diff) / sd(diff),
    wilcoxon_V = unname(wx$statistic), wilcoxon_p = wx$p.value,
    stringsAsFactors = FALSE)
  if (!is.null(kd)) row <- cbind(row, kd)
  row
})
out <- do.call(rbind, res)

# ---- readable APA-style lines ----------------------------------------------------
f2 <- function(x, d = 3) sub("^(-?)0\\.", "\\1.", sprintf(paste0("%.", d, "f"), x))
fp <- function(p) ifelse(p < .001, "p < .001", paste0("p = ", f2(p)))
apa <- data.frame(
  model = out$model,
  correlation = sprintf("Pearson r = %s, 95%% CI [%s, %s], t(%d) = %.2f, %s; Spearman rho = %s, %s, 95%% BCa CI [%s, %s]",
                        f2(out$pearson_r), f2(out$r_ci_low), f2(out$r_ci_high), as.integer(out$r_df), out$r_t, fp(out$r_p),
                        f2(out$spearman_rho), fp(out$rho_p), f2(out$rho_ci_low), f2(out$rho_ci_high)),
  paired = sprintf("mean difference (LLM - human) = %s, 95%% CI [%s, %s], t(%d) = %.2f, %s, d_z = %s; Wilcoxon %s",
                   sprintf("%.3f", out$mean_diff), sprintf("%.3f", out$diff_ci_low), sprintf("%.3f", out$diff_ci_high),
                   as.integer(out$t_df), out$t, fp(out$t_p), sprintf("%.2f", out$d_z), fp(out$wilcoxon_p)),
  distribution = sprintf("%.1f%% of words at %s; %d distinct values",
                         out$pct_at_modal, format(out$modal_value), out$n_distinct_values),
  stringsAsFactors = FALSE)

dir.create("output/rq1", recursive = TRUE, showWarnings = FALSE)
write_xlsx(list(apa_lines = apa, full_results = out), "output/rq1/rq1_human_llm_agreement.xlsx")
for (i in seq_len(nrow(apa))) {
  cat("\n--", apa$model[i], "--\n", apa$correlation[i], "\n", apa$paired[i], "\n", apa$distribution[i], "\n")
}
cat("\nSaved output/rq1/rq1_human_llm_agreement.xlsx\n")
