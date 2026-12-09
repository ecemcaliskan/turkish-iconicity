# Bridging Minds and Models in an Understudied Language

Code and LLM outputs for Çalışkan et al.: human and LLM iconicity ratings for Turkish words.

**Status:** work in progress. The pipeline is being added step by step.

## Pipeline

| Step | Folder | What it does |
|---|---|---|
| 00 | `code/00_pseudonymise/` | Replaces participant codes with pseudocodes (needs the original files; run by the authors only) |
| 01 | `code/01_cleaning/` | Cleans each PsyToolkit block |
| 02 | `code/02_frequency/` | Adds word frequency (SON CORPUS) and fills in missing values |
| 03 | `code/03_llm_ratings/` | Collects LLM ratings and parses the raw outputs |
| 04 | `code/04_merge/` | Merges blocks, frequency and LLM ratings into one trial-level file |
| 05 | `code/05_analysis/` | Descriptives, reliability, analyses |
