# Bridging Minds and Models in an Understudied Language

Code and LLM outputs for Çalışkan et al.: human and LLM iconicity ratings for Turkish words.

**Status:** work in progress. The pipeline is being added step by step.

## Pipeline

| Step | Folder | What it does |
|---|---|---|
| 01 | `code/01_cleaning/` | Cleans each PsyToolkit block |
| 02 | `code/02_missing_check/` | Missing-word checks and frequency fixes |
| 04 | `code/04_llm_ratings/` | Collects LLM ratings and parses the raw outputs |
| 05 | `code/05_merge/` | Merges blocks, frequency and LLM ratings into one trial-level file |
| 06 | `code/06_analysis/` | Descriptives, reliability, analyses |
