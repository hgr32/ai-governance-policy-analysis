# Soft Ethics vs. Hard Regulation

A Comparative Study of AI Governance Tools and Trust-Building in China and the Nordic Region, based on approximately 100 policy documents.

## Workflow

1. `01_text_preparation.R` — Import and clean policy texts.
2. `02_stm_analysis.R` — Estimate separate STM models and export topic proportions and keywords.
3. `03_comparative_analysis.R` — Classify topics and compare governance-topic shares.
4. `04_fsqca_analysis.R` — Case-level fuzzy-set calibration, truth tables and configurational analysis.

## Run

Install the packages:

```r
install.packages(c("readtext", "readr", "dplyr", "stringr",
                   "quanteda", "stopwords", "stm", "QCA"))
```

Open the project in RStudio. Place policy documents in `data/raw/China/` and `data/raw/Nordic/`, then run the scripts in order.

After estimating the STM models, review the topic labels and complete `STM_outputs_full/topic_map_template.csv` with Soft, Hard or Neutral categories. Save it as `STM_outputs_full/topic_map.csv` before running the comparison.

For fsQCA, prepare `data/derived/fsqca_cases.csv` (one row per case, with `case_id`, conditions and outcome) and `data/derived/fsqca_calibration.csv` (`variable`, `nonmembership`, `crossover`, `membership`). Set the outcome, cutoffs and any directional expectations in the fourth script.
