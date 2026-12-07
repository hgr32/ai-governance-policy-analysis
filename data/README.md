# Data inputs

- `data/raw/China/` and `data/raw/Nordic/`: policy documents in PDF, DOCX or TXT format.
- `data/derived/fsqca_cases.csv`: case-level data with `case_id`, conditions and the selected outcome.
- `data/derived/fsqca_calibration.csv`: calibration anchors with `variable`, `nonmembership`, `crossover` and `membership`.

The text-preparation script generates the cleaned corpus in `data/derived/AI_policy_texts_clean.csv`. Source documents, case data, model files and analysis outputs are kept locally.
