# Output Inventory

Last generated: 2026-06-14

The pipeline was executed end-to-end using cached DATASUS and INMET downloads. Final outputs are stored under:

- `data_processed/`: processed monthly analysis dataset.
- `results/figures/`: publication figures and visual diagnostics.
- `results/tables/`: analytical tables, completeness checks, correlations, and validation summaries.
- `results/models/`: fitted model summaries, model objects, and diagnostics.
- `audit/`: execution logs, checkpoints, cache files, and validation reports.

Generation summary from the final run:

- `results/figures/`: 91 PNG files and 2 CSV files.
- `results/tables/`: 121 table files.
- `results/models/`: 76 PNG files, 23 CSV files, 16 TXT files, and 2 RDS files.

Validation notes:

- The automated validation found no missing PNG files.
- CSV files containing `NA` values are expected in climate, lag, and completeness outputs because some INMET monthly batches had partial coverage.
- Empty inversion-audit tables are expected when no physical inversions are detected.

