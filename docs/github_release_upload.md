# GitHub Release Upload Notes

This repository is designed so that source code, documentation, and processed data can be tracked in GitHub, while generated audit files and final result folders remain local and reproducible through the pipeline.

## What to Upload

- `README.md`
- `LICENSE`
- `CITATION.cff`
- `.gitignore`
- `run_pipeline.R`
- `circulatory.R`
- `scripts/`
- `docs/`
- `data_processed/`
- Empty directory placeholders such as `.gitkeep`

## What Not to Upload

- `data_raw/`
- `data_interim/`
- `audit/`
- `results/`
- Large binary files such as `.rds`, `.RData`, `.dbc`, `.dbf`, `.zip`, `.gz`, and `.parquet` files generated during execution

## How to Regenerate Omitted Folders

The `audit/` and `results/` folders are not uploaded to GitHub. They are generated locally by running the complete pipeline:

```r
source("run_pipeline.R")
```

After the script finishes, `results/` will contain the final figures, tables, model outputs and reports. The `audit/` folder will contain logs, checkpoints, caches and validation files.

## Recommended Git Commands

If generated folders were already added to Git, `.gitignore` will not remove them automatically. Untrack the generated folders, keep the files locally, and commit the cleaned repository index:

```powershell
git rm -r --cached data_raw data_interim audit results
git add .gitignore README.md LICENSE CITATION.cff run_pipeline.R circulatory.R scripts docs data_processed
git commit -m "Prepare reproducible public release"
git push
```

If GitHub still rejects the push because a file larger than 100 MB exists in the commit history, remove it from history with `git filter-repo` or create a fresh public repository from a clean working tree that excludes generated raw/cache/result files.

## Notes for Web Uploads

The GitHub web uploader may fail when entire generated folders are dragged into the browser. If using the web interface, upload only the folders listed in "What to Upload".
