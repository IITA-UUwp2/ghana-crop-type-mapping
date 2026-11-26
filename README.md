# Northern Ghana crop-type mapping

R and Google Earth Engine workflows for crop-type mapping with annual Google Satellite Embedding V1 features generated using AlphaEarth Foundations.

## Start here

- [Report](reports/Embeddings_Report.docx) and [appendix](reports/Embeddings_Appendix.docx)
- [Workflow and execution order](docs/Workflow.md)
- [Exact script index](docs/Script_Index.md)
- [Data and reproducibility](docs/Data_And_Reproducibility.md)
- [Package versions](docs/Package_Versions.txt)
- [Old-to-new file locations](docs/File_Reorganisation.csv)

## Structure

```text
IITA/
├── README.md
├── .gitignore
├── IITA.Rproj
├── docs/                    # Workflow, run guides and reproducibility
├── scripts/
│   ├── Workflow_Settings.R  # Final-model and assessment configuration
│   ├── preparation/         # Labels, partitions, buffering and samples
│   ├── modelling/           # Budget screening and nested model validation
│   ├── assessment/          # Final fitting and test assessment
│   ├── mapping/             # Prediction-map generation
│   ├── reporting/           # Workflow, plots and Word documents
│   ├── lib/                 # Shared implementation functions
│   └── checks/              # Validation and diagnostic checks
├── gee/                     # Earth Engine JavaScript and instructions
└── reports/
    ├── Embeddings_Report.docx
    ├── Embeddings_Appendix.docx
    ├── Figure_Locations.txt
    ├── figures/             # PNG figures for report insertion
    └── tables/              # Aggregate counts and validation results
```

`data/`, `output/` and `archive/` remain local and are ignored by Git. Historical training artifacts and working report versions retain their existing locations.

## Status

The embeddings experiment completed 45 model fits and 81 evaluations using Random Forest, XGBoost and linear SVM. Final fitting, reserved-test assessment, independent-data assessment and prediction mapping remain pending. The study-area map is complete. Sentinel experiments were deferred; they are not required to complete the embeddings report.

## Run from the project root

Open `IITA.Rproj`. Scripts continue to resolve data paths relative to the project root, even though the scripts themselves are grouped into subfolders. Do not set the working directory to a script subfolder.

To redraw only the current workflow:

```r
source("scripts/reporting/09_Draw_Workflow_Overview.R")
```

To regenerate working report figures from saved local evidence:

```r
source("scripts/reporting/13_Render_Embeddings_Report.R")
```

To refresh the separate appendix, embedded figures and appendix page references, save and close both Word documents, then run in a PowerShell terminal:

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File scripts/reporting/14_Build_Embeddings_Report.ps1
```

Figure commands overwrite PNGs in `reports/figures/` without generating per-figure PDFs. The study-area map is prepared separately in QGIS. Redrawing PNGs alone does not refresh images embedded in Word. Script 14 backs up both current Word files locally, preserves the main-report narrative, rebuilds the appendix and updates its page references using Microsoft Word. It overwrites the same two DOCX filenames under `reports/`; Windows and Microsoft Word are required. Saved local evidence is required as described in the data documentation.

For modelling, read [the run guide](docs/Model_Run_Guide.md). Script 06 defaults to check mode. Final fitting and assessment use [the assessment guide](docs/Assessment_Run_Guide.md) and `scripts/Workflow_Settings.R`.

## Environment and historical runs

The analysis used R 4.6.0 on Windows. Package versions are recorded, but there is no tested dependency lockfile. Original data are not automatically downloaded or included in this repository.

Grouping changed code paths and some provenance strings. Existing models and manifests were left unchanged. Their fingerprint checks may reject a continuation with reorganised code. Do not rewrite historical manifests to bypass this; use the archived code for an exact continuation, or a new run version for a changed analysis. See the workflow documentation for the backup location.

The repository includes code, documentation, reviewed reports, PNG figures and aggregate tables. Raw data, extracted predictors, fitted models and historical outputs are excluded. No open-source licence has been assigned; uploading does not grant an additional reuse licence. See [GitHub_Setup.md](docs/GitHub_Setup.md) for the upload commands.
