# Preliminary sampling-budget screen

This screen has already been completed. It compared maximum budgets of 1,000, 2,000 and 5,000 pixels per class using fixed learner configurations in three example training pools: pooled-year spatial validation, 2025 temporal-source training, and 2025 spatio-temporal-source training excluding geographic fold 1.

The screen comprised 27 learner/pool/budget jobs evaluated on their existing inner splits. It was not a complete tuning comparison across every pool. Random Forest preferred 1,000 in the three examples, XGBoost showed small differences, and SVM benefited from larger budgets in some examples. The reported models used 1,000 as a computational compromise; the full-training budget remains a separate decision.

- Calculation entry point: `scripts/modelling/06A_Screen_Class_Budgets.R`.
- Report-only entry point: `scripts/modelling/06B_Rebuild_Budget_Screen_Reports.R`.
- Saved evidence: `output/4b.class_budget_screen/class_budget_screen_embeddings_v1/`.

For report-only recovery, run from the project root:

```r
source("scripts/modelling/06B_Rebuild_Budget_Screen_Reports.R")
```

Do not restart the calculation merely to redraw a figure. A new scientific configuration needs a new run label; do not rewrite historical manifests to bypass a fingerprint mismatch.
