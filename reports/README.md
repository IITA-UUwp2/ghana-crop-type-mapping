# Report files

- `Embeddings_Report.docx`: the reviewed main report.
- `Embeddings_Appendix.docx`: supplementary figures and confusion matrices.
- `Figure_Locations.txt`: figure captions and image locations.
- `tables/`: aggregate results, counts and figure indexes.
- `figures/`: PNG images for insertion into reports. Figure renderers overwrite these images and do not create per-figure PDFs.

Run `scripts/reporting/13_Render_Embeddings_Report.R` from the project root to redraw figures from saved results. It does not fit models. Figure text and the workflow drawing are defined in that script. Script 09 supports redrawing only the workflow or separation figure.

After saving and closing both Word files, run `scripts/reporting/14_Build_Embeddings_Report.ps1` from the project root to refresh the complete appendix, embedded images and appendix page references. This preserves the current main-report narrative and backs up both Word documents under the local `archive/report_updates/` directory. Microsoft Word is required for pagination. The updater saves the two Word documents without generating PDFs; individual figures are supplied as PNGs only.

The buffer-retention distribution pools 2023-2025: all 11 classes remain at 10 m in the pooled data, while 2023 soybean is completely lost (6 fields and 26 pixels before buffering; zero at 10 m). The buffer distances are metres, not percentages.