# Finalise an explicitly reviewed design from saved evidence; no search or fits.
library(data.table)
project_dir <- getwd()
tag <- "block_5000m_test_30pct_gap_250m_Seed_123_v1"
# Read ONLY the three choice assignments from 03, never execute the design search.
choice <- new.env(parent=baseenv())
for(expr in parse(file.path(project_dir,"scripts/preparation/03_Design_Development_CV_Folds.R"))) {
  if(is.call(expr) && identical(expr[[1]],as.name("<-")) && is.symbol(expr[[2]]) &&
     as.character(expr[[2]]) %in% c("selected_cv_design_id","sensitivity_cv_design_id","cv_decision_basis"))
    eval(expr,choice)
}
evidence_path <- file.path(project_dir,"data/interim",paste0("Development_CV_Design_Evidence_",tag,".rds"))
e <- readRDS(evidence_path)
inner_path <- file.path(project_dir,"data/interim",paste0("Candidate_Inner_Split_Check_",tag,".rds"))
ic <- readRDS(inner_path)
stopifnot(identical(ic$source_md5,tools::md5sum(evidence_path)),
          identical(e$settings$allocation_population,"post_buffer_eligible_fields"))
id <- choice$selected_cv_design_id
stopifnot(id %in% names(e$designs),choice$sensitivity_cv_design_id %in% names(e$designs))
z <- e$comparison[design_id==id]
ii <- ic$summary[design_id==id]
stopifnot(nrow(z)==1L,nrow(ii)>0,z$missing_training_class_folds==0,
  z$missing_validation_class_folds==0,all(ii$missing_training_classes==0),all(ii$missing_validation_classes==0))
stopifnot(identical(e$split_md5,tools::md5sum(e$split_path)),
          identical(e$buffer_diagnostics_md5,tools::md5sum(e$buffer_diagnostics_path)))
buffers <- readRDS(e$buffer_diagnostics_path)
chosen <- e$designs[[id]]
chosen$split_id <- e$split_id
chosen$split_md5 <- e$split_md5
chosen$buffer_diagnostics_path <- e$buffer_diagnostics_path
chosen$buffer_diagnostics_md5 <- e$buffer_diagnostics_md5
chosen$coverage_path <- buffers$coverage_path
chosen$coverage_md5 <- tools::md5sum(buffers$coverage_path)
chosen$design_id <- id
chosen$decision_basis <- choice$cv_decision_basis
chosen$sensitivity_design_id <- choice$sensitivity_cv_design_id
chosen$class_fold_support <- e$class_fold_support[design_id==id]
chosen$per_run_summary <- e$per_run[design_id==id]
chosen$status <- "reviewed_working_cv_selected_no_models_trained"
chosen$allocation_population <- e$settings$allocation_population
chosen$inner_support_summary <- ii
dest <- file.path(project_dir,"data/interim",paste0("Development_CV_",tag,"_",id,".rds"))
report <- file.path(project_dir,"output/development_cv",tag,"Development_CV_Design_Evidence.md")
backup <- file.path(project_dir,"archive/design_evidence",format(Sys.time(),"%Y%m%d_%H%M%S"))
dir.create(backup,recursive=TRUE,showWarnings=FALSE)
for(p in c(evidence_path,report,dest)) if(file.exists(p))
  stopifnot(file.copy(p,file.path(backup,basename(p))))
e$selection <- list(design_id=id,sensitivity_design_id=choice$sensitivity_cv_design_id,
                   decision_basis=choice$cv_decision_basis)
e$status <- chosen$status
e$provenance$selection_script_md5 <- tools::md5sum(file.path(project_dir,"scripts/preparation/03D_Save_Reviewed_CV_Choice.R"))
saveRDS(chosen,dest)
saveRDS(e,evidence_path)
# Selection metadata changed, allocations did not. Record the prior fingerprint
# and update the diagnostic link so reports remain verifiably reusable.
ic$source_md5_before_selection <- ic$source_md5
ic$source_md5 <- tools::md5sum(evidence_path)
saveRDS(ic,inner_path)
lines <- readLines(report,warn=FALSE)
lines <- lines[!grepl("^(Selected working CV:|Sensitivity option:|Post-buffer fold allocations rebuilt;)",lines)]
writeLines(c(lines[1],"",paste("Selected working CV:",id),
  paste("Sensitivity option:",choice$sensitivity_cv_design_id),choice$cv_decision_basis,
  "",lines[-1]),report)
writeLines(c("# Reviewed spatial CV choice", "",choice$cv_decision_basis,"",
  "Selection recorded 23 October 2026. Three outer folds imply two inner validation rounds.",
  "The 500 m sensitivity is recorded, not fitted. Final geographic test split is unchanged.",
  "Scripts 04-06 require revised sampling/training updates before rerunning; old models use different folds.",
  paste("Selected object:",dest)),file.path(dirname(report),"Selected_CV_Choice.md"))
stopifnot(identical(readRDS(dest)$design_id,id),identical(readRDS(evidence_path)$selection$design_id,id))
message("Saved reviewed CV: ",dest,". No search, sampling or models run.")
