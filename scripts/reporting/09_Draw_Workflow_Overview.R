# Render the workflow or an actual field-separation example without running model scripts.
# Edit drawing functions in scripts/reporting/13_Render_Embeddings_Report.R.
render_report_figure <- function(figure=c('workflow','separation'),...) {
 figure<-match.arg(figure)
 expressions<-parse('scripts/reporting/13_Render_Embeddings_Report.R')
 function_name<-switch(figure,workflow='draw_embeddings_workflow',separation='draw_training_test_separation')
 selected<-vapply(expressions,function(z)is.call(z)&&length(z)>=3L&&identical(z[[1]],as.name('<-'))&&identical(z[[2]],as.name(function_name)),logical(1))
 stopifnot(sum(selected)==1L)
 env<-new.env(parent=globalenv());eval(expressions[[which(selected)]],envir=env)
 draw<-get(function_name,envir=env)
 if(figure=='separation')return(invisible(do.call(draw,list(...))))
 library(grid)
 folder<-'reports/figures';dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 for(kind in c('png')){
  path<-file.path(folder,paste0('Workflow_Embeddings.',kind))
  switch(kind,png=png(path,width=2550,height=2745,res=300))
  tryCatch(draw(),finally=dev.off())
  message('Saved: ',path)
 }
 invisible(NULL)
}
render_report_figure('workflow')
