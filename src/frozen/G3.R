# Source from the NHANES_R03_Project root. Loading this API never launches work.
local({
  package_path <- normalizePath('10_stageC_G3',winslash='/',mustWork=TRUE)
  engine <- new.env(parent=asNamespace('stats'))
  engine$package_path <- package_path
  module_files <- c('00_core.R','10_evaluation.R','20_metrics.R','30_execution.R','40_prelaunch.R','50_collection.R')
  # Parse every module before any is evaluated; no participant files are read by this loader.
  for (fn in module_files) parse(file=file.path(package_path,'R',fn))
  for (fn in module_files) sys.source(file.path(package_path,'R',fn),envir=engine)
  # Separate public wrappers close over a private engine, avoiding global fixture-counter collisions.
  assign('g3_initialize',function(pi_accept=FALSE,workers=2L,project=getwd(),supersede_incomplete=FALSE)
    engine$g3_initialize_impl(package_path,pi_accept,workers,project,supersede_incomplete),envir=.GlobalEnv)
  assign('g3_prelaunch',function()engine$g3_prelaunch_impl(package_path),envir=.GlobalEnv)
  assign('g3_run',function(recover=FALSE)engine$g3_run_impl(package_path,recover),envir=.GlobalEnv)
  assign('g3_summarize_collect',function(recover=FALSE)engine$g3_summarize_impl(package_path,recover),envir=.GlobalEnv)
  assign('g3_collect_diagnostics',function()engine$g3_diagnostics_impl(package_path),envir=.GlobalEnv)
  assign('g3_status',function()engine$g3_status_impl(package_path),envir=.GlobalEnv)
  message('G3 API loaded. No computation started. Use g3_initialize(pi_accept=TRUE, workers=2L) for a first run; use supersede_incomplete=TRUE only after reviewed prelaunch-only failure with zero calibration batches.')
})
