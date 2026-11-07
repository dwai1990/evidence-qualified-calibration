# G3 core: new execution infrastructure. Does not read any real participant data.
g3_assert <- function(x, message) {
  if (!isTRUE(x)) stop(message, call. = FALSE)
  invisible(TRUE)
}
g3_sha <- function(path) {
  g3_assert(file.exists(path) && !dir.exists(path), paste('File missing:', path))
  digest::digest(file = path, algo = 'sha256', serialize = FALSE)
}
g3_obj_sha <- function(x) digest::digest(serialize(x, NULL, version = 3L), algo='sha256', serialize=FALSE)
g3_read_csv <- function(path) utils::read.csv(path, stringsAsFactors=FALSE, check.names=FALSE, na.strings=c('NA',''))
g3_csv <- function(x, path, append=FALSE) {
  dir.create(dirname(path), recursive=TRUE, showWarnings=FALSE)
  utils::write.table(g3_export_precision(x), file=path, sep=',', quote=TRUE, row.names=FALSE,
                    col.names=!append, append=append, na='NA', qmethod='double')
  invisible(path)
}
g3_note <- function(run, event, detail) {
  p <- file.path(run,'events.csv')
  g3_csv(data.frame(time=format(Sys.time(),'%Y-%m-%d %H:%M:%S %z'),
                    event=as.character(event), detail=as.character(detail)),p,append=file.exists(p))
}
g3_paths_inside <- function(root, relative) {
  g3_assert(all(!is.na(relative) & nzchar(relative)), 'Blank allowlist path.')
  g3_assert(!any(grepl('(^[A-Za-z]:|^/|\\\\|(^|/)\\.\\.(/|$))',relative)), 'Unsafe relative path.')
  root <- normalizePath(root,winslash='/',mustWork=TRUE)
  paths <- file.path(root,relative)
  g3_assert(all(file.exists(paths)), paste('Missing permitted files:',paste(relative[!file.exists(paths)],collapse='; ')))
  canonical <- normalizePath(paths,winslash='/',mustWork=TRUE)
  g3_assert(all(startsWith(canonical,paste0(root,'/'))),'Allowlisted file resolves outside project root.')
  canonical
}
g3_verify_package <- function(pkg) {
  m <- g3_read_csv(file.path(pkg,'PACKAGE_MANIFEST.csv'))
  g3_assert(identical(names(m),c('relative_path','size_bytes','sha256')),'Package manifest schema mismatch.')
  g3_assert(!anyDuplicated(m$relative_path),'Duplicate package manifest entries.')
  paths <- g3_paths_inside(pkg,m$relative_path)
  actual <- vapply(paths,g3_sha,character(1))
  sizes <- as.numeric(file.info(paths)$size)
  g3_assert(all(actual==m$sha256 & sizes==m$size_bytes),'Package byte identity changed; do not run altered code.')
  list(manifest=m, hash=g3_sha(file.path(pkg,'PACKAGE_MANIFEST.csv')))
}
g3_runtime <- function() {
  options(stringsAsFactors=FALSE, survey.lonely.psu='fail', survey.adjust.domain.lonely=FALSE)
  RNGkind("L'Ecuyer-CMRG",'Inversion','Rejection')
  # Avoid nested BLAS/OpenMP oversubscription. This does not alter task allocation.
  Sys.setenv(OMP_NUM_THREADS='1', OPENBLAS_NUM_THREADS='1', MKL_NUM_THREADS='1')
  data.frame(item=c('R','platform','digest','stats','parallel','RNGkind','survey.lonely.psu',
                    'survey.adjust.domain.lonely'),
             value=c(as.character(getRversion()),R.version$platform,
                     as.character(utils::packageVersion('digest')),
                     as.character(utils::packageVersion('stats')),
                     as.character(utils::packageVersion('parallel')),paste(RNGkind(),collapse='|'),
                     'fail','FALSE'), stringsAsFactors=FALSE)
}
g3_seed <- function(x) {
  g3_assert(is.integer(x) && length(x)==7L && !anyNA(x),'Invalid full seven-integer RNG state.')
  g3_assert(x[1L]==10407L,'Expected L\'Ecuyer-CMRG / Inversion / Rejection state.')
  x
}
g3_write_envelope <- function(path, body, kind, parent) {
  # Whole self-checking envelope is committed with one file rename.
  g3_assert(!file.exists(path),paste('Refusing to overwrite committed record:',path))
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- paste0(path,'.pending.',Sys.getpid())
  g3_assert(!file.exists(tmp),paste('Uncommitted envelope exists:',tmp))
  env <- list(schema='G3_ENVELOPE_1',kind=kind,parent=parent,body=body,body_sha256=g3_obj_sha(body))
  saveRDS(env,tmp,compress=FALSE,version=3L)
  probe <- readRDS(tmp)
  g3_assert(identical(probe,env),'Envelope readback failed.')
  g3_assert(file.rename(tmp,path),paste('Cannot commit envelope:',path))
  invisible(path)
}
g3_read_envelope <- function(path,kind,parent=NULL) {
  g3_assert(file.exists(path),paste('Required state missing:',path))
  x <- tryCatch(readRDS(path),error=function(e)stop(paste('Unreadable state:',basename(path)),call.=FALSE))
  g3_assert(is.list(x) && identical(x$schema,'G3_ENVELOPE_1') && identical(x$kind,kind),'Envelope kind/schema mismatch.')
  if (!is.null(parent)) g3_assert(identical(x$parent,parent),'Wrong parent signature.')
  g3_assert(identical(g3_obj_sha(x$body),x$body_sha256),'Envelope payload checksum mismatch.')
  x
}
g3_current <- function(pkg) {
  p <- file.path(pkg,'CURRENT_RUN.txt')
  g3_assert(file.exists(p),'No G3 run initialized. Run g3_initialize() first.')
  rel <- readLines(p,warn=FALSE)
  g3_assert(length(rel)==1L && grepl('^runs/G3_[A-Za-z0-9_]+$',rel),'Invalid G3 run pointer.')
  run <- file.path(pkg,rel)
  g3_assert(dir.exists(run),'G3 run directory missing.')
  normalizePath(run,winslash='/',mustWork=TRUE)
}
g3_verify_parents <- function(project,pkg,log_run=NULL) {
  m <- g3_read_csv(file.path(pkg,'reference','LOCAL_SYNTHETIC_ALLOWLIST.csv'))
  g3_assert(identical(names(m),c('item','path','size_bytes','sha256')),'Parent allowlist schema mismatch.')
  g3_assert(identical(m$item,c('population','roster','scenarios','truth','scaffold','quota','calibration','stream_map','pilot_seed_list')),
            'Parent role list differs from approved evidence.')
  g3_assert(all(startsWith(m$path,'10_stageC_synthetic/G2_NATIVE_PILOT_20260929T204516/')),
            'Unexpected original synthetic directory.')
  p <- g3_paths_inside(project,m$path)
  if (!is.null(log_run)) g3_note(log_run,'PARENT_HASH_CHECK',paste(m$item,collapse='|'))
  hashes <- vapply(p,g3_sha,character(1)); sizes <- as.numeric(file.info(p)$size)
  g3_assert(all(hashes==sub('^SHA256:','',m$sha256) & sizes==m$size_bytes),
            'Existing synthetic input hash/size mismatch. STOP; do not regenerate or substitute it.')
  m$resolved_path <- p; m$observed_sha256 <- hashes
  m
}
g3_verify_run <- function(pkg,deep=TRUE) {
  g3_assert(requireNamespace('digest',quietly=TRUE),'The existing digest package is required.')
  g3_assert(requireNamespace('digest',quietly=TRUE),'The existing digest package is required.')
  pm <- g3_verify_package(pkg); run <- g3_current(pkg)
  rec <- g3_read_envelope(file.path(run,'RUN_CONTRACT.rds'),'RUN_CONTRACT')
  cfg <- rec$body
  g3_assert(identical(rec$parent,pm$hash) && identical(cfg$package_hash,pm$hash),'Run belongs to different package code/configuration.')
  g3_assert(isTRUE(cfg$pi_accept),'PI acceptance of G3 scope has not been recorded.')
  env <- g3_runtime()
  g3_assert(identical(env,cfg$environment),'R/platform/package environment changed. Do not mix environments mid-run.')
  g3_assert(cfg$total_tasks==66000L && cfg$per_scenario==3000L && cfg$scenario_n==22L,'Frozen G3 task count changed.')
  if(deep) {
    pp <- g3_verify_parents(cfg$project,pkg,run)
    g3_assert(identical(pp$observed_sha256,cfg$parents$observed_sha256),'Synthetic parents changed.')
  }
  list(run=run,cfg=cfg,signature=g3_obj_sha(cfg))
}
g3_lock <- function(run,recover=FALSE) {
  lock <- file.path(run,'PROCESS_LOCK')
  if(dir.exists(lock)) {
    g3_assert(isTRUE(recover),'Another G3 process or stale lock exists. Stop all earlier workers before using recover=TRUE.')
    dst <- file.path(run,'recovery',paste0('LOCK_',format(Sys.time(),'%Y%m%dT%H%M%S'),'_',Sys.getpid()))
    dir.create(dirname(dst),recursive=TRUE,showWarnings=FALSE)
    g3_assert(file.rename(lock,dst),'Cannot preserve stale lock.')
    g3_note(run,'EXPLICIT_RECOVERY','User requested recover=TRUE after stopping earlier G3 processes.')
  }
  g3_assert(dir.create(lock,showWarnings=FALSE),'Cannot acquire exclusive G3 lock.')
  writeLines(c(as.character(Sys.getpid()),Sys.info()[['nodename']],as.character(Sys.time())),file.path(lock,'owner.txt'))
  lock
}
g3_release <- function(lock) { if(dir.exists(lock)) unlink(lock,recursive=TRUE); invisible(NULL) }
g3_memory <- function() {
  # Portable GC vector-heap maximum since reset, NOT a claim of OS resident/peak memory.
  x <- gc()
  list(vcells_used_mb=as.numeric(x['Vcells',2L]), vcells_max_mb=as.numeric(x['Vcells',6L]),
       scope='R_GC_VECTOR_HEAP_SINCE_RESET_NOT_OS_RSS')
}
g3_empty_logs <- function() data.frame(type=character(),message=character(),stringsAsFactors=FALSE)
g3_equal_numeric <- function(a,b,tolerance=1e-10) {
  if(length(a)!=length(b) || !identical(is.na(a),is.na(b)))return(FALSE)
  k <- !is.na(a)
  if(any(!is.finite(a[k])) || any(!is.finite(b[k])))return(identical(a,b))
  all(abs(a[k]-b[k]) <= tolerance*(1+abs(a[k])))
}
g3_prelaunch_gate <- function(run,sig) {
  g3_assert(!file.exists(file.path(run,'PRELAUNCH_FAILED.rds')),'Contradictory prelaunch failure exists.')
  m<-g3_read_envelope(file.path(run,'PRELAUNCH_PASS.rds'),'PRELAUNCH_PASS',sig)$body
  paths<-g3_paths_inside(run,c(m$test_results,m$evidence_manifest))
  g3_assert(g3_sha(paths[1])==m$test_results_sha256 && g3_sha(paths[2])==m$evidence_manifest_sha256,
            'Prelaunch evidence hash changed.')
  tests<-g3_read_csv(paths[1])
  g3_assert(nrow(tests)==m$n_tests && is.logical(tests$pass) && !anyNA(tests$pass) && all(tests$pass),
            'Prelaunch success is not supported by complete passing evidence.')
  man<-g3_read_csv(paths[2]);files<-g3_paths_inside(run,man$relative_path)
  g3_assert(all(vapply(files,g3_sha,character(1))==man$sha256),'A prelaunch evidence component changed.')
  invisible(m)
}
g3_export_precision <- function(x) {
  # Preserve binary-double values in text exports; integer/logical columns retain their types.
  for(nm in names(x))if(is.double(x[[nm]])) {
    z<-sprintf('%.17g',x[[nm]]);z[is.na(x[[nm]])]<-NA_character_;x[[nm]]<-z
  }
  x
}
