# G3 orchestration. No calibration launches from source() or initialization.
g3_make_plan <- function(scenarios,seed) {
  ss<-g3_seed(seed);n<-nrow(scenarios)*3000L
  mat<-matrix(0L,n,7L)
  for(i in seq_len(n)){mat[i,]<-ss;ss<-parallel::nextRNGSubStream(ss)}
  colnames(mat)<-paste0('seed',seq_len(7L))
  d<-data.frame(task_id=seq_len(n),scenario_index=rep(seq_len(nrow(scenarios)),each=3000L),
                scenario_id=rep(scenarios$scenario_id,each=3000L),replicate=rep(seq_len(3000L),times=nrow(scenarios)),
                stringsAsFactors=FALSE)
  cbind(d,as.data.frame(mat))
}
g3_plan_check <- function(plan,scenarios,reserved_seed) {
  g3_assert(identical(names(plan),c('task_id','scenario_index','scenario_id','replicate',paste0('seed',1:7))),
            'Task-map column schema mismatch.')
  g3_assert(nrow(plan)==66000L && identical(plan$task_id,seq_len(66000L)),'Task IDs incomplete, unordered or duplicated.')
  g3_assert(identical(plan$scenario_index,rep(seq_len(22L),each=3000L)), 'Task-map scenario index changed.')
  g3_assert(identical(plan$scenario_id,rep(scenarios$scenario_id,each=3000L)) &&
            identical(plan$replicate,rep(seq_len(3000L),times=22L)),'Task-map scenario/repetition order changed.')
  seed_matrix<-as.matrix(plan[paste0('seed',1:7)])
  g3_assert(is.integer(seed_matrix) && !anyNA(seed_matrix),'RNG map not full integer states.')
  ss<-g3_seed(reserved_seed)
  for(i in seq_len(nrow(plan))) {
    g3_assert(identical(unname(seed_matrix[i,]),ss),'Reserved RNG substream mapping mismatch.')
    ss<-parallel::nextRNGSubStream(ss)
  }
  g3_assert(!anyDuplicated(apply(seed_matrix,1L,paste,collapse='|')),'Duplicate task RNG states.')
  invisible(TRUE)
}
g3_task_from_row <- function(row,stage='SUPPORT_CALIBRATION') {
  list(task_id=as.integer(row$task_id),scenario_id=as.character(row$scenario_id),
       replicate=as.integer(row$replicate),seed=as.integer(unlist(row[paste0('seed',1:7)],use.names=FALSE)),stage=stage)
}
g3_plan_tasks <- function(plan,ids) lapply(ids,function(i)g3_task_from_row(plan[i,,drop=FALSE]))
g3_initialize_impl <- function(pkg,pi_accept=FALSE,workers=2L,project=getwd(),supersede_incomplete=FALSE) {
  g3_assert(isTRUE(pi_accept),'Pass pi_accept=TRUE only after accepting the supplied bounded G3 contract.')
  g3_assert(requireNamespace('digest',quietly=TRUE),'The existing digest package is required; no automatic installation.')
  pkg<-normalizePath(pkg,winslash='/',mustWork=TRUE);project<-normalizePath(project,winslash='/',mustWork=TRUE)
  g3_assert(file.exists(file.path(project,'NHANES_R03_Project.Rproj')),'Open the existing NHANES_R03_Project root first.')
  current_pointer<-file.path(pkg,'CURRENT_RUN.txt');old_pointer<-NULL
  if(file.exists(current_pointer)) {
    g3_assert(isTRUE(supersede_incomplete),
              'A G3 run already exists. Use status/prelaunch/run, or set supersede_incomplete=TRUE only for a reviewed prelaunch-only run with zero calibration batches.')
    rel0<-readLines(current_pointer,warn=FALSE)
    g3_assert(length(rel0)==1L && grepl('^runs/G3_[A-Za-z0-9_]+$',rel0),'Existing G3 run pointer is invalid.')
    run0<-file.path(pkg,rel0);g3_assert(dir.exists(run0),'Existing G3 run directory is missing.')
    n_done<-length(list.files(file.path(run0,'batches'),pattern='\\.done$'))
    g3_assert(n_done==0L,'Existing G3 run has committed calibration batches; refusing to supersede it.')
    g3_assert(!file.exists(file.path(run0,'CALIBRATION_COMPLETE.rds')),'Existing G3 run is complete; refusing to supersede it.')
    g3_assert(!file.exists(file.path(run0,'PRELAUNCH_PASS.rds')),'Existing G3 run already passed prelaunch; refusing to supersede it.')
    old_pointer<-list(relative=rel0,run=run0,committed_batches=n_done)
  }
  g3_assert(length(workers)==1L && is.finite(workers) && workers>=1L && workers<=8L && workers==floor(workers),
            'workers must be an integer from 1 to 8; 2 is the conservative default.')
  pm<-g3_verify_package(pkg);env<-g3_runtime()
  # Accepted sampling engine environment. Do not silently upgrade or downgrade it.
  g3_assert(as.character(getRversion())=='4.6.1','Parent sampling engine used R 4.6.1. Reconcile a different R version before launch.')
  g3_assert(as.character(utils::packageVersion('digest'))=='0.6.39','Parent evidence used digest 0.6.39; changed dependency requires reconciliation.')
  parents<-g3_verify_parents(project,pkg)
  ctx<-g3_context(pkg,parents,load_population=FALSE);g3_validate_config(ctx)
  paths<-stats::setNames(parents$resolved_path,parents$item)
  streams<-readRDS(paths[['stream_map']])
  g3_assert(identical(names(streams),c('master','population','pilot','support_calibration','confirmation')),
            'Reserved RNG stream-map schema differs from accepted generator.')
  for(x in streams)g3_seed(x)
  for(i in 2:length(streams))g3_assert(identical(streams[[i]],parallel::nextRNGStream(streams[[i-1L]])),
                                    'Stage stream sequence differs from accepted construction.')
  # Only the reserved support_calibration stream is expanded for G3.
  plan<-g3_make_plan(ctx$scenarios,streams$support_calibration)
  g3_plan_check(plan,ctx$scenarios,streams$support_calibration)
  pilot_seeds<-readRDS(paths[['pilot_seed_list']])
  g3_assert(is.list(pilot_seeds)&&length(pilot_seeds)==120L,'Original pilot seed list invalid.')
  heads<-vapply(pilot_seeds,function(s)paste(g3_seed(s),collapse='|'),character(1))
  g3_assert(!any(apply(as.matrix(plan[paste0('seed',1:7)]),1L,paste,collapse='|') %in% heads),'Calibration/pilot seed overlap.')
  tr<-g3_read_csv(paths[['truth']])
  keys<-paste(tr$scenario_id,tr$domain)
  g3_assert(nrow(tr)==242L && !anyDuplicated(keys) && setequal(keys,as.vector(outer(ctx$scenarios$scenario_id,g3_domains,paste))),
            'Truth ledger task/domain membership differs.')
  g3_assert(all(is.finite(as.matrix(tr[c('C_W_star','C_E_star','Delta_star')]))),'Truth ledger contains nonfinite targets.')
  rel<-paste0('runs/G3_',format(Sys.time(),'%Y%m%dT%H%M%S'),'_',Sys.getpid())
  run<-file.path(pkg,rel);g3_assert(!dir.exists(run),'Run-directory collision.')
  for(d in c('','prelaunch','batches','recovery','summary','diagnostics'))dir.create(file.path(run,d),recursive=TRUE,showWarnings=FALSE)
  cfg<-list(schema='G3_CONTRACT_1',stage='SUPPORT_CALIBRATION',pi_accept=TRUE,
            accepted_at=format(Sys.time(),'%Y-%m-%d %H:%M:%S %z'),project=project,
            package_hash=pm$hash,parents=parents,environment=env,workers=as.integer(workers),
            scenario_n=22L,per_scenario=3000L,total_tasks=66000L,batch_size=20L,
            scenarios=ctx$scenarios,rules=ctx$rules,targets=g3_read_csv(file.path(pkg,'config/engineering_targets.csv')),
            plan_sha256=g3_obj_sha(plan),reserved_state=streams$support_calibration,
            confirmation_state_sha256=g3_obj_sha(streams$confirmation),
            no_jkn=TRUE,no_confirmation=TRUE,no_protected_outcomes=TRUE)
  sig<-g3_obj_sha(cfg)
  g3_write_envelope(file.path(run,'RUN_CONTRACT.rds'),cfg,'RUN_CONTRACT',pm$hash)
  g3_write_envelope(file.path(run,'TASK_PLAN.rds'),plan,'TASK_PLAN',sig)
  g3_csv(plan,file.path(run,'task_rng_map.csv'));g3_csv(parents,file.path(run,'synthetic_input_verification.csv'))
  g3_csv(env,file.path(run,'environment.csv'))
  g3_csv(data.frame(role=parents$item,path=parents$resolved_path,
      operation=ifelse(parents$item %in% c('stream_map','pilot_seed_list'),'HASH_AND_READ_RDS','HASH_BYTES_ONLY_AT_INITIALIZATION'),
      evidence_scope='SOURCE_LOADER_LOG_NOT_OS_TELEMETRY'),file.path(run,'initializer_read_log.csv'))
  writeLines(utils::capture.output(utils::sessionInfo()),file.path(run,'session_info.txt'))
  g3_csv(data.frame(stage=names(streams),full_state=vapply(streams,paste,character(1),collapse='|'),
                    usage=c('IDENTITY_ONLY','UNCHANGED_POPULATION','PRELAUNCH_ONLY','G3_66000_TASKS','RESERVED_UNUSED')),
         file.path(run,'stage_rng_roles.csv'))
  g3_csv(ctx$read_log,file.path(run,'initializer_context_read_log.csv'))
  # Read log lists explicitly permitted inputs, not an OS-level surveillance claim.
  g3_note(run,'INITIALIZED','PI scope accepted at explicit initializer call; long run NOT started.')
  tmp<-file.path(pkg,'CURRENT_RUN.txt.pending');g3_assert(!file.exists(tmp),'Stale uncommitted run pointer.')
  writeLines(rel,tmp)
  if(!is.null(old_pointer)) {
    histdir<-file.path(pkg,'run_pointer_history');dir.create(histdir,recursive=TRUE,showWarnings=FALSE)
    hist<-file.path(histdir,paste0('CURRENT_RUN_',format(Sys.time(),'%Y%m%dT%H%M%S'),'_',Sys.getpid(),'.txt'))
    g3_assert(file.rename(current_pointer,hist),'Could not preserve the prior incomplete G3 run pointer.')
    if(!file.rename(tmp,current_pointer)) {
      file.rename(hist,current_pointer)
      stop('Run pointer commit failed; prior pointer restoration attempted.',call.=FALSE)
    }
    g3_csv(data.frame(time=format(Sys.time(),'%Y-%m-%d %H:%M:%S %z'),
                      old_run=old_pointer$relative,new_run=rel,old_committed_batches=old_pointer$committed_batches,
                      reason='EXPLICIT_REVIEWED_PRELAUNCH_SUPERSESSION',stringsAsFactors=FALSE),
           file.path(histdir,paste0('SUPERSESSION_',format(Sys.time(),'%Y%m%dT%H%M%S'),'_',Sys.getpid(),'.csv')))
  } else {
    g3_assert(file.rename(tmp,current_pointer),'Run pointer commit failed.')
  }
  cat('COMPLETE: G3 initialized; 66,000 tasks and full states fixed.\n')
  cat('NEXT: g3_prelaunch()\nNO CALIBRATION STARTED / NO DEFINITIVE CONFIRMATION / NO OUTCOME RELEASE.\n')
  invisible(run)
}
g3_get_plan <- function(state) {
  p<-g3_read_envelope(file.path(state$run,'TASK_PLAN.rds'),'TASK_PLAN',state$signature)$body
  g3_assert(identical(g3_obj_sha(p),state$cfg$plan_sha256),'Plan payload differs from run contract.')
  p
}
g3_batch_key <- function(i) sprintf('B%06d',as.integer(i))
g3_batch_read <- function(root,key,parent,tasks) {
  folder<-file.path(root,paste0(key,'.done'))
  g3_assert(dir.exists(folder),paste('Committed batch missing:',key))
  g3_assert(setequal(list.files(folder,all.files=TRUE,no..=TRUE),c('payload.rds','receipt.rds')),'Committed batch member set invalid.')
  r<-g3_read_envelope(file.path(folder,'receipt.rds'),'BATCH_RECEIPT',parent)$body
  g3_assert(identical(r$key,key) && identical(r$task_ids,vapply(tasks,`[[`,integer(1),'task_id')),
            'Committed batch task-set/ID mismatch.')
  g3_assert(identical(r$task_spec_hash,g3_obj_sha(tasks)),'Batch task/start-state specification differs.')
  p<-file.path(folder,'payload.rds')
  g3_assert(identical(g3_sha(p),r$file_sha256) && identical(as.numeric(file.info(p)$size),r$bytes),
            'Checkpoint payload checksum/size mismatch.')
  x<-tryCatch(readRDS(p),error=function(e)stop('Unreadable/truncated batch payload.',call.=FALSE))
  g3_assert(is.list(x)&&length(x)==length(tasks),'Checkpoint task count invalid.')
  for(i in seq_along(tasks))g3_check_task_result(x[[i]],tasks[[i]])
  x
}
g3_batch_commit <- function(root,key,parent,tasks,values) {
  g3_assert(length(values)==length(tasks),'Missing worker result; do not commit partial batch.')
  for(i in seq_along(tasks))g3_check_task_result(values[[i]],tasks[[i]])
  final<-file.path(root,paste0(key,'.done'));tmp<-file.path(root,paste0(key,'.pending_',Sys.getpid()))
  g3_assert(!file.exists(final)&&!file.exists(tmp),'Refusing to overwrite existing committed/uncommitted batch.')
  dir.create(tmp,recursive=TRUE)
  p<-file.path(tmp,'payload.rds');saveRDS(values,p,compress=FALSE,version=3L)
  probe<-readRDS(p);g3_assert(identical(values,probe),'Batch readback differs.')
  rec<-list(key=key,task_ids=vapply(tasks,`[[`,integer(1),'task_id'),task_spec_hash=g3_obj_sha(tasks),
            bytes=as.numeric(file.info(p)$size),file_sha256=g3_sha(p))
  g3_write_envelope(file.path(tmp,'receipt.rds'),rec,'BATCH_RECEIPT',parent)
  g3_assert(file.rename(tmp,final),'Atomic directory commit failed. Preserve the pending directory.')
  invisible(final)
}
g3_pool <- function(pkg,cfg,workers,logfile) {
  cl<-parallel::makePSOCKcluster(workers,outfile=logfile)
  ok<-FALSE;on.exit(if(!ok)parallel::stopCluster(cl),add=TRUE)
  # Worker imports only fixed package modules and whitelisted synthetic parents; no truth.
  meta<-parallel::clusterCall(cl,function(pkg,cfg) {
    e<-new.env(parent=asNamespace('stats'))
    for(fn in c('00_core.R','10_evaluation.R','20_metrics.R'))sys.source(file.path(pkg,'R',fn),envir=e)
    e$g3_verify_package(pkg)
    env<-e$g3_runtime();e$g3_assert(identical(env,cfg$environment),'Worker environment differs from frozen run.')
    # Parent data are verified before deserialization on each worker.
    pp<-e$g3_verify_parents(cfg$project,pkg)
    e$ctx<-e$g3_context(pkg,pp,load_population=TRUE);e$g3_validate_config(e$ctx)
    assign('.G3_WORKER',e,envir=.GlobalEnv)
    list(pid=Sys.getpid(),context_bytes=as.numeric(utils::object.size(e$ctx$pop)),environment=env,read_log=e$ctx$read_log)
  },pkg,cfg)
  ok<-TRUE;list(cluster=cl,metadata=meta)
}
g3_pool_apply <- function(pool,tasks) {
  parallel::parLapply(pool$cluster,tasks,function(task) {
    e<-get('.G3_WORKER',envir=.GlobalEnv);e$g3_task(task,e$ctx)
  })
}
g3_run_impl <- function(pkg,recover=FALSE) {
  st<-g3_verify_run(pkg,deep=TRUE);run<-st$run;cfg<-st$cfg;sig<-st$signature
  g3_prelaunch_gate(run,sig)
  if(file.exists(file.path(run,'CALIBRATION_COMPLETE.rds'))) {
    g3_read_envelope(file.path(run,'CALIBRATION_COMPLETE.rds'),'CALIBRATION_COMPLETE',sig)
    cat('G3 already complete. NEXT: g3_summarize_collect()\n');return(invisible(run))
  }
  plan<-g3_get_plan(st);g3_plan_check(plan,cfg$scenarios,cfg$reserved_state)
  lock<-g3_lock(run,recover=recover);on.exit(g3_release(lock),add=TRUE)
  root<-file.path(run,'batches');nb<-as.integer(cfg$total_tasks/cfg$batch_size)
  valid_names<-paste0(vapply(seq_len(nb),g3_batch_key,character(1)),'.done')
  existing<-list.files(root,pattern='\\.done$',full.names=FALSE)
  root_names<-list.files(root,all.files=TRUE,no..=TRUE)
  g3_assert(all(root_names %in% valid_names | grepl('^B[0-9]{6}\\.pending_[0-9]+$',root_names)),
            'Unrecognized entry in checkpoint directory; preserve it for review.')
  g3_assert(all(existing %in% valid_names),'Unexpected committed batch; cannot silently omit it.')
  pending<-list.files(root,pattern='\\.pending_',full.names=TRUE)
  if(length(pending)) {
    g3_assert(isTRUE(recover),'Uncommitted batch exists. Use recover=TRUE only after stopping previous processes.')
    for(p in pending) {
      dst<-file.path(run,'recovery',paste0(basename(p),'_',format(Sys.time(),'%Y%m%dT%H%M%S')))
      g3_assert(file.rename(p,dst),'Cannot preserve uncommitted batch.')
      g3_note(run,'UNCOMMITTED_BATCH_PRESERVED',basename(dst))
    }
  }
  done<-rep(FALSE,nb)
  for(b in seq_len(nb))if(paste0(g3_batch_key(b),'.done') %in% existing) {
    ids<-((b-1L)*20L+1L):(b*20L);tasks<-g3_plan_tasks(plan,ids)
    xx<-g3_batch_read(root,g3_batch_key(b),sig,tasks)
    g3_assert(all(vapply(xx,`[[`,logical(1),'ok')),'A committed runtime-error task exists; preserve it and return for review.')
    done[b]<-TRUE
  }
  cat(sum(done)*20L,'/ 66000 tasks already committed and verified.\n',sep='')
  pool<-g3_pool(pkg,cfg,cfg$workers,file.path(run,'worker_console.log'))
  on.exit(parallel::stopCluster(pool$cluster),add=TRUE)
  saveRDS(pool$metadata,file.path(run,paste0('worker_environment_',format(Sys.time(),'%Y%m%dT%H%M%S'),'.rds')))
  start<-proc.time()[['elapsed']];fresh<-0L
  g3_note(run,'CALIBRATION_STARTED_OR_RESUMED',paste('workers',cfg$workers,'tasks_remaining',sum(!done)*20L))
  for(b in which(!done)) {
    ids<-((b-1L)*20L+1L):(b*20L);tasks<-g3_plan_tasks(plan,ids)
    xx<-tryCatch(g3_pool_apply(pool,tasks),error=function(e) {
      g3_note(run,'WORKER_TRANSPORT_FAILURE',paste('batch',b,conditionMessage(e)))
      stop('Worker transport failed. In-flight tasks are uncommitted; preserve logs and recover explicitly.',call.=FALSE)
    })
    g3_batch_commit(root,g3_batch_key(b),sig,tasks,xx)
    done[b]<-TRUE;fresh<-fresh+20L
    states<-vapply(xx,`[[`,logical(1),'ok')
    if(!all(states)) {
      g3_note(run,'COMMITTED_RUNTIME_ERROR',paste(vapply(xx[!states],`[[`,character(1),'error'),collapse=' | '))
      stop('A task raised an engineering/numerical error and was retained. STOP for review; do not drop or replace it.',call.=FALSE)
    }
    elapsed<-proc.time()[['elapsed']]-start;left<-sum(!done)*20L
    cat(sprintf('G3 %d/66000 | %s reps %d-%d | elapsed %.1f h | projected remaining %.1f h\n',
                sum(done)*20L,tasks[[1]]$scenario_id,tasks[[1]]$replicate,tasks[[length(tasks)]]$replicate,
                elapsed/3600,if(fresh>0)elapsed/fresh*left/3600 else NA_real_))
    utils::flush.console()
    g3_note(run,'BATCH_COMMITTED',paste(b,'tasks',sum(done)*20L,'of',66000L))
  }
  g3_assert(all(done),'Incomplete calibration; no completion record created.')
  # Completion inventory binds all atomic receipts/payloads. Summary revalidates exact task sets.
  inventory<-do.call(rbind,lapply(seq_len(nb),function(b){d<-file.path(root,paste0(g3_batch_key(b),'.done'))
    data.frame(batch=b,task_first=(b-1L)*20L+1L,task_last=b*20L,
               payload_sha256=g3_sha(file.path(d,'payload.rds')),receipt_sha256=g3_sha(file.path(d,'receipt.rds')))}))
  g3_csv(inventory,file.path(run,'batch_manifest.csv'))
  g3_write_envelope(file.path(run,'CALIBRATION_COMPLETE.rds'),list(n_tasks=66000L,n_batches=nb,
                     batch_manifest_sha256=g3_sha(file.path(run,'batch_manifest.csv'))),
                    'CALIBRATION_COMPLETE',sig)
  cat('COMPLETE: all 66,000 support-calibration attempts retained.\nNEXT: g3_summarize_collect()\n')
  cat('NO DEFINITIVE CONFIRMATION / NO OUTCOME RELEASE.\n')
  invisible(run)
}
