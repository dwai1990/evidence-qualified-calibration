# Consolidation reads only checksum-verified synthetic task outputs. Truth is joined here, never by the estimator.
g3_write_gzip_csv <- function(x,path) {
  con<-gzfile(path,open='wt');on.exit(close(con),add=TRUE)
  utils::write.table(g3_export_precision(x),con,sep=',',quote=TRUE,row.names=FALSE,col.names=TRUE,na='NA',qmethod='double')
  invisible(path)
}
g3_append_gzip_csv <- function(x,path,append=FALSE) {
  con<-gzfile(path,open=if(append)'at' else 'wt');on.exit(close(con),add=TRUE)
  utils::write.table(g3_export_precision(x),con,sep=',',quote=TRUE,row.names=FALSE,col.names=!append,append=FALSE,na='NA',qmethod='double')
  invisible(path)
}
g3_return_archive <- function(pkg,run,status,summary_dir=NULL) {
  stamp<-format(Sys.time(),'%Y%m%dT%H%M%S')
  out<-file.path(run,'returns',paste0('G3_',status,'_',stamp));payload<-file.path(out,'payload')
  dir.create(payload,recursive=TRUE)
  put<-function(from,relative) {
    to<-file.path(payload,relative);dir.create(dirname(to),recursive=TRUE,showWarnings=FALSE)
    g3_assert(file.copy(from,to,overwrite=FALSE),paste('Return copy failed:',relative))
  }
  # All immutable package sources and declarations, including complete read-only parent archive.
  pm<-g3_read_csv(file.path(pkg,'PACKAGE_MANIFEST.csv'))
  keep<-pm$relative_path
  for(p in keep)put(file.path(pkg,p),file.path('package',p))
  put(file.path(pkg,'PACKAGE_MANIFEST.csv'),'package/ISSUED_PACKAGE_MANIFEST.csv')
  if(!is.null(summary_dir)) {
    paths<-list.files(summary_dir,recursive=TRUE,full.names=TRUE)
    for(p in paths)if(!dir.exists(p))put(p,file.path('calibration',substring(p,nchar(summary_dir)+2L)))
  }
  pfiles<-list.files(file.path(run,'prelaunch'),recursive=TRUE,full.names=TRUE)
  # Keep executed prelaunch fixtures, including bounded corruption examples as historical test evidence.
  for(p in pfiles)if(!dir.exists(p))put(p,file.path('prelaunch',substring(p,nchar(file.path(run,'prelaunch'))+2L)))
  top<-list.files(run,recursive=FALSE,full.names=TRUE)
  top<-top[!dir.exists(top)]
  for(p in top)put(p,file.path('run',basename(p)))
  # Recovery may contain incomplete batch data. Return a manifest/log of it, not unidentified payload bytes.
  recovery<-list.files(file.path(run,'recovery'),recursive=TRUE,full.names=TRUE)
  if(length(recovery)) {
    recovery<-recovery[!dir.exists(recovery)]
    g3_csv(data.frame(path=substring(recovery,nchar(run)+2L),size_bytes=as.numeric(file.info(recovery)$size),
                       sha256=vapply(recovery,g3_sha,character(1))),file.path(payload,'run/recovery_manifest.csv'))
  }
  if(status=='DIAGNOSTICS') {
    # Expose recorded runtime errors/warnings without claiming an incomplete study is calibration evidence.
    dirs<-list.dirs(file.path(run,'batches'),recursive=FALSE,full.names=TRUE)
    rows<-list();kk<-0L
    for(d in dirs[grepl('\\.done$',dirs)]) {
      kk<-kk+1L
      rows[[kk]]<-data.frame(batch=basename(d),payload_sha256=tryCatch(g3_sha(file.path(d,'payload.rds')),error=function(e)NA_character_),
                              receipt_sha256=tryCatch(g3_sha(file.path(d,'receipt.rds')),error=function(e)NA_character_))
    }
    if(length(rows))g3_csv(do.call(rbind,rows),file.path(payload,'run/partial_checkpoint_inventory.csv'))
    # Decode only valid, parent-bound G3 batches; never deserialize a checksum-invalid payload.
    rec<-try(g3_read_envelope(file.path(run,'RUN_CONTRACT.rds'),'RUN_CONTRACT'),silent=TRUE)
    if(!inherits(rec,'try-error')) {
      st<-list(run=run,cfg=rec$body,signature=g3_obj_sha(rec$body))
      plan<-try(g3_get_plan(st),silent=TRUE);diagnostic_logs<-list();dl<-0L
      if(!inherits(plan,'try-error'))for(d in dirs[grepl('\\.done$',dirs)]) {
        key<-sub('\\.done$','',basename(d));bn<-suppressWarnings(as.integer(sub('^B','',key)))
        if(is.na(bn)||bn<1L||bn>3300L)next
        tasks<-g3_plan_tasks(plan,((bn-1L)*20L+1L):(bn*20L))
        values<-try(g3_batch_read(file.path(run,'batches'),key,st$signature,tasks),silent=TRUE)
        if(inherits(values,'try-error')) {
          dl<-dl+1L;diagnostic_logs[[dl]]<-data.frame(batch=key,task_id=NA_integer_,type='CHECKPOINT_INVALID',message=as.character(values))
        } else for(x in values) {
          if(nrow(x$logs)) {
            dl<-dl+1L;diagnostic_logs[[dl]]<-cbind(data.frame(batch=key,task_id=x$task_id),x$logs)
          }
          if(!isTRUE(x$ok)) {
            dir.create(file.path(payload,'failed_tasks'),showWarnings=FALSE)
            saveRDS(x,file.path(payload,'failed_tasks',sprintf('task_%06d.rds',x$task_id)))
          }
        }
      }
      if(length(diagnostic_logs))g3_csv(do.call(rbind,diagnostic_logs),file.path(payload,'run/failed_attempt_and_warning_log.csv'))
    }
  }
  boundary<-data.frame(item=c('real_participant_objects','actual_prediction_arrays','protected_validation_outcomes',
            'reserve_objects','MI_model_prediction_reruns','population_regeneration','JKn_during_calibration','definitive_confirmation','outcome_release'),
            package_authorized=FALSE,scope='DECLARED_ALLOWLIST_AND_SOURCE_LOGIC_NOT_OS_TELEMETRY')
  g3_csv(boundary,file.path(payload,'BOUNDARY_SCOPE.csv'))
  writeLines(c(paste('G3 evidence state:',status),
               if(status=='SUPPORT_CALIBRATION')'READY FOR PRO SUPPORT-CALIBRATION REVIEW.' else 'INCOMPLETE G3: READY FOR IMPLEMENTATION/ERROR REVIEW ONLY.',
               'NO DEFINITIVE CONFIRMATION / NO OUTCOME RELEASE.'),file.path(payload,'READ_THIS_STATUS.txt'))
  p<-list.files(payload,recursive=TRUE,full.names=TRUE);p<-p[!dir.exists(p)]
  m<-data.frame(relative_path=substring(p,nchar(payload)+2L),size_bytes=as.numeric(file.info(p)$size),sha256=vapply(p,g3_sha,character(1)))
  g3_csv(m,file.path(payload,'OUTPUT_MANIFEST.csv'))
  oldwd<-getwd();on.exit(setwd(oldwd),add=TRUE);setwd(payload)
  archive<-file.path(normalizePath(out,winslash='/',mustWork=TRUE),paste0('NLM_R03_STAGEC_G3_',status,'_RETURN_',stamp,'.zip'))
  names<-list.files('.',recursive=TRUE,full.names=FALSE)
  result<-try(if(requireNamespace('zip',quietly=TRUE))zip::zipr(archive,files=names,root='.') else
                utils::zip(archive,files=names,flags='-r9Xq'),silent=TRUE)
  good<-!inherits(result,'try-error')&&file.exists(archive)&&file.info(archive)$size>0
  if(good) {
    listing<-try(utils::unzip(archive,list=TRUE),silent=TRUE)
    good<-!inherits(listing,'try-error')&&setequal(listing$Name,names)
  }
  if(!good) {
    # Internal tar requires no separately installed ZIP utility.
    archive<-sub('\\.zip$','.tar.gz',archive)
    result<-try(utils::tar(archive,files=names,compression='gzip',tar='internal'),silent=TRUE)
    good<-!inherits(result,'try-error')&&file.exists(archive)&&file.info(archive)$size>0
  }
  setwd(oldwd)
  cat(if(status=='SUPPORT_CALIBRATION')'READY FOR PRO SUPPORT-CALIBRATION REVIEW.\n' else 'G3 incomplete; diagnostic return only.\n')
  cat('NO DEFINITIVE CONFIRMATION / NO OUTCOME RELEASE.\n')
  if(good)cat('UPLOAD THIS ARCHIVE: ',normalizePath(archive,winslash='/',mustWork=TRUE),'\n',sep='') else
    cat('Archive utility failed. Archive this exact payload folder manually: ',payload,'\n',sep='')
  invisible(if(good)archive else payload)
}
g3_summarize_impl <- function(pkg,recover=FALSE) {
  st<-g3_verify_run(pkg,deep=TRUE);run<-st$run;cfg<-st$cfg;sig<-st$signature
  comp<-g3_read_envelope(file.path(run,'CALIBRATION_COMPLETE.rds'),'CALIBRATION_COMPLETE',sig)$body
  g3_assert(comp$n_tasks==66000L && comp$n_batches==3300L,'Completion count mismatch.')
  g3_assert(g3_sha(file.path(run,'batch_manifest.csv'))==comp$batch_manifest_sha256,'Batch manifest changed.')
  bman<-g3_read_csv(file.path(run,'batch_manifest.csv'))
  g3_assert(nrow(bman)==3300L && identical(as.integer(bman$batch),seq_len(3300L)),'Batch identity list incomplete.')
  plan<-g3_get_plan(st)
  lock<-g3_lock(run,recover=recover);on.exit(g3_release(lock),add=TRUE)
  root<-file.path(run,'batches');expected<-paste0(vapply(seq_len(3300L),g3_batch_key,character(1)),'.done')
  g3_assert(setequal(list.files(root,pattern='\\.done$'),expected),'Cannot consolidate missing/extra committed batches.')
  out<-file.path(run,'summary',paste0('SUMMARY_',format(Sys.time(),'%Y%m%dT%H%M%S')))
  g3_assert(!dir.exists(out),'Summary directory collision.');dir.create(out,recursive=TRUE)
  p<-stats::setNames(cfg$parents$resolved_path,cfg$parents$item);truth<-g3_read_csv(p[['truth']])
  g3_csv(data.frame(role='truth',path=p[['truth']],operation='HASH_VERIFIED_SYNTHETIC_TRUTH_JOIN_SUMMARY_ONLY',
                    scope='NOT_AVAILABLE_TO_ESTIMATOR'),file.path(out,'summary_truth_read_log.csv'))
  reporting<-errors<-matrices<-status_counts<-list();count<-0L
  for(si in seq_len(22L)) {
    sc<-cfg$scenarios[si,,drop=FALSE];all_results<-all_support<-list();task_logs<-task_meta<-list();kk<-0L
    for(b in ((si-1L)*150L+1L):(si*150L)) {
      d<-file.path(root,paste0(g3_batch_key(b),'.done'))
      g3_assert(g3_sha(file.path(d,'payload.rds'))==bman$payload_sha256[b] &&
                  g3_sha(file.path(d,'receipt.rds'))==bman$receipt_sha256[b],'Committed checkpoint changed after completion.')
      ids<-((b-1L)*20L+1L):(b*20L);tasks<-g3_plan_tasks(plan,ids)
      xx<-g3_batch_read(root,g3_batch_key(b),sig,tasks)
      g3_assert(all(vapply(xx,`[[`,logical(1),'ok')),'Runtime failure cannot be converted to statistical nonreporting.')
      for(x in xx) {
        kk<-kk+1L;count<-count+1L;all_results[[kk]]<-x$results;all_support[[kk]]<-x$support
        task_meta[[kk]]<-data.frame(task_id=x$task_id,scenario_id=x$scenario_id,replicate=x$replicate,
          seed_start=paste(x$seed_start,collapse='|'),seed_end=paste(x$seed_end,collapse='|'),
          sampled_input_sha256=x$input_sha256,status='COMPLETE',warnings=sum(x$logs$type=='WARNING'),
          errors=sum(x$logs$type=='ERROR'),elapsed_seconds=x$elapsed_seconds,worker_pid=x$worker_pid,
          vheap_used_mb=x$memory$vcells_used_mb,vheap_max_mb=x$memory$vcells_max_mb,memory_scope=x$memory$scope)
        if(nrow(x$logs))task_logs[[length(task_logs)+1L]]<-cbind(data.frame(task_id=x$task_id,scenario_id=x$scenario_id,
                                                 replicate=x$replicate),x$logs)
      }
    }
    g3_assert(kk==3000L,'Scenario has wrong attempted task count.')
    res<-do.call(rbind,all_results);sup<-do.call(rbind,all_support);meta<-do.call(rbind,task_meta)
    g3_assert(nrow(res)==33000L && nrow(sup)==99000L,'Scenario record counts mismatch.')
    g3_assert(!anyDuplicated(paste(res$task_id,res$domain)) && !anyDuplicated(paste(sup$task_id,sup$domain,sup$cycle)),
              'Duplicate consolidation keys.')
    s<-g3_scenario_summary(res,truth[truth$scenario_id==sc$scenario_id,,drop=FALSE],sc,cfg$targets)
    reporting[[si]]<-s$reporting;errors[[si]]<-s$errors;matrices[[si]]<-s$matrix
    for(v in c('point_status','interval_status')) {
      z<-as.data.frame(table(res$domain,res[[v]]),stringsAsFactors=FALSE);names(z)<-c('domain','state','n')
      z$scenario_id<-sc$scenario_id;z$state_type<-v;status_counts[[length(status_counts)+1L]]<-z
    }
    g3_write_gzip_csv(res,file.path(out,paste0(sc$scenario_id,'_estimates_masks.csv.gz')))
    g3_write_gzip_csv(sup,file.path(out,paste0(sc$scenario_id,'_cycle_support.csv.gz')))
    g3_write_gzip_csv(meta,file.path(out,paste0(sc$scenario_id,'_task_rng_resources.csv.gz')))
    logs<-if(length(task_logs))do.call(rbind,task_logs) else data.frame(task_id=integer(),scenario_id=character(),
                                             replicate=integer(),type=character(),message=character())
    g3_csv(logs,file.path(out,paste0(sc$scenario_id,'_warnings_errors.csv')))
    cat('Summarized ',si,'/22: ',sc$scenario_id,'\n',sep='')
    rm(all_results,all_support,task_meta,res,sup);gc()
  }
  g3_assert(count==66000L,'Consolidated attempt denominator changed.')
  r<-do.call(rbind,reporting);em<-do.call(rbind,errors);mx<-do.call(rbind,matrices)
  g3_assert(nrow(r)==22L*11L*3L*4L && nrow(mx)==22L*11L*3L*4L*4L,'Metric table shape mismatch.')
  sel<-g3_selection(mx,567L)
  g3_csv(r,file.path(out,'q_c_s_reporting_coverage.csv'));g3_csv(em,file.path(out,'matching_subset_error_SE_width_metrics.csv'))
  g3_csv(mx,file.path(out,'candidate_metric_classification_matrix.csv'))
  g3_csv(sel$table,file.path(out,'candidate_adjudication.csv'))
  g3_csv(do.call(rbind,status_counts),file.path(out,'all_status_counts.csv'))
  g3_csv(data.frame(decision=sel$decision,provisional_candidate=sel$candidate,interpretation=sel$interpretation,
                     confirmation_authorized=FALSE,outcome_release_authorized=FALSE),file.path(out,'PROVISIONAL_SELECTION_ONLY.csv'))
  file.copy(file.path(pkg,'docs','PARENT_ERROR_ADJUDICATION.csv'),file.path(out,'APPENDED_PARENT_ERROR_ADJUDICATION.csv'))
  g3_note(run,'SUPPORT_CALIBRATION_SUMMARIZED',paste(sel$decision,sel$candidate,'NOT confirmation'))
  writeLines(c('Completed fixed support-calibration workload: 66,000 attempted datasets.',
               paste('Development decision:',sel$decision),paste('Provisional candidate:',sel$candidate),
               'Marginal Monte Carlo diagnostics; no simultaneous validation or scientific acceptance is asserted.',
               'Definitive confirmation and all protected outcomes remain closed.'),file.path(out,'SUMMARY_README.txt'))
  g3_return_archive(pkg,run,'SUPPORT_CALIBRATION',summary_dir=out)
}
g3_diagnostics_impl <- function(pkg) {
  # Does not bypass a failed gate, recompute estimates, or classify an incomplete study.
  run<-g3_current(pkg)
  g3_return_archive(pkg,run,'DIAGNOSTICS')
}
g3_status_impl <- function(pkg) {
  run<-g3_current(pkg)
  cat('Run: ',run,'\n',sep='')
  cat('Committed batches: ',length(list.files(file.path(run,'batches'),pattern='\\.done$')),' / 3300\n',sep='')
  for(f in c('PRELAUNCH_PASS.rds','PRELAUNCH_FAILED.rds','CALIBRATION_COMPLETE.rds'))cat(f,': ',file.exists(file.path(run,f)),'\n',sep='')
  cat('Status display only; not a checksum audit or scientific release.\n')
  invisible(run)
}
