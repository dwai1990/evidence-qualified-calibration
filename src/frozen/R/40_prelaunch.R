# G3 prelaunch. All tests are separate from calibration; no reserved G3 tasks executed.
g3_test_harness <- function() {
  e<-new.env(parent=baseenv());e$rows<-list();e$details<-list()
  e$check<-function(name,code) {
    err<-'';val<-tryCatch(force(code),error=function(x){err<<-conditionMessage(x);FALSE})
    pass<-isTRUE(val)
    e$rows[[length(e$rows)+1L]]<-data.frame(test=name,pass=pass,detail=if(pass)'OK' else err,stringsAsFactors=FALSE)
    invisible(pass)
  }
  e$error<-function(expr)inherits(try(force(expr),silent=TRUE),'try-error')
  e$table<-function()do.call(rbind,e$rows)
  e
}
g3_test_metrics <- function(pkg,t) {
  rules<-g3_read_csv(file.path(pkg,'config/support_rules.csv'))
  support<-data.frame(cycle=g3_cycles,observed_event_n=c(30L,30L,30L),risk_kish_W=c(100,100,100),risk_kish_E=c(120,120,120))
  t$check('support_all_four',all(g3_masks('OK','OK',c(.1,.2,.05),48,support,rules)$mask))
  t$check('support_event_boundary_exact',{
    z<-support;z$observed_event_n[1]<-5
    identical(unname(g3_masks('OK','OK',c(.1,.2,.05),48,z,rules)$mask),c(TRUE,TRUE,FALSE,FALSE))})
  t$check('support_missing_cycle_not_skipped',{
    z<-support;z$risk_kish_W[2]<-NA_real_
    identical(unname(g3_masks('OK','OK',c(.1,.2,.05),48,z,rules)$mask),c(TRUE,FALSE,FALSE,FALSE))})
  t$check('support_duplicate_cycle_rejected',{
    z<-support;z$cycle[3]<-z$cycle[2]
    !any(g3_masks('OK','OK',c(.1,.2,.05),48,z,rules)$mask)})
  t$check('support_df_boundary_exact',identical(unname(g3_masks('OK','OK',c(.1,.2,.05),8,support,rules)$mask),c(TRUE,TRUE,FALSE,FALSE)))
  t$check('support_degenerate_excluded',!any(g3_masks('OK','DEGENERATE',c(.1,.1,0),48,support,rules)$mask))
  t$check('support_nonestimable_excluded',!any(g3_masks('NONESTIMABLE','NO_POINT_ESTIMATE',rep(NA_real_,3),48,support,rules)$mask))
  t$check('support_boundary_excluded',!any(g3_masks('OK','UNSUPPORTED',c(.1,.1,.01),48,support,rules)$mask))
  t$check('support_finite_positive_joint_variance',!any(g3_masks('OK','OK',c(.1,NA_real_,.01),48,support,rules)$mask))
  golden<-g3_read_csv(file.path(pkg,'tests/mc_expected_python.csv'));expected<-stats::setNames(golden$expected,golden$metric)
  inp<-g3_read_csv(file.path(pkg,'tests/mc_fixture.csv'));m<-g3_error_metrics(inp$error,inp$estimated_variance)
  for(name in intersect(names(m),names(expected)))local({nn<-name;t$check(paste0('mc_python_',nn),abs(m[[nn]]-expected[[nn]])<=1e-12)})
  for(tag in c('q','c','s','zero','all'))local({
    z<-switch(tag,q=c(8,10),c=c(6,8),s=c(6,10),zero=c(0,10),all=c(10,10))
    ci<-g3_cp(z[1],z[2]);ex<-expected[paste0(tag,c('_est','_lo','_hi'))]
    t$check(paste0('cp_python_',tag),g3_equal_numeric(unname(ci[1:3]),unname(ex),1e-12))
  })
  t$check('qcs_distinct_denominators',{
    reported<-c(rep(TRUE,8L),FALSE,FALSE);covered<-c(rep(TRUE,6L),FALSE,FALSE,FALSE,FALSE)
    q<-sum(reported)/length(reported);c<-sum(reported & covered)/sum(reported);s<-sum(reported & covered)/length(reported)
    abs(q*c-s)<1e-15 && q==.8 && c==.75 && s==.6
  })
  t$check('cp_zero_denominator_undefined',all(is.na(g3_cp(0L,0L))))
  t$check('cp_impossible_numerator_rejected',t$error(g3_cp(11,10)))
  t$check('moments_empty_undefined',all(is.na(g3_error_metrics(numeric(),numeric())[c('B_lower','A_upper')])))
  t$check('moments_zero_empirical_sd_undefined',all(is.na(g3_error_metrics(rep(.1,5),rep(.01,5))[c('B_lower','A_lower')])))
  t$check('matching_subset_not_silent_na_drop',is.na(g3_error_metrics(c(-1,0,1),c(1,NA,1))[['root_mean_variance']]))
  t$check('classification_inside',g3_classify(.945,.955,.94,.96)=='WITHIN_TARGET')
  t$check('classification_overlap',g3_classify(.935,.95,.94,.96)=='UNRESOLVED')
  t$check('classification_disjoint',g3_classify(.91,.93,.94,.96)=='CONTRADICTED')
  t$check('classification_undefined',g3_classify(NA_real_,.96,.94,.96)=='UNDEFINED')
  t$check('classification_touching_is_unresolved',g3_classify(.93,.94,.94,.96)=='UNRESOLVED')
  t$check('classification_exact_target_inclusive',g3_classify(.94,.96,.94,.96)=='WITHIN_TARGET')
  proto<-expand.grid(candidate=c('S0','S1','S2','S3'),metric=c('q','c','B','A'),stringsAsFactors=FALSE)
  proto$scenario_id<-'TEST';proto$domain<-'TEST';proto$quantity<-'TEST';proto$selection_family<-TRUE
  proto$classification<-'WITHIN_TARGET'
  t$check('selection_least_restrictive',g3_selection(proto,1L)$candidate=='S0')
  t$check('selection_unresolved_not_validation',{
    z<-proto;z$classification[z$candidate=='S0']<-'UNRESOLVED'
    x<-g3_selection(z,1L);x$candidate=='S0'&&x$decision=='PROVISIONAL_CANDIDATE_ONLY'})
  t$check('selection_contradicted_moves_to_S1',{
    z<-proto;z$classification[z$candidate=='S0'&z$metric=='c']<-'CONTRADICTED'
    g3_selection(z,1L)$candidate=='S1'})
  t$check('selection_all_contradicted_modify',{
    z<-proto;z$classification[z$metric=='c']<-'CONTRADICTED';g3_selection(z,1L)$decision=='MODIFY'})
  t$check('selection_undefined_inconclusive',{
    z<-proto;z$classification[z$metric=='c']<-'CONTRADICTED';z$classification[z$candidate=='S0'&z$metric=='c']<-'UNDEFINED'
    g3_selection(z,1L)$decision=='INCONCLUSIVE'})
  t$check('selection_missing_assessment_stops',t$error(g3_selection(proto[-1L,],1L)))
  t$check('selection_duplicate_assessment_stops',t$error(g3_selection(rbind(proto[-1L,],proto[2L,]),1L)))
  # Differentiate B and log A as functions of the moment vector, not pilot outcomes.
  mu<-.2;m2<-1.7;v<-.9;n<-11;k<-n/(n-1);D<-k*(m2-mu^2)
  fB<-function(a)a[1]/sqrt(k*(a[2]-a[1]^2))
  fL<-function(a).5*(log(a[3])-log(k*(a[2]-a[1]^2)))
  a<-c(mu,m2,v);h<-1e-6
  fd<-function(f)vapply(1:3,function(j){b<-a;c<-a;b[j]<-b[j]+h;c[j]<-c[j]-h;(f(b)-f(c))/(2*h)},numeric(1))
  t$check('gradient_B_finite_difference',max(abs(fd(fB)-c(D^(-.5)+k*mu^2*D^(-1.5),-k*mu/(2*D^1.5),0)))<1e-7)
  t$check('gradient_logA_finite_difference',max(abs(fd(fL)-c(k*mu/D,-k/(2*D),1/(2*v))))<1e-7)
  invisible(NULL)
}
g3_normalized_task <- function(x) x[c('ok','error','task_id','scenario_id','replicate','stage','results','support','seed_start','seed_end','input_sha256','logs')]
g3_prelaunch_impl <- function(pkg) {
  st<-g3_verify_run(pkg,deep=TRUE);run<-st$run;sig<-st$signature;cfg<-st$cfg
  g3_assert(!length(list.files(file.path(run,'batches'),pattern='\\.done$')),
            'Calibration checkpoints exist; do not rerun prelaunch after observing calibration.')
  if(file.exists(file.path(run,'PRELAUNCH_PASS.rds'))) {
    g3_prelaunch_gate(run,sig)
    cat('G3 prelaunch already passed for these exact parents/code. NEXT: g3_run()\n');return(invisible(run))
  }
  g3_assert(!file.exists(file.path(run,'PRELAUNCH_FAILED.rds')),'A prior prelaunch failure exists. Preserve it for review; do not bypass it.')
  lock<-g3_lock(run);on.exit(g3_release(lock),add=TRUE)
  td<-file.path(run,'prelaunch',paste0('TEST_',format(Sys.time(),'%Y%m%dT%H%M%S')))
  dir.create(td,recursive=TRUE);t<-g3_test_harness();passed<-FALSE
  on.exit({
    if(!passed) {
      tab<-t$table();if(is.null(tab))tab<-data.frame(test='prelaunch_aborted',pass=FALSE,detail='Aborted before any test completed.')
      g3_csv(tab,file.path(td,'prelaunch_tests.csv'))
      if(!file.exists(file.path(run,'PRELAUNCH_FAILED.rds')))
        g3_write_envelope(file.path(run,'PRELAUNCH_FAILED.rds'),list(results=file.path(td,'prelaunch_tests.csv')),'PRELAUNCH_FAILED',sig)
    }
  },add=TRUE)
  g3_test_metrics(pkg,t)
  plan<-g3_get_plan(st)
  t$check('full_reserved_taskmap', {g3_plan_check(plan,cfg$scenarios,cfg$reserved_state);TRUE})
  t$check('wrong_envelope_parent_rejected',t$error(g3_read_envelope(file.path(run,'TASK_PLAN.rds'),'TASK_PLAN','WRONG_PARENT')))
  t$check('tampered_envelope_checksum_rejected',{
    z<-readRDS(file.path(run,'TASK_PLAN.rds'));z$body$replicate[1L]<-2L
    f<-file.path(td,'intentional_tampered_plan.rds');saveRDS(z,f)
    t$error(g3_read_envelope(f,'TASK_PLAN',sig))})
  t$check('bad_task_map_order_rejected',{
    z<-plan;z$replicate[1]<-2L;t$error(g3_plan_check(z,cfg$scenarios,cfg$reserved_state))})
  t$check('bad_task_map_seed_rejected',{
    z<-plan;z$seed7[1]<-z$seed7[1]+1L;t$error(g3_plan_check(z,cfg$scenarios,cfg$reserved_state))})
  if(any(!t$table()$pass))stop('G3 mathematical/mask/task-map tests failed. No calibration started.',call.=FALSE)
  cat('G3 unit/mask/Monte Carlo tests passed; loading existing population for six full-evaluator checks.\n')
  ctx<-g3_context(pkg,cfg$parents,load_population=TRUE);g3_validate_config(ctx)
  oldseeds<-g3_read_csv(file.path(pkg,'reference/pilot_full_seed_ledger.csv'))
  ss<-oldseeds[match(paste(g3_pilot_cells,1L),paste(oldseeds$scenario_id,oldseeds$replicate)),,drop=FALSE]
  g3_assert(nrow(ss)==6L&&!anyNA(ss$seed_state),'Six permitted pilot states missing.')
  tasks<-lapply(seq_len(6L),function(i)list(task_id=as.integer(-i),scenario_id=ss$scenario_id[i],replicate=1L,
                 seed=as.integer(strsplit(ss$seed_state[i],'|',fixed=TRUE)[[1L]]),stage='PRELAUNCH_PILOT_REPLAY'))
  serial<-lapply(tasks,function(task)g3_task(task,ctx))
  t$check('six_serial_tasks_complete',all(vapply(serial,`[[`,logical(1),'ok')))
  for(i in seq_len(6L))local({ii<-i;t$check(paste0('serial_task_schema_',ii),{g3_check_task_result(serial[[ii]],tasks[[ii]]);TRUE})})
  # Warning preservation on failure is tested with a complete copy of the synthetic context.
  # Environment `$` lookup is local to the environment; merely setting parent=ctx does not clone
  # ctx bindings such as scenarios. Copy the bindings first, then override only sample_population.
  badctx<-list2env(as.list.environment(ctx,all.names=TRUE),parent=parent.env(ctx))
  badctx$sample_population<-function(kappa){warning('INTENTIONAL_G3_TEST_WARNING');stop('INTENTIONAL_G3_TEST_ERROR')}
  bad<-g3_task(tasks[[1L]],badctx)
  t$check('warnings_retained_on_failed_attempt',!bad$ok && identical(bad$error,'INTENTIONAL_G3_TEST_ERROR') &&
          identical(bad$logs$type,c('WARNING','ERROR')) &&
          identical(bad$logs$message,c('INTENTIONAL_G3_TEST_WARNING','INTENTIONAL_G3_TEST_ERROR')))
  pool<-g3_pool(pkg,cfg,cfg$workers,file.path(td,'worker_console.log'))
  pool_active<-TRUE
  on.exit(if(pool_active)parallel::stopCluster(pool$cluster),add=TRUE)
  worker<-g3_pool_apply(pool,tasks)
  for(i in seq_len(6L))local({ii<-i;t$check(paste0('full_evaluator_serial_worker_',ii),
             identical(g3_normalized_task(serial[[ii]]),g3_normalized_task(worker[[ii]])))})
  ref<-g3_read_csv(file.path(pkg,'reference/replay_results.csv'));refsup<-g3_read_csv(file.path(pkg,'reference/replay_cycle_support.csv'))
  diffs<-list();di<-0L
  for(i in seq_len(6L)) {
    a<-serial[[i]]$results;b<-ref[ref$scenario_id==tasks[[i]]$scenario_id & ref$replicate==1L,,drop=FALSE]
    b<-b[match(a$domain,b$domain),,drop=FALSE]
    cols<-setdiff(intersect(names(a),names(b)),c('scenario_id','replicate','domain'))
    for(col in cols) {
      aa<-a[[col]];bb<-b[[col]]
      same<-if(is.numeric(aa))g3_equal_numeric(aa,bb,1e-10) else {
        aa<-as.character(aa);bb<-as.character(bb);aa[is.na(aa)]<-'';bb[is.na(bb)]<-'';identical(aa,bb)
      }
      di<-di+1L;diffs[[di]]<-data.frame(scenario_id=tasks[[i]]$scenario_id,field=col,pass=same)
    }
    aa<-serial[[i]]$support;bb<-refsup[refsup$scenario_id==tasks[[i]]$scenario_id & refsup$replicate==1L,,drop=FALSE]
    bb<-bb[match(paste(aa$domain,aa$cycle),paste(bb$domain,bb$cycle)),,drop=FALSE]
    for(col in setdiff(intersect(names(aa),names(bb)),c('scenario_id','replicate','domain','cycle'))) {
      di<-di+1L;diffs[[di]]<-data.frame(scenario_id=tasks[[i]]$scenario_id,field=paste0('support:',col),
                                       pass=g3_equal_numeric(aa[[col]],bb[[col]],1e-10))
    }
  }
  dtab<-do.call(rbind,diffs);g3_csv(dtab,file.path(td,'parent_replay_comparison.csv'))
  t$check('six_tasks_parent_replay_comparison',all(dtab$pass))
  # Real atomic batch functions exercised with two completed full-evaluator tasks.
  br<-file.path(td,'restart_fixture');dir.create(br)
  tt<-tasks[1:2];vv<-serial[1:2]
  g3_batch_commit(br,'FIRST',sig,tt[1L],vv[1L])
  t$check('committed_batch_restart_read',identical(g3_batch_read(br,'FIRST',sig,tt[1L]),vv[1L]))
  t$check('wrong_batch_parent_rejected',t$error(g3_batch_read(br,'FIRST','WRONG_PARENT',tt[1L])))
  t$check('wrong_batch_task_spec_rejected',t$error(g3_batch_read(br,'FIRST',sig,tt[2L])))
  t$check('duplicate_commit_rejected',t$error(g3_batch_commit(br,'FIRST',sig,tt[1L],vv[1L])))
  # A partial write is not a committed result and is never silently promoted.
  partial<-file.path(br,'SECOND.pending_test');dir.create(partial);writeBin(as.raw(1:10),file.path(partial,'payload.rds'))
  t$check('uncommitted_partial_not_accepted',t$error(g3_batch_read(br,'SECOND',sig,tt[2L])))
  g3_assert(file.rename(partial,file.path(td,'preserved_partial_write')),'Could not preserve partial-write fixture.')
  rerun<-g3_pool_apply(pool,tt[2L])
  g3_batch_commit(br,'SECOND',sig,tt[2L],rerun)
  combined<-c(g3_batch_read(br,'FIRST',sig,tt[1L]),g3_batch_read(br,'SECOND',sig,tt[2L]))
  t$check('full_evaluator_interrupted_restart_equivalence',
           identical(lapply(combined,g3_normalized_task),lapply(vv,g3_normalized_task)))
  t$check('exact_once_two_task_consolidation',identical(vapply(combined,`[[`,integer(1),'task_id'),c(-1L,-2L)))
  corrupt<-file.path(br,'CORRUPT.done');dir.create(corrupt)
  file.copy(list.files(file.path(br,'FIRST.done'),full.names=TRUE),corrupt)
  writeBin(as.raw(1:20),file.path(corrupt,'payload.rds'))
  # key FIRST requested through copied directory name FIRST at a separate root, to exercise checksum rather than key mismatch.
  cr<-file.path(td,'corruption_root');dir.create(cr);file.rename(corrupt,file.path(cr,'FIRST.done'))
  t$check('corrupt_payload_rejected',t$error(g3_batch_read(cr,'FIRST',sig,tt[1L])))
  mal<-vv;mal[[1L]]$results<-mal[[1L]]$results[-1L,,drop=FALSE]
  t$check('missing_domain_row_rejected',t$error(g3_check_task_result(mal[[1L]],tt[[1L]])))
  mal<-vv;mal[[1L]]$seed_start[7L]<-mal[[1L]]$seed_start[7L]+1L
  t$check('wrong_start_state_rejected',t$error(g3_check_task_result(mal[[1L]],tt[[1L]])))
  g3_csv(do.call(rbind,lapply(seq_along(serial),function(i)data.frame(
      scenario_id=tasks[[i]]$scenario_id,seed=paste(tasks[[i]]$seed,collapse='|'),
      serial_input_sha256=serial[[i]]$input_sha256,worker_input_sha256=worker[[i]]$input_sha256,
      serial_seconds=serial[[i]]$elapsed_seconds,worker_seconds=worker[[i]]$elapsed_seconds,
      worker_vheap_max_mb=worker[[i]]$memory$vcells_max_mb))),file.path(td,'full_evaluator_prelaunch.csv'))
  saveRDS(list(tasks=tasks,serial=serial,worker=worker,worker_metadata=pool$metadata),file.path(td,'prelaunch_full_evidence.rds'))
  parallel::stopCluster(pool$cluster);pool_active<-FALSE
  tab<-t$table();g3_csv(tab,file.path(td,'prelaunch_tests.csv'))
  if(any(!tab$pass)) {
    fail_path<-file.path(run,'PRELAUNCH_FAILED.rds')
    if(!file.exists(fail_path))
      g3_write_envelope(fail_path,list(results=file.path(td,'prelaunch_tests.csv'),
                        results_sha256=g3_sha(file.path(td,'prelaunch_tests.csv')),
                        failed_tests=tab$test[!tab$pass]),'PRELAUNCH_FAILED',sig)
    g3_note(run,'PRELAUNCH_FAILED',paste(tab$test[!tab$pass],collapse='|'))
    stop('G3 prelaunch has failed checks. STOP; run g3_collect_diagnostics().',call.=FALSE)
  }
  manifest<-data.frame(relative_path=substring(list.files(td,recursive=TRUE,full.names=TRUE),nchar(run)+2L),stringsAsFactors=FALSE)
  manifest$sha256<-vapply(file.path(run,manifest$relative_path),g3_sha,character(1))
  g3_csv(manifest,file.path(td,'PRELAUNCH_EVIDENCE_MANIFEST.csv'))
  rel<-substring(file.path(td,'prelaunch_tests.csv'),nchar(run)+2L)
  g3_write_envelope(file.path(run,'PRELAUNCH_PASS.rds'),list(test_results=rel,
        test_results_sha256=g3_sha(file.path(td,'prelaunch_tests.csv')),n_tests=nrow(tab),
        evidence_manifest=substring(file.path(td,'PRELAUNCH_EVIDENCE_MANIFEST.csv'),nchar(run)+2L),
        evidence_manifest_sha256=g3_sha(file.path(td,'PRELAUNCH_EVIDENCE_MANIFEST.csv'))),
        'PRELAUNCH_PASS',sig)
  passed<-TRUE;g3_note(run,'PRELAUNCH_PASSED',paste(nrow(tab),'checks; no calibration observations used.'))
  cat('PASS: G3 prelaunch checks. Six full-evaluator serial/worker checks and restart tests complete.\n')
  cat('NEXT: g3_run()\nNO DEFINITIVE CONFIRMATION / NO OUTCOME RELEASE.\n')
  invisible(run)
}
