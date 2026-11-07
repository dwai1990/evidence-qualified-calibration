# Literal sampler definitions are loaded into a context with NO truth ledger.
g3_cycles <- c('2009_2010','2011_2012','2013_2014')
g3_races <- c('Mexican American','Non-Hispanic Black','Non-Hispanic White',
              'Other Hispanic','Other Race - Including Multi-Racial')
g3_domains <- c('OVERALL','Female','Male',g3_races,'CC','RARE_DISPERSED','RARE_CONCENTRATED')
g3_pilot_cells <- c('CORE_K2_C00_TZERO','CORE_K6_C35_TZERO','STRESS_RESIDUAL_CLUSTER',
                    'STRESS_EXTREME_SCORE','STRESS_LOW_EVENT','STRESS_INFORMATIVE_CENSOR')
g3_context <- function(pkg, parents, load_population=TRUE) {
  p <- stats::setNames(parents$resolved_path,parents$item)
  ctx <- new.env(parent=environment(g3_context))
  ctx$scaffold <- g3_read_csv(p[['scaffold']]); ctx$quota <- g3_read_csv(p[['quota']])
  ctx$calibration <- g3_read_csv(p[['calibration']])
  ctx$scenarios <- g3_read_csv(p[['scenarios']])
  ctx$race_levels <- g3_races;ctx$domain_names <- g3_domains
  ctx$required_cycles <- g3_cycles
  ctx$cycle_factor <- c('2009_2010'=.5,'2011_2012'=1,'2013_2014'=1.5)
  ctx$rules <- g3_read_csv(file.path(pkg,'config','support_rules.csv'))
  roles <- c('scaffold','quota','calibration','scenarios',if(load_population)c('population','roster'))
  ctx$read_log <- data.frame(role=roles,path=unname(p[roles]),
      operation=ifelse(roles %in% c('population','roster'),'readRDS_HASH_VERIFIED_SYNTHETIC','read.csv_HASH_VERIFIED_SYNTHETIC'),
      evidence_scope='EXPLICIT_LOADER_LOG_NOT_OS_TELEMETRY',stringsAsFactors=FALSE)
  ctx$evaluator <- new.env(parent=environment(g3_context))
  sys.source(file.path(pkg,'vendor','repaired_estimator.R'),envir=ctx$evaluator)
  sys.source(file.path(pkg,'vendor','sampling_definitions.R'),envir=ctx)
  if(load_population) {
    ctx$pop <- readRDS(p[['population']]);ctx$synthetic_psu <- readRDS(p[['roster']])
    g3_assert(is.list(ctx$pop) && all(lengths(ctx$pop)==5884600L),'Synthetic population vector sizes changed.')
    expected <- c('stratum_id','psu_id','z','x','eligible','female','race','cc','rare_dispersed',
                  'rare_concentrated','extreme_selected','extreme_high','q_base','event_month_base',
                  'event_base','q_low','event_month_low','event_low')
    g3_assert(identical(names(ctx$pop),expected),'Unexpected synthetic population schema.')
    g3_assert(nrow(ctx$synthetic_psu)==9200L && !anyDuplicated(ctx$synthetic_psu$psu_id),
              'Synthetic PSU roster size/key mismatch.')
    g3_assert(all(c('psu_id','stratum_id','stratum_key','cycle','n_h','row_start','residual_sign') %in% names(ctx$synthetic_psu)),
              'Synthetic PSU roster columns missing.')
  }
  ctx
}
g3_validate_config <- function(ctx) {
  s <- ctx$scenarios
  g3_assert(nrow(s)==22L && !anyDuplicated(s$scenario_id) && !anyNA(s),'Scenario table invalid.')
  g3_assert(sum(!s$informative_censoring)==21L && sum(s$pilot)==6L,'Scenario-role assignment changed.')
  g3_assert(nrow(ctx$scaffold)==44L && sum(ctx$scaffold$m_h)==92L,'Synthetic scaffold shape changed.')
  g3_assert(sum(ctx$scaffold$m_h*ctx$scaffold$n_h)==29423L,'Synthetic sample size changed.')
  g3_assert(nrow(ctx$quota)==88L && all(ctx$quota$n_h0>0 & ctx$quota$n_h1>0),'Invalid block quotas.')
  g3_assert(all(ctx$quota$n_h0+ctx$quota$n_h1==ctx$quota$n_h),'Quota sum mismatch.')
  g3_assert(setequal(ctx$scaffold$cycle,g3_cycles),'Cycle mismatch.')
  g3_assert(nrow(ctx$calibration)==7L && all(is.finite(ctx$calibration$a)) && all(is.finite(ctx$calibration$b)),
            'Frozen score-constant schema changed.')
  invisible(TRUE)
}
g3_masks <- function(point_status, interval_status, variance, df, support, rules) {
  exact_cycles <- nrow(support)==3L && !anyDuplicated(support$cycle) && setequal(support$cycle,g3_cycles)
  regular <- identical(point_status,'OK') && identical(interval_status,'OK') &&
             length(variance)==3L && all(is.finite(variance) & variance>0) && is.finite(df) && df>0
  out <- logical(nrow(rules)); why <- character(nrow(rules))
  for(j in seq_len(nrow(rules))) {
    reason <- character()
    if(!regular)reason <- c(reason,paste0('STRUCTURAL_',interval_status))
    if(!exact_cycles)reason <- c(reason,'CYCLE_SCHEMA')
    if(j>1L) {
      if(!is.finite(df) || df<rules$min_df[j])reason <- c(reason,'DF')
      if(!exact_cycles || any(!is.finite(support$observed_event_n)) || any(support$observed_event_n<rules$min_cycle_events[j]))
        reason <- c(reason,'CYCLE_EVENTS')
      for(b in c('W','E')) {
        kk <- support[[paste0('risk_kish_',b)]]
        if(!exact_cycles || length(kk)!=3L || any(!is.finite(kk)) || any(kk<rules$min_cycle_kish[j]))
          reason <- c(reason,paste0('CYCLE_KISH_',b))
      }
    }
    out[j] <- !length(reason);why[j] <- paste(reason,collapse=';')
  }
  g3_assert(all(diff(as.integer(out))<=0L),'Support candidates are not nested.')
  list(mask=stats::setNames(out,rules$candidate),reason=stats::setNames(why,rules$candidate))
}
g3_task <- function(task, ctx) {
  # task is a list carrying exact stage/scenario/repetition/state. No truth is passed.
  start <- g3_seed(task$seed);assign('.Random.seed',start,envir=.GlobalEnv)
  t0 <- proc.time()[['elapsed']];gc(reset=TRUE)
  logs <- g3_empty_logs();result_rows <- list();support_rows <- list()
  input_hash <- NA_character_
  ans <- tryCatch(withCallingHandlers({
    sc <- ctx$scenarios[ctx$scenarios$scenario_id==task$scenario_id,,drop=FALSE]
    g3_assert(nrow(sc)==1L,'Task scenario missing/duplicated.')
    samp <- ctx$sample_population(sc$kappa)
    dat <- ctx$make_sample_df(sc,samp)
    domains <- lapply(g3_domains,function(dn)ctx$domain_vector(dn,samp$idx))
    names(domains) <- g3_domains
    g3_assert(nrow(dat)==29423L && nrow(samp$roster)==92L,'Sample size/PSU shape changed.')
    input_hash <- g3_obj_sha(list(data=dat,roster=samp$roster,domains=domains))
    for(j in seq_along(g3_domains)) {
      dn <- g3_domains[j];d <- domains[[j]]
      ev <- ctx$evaluator$g2r_eval_pair(dat,d,samp$roster,g3_cycles)
      support <- do.call(rbind,lapply(g3_cycles,function(k) {
        ii <- d & dat$cycle==k;ri <- ii & dat$time>=60
        fetch <- function(branch,column) {
          z<-branch$support
          if(is.null(z))return(NA_real_)
          z<-z[z$cycle==k,,drop=FALSE]
          if(nrow(z)!=1L)return(NA_real_)
          as.numeric(z[[column]][1L])
        }
        data.frame(task_id=task$task_id,scenario_id=task$scenario_id,replicate=task$replicate,
                   domain=dn,cycle=k,domain_cycle_n=sum(ii),observed_event_n=sum(ii & dat$event==1),
                   risk_kish_W=if(any(ri))ctx$evaluator$g2r_kish(dat$weight[ri]) else NA_real_,
                   risk_kish_E=if(any(ri))sum(ri) else NA_real_,
                   risk_set_n=sum(ri),W_risk_mass_horizon=fetch(ev$W,'risk_mass_horizon'),
                   E_risk_mass_horizon=fetch(ev$E,'risk_mass_horizon'),
                   W_survival=fetch(ev$W,'survival'),E_survival=fetch(ev$E,'survival'),
                   W_min_factor=fetch(ev$W,'min_factor'),E_min_factor=fetch(ev$E,'min_factor'),
                   stringsAsFactors=FALSE)
      }))
      v <- c(ev$V[1,1],ev$V[2,2],ev$var_delta)
      est <- if(identical(ev$point_status,'OK'))c(ev$W$C,ev$E$C,ev$delta) else rep(NA_real_,3L)
      se <- lo <- hi <- rep(NA_real_,3L)
      if(identical(ev$interval_status,'OK')) {
        ci <- ev$ci[match(c('C_W','C_E','DELTA'),ev$ci$quantity),,drop=FALSE]
        g3_assert(nrow(ci)==3L && !anyNA(ci$quantity),'Interval quantity schema invalid.')
        se<-ci$se;lo<-ci$lower;hi<-ci$upper
      }
      m <- g3_masks(ev$point_status,ev$interval_status,v,ev$df_info$df,support,ctx$rules)
      # Numerical failures are fatal engineering errors, not ordinary statistical nonreporting.
      fatal <- grepl('NUMERICAL|INVALID_VARIANCE|INVALID_HAZARD|INVALID_RISK_SET|NONFINITE|MATERIAL_|CROSSCHECK_MISMATCH',
                     paste(ev$point_reason,ev$interval_reason))
      if(fatal)stop(paste('Numerical evaluator failure:',dn,ev$point_reason,ev$interval_reason),call.=FALSE)
      min_required <- function(x)if(length(x)==3L && all(is.finite(x)))min(x) else NA_real_
      row <- data.frame(task_id=task$task_id,scenario_id=task$scenario_id,replicate=task$replicate,domain=dn,
         sampled_domain_n=sum(d),point_status=ev$point_status,point_reason=ev$point_reason,
         interval_status=ev$interval_status,interval_reason=ev$interval_reason,
         J=ev$df_info$J,H=ev$df_info$H,df=ev$df_info$df,observed_event_n=sum(d & dat$event==1),
         min_cycle_event_n=min_required(support$observed_event_n),
         min_cycle_risk_kish_W=min_required(support$risk_kish_W),
         min_cycle_risk_kish_E=min_required(support$risk_kish_E),
         domain_weight_kish=if(any(d))ctx$evaluator$g2r_kish(dat$weight[d]) else NA_real_,
         C_W=est[1],C_E=est[2],Delta=est[3],V_WW=v[1],V_WE=ev$V[1,2],V_EE=v[2],V_Delta=v[3],
         var_Delta_subtraction=ev$var_delta_subtraction,
         delta_variance_crosscheck_status=ev$var_delta_crosscheck_status,
         se_W=se[1],se_E=se[2],se_Delta=se[3],lower_W=lo[1],upper_W=hi[1],
         lower_E=lo[2],upper_E=hi[2],lower_Delta=lo[3],upper_Delta=hi[3],stringsAsFactors=FALSE)
      for(cn in ctx$rules$candidate) {
        row[[paste0('report_',cn)]]<-unname(m$mask[cn]);row[[paste0('reason_',cn)]]<-unname(m$reason[cn])
      }
      result_rows[[j]]<-row;support_rows[[j]]<-support
    }
    list(ok=TRUE,error='',results=do.call(rbind,result_rows),support=do.call(rbind,support_rows))
  },warning=function(w){logs<<-rbind(logs,data.frame(type='WARNING',message=conditionMessage(w)));invokeRestart('muffleWarning')}),
  error=function(e) {
    logs<<-rbind(logs,data.frame(type='ERROR',message=conditionMessage(e)))
    list(ok=FALSE,error=conditionMessage(e),results=if(length(result_rows))do.call(rbind,result_rows) else data.frame(),
         support=if(length(support_rows))do.call(rbind,support_rows) else data.frame())
  })
  ans$task_id<-task$task_id;ans$scenario_id<-task$scenario_id;ans$replicate<-task$replicate;ans$stage<-task$stage
  ans$seed_start<-start;ans$seed_end<-get('.Random.seed',envir=.GlobalEnv)
  ans$input_sha256<-input_hash;ans$logs<-logs;ans$elapsed_seconds<-proc.time()[['elapsed']]-t0
  ans$memory<-g3_memory();ans$worker_pid<-Sys.getpid()
  ans
}
g3_check_task_result <- function(x,task) {
  g3_assert(is.list(x) && identical(x$task_id,task$task_id) && identical(x$scenario_id,task$scenario_id) &&
            identical(x$replicate,task$replicate) && identical(x$stage,task$stage),'Checkpoint task identity mismatch.')
  g3_assert(identical(x$seed_start,task$seed),'Checkpoint starting state mismatch.')
  g3_seed(x$seed_end)
  g3_assert(is.logical(x$ok) && length(x$ok)==1L && !is.na(x$ok),'Missing success/error state.')
  if(isTRUE(x$ok)) {
    g3_assert(is.data.frame(x$results) && nrow(x$results)==11L && identical(x$results$domain,g3_domains),
              'Successful task has wrong domain rows.')
    g3_assert(is.data.frame(x$support) && nrow(x$support)==33L,'Successful task has wrong cycle rows.')
    for(z in list(x$results,x$support))g3_assert(all(z$task_id==task$task_id & z$scenario_id==task$scenario_id & z$replicate==task$replicate),
                                               'Task row identity mismatch.')
    sk <- paste(x$support$domain,x$support$cycle)
    g3_assert(!anyDuplicated(sk) && setequal(sk,as.vector(outer(g3_domains,g3_cycles,paste))),'Cycle support keys incorrect.')
    for(cn in c('S0','S1','S2','S3')) {
      a<-x$results[[paste0('report_',cn)]]
      g3_assert(is.logical(a) && length(a)==11L && !anyNA(a),'Reporting mask schema invalid.')
    }
    g3_assert(is.character(x$input_sha256) && grepl('^[a-f0-9]{64}$',x$input_sha256),'Sample fingerprint missing.')
    needed<-c('task_id','scenario_id','replicate','domain','point_status','point_reason','interval_status','interval_reason',
              'df','C_W','C_E','Delta','V_WW','V_WE','V_EE','V_Delta','lower_W','upper_W','lower_E','upper_E','lower_Delta','upper_Delta',
              paste0('report_',c('S0','S1','S2','S3')),paste0('reason_',c('S0','S1','S2','S3')))
    g3_assert(all(needed %in% names(x$results)),'Required estimate columns missing from checkpoint.')
    pp<-x$results$point_status=='OK';reg<-x$results$interval_status=='OK'
    g3_assert(!anyNA(pp)&&!anyNA(reg),'Missing point/interval status.')
    for(nm in c('C_W','C_E','Delta'))g3_assert(all(is.finite(x$results[[nm]][pp])),'Point-OK missing estimate.')
    for(nm in c('V_WW','V_EE','V_Delta'))g3_assert(all(is.finite(x$results[[nm]][reg]) & x$results[[nm]][reg]>0),
                                                'Regular interval has invalid variance.')
    rules<-data.frame(candidate=c('S0','S1','S2','S3'),min_df=c(0,8,15,20),
                      min_cycle_events=c(0,5,10,20),min_cycle_kish=c(0,20,40,60))
    for(j in seq_len(11L)) {
      z<-x$results[j,,drop=FALSE];sp<-x$support[x$support$domain==z$domain,,drop=FALSE]
      q<-g3_masks(z$point_status,z$interval_status,c(z$V_WW,z$V_EE,z$V_Delta),z$df,sp,rules)
      for(cn in rules$candidate)g3_assert(identical(unname(q$mask[cn]),z[[paste0('report_',cn)]]),
                                        'Checkpoint report mask disagrees with complete-cycle support.')
    }
  }
  g3_assert(is.data.frame(x$logs) && identical(names(x$logs),c('type','message')),'Warning/error log schema incorrect.')
  invisible(TRUE)
}
