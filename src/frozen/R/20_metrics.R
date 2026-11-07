# G3 Monte Carlo summary/selection: exactly section 9.6 of the supplied contract.
g3_cp <- function(success,n) {
  g3_assert(length(n)==1L && is.finite(n) && n>=0 && n==floor(n),'Invalid binomial denominator.')
  g3_assert(length(success)==1L && is.finite(success) && success>=0 && success<=n && success==floor(success),
            'Invalid binomial numerator.')
  if(n==0L)return(c(estimate=NA_real_,lower=NA_real_,upper=NA_real_,mcse=NA_real_))
  ci<-stats::binom.test(success,n,conf.level=.95)$conf.int
  p<-success/n
  c(estimate=p,lower=unname(ci[1L]),upper=unname(ci[2L]),mcse=sqrt(p*(1-p)/n))
}
g3_classify <- function(lower,upper,target_lower,target_upper) {
  if(any(!is.finite(c(lower,upper))) || lower>upper)return('UNDEFINED')
  if(lower>=target_lower && upper<=target_upper)return('WITHIN_TARGET')
  if(upper<target_lower || lower>target_upper)return('CONTRADICTED')
  'UNRESOLVED'
}
g3_quad_mc <- function(g,Omega) {
  terms<-outer(g,g)*Omega
  q<-sum(terms);bound<-128*.Machine$double.eps*sum(abs(terms))
  if(!is.finite(q) || q < -bound)return(NA_real_)
  max(0,q)
}
g3_error_metrics <- function(e,V,width_pp=rep(NA_real_,length(e))) {
  g3_assert(length(e)==length(V) && length(e)==length(width_pp),'Error/variance/width lengths differ.')
  g3_assert(all(is.finite(e)),'Nonfinite error entered an estimable-subset summary.')
  n<-length(e)
  out<-c(n=n,bias=NA_real_,bias_mcse=NA_real_,empirical_sd=NA_real_,empirical_sd_mcse=NA_real_,
         mean_se=NA_real_,mean_se_mcse=NA_real_,root_mean_variance=NA_real_,rmse=NA_real_,rmse_mcse=NA_real_,
         B=NA_real_,B_mcse=NA_real_,B_lower=NA_real_,B_upper=NA_real_,A=NA_real_,A_mcse=NA_real_,A_lower=NA_real_,A_upper=NA_real_,
         invalid_variance_n=sum(!is.finite(V)|V<0),width_n=sum(is.finite(width_pp)),
         width_mean_pp=NA_real_,width_mean_mcse_pp=NA_real_,width_median_pp=NA_real_,width_p05_pp=NA_real_,
         width_p95_pp=NA_real_,width_max_pp=NA_real_)
  ww<-width_pp[is.finite(width_pp)]
  if(length(ww)) {
    out[c('width_mean_pp','width_median_pp','width_p05_pp','width_p95_pp','width_max_pp')]<-
      c(mean(ww),stats::median(ww),stats::quantile(ww,.05,names=FALSE,type=7),
        stats::quantile(ww,.95,names=FALSE,type=7),max(ww))
    if(length(ww)>1L)out['width_mean_mcse_pp']<-stats::sd(ww)/sqrt(length(ww))
  }
  if(!n)return(out)
  mu<-mean(e);m2<-mean(e*e);out['bias']<-mu;out['rmse']<-sqrt(m2)
  valid_v<-all(is.finite(V) & V>=0)
  if(valid_v) {
    out['mean_se']<-mean(sqrt(V));out['root_mean_variance']<-sqrt(mean(V))
    if(n>1L)out['mean_se_mcse']<-stats::sd(sqrt(V))/sqrt(n)
  }
  if(n<2L)return(out)
  D<-stats::var(e);out['empirical_sd']<-sqrt(D);out['bias_mcse']<-sqrt(D/n)
  if(m2>0)out['rmse_mcse']<-stats::sd(e*e)/(2*sqrt(n*m2))
  if(!is.finite(D)||D<=0)return(out)
  k<-n/(n-1)
  Om2<-stats::cov(cbind(e,e*e))/n
  gsd<-c(-k*mu/sqrt(D),k/(2*sqrt(D)))
  out['empirical_sd_mcse']<-sqrt(g3_quad_mc(gsd,Om2))
  # The screening B interval can be computed only with the specified moment record.
  if(!valid_v)return(out)
  v<-mean(V);Omega<-stats::cov(cbind(e,e*e,V))/n
  gB<-c(D^(-.5)+k*mu*mu*D^(-1.5),-k*mu/(2*D^(1.5)),0)
  vb<-g3_quad_mc(gB,Omega);B<-mu/sqrt(D);z<-stats::qnorm(.975)
  out['B']<-B;out['B_mcse']<-sqrt(vb)
  if(is.finite(vb))out[c('B_lower','B_upper')]<-B+c(-1,1)*z*sqrt(vb)
  if(!is.finite(v)||v<=0)return(out)
  A<-sqrt(v/D);gL<-c(k*mu/D,-k/(2*D),1/(2*v));vl<-g3_quad_mc(gL,Omega)
  out['A']<-A;out['A_mcse']<-A*sqrt(vl)
  if(is.finite(vl)) {
    lim<-exp(log(A)+c(-1,1)*z*sqrt(vl))
    if(all(is.finite(lim)))out[c('A_lower','A_upper')]<-lim
  }
  out
}
g3_selection <- function(metric_matrix,expected_assessments=567L) {
  candidates<-c('S0','S1','S2','S3');res<-vector('list',4L)
  family<-metric_matrix[metric_matrix$selection_family,,drop=FALSE]
  for(j in seq_along(candidates)) {
    z<-family[family$candidate==candidates[j],,drop=FALSE]
    # Each scenario/domain/quantity assessment has exactly q,c,B,A comparisons.
    g3_assert(nrow(z)==expected_assessments*4L,'Selection family incomplete; refuse to select a candidate.')
    key<-paste(z$scenario_id,z$domain,z$quantity,z$metric,sep='|')
    g3_assert(!anyDuplicated(key),'Duplicate Monte Carlo selection comparison.')
    g3_assert(all(z$classification %in% c('WITHIN_TARGET','UNRESOLVED','CONTRADICTED','UNDEFINED')),
              'Unknown Monte Carlo classification.')
    cc<-sum(z$classification=='CONTRADICTED');uu<-sum(z$classification=='UNDEFINED')
    res[[j]]<-data.frame(candidate=candidates[j],comparisons=nrow(z),
      within_target=sum(z$classification=='WITHIN_TARGET'),unresolved=sum(z$classification=='UNRESOLVED'),
      contradicted=cc,undefined=uu,provisionally_eligible=(cc==0L && uu==0L),stringsAsFactors=FALSE)
  }
  tab<-do.call(rbind,res);ix<-which(tab$provisionally_eligible)
  chosen<-if(length(ix))tab$candidate[ix[1L]] else NA_character_
  decision<-if(length(ix))'PROVISIONAL_CANDIDATE_ONLY' else if(all(tab$contradicted>0L))'MODIFY' else 'INCONCLUSIVE'
  list(table=tab,decision=decision,candidate=chosen,
       interpretation='Development selection only; not confirmation, supported-region certification, or outcome release.')
}
g3_scenario_summary <- function(results,truth_rows,scenario,targets) {
  out<-list();mom<-list();mx<-list();no<-nm<-nx<-0L
  map<-list(C_W=c('C_W','V_WW','lower_W','upper_W','C_W_star'),
            C_E=c('C_E','V_EE','lower_E','upper_E','C_E_star'),
            DELTA=c('Delta','V_Delta','lower_Delta','upper_Delta','Delta_star'))
  for(dn in g3_domains) {
    z<-results[results$domain==dn,,drop=FALSE];z<-z[order(z$replicate),,drop=FALSE]
    g3_assert(nrow(z)==3000L && identical(as.integer(z$replicate),seq_len(3000L)),
              'Scenario/domain repetition denominator is not exactly 3000.')
    tr<-truth_rows[truth_rows$domain==dn,,drop=FALSE]
    g3_assert(nrow(tr)==1L,'Missing/duplicated stored truth row.')
    fam<-!isTRUE(scenario$informative_censoring) && dn %in% g3_domains[1:9]
    for(qn in names(map)) {
      cols<-map[[qn]];theta<-as.numeric(tr[[cols[5L]]]);est<-z[[cols[1L]]];V<-z[[cols[2L]]]
      lo<-z[[cols[3L]]];hi<-z[[cols[4L]]]
      g3_assert(is.finite(theta),'Fixed truth not finite.')
      pp<-z$point_status=='OK';g3_assert(all(is.finite(est[pp])),'Nonfinite point-OK estimate.')
      allm<-g3_error_metrics(est[pp]-theta,V[pp],100*(hi[pp]-lo[pp]))
      nm<-nm+1L;mom[[nm]]<-cbind(data.frame(scenario_id=scenario$scenario_id,domain=dn,quantity=qn,
                                         candidate='ALL_POINT_ESTIMABLE',subset='POINT_ESTIMABLE'),
                                as.data.frame(as.list(allm),stringsAsFactors=FALSE))
      for(cn in c('S0','S1','S2','S3')) {
        r<-z[[paste0('report_',cn)]]
        g3_assert(is.logical(r)&&!anyNA(r),'Reporting indicator invalid.')
        g3_assert(all(pp[r])&&all(is.finite(lo[r]) & is.finite(hi[r]) & V[r]>0),'Reported interval is not valid.')
        hit<-r & !is.na(lo) & !is.na(hi) & lo<=theta & theta<=hi
        n<-nrow(z);nr<-sum(r);nh<-sum(hit)
        qp<-g3_cp(nr,n);cp<-g3_cp(nh,nr);sp<-g3_cp(nh,n)
        em<-g3_error_metrics(est[r]-theta,V[r],100*(hi[r]-lo[r]))
        no<-no+1L;out[[no]]<-data.frame(scenario_id=scenario$scenario_id,domain=dn,quantity=qn,candidate=cn,
          selection_family=fam,truth=theta,n_attempted=n,n_point_estimable=sum(pp),n_reported=nr,n_cover_reported=nh,
          q=qp['estimate'],q_lower=qp['lower'],q_upper=qp['upper'],q_mcse=qp['mcse'],
          c=cp['estimate'],c_lower=cp['lower'],c_upper=cp['upper'],c_mcse=cp['mcse'],
          s=sp['estimate'],s_lower=sp['lower'],s_upper=sp['upper'],s_mcse=sp['mcse'],stringsAsFactors=FALSE,row.names=NULL)
        nm<-nm+1L;mom[[nm]]<-cbind(data.frame(scenario_id=scenario$scenario_id,domain=dn,quantity=qn,
                                           candidate=cn,subset='REPORTED_INTERVALS'),
                                  as.data.frame(as.list(em),stringsAsFactors=FALSE))
        metr<-list(q=qp,c=cp,B=c(estimate=em[['B']],lower=em[['B_lower']],upper=em[['B_upper']],mcse=em[['B_mcse']]),
                   A=c(estimate=em[['A']],lower=em[['A_lower']],upper=em[['A_upper']],mcse=em[['A_mcse']]))
        for(mm in names(metr)) {
          a<-metr[[mm]];t<-targets[targets$metric==mm,,drop=FALSE];g3_assert(nrow(t)==1L,'Target missing.')
          nx<-nx+1L;mx[[nx]]<-data.frame(scenario_id=scenario$scenario_id,domain=dn,quantity=qn,candidate=cn,
             metric=mm,selection_family=fam,estimate=unname(a['estimate']),mc_lower=unname(a['lower']),
             mc_upper=unname(a['upper']),mcse=unname(a['mcse']),target_lower=t$lower,target_upper=t$upper,
             classification=g3_classify(a['lower'],a['upper'],t$lower,t$upper),
             n_attempted=n,n_reported=nr,stringsAsFactors=FALSE)
        }
      }
    }
  }
  list(reporting=do.call(rbind,out),errors=do.call(rbind,mom),matrix=do.call(rbind,mx))
}
