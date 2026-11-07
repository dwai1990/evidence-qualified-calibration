# Literal definitions from accepted G2-R replay; no pipeline or JKn executed.

get_cal <- function(event_family,kappa,t) {
  z <- calibration[calibration$event_family==event_family & calibration$kappa==kappa & abs(calibration$t-t)<1e-12,]
  if (nrow(z)!=1L) stop("Pilot calibration row not unique.",call.=FALSE)
  z
}

sample_population <- function(kappa) {
  idx_all <- integer(); w_all <- numeric(); selected_psu <- integer()
  for (hh in scaffold$stratum_id) {
    sr <- synthetic_psu[synthetic_psu$stratum_id==hh,]
    mh <- scaffold$m_h[scaffold$stratum_id==hh]
    chosen <- sample(sr$psu_id,size=mh,replace=FALSE)
    selected_psu <- c(selected_psu,chosen)
    qt <- quota[quota$kappa==kappa & quota$stratum_id==hh,]
    if (nrow(qt)!=1L) stop("Quota row not unique.",call.=FALSE)
    for (pid in chosen) {
      r <- sr[sr$psu_id==pid,]
      nh <- r$n_h; start <- r$row_start
      i0 <- start - 1L + sample.int(nh,qt$n_h0,replace=FALSE)
      i1 <- start - 1L + nh + sample.int(nh,qt$n_h1,replace=FALSE)
      idx_all <- c(idx_all,i0,i1)
      w_all <- c(w_all,rep(1/qt$pi0,length(i0)),rep(1/qt$pi1,length(i1)))
    }
  }
  rr <- synthetic_psu[match(selected_psu,synthetic_psu$psu_id),c("stratum_id","stratum_key","cycle","psu_id")]
  rr$psu_key <- paste0("SYN_PSU_",rr$psu_id)
  rr <- rr[c("stratum_key","psu_key","cycle","psu_id","stratum_id")]
  list(idx=idx_all,weight=w_all,roster=rr)
}

score_sample <- function(sc,idx) {
  cal <- get_cal(sc$event_family,sc$kappa,sc$t)
  p0 <- if (sc$event_family=="low") pop$q_low[idx] else pop$q_base[idx]
  p <- p0+cal$a+cal$b*pop$z[idx]
  if (sc$kind=="RESIDUAL_CLUSTER") p <- p + .03*synthetic_psu$residual_sign[match(pop$psu_id[idx],synthetic_psu$psu_id)]
  if (sc$kind=="EXTREME_SCORE") {
    sel <- pop$extreme_selected[idx]
    p[sel] <- ifelse(pop$extreme_high[idx][sel],.99,.01)
  }
  if (any(!is.finite(p))||any(p<0|p>1)) stop("Sample score left [0,1]; no clipping permitted.",call.=FALSE)
  p
}

full_event_sample <- function(sc,idx) {
  if (sc$event_family=="low") list(event=pop$event_low[idx],month=pop$event_month_low[idx]) else list(event=pop$event_base[idx],month=pop$event_month_base[idx])
}

domain_vector <- function(name,idx) {
  elig <- pop$eligible[idx]
  if (name=="OVERALL") return(elig)
  if (name=="Female") return(elig & pop$female[idx])
  if (name=="Male") return(elig & !pop$female[idx])
  if (name %in% race_levels) return(elig & pop$race[idx]==match(name,race_levels))
  if (name=="CC") return(elig & pop$cc[idx])
  if (name=="RARE_DISPERSED") return(pop$rare_dispersed[idx])
  if (name=="RARE_CONCENTRATED") return(pop$rare_concentrated[idx])
  stop("Unknown domain.",call.=FALSE)
}

apply_censoring <- function(sc,idx,full_event) {
  cyc <- scaffold$cycle[match(pop$stratum_id[idx],scaffold$stratum_id)]
  basep <- sc$censoring*cycle_factor[cyc]
  if (sc$informative_censoring) {
    if (any(basep<=0|basep>=1)) stop("Informative-censoring reference probabilities must be interior.",call.=FALSE)
    opp <- stats::plogis(stats::qlogis(basep)+1.5*pop$x[idx])
  } else opp <- basep
  early <- stats::runif(length(idx))<opp
  censor_month <- rep(60L,length(idx)); censor_month[early] <- floor(stats::runif(sum(early))*60)
  delta <- full_event$event & full_event$month<=censor_month
  obs_time <- ifelse(delta,full_event$month,censor_month)
  list(time=as.integer(obs_time),event=as.integer(delta),early=early,censor_month=censor_month)
}

make_sample_df <- function(sc,samp) {
  idx <- samp$idx; pred <- score_sample(sc,idx); fe <- full_event_sample(sc,idx); oc <- apply_censoring(sc,idx,fe)
  sid <- pop$stratum_id[idx]
  psu_id <- pop$psu_id[idx]
  data.frame(
    unit_id=idx,
    cycle=scaffold$cycle[match(sid,scaffold$stratum_id)],
    stratum_key=scaffold$stratum_key[match(sid,scaffold$stratum_id)],
    psu_key=paste0("SYN_PSU_",psu_id),
    time=oc$time,event=oc$event,pred=pred,weight=samp$weight,
    stringsAsFactors=FALSE
  )
}
