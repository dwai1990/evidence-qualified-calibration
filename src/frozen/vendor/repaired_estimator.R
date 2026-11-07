# 10C3_stageC_estimator_helpers.R
# NIH/NLM R03 — Stage C G2 native estimator helpers
# Synthetic/native-test code only. No participant/project data are read here.

options(stringsAsFactors = FALSE)

`%||%` <- function(x, y) if (is.null(x)) y else x

g2r_assert <- function(cond, msg) {
  if (!isTRUE(cond)) stop(msg, call. = FALSE)
}

g2r_round_half_up <- function(x) floor(x + 0.5)

g2r_kish <- function(w) {
  w <- as.numeric(w)
  if (!length(w) || any(!is.finite(w)) || any(w < 0) || sum(w) <= 0) return(NA_real_)
  sum(w)^2 / sum(w^2)
}

g2r_hash_file <- function(path) {
  g2r_assert(requireNamespace("digest", quietly = TRUE), "Package 'digest' is required.")
  paste0("SHA256:", digest::digest(file = path, algo = "sha256", serialize = FALSE))
}

g2r_write_csv <- function(x, path) {
  utils::write.csv(x, path, row.names = FALSE, na = "")
}

g2r_current_workdir <- function() {
  p <- "10_stageC_synthetic/G2R_CURRENT_WORKDIR.txt"
  g2r_assert(file.exists(p), "G2-R current-workdir pointer is missing. Run 10C2R first.")
  x <- trimws(readLines(p, warn = FALSE)[1])
  g2r_assert(nzchar(x) && dir.exists(x), "G2-R current work directory does not exist.")
  x
}

g2r_required_data_columns <- c(
  "unit_id", "cycle", "stratum_key", "psu_key",
  "time", "event", "pred", "weight"
)

g2r_validate_eval_inputs <- function(data, domain, full_roster, case_mult = NULL,
                                      horizon = 60L, required_cycles = NULL) {
  g2r_assert(is.data.frame(data), "data must be a data.frame.")
  miss <- setdiff(g2r_required_data_columns, names(data))
  g2r_assert(!length(miss), paste("Evaluation data missing columns:", paste(miss, collapse = ", ")))

  g2r_assert(length(domain) == nrow(data), "domain length mismatch.")
  if (is.logical(domain)) {
    dom <- domain
  } else if (is.numeric(domain) || is.integer(domain)) {
    g2r_assert(!anyNA(domain) && all(domain %in% c(0, 1)), "domain must be logical or numeric 0/1.")
    dom <- as.logical(domain)
  } else {
    stop("domain must be logical or numeric 0/1.", call. = FALSE)
  }
  g2r_assert(!anyNA(dom), "domain contains NA.")

  uid <- data$unit_id
  g2r_assert(!anyNA(uid), "unit_id contains NA.")
  uid_chr <- as.character(uid)
  g2r_assert(all(nzchar(trimws(uid_chr))), "unit_id contains blank values.")
  g2r_assert(length(uid_chr) == length(unique(uid_chr)), "unit_id must be unique within the sampled dataset.")

  for (nm in c("cycle","stratum_key","psu_key")) {
    x <- as.character(data[[nm]])
    g2r_assert(!anyNA(data[[nm]]) && all(nzchar(trimws(x))), paste(nm, "contains missing/blank values."))
  }
  g2r_assert(all(is.finite(data$time)) && all(data$time >= 0 & data$time <= horizon),
             "Observed times must lie in [0,horizon].")
  g2r_assert(!anyNA(data$event) && all(data$event %in% c(0, 1)), "event must be coded 0/1.")
  g2r_assert(all(is.finite(data$pred)) && all(data$pred >= 0 & data$pred <= 1), "pred must lie in [0,1].")
  g2r_assert(all(is.finite(data$weight)) && all(data$weight > 0), "Base survey weights must be finite and positive.")

  if (is.null(case_mult)) case_mult <- rep(1, nrow(data))
  g2r_assert(length(case_mult) == nrow(data), "case_mult length mismatch.")
  g2r_assert(all(is.finite(case_mult)) && all(case_mult >= 0), "case_mult must be finite and nonnegative.")

  g2r_assert(is.data.frame(full_roster), "full_roster must be a data.frame.")
  g2r_assert(all(c("cycle","stratum_key","psu_key") %in% names(full_roster)),
             "full_roster requires cycle, stratum_key and psu_key.")
  for (nm in c("cycle","stratum_key","psu_key")) {
    x <- as.character(full_roster[[nm]])
    g2r_assert(!anyNA(full_roster[[nm]]) && all(nzchar(trimws(x))),
               paste("full_roster", nm, "contains missing/blank values."))
  }
  rr <- unique(full_roster[c("cycle","stratum_key","psu_key")])
  g2r_assert(nrow(rr) == nrow(full_roster), "full_roster PSU rows must be unique.")

  # One cycle per stratum and one stratum/cycle per PSU key.
  cyc_by_h <- stats::aggregate(cycle ~ stratum_key, data = rr,
                               FUN = function(x) length(unique(as.character(x))))
  g2r_assert(all(cyc_by_h$cycle == 1L), "A full_roster stratum_key maps to multiple cycles.")
  h_by_p <- stats::aggregate(stratum_key ~ psu_key, data = rr,
                             FUN = function(x) length(unique(as.character(x))))
  g2r_assert(all(h_by_p$stratum_key == 1L), "A full_roster psu_key maps to multiple strata.")

  smap <- unique(data[c("cycle","stratum_key","psu_key")])
  key_sample <- paste(as.character(smap$cycle), as.character(smap$stratum_key),
                      as.character(smap$psu_key), sep = "\r")
  key_roster <- paste(as.character(rr$cycle), as.character(rr$stratum_key),
                      as.character(rr$psu_key), sep = "\r")
  g2r_assert(all(key_sample %in% key_roster),
             "Sample cycle/stratum/PSU keys are not contained in full_roster.")

  if (!is.null(required_cycles)) {
    rc <- as.character(required_cycles)
    g2r_assert(length(rc) > 0L && !anyNA(rc) && all(nzchar(trimws(rc))),
               "required_cycles contains missing/blank values.")
    g2r_assert(length(unique(rc)) == length(rc), "required_cycles contains duplicates.")

    # Reject unexpected cycles, but DO NOT require every declared cycle to be present
    # in the observed sample/roster here. A missing declared cycle is an estimand-
    # support condition handled downstream by g2r_branch_estimate(), which must
    # return the structured MISSING_CYCLE_SUPPORT status rather than a hard input error.
    data_cycles <- unique(as.character(data$cycle))
    roster_cycles <- unique(as.character(rr$cycle))
    g2r_assert(all(data_cycles %in% rc),
               "Sample contains cycle(s) outside required_cycles.")
    g2r_assert(all(roster_cycles %in% rc),
               "Full-roster contains cycle(s) outside required_cycles.")
  }

  list(domain = dom, case_mult = as.numeric(case_mult))
}

g2r_prod_excluding <- function(factors, j) {
  g2r_assert(length(j) == 1L && is.finite(j) && j >= 1L && j <= length(factors),
             "Invalid excluded-factor index.")
  g2r_assert(all(is.finite(factors)) && all(factors >= 0),
             "Product factors must be finite and nonnegative.")

  vals <- factors[-j]
  if (!length(vals)) return(list(status = "OK", value = 1))
  if (any(vals == 0)) return(list(status = "OK", value = 0))

  lp <- sum(log(vals))
  if (!is.finite(lp)) return(list(status = "NUMERICAL_PRODUCT_FAILURE", value = NA_real_))
  if (lp < log(.Machine$double.xmin)) {
    return(list(status = "NUMERICAL_PRODUCT_UNDERFLOW", value = NA_real_))
  }
  list(status = "OK", value = exp(lp))
}

g2r_branch_estimate <- function(data, domain, q, required_cycles, horizon = 60L,
                               numerical_tol = 1e-12) {
  n <- nrow(data)
  out <- list(
    point_status = "OK", point_reason = "",
    interval_boundary_flag = FALSE, interval_boundary_reason = "",
    C = NA_real_, O = NA_real_, P = NA_real_,
    W = NA_real_, Wk = NULL, alpha = NULL, Fk = NULL,
    ell = rep(NA_real_, n), v_by_cycle = list(), support = NULL
  )

  g2r_assert(length(q) == n, "q length mismatch.")
  g2r_assert(all(is.finite(q)) && all(q >= 0),
             "Branch perturbation weights must be finite/nonnegative.")

  required_cycles <- as.character(required_cycles)
  g2r_assert(length(required_cycles) > 0L && !anyNA(required_cycles) &&
             length(unique(required_cycles)) == length(required_cycles),
             "required_cycles must be nonmissing and unique.")
  domain <- as.logical(domain)
  if (!any(domain)) {
    out$point_status <- "EMPTY_DOMAIN"
    out$point_reason <- "No sampled record belongs to the declared domain."
    return(out)
  }

  Wk <- setNames(rep(0, length(required_cycles)), required_cycles)
  for (k in required_cycles) Wk[k] <- sum(q[domain & as.character(data$cycle) == k])
  if (any(!is.finite(Wk)) || any(Wk <= 0)) {
    out$point_status <- "MISSING_CYCLE_SUPPORT"
    out$point_reason <- paste("Nonpositive branch mass in required cycle(s):",
                              paste(names(Wk)[Wk <= 0], collapse = ", "))
    return(out)
  }

  W <- sum(Wk); alpha <- Wk / W
  Fk <- setNames(rep(NA_real_, length(required_cycles)), required_cycles)
  v_by_cycle <- vector("list", length(required_cycles)); names(v_by_cycle) <- required_cycles
  support_rows <- vector("list", length(required_cycles)); names(support_rows) <- required_cycles

  for (k in required_cycles) {
    idx_cycle <- domain & as.character(data$cycle) == k
    times <- sort(unique(data$time[idx_cycle & data$event == 1 & q > 0 & data$time <= horizon]))

    if (!length(times)) {
      risk_h <- sum(q[idx_cycle & data$time >= horizon])
      Fk[k] <- 0; v_by_cycle[[k]] <- rep(0, n)
      support_rows[[k]] <- data.frame(
        cycle = k, risk_mass_horizon = risk_h, event_time_n = 0L,
        min_factor = 1, max_hazard = 0, survival = 1,
        survival_positive = TRUE, numerical_survival_underflow = FALSE,
        stringsAsFactors = FALSE
      )
      if (risk_h <= 0) {
        out$point_status <- "UNSUPPORTED_HORIZON"
        out$point_reason <- paste("No positive branch risk-set mass at horizon in cycle", k,
                                  "while survival remains positive.")
        return(out)
      }
      out$interval_boundary_flag <- TRUE
      out$interval_boundary_reason <- paste(unique(c(out$interval_boundary_reason,
                                                      paste0("risk_zero:", k))), collapse = ";")
      next
    }

    R <- D <- h <- numeric(length(times))
    for (j in seq_along(times)) {
      tt <- times[j]
      R[j] <- sum(q[idx_cycle & data$time >= tt])
      D[j] <- sum(q[idx_cycle & data$time == tt & data$event == 1])
      if (!is.finite(R[j]) || R[j] <= 0) {
        out$point_status <- "INVALID_RISK_SET"
        out$point_reason <- paste("Nonpositive risk set at event time", tt, "cycle", k)
        return(out)
      }
      h[j] <- D[j] / R[j]
      if (!is.finite(h[j]) || h[j] < -numerical_tol || h[j] > 1 + numerical_tol) {
        out$point_status <- "INVALID_HAZARD"
        out$point_reason <- paste("Weighted hazard outside [0,1] at time", tt, "cycle", k)
        return(out)
      }
      h[j] <- min(1, max(0, h[j]))
    }

    factors <- 1 - h
    survival_positive <- all(factors > 0)
    survival_underflow <- FALSE
    if (any(factors == 0)) {
      S <- 0
    } else {
      logS <- sum(log(factors))
      if (!is.finite(logS)) {
        out$point_status <- "NUMERICAL_SURVIVAL_FAILURE"
        out$point_reason <- paste("Nonfinite log-survival in cycle", k)
        return(out)
      }
      if (logS < log(.Machine$double.xmin)) {
        survival_underflow <- TRUE
        S <- 0
      } else S <- exp(logS)
    }
    Fk[k] <- if (survival_underflow) 1 else -expm1(if (any(factors == 0)) -Inf else sum(log(factors)))
    if (!is.finite(Fk[k])) Fk[k] <- 1 - S

    risk_h <- sum(q[idx_cycle & data$time >= horizon])
    support_rows[[k]] <- data.frame(
      cycle = k, risk_mass_horizon = risk_h, event_time_n = length(times),
      min_factor = min(factors), max_hazard = max(h), survival = S,
      survival_positive = survival_positive,
      numerical_survival_underflow = survival_underflow,
      stringsAsFactors = FALSE
    )

    # Identification depends on mathematical positivity, not a numerical tolerance.
    if (survival_positive && risk_h <= 0) {
      out$point_status <- "UNSUPPORTED_HORIZON"
      out$point_reason <- paste("Follow-up support ends before horizon in cycle", k,
                                "while survival remains mathematically positive.")
      return(out)
    }
    if (survival_underflow) {
      out$point_status <- "NUMERICAL_SURVIVAL_UNDERFLOW"
      out$point_reason <- paste("Positive survival underflowed numerically in cycle", k)
      return(out)
    }
    if (Fk[k] <= numerical_tol || Fk[k] >= 1 - numerical_tol) {
      out$interval_boundary_flag <- TRUE
      out$interval_boundary_reason <- paste(unique(c(out$interval_boundary_reason,
                                                      paste0("boundary_risk:", k))), collapse = ";")
    }

    v <- rep(0, n)
    ids <- which(idx_cycle & q > 0)
    if (length(ids)) {
      for (j in seq_along(times)) {
        tt <- times[j]
        pe <- g2r_prod_excluding(factors, j)
        if (pe$status != "OK") {
          out$point_status <- pe$status
          out$point_reason <- paste("Product-excluding-current-factor calculation failed in cycle", k,
                                    "event index", j)
          return(out)
        }
        dN <- as.numeric(data$time[ids] == tt & data$event[ids] == 1)
        Yat <- as.numeric(data$time[ids] >= tt)
        v[ids] <- v[ids] + pe$value * q[ids] * (dN - h[j] * Yat) / R[j]
      }
    }
    v_by_cycle[[k]] <- v
  }

  O <- sum(alpha * Fk[names(alpha)])
  P <- sum(q[domain] * data$pred[domain]) / W
  C <- O - P

  ell <- rep(0, n)
  for (k in required_cycles) ell <- ell + alpha[k] * v_by_cycle[[k]]
  ids <- which(domain & q > 0)
  if (length(ids)) {
    f_i <- Fk[as.character(data$cycle[ids])]
    ell[ids] <- ell[ids] + q[ids] / W * (f_i - data$pred[ids] - C)
  }

  if (any(!is.finite(c(O, P, C, ell)))) {
    out$point_status <- "NONFINITE_RESULT"
    out$point_reason <- "Nonfinite branch estimate or influence contribution."
    return(out)
  }

  out$C <- C; out$O <- O; out$P <- P; out$W <- W
  out$Wk <- Wk; out$alpha <- alpha; out$Fk <- Fk; out$ell <- ell
  out$v_by_cycle <- v_by_cycle; out$support <- do.call(rbind, support_rows)
  out
}

g2r_psu_covariance <- function(ellW, ellE, data, full_roster, numerical_tol = 1e-12) {
  tmp <- data.frame(
    cycle = as.character(data$cycle),
    stratum_key = as.character(data$stratum_key),
    psu_key = as.character(data$psu_key),
    ellW = ellW, ellE = ellE,
    stringsAsFactors = FALSE
  )
  agg <- stats::aggregate(cbind(ellW, ellE) ~ cycle + stratum_key + psu_key, data = tmp, FUN = sum)
  rr <- full_roster[c("cycle","stratum_key","psu_key")]
  rr$cycle <- as.character(rr$cycle); rr$stratum_key <- as.character(rr$stratum_key); rr$psu_key <- as.character(rr$psu_key)
  a <- merge(rr, agg, by = c("cycle","stratum_key","psu_key"), all.x = TRUE, sort = FALSE)
  a$ellW[is.na(a$ellW)] <- 0; a$ellE[is.na(a$ellE)] <- 0
  a$ellD <- a$ellW - a$ellE

  V <- matrix(0, 2, 2); varD <- 0
  true_singletons <- character()
  for (h in unique(a$stratum_key)) {
    z <- a[a$stratum_key == h, c("ellW","ellE","ellD"), drop = FALSE]
    m <- nrow(z)
    if (m <= 1L) { true_singletons <- c(true_singletons, h); next }
    M <- as.matrix(z[c("ellW","ellE")])
    ctr <- sweep(M, 2, colMeans(M), "-")
    V <- V + (m/(m-1)) * crossprod(ctr)
    d <- z$ellD - mean(z$ellD)
    varD <- varD + (m/(m-1)) * sum(d*d)
  }
  V <- (V + t(V))/2
  ev <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
  pscale <- max(sum(abs(V)), .Machine$double.xmin)
  material_indefinite <- min(ev) < -numerical_tol * pscale
  subD <- V[1,1] + V[2,2] - 2*V[1,2]
  disc <- abs(varD - subD)
  roundoff_bound <- 128 * .Machine$double.eps * pscale
  relative_bound <- 1e-8 * max(abs(varD), abs(subD), .Machine$double.xmin)
  cross_status <- if (disc <= max(roundoff_bound, relative_bound)) {
    if (varD > 0 && subD <= 0 && varD <= roundoff_bound) "CANCELLATION_SENSITIVE" else "OK"
  } else "MATERIAL_MISMATCH"

  list(V = V, var_delta_direct = varD, var_delta_subtraction = subD,
       var_delta_discrepancy = disc, var_delta_crosscheck_status = cross_status,
       psu_totals = a, true_singletons = unique(true_singletons),
       eigenvalues = ev, material_indefinite = material_indefinite)
}

g2r_domain_df <- function(data, domain) {
  d <- data[as.logical(domain), c("stratum_key", "psu_key"), drop = FALSE]
  if (!nrow(d)) return(list(J = 0L, H = 0L, df = 0L, domain_singleton_strata = character()))
  psu <- unique(d)
  J <- nrow(psu)
  H <- length(unique(psu$stratum_key))
  n_by_h <- table(psu$stratum_key)
  list(
    J = J, H = H, df = J - H,
    domain_singleton_strata = names(n_by_h)[n_by_h == 1L]
  )
}

g2r_eval_pair <- function(data, domain, full_roster, required_cycles,
                         case_mult = NULL, horizon = 60L,
                         numerical_tol = 1e-12,
                         structural_zero_control = FALSE) {
  vv <- g2r_validate_eval_inputs(data, domain, full_roster, case_mult, horizon, required_cycles)
  domain <- vv$domain; case_mult <- vv$case_mult

  bW <- g2r_branch_estimate(data, domain, data$weight * case_mult, required_cycles, horizon, numerical_tol)
  bE <- g2r_branch_estimate(data, domain, case_mult, required_cycles, horizon, numerical_tol)

  out <- list(
    point_status = "OK", point_reason = "",
    interval_status = "OK", interval_reason = "",
    W = bW, E = bE, delta = NA_real_,
    V = matrix(NA_real_, 2, 2), var_delta = NA_real_,
    var_delta_direct = NA_real_, var_delta_subtraction = NA_real_,
    var_delta_crosscheck_status = NA_character_,
    structural_zero_control = isTRUE(structural_zero_control),
    df_info = g2r_domain_df(data, domain),
    ci = NULL, covariance_detail = NULL
  )

  if (bW$point_status != "OK" || bE$point_status != "OK") {
    out$point_status <- "NONESTIMABLE"
    out$point_reason <- paste("W:", bW$point_status, bW$point_reason,
                              "| E:", bE$point_status, bE$point_reason)
    out$interval_status <- "NO_POINT_ESTIMATE"; out$interval_reason <- out$point_reason
    return(out)
  }

  out$delta <- bW$C - bE$C
  covd <- g2r_psu_covariance(bW$ell, bE$ell, data, full_roster, numerical_tol)
  out$covariance_detail <- covd; out$V <- covd$V
  out$var_delta_direct <- covd$var_delta_direct
  out$var_delta_subtraction <- covd$var_delta_subtraction
  out$var_delta_crosscheck_status <- covd$var_delta_crosscheck_status
  out$var_delta <- covd$var_delta_direct

  if (isTRUE(structural_zero_control)) {
    if (!g2r_structural_equal_branches(data, domain)) {
      out$interval_status <- "UNSUPPORTED"
      out$interval_reason <- "DECLARED_STRUCTURAL_ZERO_CONTROL_HAS_NONCONSTANT_BASE_WEIGHTS"
      return(out)
    }
    ztol <- 1024 * .Machine$double.eps * max(sum(abs(out$V)), 1)
    if (abs(out$delta) > ztol || abs(out$var_delta) > ztol) {
      out$interval_status <- "UNSUPPORTED"
      out$interval_reason <- "STRUCTURAL_ZERO_CONTROL_NUMERICAL_IDENTITY_FAILED"
      return(out)
    }
    out$delta <- 0; out$var_delta <- 0
    out$interval_status <- "STRUCTURAL_ZERO_CONTROL"
    out$interval_reason <- "Declared constant-weight design control; no ordinary inferential interval."
    return(out)
  }

  reasons <- character()
  if (length(covd$true_singletons)) reasons <- c(reasons, "TRUE_FULL_DESIGN_SINGLETON")
  if (covd$material_indefinite) reasons <- c(reasons, "MATERIAL_COVARIANCE_INDEFINITE")
  if (covd$var_delta_crosscheck_status == "MATERIAL_MISMATCH") reasons <- c(reasons, "DELTA_VARIANCE_CROSSCHECK_MISMATCH")
  if (!all(is.finite(c(out$V, out$var_delta))) || out$var_delta < 0) reasons <- c(reasons, "INVALID_VARIANCE")
  if (out$df_info$df <= 0) reasons <- c(reasons, "NONPOSITIVE_DOMAIN_DF")
  if (bW$interval_boundary_flag || bE$interval_boundary_flag) reasons <- c(reasons, "BOUNDARY_RISK")

  # A regular t interval requires finite positive branch and contrast variances.
  vv3 <- c(out$V[1,1], out$V[2,2], out$var_delta)
  if (all(is.finite(vv3)) && any(vv3 <= 0)) reasons <- c(reasons, "DEGENERATE_REGULAR_VARIANCE")

  if (length(reasons)) {
    reasons <- unique(reasons)
    hard_unsupported <- setdiff(reasons, "DEGENERATE_REGULAR_VARIANCE")
    # Structural/design/boundary/invalid-variance reasons take precedence.
    # DEGENERATE is reserved for the case where zero/nonpositive regular
    # variance is the sole interval-blocking condition.
    out$interval_status <- if (length(hard_unsupported)) "UNSUPPORTED" else "DEGENERATE"
    out$interval_reason <- paste(reasons, collapse = ";")
    return(out)
  }

  seW <- sqrt(out$V[1,1]); seE <- sqrt(out$V[2,2]); seD <- sqrt(out$var_delta)
  crit <- stats::qt(0.975, df = out$df_info$df)
  out$ci <- data.frame(
    quantity = c("C_W","C_E","DELTA"),
    estimate = c(bW$C,bE$C,out$delta),
    se = c(seW,seE,seD),
    lower = c(bW$C-crit*seW,bE$C-crit*seE,out$delta-crit*seD),
    upper = c(bW$C+crit*seW,bE$C+crit*seE,out$delta+crit*seD),
    df = out$df_info$df, stringsAsFactors = FALSE
  )
  out
}

g2r_pair_points <- function(data, domain, required_cycles, case_mult = NULL, horizon = 60L) {
  if (is.null(case_mult)) case_mult <- rep(1, nrow(data))
  bW <- g2r_branch_estimate(data, domain, data$weight * case_mult, required_cycles, horizon)
  bE <- g2r_branch_estimate(data, domain, case_mult, required_cycles, horizon)
  if (bW$point_status != "OK" || bE$point_status != "OK") {
    return(list(status = "NONESTIMABLE", reason = paste(bW$point_status, bE$point_status), theta = c(NA_real_, NA_real_)))
  }
  list(status = "OK", reason = "", theta = c(C_W = bW$C, C_E = bE$C))
}

g2r_jkn <- function(data, domain, full_roster, required_cycles, horizon = 60L) {
  vv <- g2r_validate_eval_inputs(data, domain, full_roster, rep(1,nrow(data)), horizon, required_cycles)
  domain <- vv$domain
  full <- g2r_pair_points(data, domain, required_cycles, rep(1, nrow(data)), horizon)
  if (full$status != "OK") {
    return(list(status = "INCOMPLETE", reason = "Full estimate nonestimable", V = matrix(NA_real_, 2, 2), reps = data.frame()))
  }

  rr <- full_roster[c("cycle", "stratum_key", "psu_key")]
  rr$cycle <- as.character(rr$cycle); rr$stratum_key <- as.character(rr$stratum_key); rr$psu_key <- as.character(rr$psu_key)
  rows <- vector("list", nrow(rr)); rep_theta <- vector("list", nrow(rr))
  complete <- TRUE
  for (r in seq_len(nrow(rr))) {
    h <- rr$stratum_key[r]; j <- rr$psu_key[r]
    m <- sum(rr$stratum_key == h)
    a <- rep(1, nrow(data))
    same_h <- as.character(data$stratum_key) == h
    deleted <- same_h & as.character(data$psu_key) == j
    a[deleted] <- 0
    a[same_h & !deleted] <- m / (m - 1)
    pt <- g2r_pair_points(data, domain, required_cycles, a, horizon)
    rows[[r]] <- data.frame(
      replicate = r, cycle = rr$cycle[r], stratum_key = h, deleted_psu_key = j, m_h = m,
      status = pt$status, reason = pt$reason,
      C_W = pt$theta[1], C_E = pt$theta[2],
      stringsAsFactors = FALSE
    )
    rep_theta[[r]] <- pt$theta
    if (pt$status != "OK") complete <- FALSE
  }
  repdf <- do.call(rbind, rows)
  if (!complete) {
    return(list(status = "INCOMPLETE", reason = "At least one delete-one replicate was nonestimable; no survivor-rescaling performed.",
                V = matrix(NA_real_, 2, 2), reps = repdf, full = full$theta))
  }

  V <- matrix(0, 2, 2)
  for (h in unique(rr$stratum_key)) {
    ids <- which(rr$stratum_key == h)
    m <- length(ids)
    for (r in ids) {
      d <- rep_theta[[r]] - full$theta
      V <- V + ((m - 1) / m) * tcrossprod(d)
    }
  }
  list(status = "OK", reason = "", V = V, reps = repdf, full = full$theta)
}

g2r_linearized_jkn_cov <- function(eval_pair, full_roster) {
  g2r_assert(eval_pair$point_status == "OK", "Linearized JKn requires an estimable full result.")
  a <- eval_pair$covariance_detail$psu_totals
  full_roster <- full_roster[c("cycle","stratum_key","psu_key")]
  full_roster$cycle <- as.character(full_roster$cycle)
  full_roster$stratum_key <- as.character(full_roster$stratum_key)
  full_roster$psu_key <- as.character(full_roster$psu_key)
  a$cycle <- as.character(a$cycle); a$stratum_key <- as.character(a$stratum_key); a$psu_key <- as.character(a$psu_key)
  a <- merge(full_roster, a, by = c("cycle","stratum_key","psu_key"), all.x = TRUE, sort = FALSE)
  a$ellW[is.na(a$ellW)] <- 0; a$ellE[is.na(a$ellE)] <- 0
  V <- matrix(0, 2, 2)
  for (h in unique(a$stratum_key)) {
    z <- a[a$stratum_key == h, c("ellW", "ellE"), drop = FALSE]
    M <- as.matrix(z); m <- nrow(M)
    bar <- colMeans(M)
    for (j in seq_len(m)) {
      d <- -m / (m - 1) * (M[j, ] - bar)
      V <- V + ((m - 1) / m) * tcrossprod(d)
    }
  }
  V
}

g2r_finite_difference <- function(data, domain, required_cycles, eps = 1e-6, horizon = 60L) {
  baseW <- g2r_branch_estimate(data, domain, data$weight, required_cycles, horizon)
  baseE <- g2r_branch_estimate(data, domain, rep(1, nrow(data)), required_cycles, horizon)
  g2r_assert(baseW$point_status == "OK" && baseE$point_status == "OK", "Finite-difference fixture is not estimable at baseline.")
  ans <- data.frame(unit_id = data$unit_id, analytic_W = baseW$ell, analytic_E = baseE$ell,
                    numeric_W = NA_real_, numeric_E = NA_real_, analytic_D = baseW$ell - baseE$ell,
                    numeric_D = NA_real_, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(data))) {
    ap <- am <- rep(1, nrow(data)); ap[i] <- ap[i] + eps; am[i] <- am[i] - eps
    pW <- g2r_branch_estimate(data, domain, data$weight * ap, required_cycles, horizon)
    mW <- g2r_branch_estimate(data, domain, data$weight * am, required_cycles, horizon)
    pE <- g2r_branch_estimate(data, domain, ap, required_cycles, horizon)
    mE <- g2r_branch_estimate(data, domain, am, required_cycles, horizon)
    g2r_assert(all(c(pW$point_status, mW$point_status, pE$point_status, mE$point_status) == "OK"), "Perturbed finite-difference point became nonestimable.")
    ans$numeric_W[i] <- (pW$C - mW$C) / (2 * eps)
    ans$numeric_E[i] <- (pE$C - mE$C) / (2 * eps)
    ans$numeric_D[i] <- ((pW$C - pE$C) - (mW$C - mE$C)) / (2 * eps)
  }
  ans
}

g2r_complete_status_means <- function(data, domain) {
  r <- data$event - data$pred
  c(
    C_W = sum(data$weight[domain] * r[domain]) / sum(data$weight[domain]),
    C_E = mean(r[domain])
  )
}

g2r_structural_equal_branches <- function(data, domain = rep(TRUE, nrow(data)), tol = 1e-12) {
  d <- as.logical(domain)
  if (!any(d)) return(FALSE)
  w <- data$weight[d]
  max(w) - min(w) <= tol * max(1, abs(mean(w)))
}


# --------------------
# G2-R reproducibility / signature / atomic-checkpoint helpers
# --------------------
g2r_hash_text <- function(x) {
  g2r_assert(requireNamespace("digest", quietly = TRUE), "Package 'digest' is required.")
  paste0("SHA256:", digest::digest(paste(x, collapse = "\n"), algo = "sha256", serialize = FALSE))
}

g2r_atomic_saveRDS <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp.", Sys.getpid())
  if (file.exists(tmp)) file.remove(tmp)
  saveRDS(object, tmp)
  probe <- readRDS(tmp)
  if (is.null(probe)) stop("Atomic checkpoint readback failed.", call. = FALSE)
  if (file.exists(path)) stop(paste("Refusing to overwrite existing committed file:", path), call. = FALSE)
  if (!file.rename(tmp, path)) stop(paste("Atomic checkpoint commit failed:", path), call. = FALSE)
  invisible(TRUE)
}

g2r_write_marker_atomic <- function(path, kind, signature, extra = list()) {
  if (file.exists(path)) file.remove(path)
  obj <- c(list(kind = kind, signature = signature,
                created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z")), extra)
  g2r_atomic_saveRDS(obj, path)
}

g2r_require_marker <- function(path, expected_signature, expected_kind) {
  g2r_assert(file.exists(path), paste("Required marker missing:", path))
  x <- tryCatch(readRDS(path), error = function(e) stop(paste("Marker unreadable:", path), call. = FALSE))
  g2r_assert(is.list(x) && identical(x$kind, expected_kind), paste("Marker kind mismatch:", path))
  g2r_assert(identical(x$signature, expected_signature), paste("Marker signature mismatch:", path))
  x
}

g2r_invalidate_markers <- function(paths) {
  p <- paths[file.exists(paths)]
  if (length(p) && !all(file.remove(p))) stop("Could not invalidate stale G2-R marker(s).", call. = FALSE)
  invisible(TRUE)
}

g2r_save_checkpoint_atomic <- function(object, path, signature, scenario_id, replicate) {
  object$g2r_signature <- signature
  object$g2r_scenario_id <- as.character(scenario_id)
  object$g2r_replicate <- as.integer(replicate)
  g2r_atomic_saveRDS(object, path)
}

g2r_load_checkpoint <- function(path, signature, scenario_id, replicate) {
  g2r_assert(file.exists(path), paste("Checkpoint missing:", path))
  x <- tryCatch(readRDS(path), error = function(e) stop(paste("Checkpoint unreadable/truncated:", basename(path)), call. = FALSE))
  g2r_assert(is.list(x), "Checkpoint must contain a list.")
  g2r_assert(identical(x$g2r_signature, signature), "Checkpoint run signature mismatch.")
  g2r_assert(identical(x$g2r_scenario_id, as.character(scenario_id)), "Checkpoint scenario mismatch.")
  g2r_assert(identical(as.integer(x$g2r_replicate), as.integer(replicate)), "Checkpoint replicate mismatch.")
  x
}




g2r_prepare_runtime_environment <- function() {
  options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  RNGkind("L'Ecuyer-CMRG")
  invisible(TRUE)
}

g2r_verify_base_signature_record <- function(base_obj) {
  g2r_assert(is.list(base_obj) && identical(base_obj$kind,"G2R_BASE_SIGNATURE"),
             "Invalid G2-R base signature record.")
  cc <- base_obj$components
  g2r_assert(is.data.frame(cc) && all(c("path","sha256","size_bytes") %in% names(cc)),
             "Base signature component schema invalid.")
  for(i in seq_len(nrow(cc))){
    p <- cc$path[i]
    g2r_assert(file.exists(p),paste("Base-signature file missing:",p))
    g2r_assert(identical(g2r_hash_file(p),cc$sha256[i]),paste("Base-signature hash changed:",p))
    g2r_assert(identical(as.numeric(file.info(p)$size),as.numeric(cc$size_bytes[i])),
               paste("Base-signature size changed:",p))
  }
  env <- base_obj$environment
  current <- c(
    "R.version.string"=R.version.string,
    "package:digest"=as.character(utils::packageVersion("digest")),
    "package:survival"=as.character(utils::packageVersion("survival")),
    "package_optional:survey"=if(requireNamespace("survey",quietly=TRUE))as.character(utils::packageVersion("survey")) else "NOT_INSTALLED",
    "RNGkind"=paste(RNGkind(),collapse=" | "),
    "option:survey.lonely.psu"=as.character(getOption("survey.lonely.psu")),
    "option:survey.adjust.domain.lonely"=as.character(getOption("survey.adjust.domain.lonely"))
  )
  for(i in seq_len(nrow(env))){
    nm <- env$item[i]
    g2r_assert(nm %in% names(current),paste("Unrecognized base environment item:",nm))
    g2r_assert(identical(as.character(current[[nm]]),as.character(env$value[i])),
               paste("Base environment changed:",nm))
  }
  invisible(TRUE)
}
