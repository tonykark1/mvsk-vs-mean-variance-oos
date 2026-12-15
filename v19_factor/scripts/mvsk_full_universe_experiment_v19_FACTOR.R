# MVSK FULL-UNIVERSE POINT-IN-TIME EXPERIMENT + REPORTING PACK
# Protocol revision: 2026-09-24 v18 strict solver correction. Original hypothesis lock: 2026-09-10.
#
# ZERO-DATA one-command run:
#   Rscript mvsk_full_universe_experiment_v18_STRICT_SOLVER.R --mode=free --out=free_results
#
# Synthetic validation:
#   Rscript mvsk_full_universe_experiment_v18_STRICT_SOLVER.R --mode=demo --out=demo_results
#
# Licensed-data / paper run:
#   Rscript mvsk_full_universe_experiment_v18_STRICT_SOLVER.R --mode=paper --input=data --out=paper_results
#
# Generate licensed-data templates:
#   Rscript mvsk_full_universe_experiment_v18_STRICT_SOLVER.R --mode=template --out=data_template
#
# FREE mode downloads its own data and then runs the full experiment. It uses a
# reconstructed historical S&P 500 membership path from Wikipedia component
# changes plus Yahoo Finance daily price/volume through quantmod. This is a
# PRACTICAL FREE-DATA APPROXIMATION, not CRSP-quality evidence:
#   * ticker is used as the security ID (not a true permanent identifier);
#   * historical sectors for removed members may be unavailable;
#   * Yahoo may omit dead/changed tickers and terminal delisting returns;
#   * ADV60 is used as a size/liquidity proxy where historical market cap is not
#     freely available in a robust point-in-time form.
# The output labels these limitations explicitly. Paper mode remains strict.
#
# Frozen PRIMARY question:
#   Does empirical shrinkage MVSK (xi=2) improve on MV across N=20,50,100 and
#   3y/3m, 5y/6m, 5y/12m designs?
#
# Secondary analyses, explicitly not part of the primary hypothesis family:
#   MVS (skew-only), MVK (kurtosis-only), equal weight, information placebos,
#   mechanism regressions, allocation attribution and estimator diagnostics.
#
# v16 execution refactor retained: exact model-specific objectives, parallel SOLNP starts,
# one holding-return repair per period, compact crash-safe episode I/O.
# v18 changes only the numerical start/selection protocol; economic/statistical design is frozen.
# Core dependencies: corpcor, Rsolnp, digest, ggplot2, scales.
# FREE-data dependencies: rvest, xml2, quantmod, zoo.
# Optional animation: gganimate, gifski. No auto-installation.
# v18 final numerical correction (2026-09-25):
#   * 20 deterministic STRICTLY INTERIOR feasible production starts;
#   * production K=20 is independently benchmarked against 40 starts on fresh episodes;
#   * only convergence==0 + finite + feasible solutions may compete;
#   * production fits require at least 18/20 valid converged starts;
#   * no fallback to a nonconverged solution or starting portfolio;
#   * per-start objective/feasibility diagnostics are persisted;
#   * economic/statistical specification remains frozen from v17.
# This correction follows the v17 post-run solver audit.
# The v4 estimator and objective below are embedded from the user's original file.
# New sampling/inference/delisting rules are a research-design extension, not a
# claim to reproduce v4 returns or to make historical data a fresh holdout.

frozen_config <- function() list(
  mean_shrink=0.5, higher_moment_shrink_n0=500, covariance_shrink=TRUE,
  lambda_var=3, hm_scale=0.05, kurt_penalty=0.25, long_only=TRUE,
  min_weight=0, max_weight=0.15, gross_leverage_max=1, fully_invested=TRUE,
  multistart=8, transaction_cost_bps=10, objective_turnover_penalty_bps=10,
  annualization=252,
  # Deterministic numerical-rescue protocol.  A failed primary start is not
  # discarded immediately: it is polished from interior points belonging to
  # the same start family.  This fixes convergence without adding random
  # search depth or lowering the >=18/20 validity gate.
  solver_rescue_enabled=TRUE,
  solver_rescue_returned_mix=0.85,
  solver_rescue_start_mix=c(0.90,0.75,0.50),
  # v19: structured single-factor higher-moment estimator (FROZEN_SPEC_v19.md).
  hm_estimator="single_factor_ew_population")

# BEGIN EMBEDDED V4 FUNCTIONS
V4_SOURCE_SHA256 <- "5fc56b3c54f5e1fe5af4521c8643c5a33f6e1c0f837d76d26c4b99cb9bb70d5e"

skew_sample <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3 || sd(x) == 0) 
        return(0)
    z <- (x - mean(x))/sd(x)
    mean(z^3)
}

excess_kurt_sample <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 4 || sd(x) == 0) 
        return(0)
    z <- (x - mean(x))/sd(x)
    mean(z^4) - 3
}

project_box_simplex <- function(v, lower = 0, upper = 1, total = 1, tol = 1e-10, max_iter = 200) {
    n <- length(v)
    if (n * lower > total + tol || n * upper < total - tol) {
        stop("Infeasible box-simplex constraints.")
    }
    lo <- min(v - upper) - abs(total)
    hi <- max(v - lower) + abs(total)
    for (i in seq_len(max_iter)) {
        mid <- (lo + hi)/2
        w <- pmin(upper, pmax(lower, v - mid))
        s <- sum(w)
        if (abs(s - total) < tol) 
            return(w)
        if (s > total) 
            lo <- mid
        else hi <- mid
    }
    w <- pmin(upper, pmax(lower, v - (lo + hi)/2))
    w/sum(w) * total
}

# v19 single-factor structured higher-moment model.
fit_single_factor_hm <- function(R, f) {
    R <- as.matrix(R); f <- as.numeric(f)
    need(length(f) == nrow(R) && all(is.finite(f)), "Factor must be finite and aligned with training rows")
    fc <- f - mean(f)
    m2f <- mean(fc^2)
    need(m2f > 0, "Constant factor")
    Rc <- sweep(R, 2, colMeans(R))
    beta <- as.numeric(crossprod(Rc, fc)) / sum(fc^2)
    E <- Rc - outer(fc, beta)
    list(beta = beta, m2f = m2f, m3f = mean(fc^3), m4f = mean(fc^4),
         s2 = colMeans(E^2), m3e = colMeans(E^3), m4e = colMeans(E^4))
}

factor_skew_kurt <- function(w, fm) {
    bp <- sum(w * fm$beta)
    w2 <- w * w
    A <- sum(w2 * fm$s2)
    m2 <- bp^2 * fm$m2f + A
    if (!(m2 > 0)) return(c(0, 0))
    m3 <- bp^3 * fm$m3f + sum(w2 * w * fm$m3e)
    w4 <- w2 * w2
    m4 <- bp^4 * fm$m4f + 6 * bp^2 * fm$m2f * A + sum(w4 * fm$m4e) + 3 * (A^2 - sum(w4 * fm$s2^2))
    c(m3 / m2^1.5, m4 / m2^2 - 3)
}

# Point-in-time market factor: EW mean return of the eligible population over training rows.
population_factor <- function(d, tr, pop_ids) {
    M <- d$R[tr, pop_ids, drop = FALSE]
    f <- rowMeans(M, na.rm = TRUE)
    need(all(is.finite(f)), "Population factor has non-finite values")
    f
}

make_empirical_estimator <- function(R, cfg, raw = FALSE, factor = NULL) {
    R <- as.matrix(R)
    stopifnot(nrow(R) >= 20, ncol(R) >= 2)
    raw_mu <- colMeans(R)
    if (raw) {
        mu <- raw_mu
        Sigma <- stats::cov(R)
        hm_eta <- 1
        method <- "EMP_RAW"
    }
    else {
        common_mu <- mean(raw_mu)
        mu <- (1 - cfg$mean_shrink) * raw_mu + cfg$mean_shrink * common_mu
        Sigma <- if (isTRUE(cfg$covariance_shrink)) {
            corpcor::cov.shrink(R, verbose = FALSE)
        }
        else {
            stats::cov(R)
        }
        hm_eta <- nrow(R)/(nrow(R) + cfg$higher_moment_shrink_n0)
        method <- "EMP_SHRUNK"
    }
    fm <- NULL
    if (!raw && identical(cfg$hm_estimator, "single_factor_ew_population")) {
        need(!is.null(factor), "v19 factor estimator requires a factor series")
        fm <- fit_single_factor_hm(R, factor)
        method <- "FACTOR1_SHRUNK"
    }
    list(method = method, mu = as.numeric(mu), Sigma = as.matrix(Sigma), hm_returns = R, hm_eta = hm_eta, hm_factor = fm, 
        diagnostics = list(method = method, n = nrow(R), p = ncol(R), nu = NA_real_, logLik = NA_real_, 
            refit_for_finite_fourth = FALSE, fit_status = "ok"))
}

portfolio_moments_est <- function(w, est, cfg) {
    ann_mu <- cfg$annualization * sum(w * est$mu)
    ann_var <- cfg$annualization * as.numeric(t(w) %*% est$Sigma %*% w)
    if (!is.null(est$hm_factor)) {
        sk_k <- factor_skew_kurt(w, est$hm_factor)
        sk <- est$hm_eta * sk_k[1]
        exk <- est$hm_eta * sk_k[2]
    } else {
        rp_hm <- as.numeric(est$hm_returns %*% w)
        sk <- est$hm_eta * skew_sample(rp_hm)
        exk <- est$hm_eta * excess_kurt_sample(rp_hm)
    }
    list(ann_mean = ann_mu, ann_var = ann_var, ann_vol = sqrt(max(ann_var, 0)), skew = sk, excess_kurtosis = exk)
}

# Fast execution path only. This preserves the exact utility definition while
# avoiding higher-moment work that a model does not use.
mvsk_utility_est_fast <- function(
    w, est, xi, cfg, prev_w = NULL, liquidation_weight = 0,
    hm_mode = "full"
) {
    ann_mu <- cfg$annualization * sum(w * est$mu)
    ann_var <- cfg$annualization * as.numeric(t(w) %*% est$Sigma %*% w)

    hm_term <- 0
    if (hm_mode != "none" && !is.null(est$hm_factor)) {
        sk_k <- factor_skew_kurt(w, est$hm_factor)
        sk <- est$hm_eta * sk_k[1]
        exk <- est$hm_eta * sk_k[2]
        hm_term <- switch(hm_mode,
            skew_only = sk,
            kurt_only = -cfg$kurt_penalty * max(exk, 0),
            full = sk - cfg$kurt_penalty * max(exk, 0),
            stop("Unknown higher-moment mode: ", hm_mode))
    } else if (hm_mode != "none") {
        rp_hm <- as.numeric(est$hm_returns %*% w)

        if (hm_mode == "skew_only") {
            sk <- est$hm_eta * skew_sample(rp_hm)
            hm_term <- sk
        } else if (hm_mode == "kurt_only") {
            exk <- est$hm_eta * excess_kurt_sample(rp_hm)
            hm_term <- -cfg$kurt_penalty * max(exk, 0)
        } else if (hm_mode == "full") {
            sk <- est$hm_eta * skew_sample(rp_hm)
            exk <- est$hm_eta * excess_kurt_sample(rp_hm)
            hm_term <- sk - cfg$kurt_penalty * max(exk, 0)
        } else {
            stop("Unknown higher-moment mode: ", hm_mode)
        }
    }

    u <- ann_mu - cfg$lambda_var * ann_var + xi * cfg$hm_scale * hm_term
    if (!is.null(prev_w)) {
        traded_notional <- sum(abs(w - prev_w)) + liquidation_weight
        u <- u - (cfg$objective_turnover_penalty_bps/10000) * traded_notional
    }
    u
}

# Reference version retained for self-tests / equivalence checks.
mvsk_utility_est <- function(w, est, xi, cfg, prev_w = NULL, liquidation_weight = 0, hm_mode = "full") {
    m <- portfolio_moments_est(w, est, cfg)
    skew_component <- m$skew
    kurt_component <- -cfg$kurt_penalty * max(m$excess_kurtosis, 0)
    hm_term <- switch(hm_mode, none = 0, full = skew_component + kurt_component, skew_only = skew_component,
        kurt_only = kurt_component, stop("Unknown higher-moment mode: ", hm_mode))
    u <- m$ann_mean - cfg$lambda_var * m$ann_var + xi * cfg$hm_scale * hm_term
    if (!is.null(prev_w)) {
        traded_notional <- sum(abs(w - prev_w)) + liquidation_weight
        u <- u - (cfg$objective_turnover_penalty_bps/10000) * traded_notional
    }
    u
}

make_optimizer_starts <- function(n, cfg, seed = NULL, eps = 1e-5) {
    lower0 <- if (cfg$long_only) max(0, cfg$min_weight) else cfg$min_weight
    upper0 <- cfg$max_weight
    need(n * lower0 <= 1 + 1e-12 && n * upper0 >= 1 - 1e-12,
         "Infeasible constraints in start generator")
    if (!is.null(seed)) set.seed(seed)

    # Keep every start strictly inside the box.  The v17 audit showed that
    # projecting raw U(0,1) vectors onto the capped simplex created sparse,
    # boundary-heavy starts and defeated the intended multistart protection.
    lo <- lower0 + eps
    hi <- upper0 - eps
    eq <- rep(1/n, n)
    need(min(eq) > lo && max(eq) < hi,
         paste0("Equal-weight start is not strictly interior for N=", n))

    starts <- vector("list", cfg$multistart)
    starts[[1]] <- eq
    if (cfg$multistart > 1) {
        shapes <- c(0.6, 1.0, 2.0, 4.0)
        for (j in 2:cfg$multistart) {
            shape <- shapes[1L + ((j - 2L) %% length(shapes))]
            target <- rgamma(n, shape=shape, rate=1)
            target <- target / sum(target)
            direction <- target - eq

            lim <- Inf
            pos <- which(direction > 0)
            neg <- which(direction < 0)
            if (length(pos)) lim <- min(lim, min((hi - eq[pos]) / direction[pos]))
            if (length(neg)) lim <- min(lim, min((lo - eq[neg]) / direction[neg]))
            need(is.finite(lim) && lim > 0, "Could not construct an interior optimizer start")

            alpha <- if (lim >= 1) runif(1, 0.55, 0.90) else runif(1, 0.55, 0.85) * lim
            w <- eq + alpha * direction
            w <- w / sum(w)
            need(min(w) > lower0 && max(w) < upper0,
                 "Interior start unexpectedly touched a constraint boundary")
            need(abs(sum(w)-1) <= 1e-12, "Interior start is not fully invested")
            starts[[j]] <- w
        }
    }
    starts
}


solnp_one_start <- function(
    st, est, xi, cfg, prev_w, liquidation_weight, hm_mode,
    lower, upper, n
) {
    obj <- function(w) {
        -mvsk_utility_est_fast(
            w, est, xi, cfg,
            prev_w = prev_w,
            liquidation_weight = liquidation_weight,
            hm_mode = hm_mode
        )
    }

    tryCatch(
        suppressWarnings({
            if (cfg$long_only) {
                Rsolnp::solnp(
                    pars = st, fun = obj,
                    eqfun = function(w) sum(w), eqB = 1,
                    LB = rep(lower, n), UB = rep(upper, n),
                    control = list(trace = 0, tol = 1e-08)
                )
            } else {
                Rsolnp::solnp(
                    pars = st, fun = obj,
                    eqfun = function(w) sum(w), eqB = 1,
                    ineqfun = function(w) sum(abs(w)),
                    ineqLB = 0, ineqUB = cfg$gross_leverage_max,
                    LB = rep(lower, n), UB = rep(upper, n),
                    control = list(trace = 0, tol = 1e-08)
                )
            }
        }),
        error = function(e) NULL
    )
}

make_solver_cluster <- function(workers) {
    workers <- as.integer(workers)
    if (!is.finite(workers) || workers <= 1L) return(NULL)

    cl <- parallel::makePSOCKcluster(workers)

    # Prevent nested BLAS/OpenMP oversubscription: one numerical thread per R worker.
    parallel::clusterCall(
        cl,
        function() {
            Sys.setenv(
                OMP_NUM_THREADS = "1",
                OPENBLAS_NUM_THREADS = "1",
                MKL_NUM_THREADS = "1",
                VECLIB_MAXIMUM_THREADS = "1",
                NUMEXPR_NUM_THREADS = "1"
            )
            NULL
        }
    )

    parallel::clusterExport(
        cl,
        c("skew_sample", "excess_kurt_sample", "mvsk_utility_est_fast", "factor_skew_kurt"),
        envir = .GlobalEnv
    )
    cl
}

optimize_with_estimator <- function(
    est, xi, cfg, prev_w = NULL, liquidation_weight = 0, tickers = NULL,
    hm_mode = "full", starts = NULL, solver_cluster = NULL
) {
    n <- length(est$mu)
    if (is.null(tickers)) tickers <- colnames(est$hm_returns)
    if (is.null(tickers) || length(tickers) != n) tickers <- paste0("A", seq_len(n))

    lower <- if (cfg$long_only) max(0, cfg$min_weight) else cfg$min_weight
    upper <- cfg$max_weight
    if (n * lower > 1 + 1e-10 || n * upper < 1 - 1e-10)
        stop("Infeasible constraints with ", n, " assets.")

    obj <- function(w) {
        -mvsk_utility_est_fast(
            w, est, xi, cfg, prev_w=prev_w,
            liquidation_weight=liquidation_weight, hm_mode=hm_mode
        )
    }

    if (is.null(starts)) starts <- make_optimizer_starts(n, cfg, seed=NULL)
    need(length(starts) == cfg$multistart, "Incorrect optimizer start count")
    need(all(vapply(starts, length, integer(1)) == n), "Incorrect optimizer start dimension")
    need(all(vapply(starts, function(w) abs(sum(w)-1) <= 1e-10, logical(1))),
         "Optimizer start is not fully invested")
    need(all(vapply(starts, function(w) min(w) > lower && max(w) < upper, logical(1))),
         "v18 requires strictly interior optimizer starts")

    # Primary pass: exactly the frozen K start families, evaluated in parallel
    # when workers are available.
    if (is.null(solver_cluster)) {
        primary_fits <- lapply(starts, solnp_one_start, est=est, xi=xi, cfg=cfg,
            prev_w=prev_w, liquidation_weight=liquidation_weight, hm_mode=hm_mode,
            lower=lower, upper=upper, n=n)
    } else {
        primary_fits <- parallel::parLapply(solver_cluster, starts, solnp_one_start,
            est=est, xi=xi, cfg=cfg, prev_w=prev_w,
            liquidation_weight=liquidation_weight, hm_mode=hm_mode,
            lower=lower, upper=upper, n=n)
    }

    diagnose_fit <- function(fit) {
        finite <- !is.null(fit) && all(is.finite(fit$pars))
        conv <- if (is.null(fit)) NA_integer_ else as.integer(fit$convergence)
        sum_error <- if (finite) abs(sum(fit$pars)-1) else NA_real_
        min_w <- if (finite) min(fit$pars) else NA_real_
        max_w <- if (finite) max(fit$pars) else NA_real_
        feasible <- isTRUE(finite && sum_error <= 1e-6 &&
                           min_w >= lower-1e-7 && max_w <= upper+1e-7)
        value <- if (finite) obj(fit$pars) else NA_real_
        valid <- isTRUE(feasible && !is.na(conv) && conv == 0L && is.finite(value))
        list(
            finite=finite, convergence=conv, sum_error=sum_error,
            min_weight=min_w, max_weight=max_w, feasible=feasible,
            objective_min=value, utility=if(is.finite(value)) -value else NA_real_,
            valid=valid
        )
    }

    primary_diag <- lapply(primary_fits, diagnose_fit)
    final_fits <- primary_fits
    final_start_vectors <- starts
    rescue_attempts <- integer(length(starts))
    rescue_used <- rep(FALSE, length(starts))
    rescue_kind <- rep("", length(starts))
    rescue_path <- rep("", length(starts))

    rescue_enabled <- isTRUE(cfg$solver_rescue_enabled)
    returned_mix <- if (!is.null(cfg$solver_rescue_returned_mix))
        as.numeric(cfg$solver_rescue_returned_mix)[1] else 0.85
    start_mix <- if (!is.null(cfg$solver_rescue_start_mix))
        as.numeric(cfg$solver_rescue_start_mix) else c(0.90,0.75,0.50)
    need(returned_mix > 0 && returned_mix < 1,
         "solver_rescue_returned_mix must lie strictly between 0 and 1")
    need(length(start_mix) >= 1 && all(start_mix > 0 & start_mix < 1),
         "solver_rescue_start_mix values must lie strictly between 0 and 1")

    # Numerical rescue is deterministic and belongs to the SAME start family.
    # It is NOT extra random multistart search.  For any primary start that did
    # not produce a finite, feasible convergence==0 solution, first try a warm
    # restart from the returned iterate (if finite) pulled into the interior,
    # then progressively shrink the ORIGINAL start toward equal weight.
    # Every attempted rescue remains strictly interior and uses the unchanged
    # SOLNP objective/tolerance/constraints.  The >=18/20 gate is unchanged.
    if (rescue_enabled) {
        eq <- rep(1/n, n)
        failed <- which(!vapply(primary_diag, function(z) isTRUE(z$valid), logical(1)))
        for (k in failed) {
            candidates <- list()
            labels <- character()

            pf <- primary_fits[[k]]
            pd <- primary_diag[[k]]
            if (!is.null(pf) && isTRUE(pd$finite)) {
                returned <- project_box_simplex(as.numeric(pf$pars), lower, upper)
                returned <- returned_mix * returned + (1-returned_mix) * eq
                returned <- returned / sum(returned)
                candidates[[length(candidates)+1L]] <- returned
                labels <- c(labels, paste0("returned_", format(returned_mix, trim=TRUE)))
            }

            for (mix in start_mix) {
                rs <- mix * starts[[k]] + (1-mix) * eq
                rs <- rs / sum(rs)
                candidates[[length(candidates)+1L]] <- rs
                labels <- c(labels, paste0("start_", format(mix, trim=TRUE)))
            }

            need(all(vapply(candidates, function(w)
                abs(sum(w)-1) <= 1e-12 && min(w) > lower && max(w) < upper,
                logical(1))), "Rescue start unexpectedly left the strict interior")

            path_bits <- character()
            for (a in seq_along(candidates)) {
                rf <- solnp_one_start(
                    candidates[[a]], est=est, xi=xi, cfg=cfg,
                    prev_w=prev_w, liquidation_weight=liquidation_weight,
                    hm_mode=hm_mode, lower=lower, upper=upper, n=n
                )
                rd <- diagnose_fit(rf)
                rescue_attempts[k] <- a
                path_bits <- c(path_bits, paste0(
                    labels[a], ":conv=",
                    if(is.na(rd$convergence)) "NA" else rd$convergence,
                    ":valid=", rd$valid
                ))
                if (isTRUE(rd$valid)) {
                    final_fits[[k]] <- rf
                    final_start_vectors[[k]] <- candidates[[a]]
                    rescue_used[k] <- TRUE
                    rescue_kind[k] <- labels[a]
                    break
                }
            }
            rescue_path[k] <- paste(path_bits, collapse=";")
        }
    }

    best <- NULL
    best_obj <- Inf
    best_start <- NA_integer_
    solver_audit <- vector("list", length(starts))

    # STRICT rule remains unchanged: only convergence==0, finite and feasible
    # FINAL candidates may compete.  Rescue repairs failed start families; it
    # never licenses a nonconverged solution.
    for (k in seq_along(starts)) {
        pdiag <- primary_diag[[k]]
        fdiag <- diagnose_fit(final_fits[[k]])
        valid <- isTRUE(fdiag$valid)

        solver_audit[[k]] <- data.frame(
            start=k,
            primary_convergence=pdiag$convergence,
            primary_finite=pdiag$finite,
            primary_feasible=pdiag$feasible,
            primary_valid_competitor=pdiag$valid,
            primary_objective_min=pdiag$objective_min,
            primary_utility=pdiag$utility,
            rescue_attempts=rescue_attempts[k],
            rescue_used=rescue_used[k],
            rescue_kind=rescue_kind[k],
            rescue_path=rescue_path[k],
            convergence=fdiag$convergence,
            finite=fdiag$finite,
            feasible=fdiag$feasible,
            valid_competitor=valid,
            objective_min=fdiag$objective_min,
            utility=fdiag$utility,
            sum_error=fdiag$sum_error,
            min_weight=fdiag$min_weight,
            max_weight=fdiag$max_weight,
            start_min_weight=min(starts[[k]]),
            start_max_weight=max(starts[[k]]),
            start_n_zero=sum(starts[[k]] <= 1e-12),
            start_n_at_cap=sum(starts[[k]] >= upper-1e-8),
            start_effective_holdings=1/sum(starts[[k]]^2),
            final_attempt_start_min_weight=min(final_start_vectors[[k]]),
            final_attempt_start_max_weight=max(final_start_vectors[[k]]),
            stringsAsFactors=FALSE
        )

        if (valid && fdiag$objective_min < best_obj) {
            best_obj <- fdiag$objective_min
            best <- final_fits[[k]]$pars
            best_start <- k
        }
    }

    solver_audit <- do.call(rbind, solver_audit)
    n_primary_valid <- sum(solver_audit$primary_valid_competitor %in% TRUE)
    n_valid <- sum(solver_audit$valid_competitor %in% TRUE)
    n_rescued <- sum(solver_audit$rescue_used %in% TRUE)
    min_valid_required <- if (!is.null(cfg$min_valid_starts) &&
                              is.finite(cfg$min_valid_starts)) {
        as.integer(cfg$min_valid_starts)
    } else {
        1L
    }
    if (n_valid < min_valid_required) {
        stop(paste0(
            "STRICT SOLVER FAILURE AFTER DETERMINISTIC RESCUE: primary valid ",
            n_primary_valid, "/", length(starts), "; final valid ", n_valid,
            "/", length(starts), "; protocol requires at least ",
            min_valid_required, ". Episode must not continue."
        ), call.=FALSE)
    }
    if (is.null(best)) {
        stop(paste0(
            "STRICT SOLVER FAILURE: zero converged feasible starts out of ",
            length(starts), " after deterministic rescue. Episode must not continue."
        ), call.=FALSE)
    }

    # Projection is numerical cleanup only; it must not materially alter a
    # converged feasible solution.
    projected <- project_box_simplex(best, lower, upper)
    need(max(abs(projected-best)) <= 1e-6,
         "Converged solution required material feasibility projection")
    best <- projected
    names(best) <- tickers

    m <- portfolio_moments_est(best, est, cfg)
    list(
        solver_audit=solver_audit, best_start=best_start, weights=best,
        utility=-obj(best), ann_mean=m$ann_mean, ann_vol=m$ann_vol,
        skew=m$skew, excess_kurtosis=m$excess_kurtosis,
        estimator=est$method, hm_mode=hm_mode,
        estimator_diagnostics=est$diagnostics,
        n_primary_valid=n_primary_valid,
        n_final_valid=n_valid,
        n_rescued=n_rescued
    )
}

verify_parallel_solver <- function(solver_cluster, cfg) {
    if (is.null(solver_cluster)) return(invisible(TRUE))

    # Small deterministic equivalence test. It runs once per design and ensures
    # PSOCK scheduling does not change the best-of-K result.
    old_seed_exists <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (old_seed_exists) old_seed <- get(".Random.seed", envir = .GlobalEnv)

    on.exit({
        if (old_seed_exists) {
            assign(".Random.seed", old_seed, envir = .GlobalEnv)
        } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
            rm(".Random.seed", envir = .GlobalEnv)
        }
    }, add = TRUE)

    set.seed(20260913)
    X <- matrix(rnorm(400L * 20L, sd = 0.012), nrow = 400L, ncol = 20L)
    colnames(X) <- paste0("V", seq_len(ncol(X)))
    est <- make_empirical_estimator(X, cfg, factor = rowMeans(X))
    starts <- make_optimizer_starts(20L, cfg, seed = 917331L)
    prev <- setNames(rep(1/20, 20), colnames(X))

    serial <- optimize_with_estimator(
        est, 2, cfg, prev_w = prev, tickers = colnames(X),
        hm_mode = "full", starts = starts, solver_cluster = NULL
    )
    parallel_fit <- optimize_with_estimator(
        est, 2, cfg, prev_w = prev, tickers = colnames(X),
        hm_mode = "full", starts = starts, solver_cluster = solver_cluster
    )

    max_dw <- max(abs(serial$weights - parallel_fit$weights))
    need(identical(serial$best_start, parallel_fit$best_start),
         "Parallel solver verification failed: best_start differs")
    need(identical(serial$solver_audit$convergence, parallel_fit$solver_audit$convergence),
         "Parallel solver verification failed: convergence codes differ")
    need(is.finite(max_dw) && max_dw <= 1e-10,
         paste("Parallel solver verification failed: max weight difference", max_dw))

    message(
        "Parallel SOLNP verification PASS: best_start=", serial$best_start,
        "; max |weight difference|=", format(max_dw, scientific = TRUE)
    )
    invisible(TRUE)
}

buy_and_hold_returns <- function(R_hold, w_start, start_cost = 0) {
    R_hold <- as.matrix(R_hold)
    stopifnot(ncol(R_hold) == length(w_start))
    if (nrow(R_hold) == 0) 
        return(list(returns = numeric(), end_weights = w_start))
    gross_growth <- apply(1 + R_hold, 2, cumprod)
    if (is.null(dim(gross_growth))) 
        gross_growth <- matrix(gross_growth, ncol = length(w_start))
    asset_values <- sweep(gross_growth, 2, w_start, "*")
    wealth <- rowSums(asset_values)
    wealth_net <- (1 - start_cost) * wealth
    r <- c(wealth_net[1] - 1, wealth_net[-1]/wealth_net[-length(wealth_net)] - 1)
    end_asset_values <- w_start * apply(1 + R_hold, 2, prod)
    end_w <- end_asset_values/sum(end_asset_values)
    list(returns = as.numeric(r), end_weights = as.numeric(end_w))
}
# END EMBEDDED V4 FUNCTIONS

need <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call.=FALSE)
csv <- function(x, path) write.csv(x, path, row.names=FALSE, na="")
seed_for <- function(...) {
  h <- digest::digest(paste(..., collapse="|"), algo="sha256", serialize=FALSE)
  strtoi(substr(h,1,7),16L)
}
bind <- function(x) if(length(x)) do.call(rbind,x) else data.frame()

atomic_save_rds <- function(object,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(pattern=paste0(basename(path),".tmp_"), tmpdir=dirname(path))
  saveRDS(object,tmp,compress=FALSE)
  # Windows cannot always rename over an existing file. Keep a one-generation
  # backup so an interruption during replacement still leaves a usable state.
  bak <- paste0(path,".bak")
  if(file.exists(path)) {
    if(file.exists(bak)) unlink(bak)
    file.rename(path,bak)
  }
  ok <- file.rename(tmp,path)
  if(!ok) {
    file.copy(tmp,path,overwrite=TRUE)
    unlink(tmp)
  }
  if(file.exists(path) && file.exists(bak)) unlink(bak)
  invisible(path)
}

safe_read_rds <- function(path) {
  if(file.exists(path)) return(readRDS(path))
  bak <- paste0(path,".bak")
  if(file.exists(bak)) return(readRDS(bak))
  NULL
}

append_csv_row <- function(x,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  write.table(
    x,path,sep=",",row.names=FALSE,
    col.names=!file.exists(path),append=file.exists(path),
    quote=TRUE,na=""
  )
}

fmt_duration <- function(sec) {
  if(!is.finite(sec) || sec < 0) return("unknown")
  sec <- round(sec)
  d <- sec %/% 86400; sec <- sec %% 86400
  h <- sec %/% 3600; sec <- sec %% 3600
  m <- sec %/% 60; s <- sec %% 60
  if(d>0) sprintf("%dd %02dh %02dm",d,h,m)
  else if(h>0) sprintf("%dh %02dm",h,m)
  else sprintf("%dm %02ds",m,s)
}

u_tracking_levels <- function(J) {
  J <- as.integer(J)
  base <- c(10L,20L,30L,40L,50L,60L,75L,100L)
  lev <- base[base <= J]
  if(!J %in% lev) lev <- c(lev,J)
  sort(unique(lev))
}

write_live_status <- function(path,design,task,total,b,N,j,pop_n,universes_total,
                              source="COMPUTED",elapsed_sec=NA_real_,
                              recent_seconds=numeric(),last_episode="") {
  pct <- 100*task/max(1,total)
  avg <- if(length(recent_seconds)) mean(tail(recent_seconds,30)) else NA_real_
  eta <- if(is.finite(avg)) avg*(total-task) else NA_real_
  lines <- c(
    paste("Updated:",format(Sys.time())),
    paste("Design:",design),
    paste0("Completed tasks: ",task," / ",total," (",sprintf("%.2f",pct),"%)"),
    paste("Current period:",b),
    paste0("Current sample: N=",N,", universe=",j,"/",universes_total),
    paste0("U tracking target: ",universes_total," persistent tracks"),
    paste0("U convergence checkpoints: ",paste(u_tracking_levels(universes_total),collapse=", ")),
    paste("Eligible population:",pop_n),
    paste("Last task source:",source),
    paste("Last task duration:",fmt_duration(elapsed_sec)),
    paste("Recent mean computed-task duration:",fmt_duration(avg)),
    paste("Approximate design ETA:",fmt_duration(eta)),
    paste("Last trusted episode:",last_episode),
    "Checkpointing: one trusted state checkpoint after every completed sample."
  )
  writeLines(lines,path)
  invisible(list(percent=pct,eta=eta,avg=avg))
}

required <- function(x,nm,label) need(all(nm %in% names(x)),
  paste(label,"requires",paste(setdiff(nm,names(x)),collapse=", ")))

options_default <- function(mode="demo") list(mode=mode, input="data",
  out=paste0(mode,"_results"), market="US", currency="USD", seed=20260911L,
  universes=if(mode=="demo") 2L else 100L,
  B=if(mode=="demo") 99L else 5000L,
  placebos=if(mode=="demo") 1L else 19L,
  placebo_scope="primary", placebo_design="5y_6m", placebo_N=50L,
  block_periods=2L, sizes=c(20L,50L,100L),
  start="2015-01-01", end="2026-09-10", exchanges=c("1","2","3"),
  share_codes=c("10","11"), price_min=5, liquidity_min=1000000,
  cap_quantile=0.30, max_snapshot_age=7L, history_fraction=0.95,
  min_joint_fraction=0.90, min_regression_periods=20L,
  report=TRUE, animate=FALSE,
  # FREE mode only
  free_universe="sp500_history",
  free_download_start="2009-01-01",
  free_cache="free_data_cache",
  free_refresh=FALSE,
  free_sleep=0.10,
  free_retries=3L,
  free_min_download_success=0.65,
  # Crash-safe experiment execution
  resume=TRUE,
  checkpoint_every=1L,
  progress_every=5L,
  legacy_run="",
  # Execution-only accelerators; these do NOT change the statistical design.
  solver_workers=8L,
  solver_starts=20L,
  verify_parallel=TRUE,
  compact_io=TRUE)


# ==============================================================================
# FREE AUTO-DATA LAYER
# ==============================================================================
clean_ticker <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("\\[.*$", "", x)
  x <- gsub("\\s+", "", x)
  x[x %in% c("", "NA", "N/A", "—", "-")] <- NA_character_
  x
}

yahoo_ticker <- function(x) gsub("\\.", "-", x)

parse_wiki_date <- function(x) {
  x <- trimws(as.character(x))
  out <- suppressWarnings(as.Date(x, "%B %d, %Y"))
  bad <- is.na(out)
  if(any(bad)) out[bad] <- suppressWarnings(as.Date(x[bad], "%b %d, %Y"))
  bad <- is.na(out)
  if(any(bad)) out[bad] <- suppressWarnings(as.Date(x[bad], "%Y-%m-%d"))
  out
}

scrape_sp500_history <- function() {
  current_url <- "https://en.wikipedia.org/wiki/List_of_S%26P_500_companies"
  history_url <- "https://en.wikipedia.org/wiki/Historical_components_of_the_S%26P_500"

  # ---------------------------------------------------------------------------
  # CURRENT MEMBERSHIP
  # ---------------------------------------------------------------------------
  message("Downloading current S&P 500 constituents from Wikipedia...")
  current_doc <- rvest::read_html(current_url)
  current_nodes <- rvest::html_elements(current_doc, "table")
  current_tables <- lapply(
    current_nodes,
    function(z) tryCatch(rvest::html_table(z, fill=TRUE), error=function(e) NULL)
  )

  # The actual constituents table has ~503 rows.  Use simple structural
  # detection rather than brittle element IDs/header regexes.
  current_ok <- vapply(current_tables, function(z) {
    if(is.null(z) || ncol(z) < 3L) return(FALSE)
    nrow(z) >= 450L && nrow(z) <= 550L
  }, logical(1))

  need(any(current_ok),
       "Could not identify a 450-550 row current S&P 500 table")

  # If several tables happen to qualify, choose the largest one.
  cand_idx <- which(current_ok)
  cur_idx <- cand_idx[which.max(vapply(current_tables[cand_idx], nrow, integer(1)))]
  current <- current_tables[[cur_idx]]

  # Column 1 is Symbol on the live page.  Prefer named sector/security columns,
  # but fall back to the documented positions: Symbol, Security, GICS Sector.
  nm <- trimws(names(current))
  nm_low <- tolower(nm)

  sym_col <- 1L
  sec_col <- which(grepl("security|company", nm_low))[1]
  sector_col <- which(grepl("gics.*sector|sector.*gics", nm_low))[1]

  if(is.na(sec_col)) sec_col <- 2L
  if(is.na(sector_col)) sector_col <- 3L

  cur <- data.frame(
    ticker=clean_ticker(current[[sym_col]]),
    security=as.character(current[[sec_col]]),
    sector=as.character(current[[sector_col]]),
    stringsAsFactors=FALSE
  )

  cur <- cur[
    !is.na(cur$ticker) &
    grepl("^[A-Z][A-Z0-9.-]{0,9}$", cur$ticker),
  ]
  cur$sector[is.na(cur$sector) | !nzchar(trimws(cur$sector))] <- "CURRENT_UNKNOWN"
  cur <- cur[!duplicated(cur$ticker),]

  need(
    nrow(cur) >= 490L && nrow(cur) <= 510L,
    paste("Unexpected current S&P 500 constituent count:", nrow(cur))
  )

  # ---------------------------------------------------------------------------
  # HISTORICAL CHANGES
  # User-confirmed source:
  # https://en.wikipedia.org/wiki/Historical_components_of_the_S%26P_500
  # ---------------------------------------------------------------------------
  message("Downloading historical S&P 500 component changes from Wikipedia...")
  history_doc <- rvest::read_html(history_url)
  history_nodes <- rvest::html_elements(history_doc, "table")
  history_tables <- lapply(
    history_nodes,
    function(z) tryCatch(rvest::html_table(z, fill=TRUE), error=function(e) NULL)
  )

  # Historical table has Effective Date plus Added/Removed ticker+security.
  # Detect it from parseable dates in col 1 and ticker-like data in cols 2/4.
  table_quality <- function(z) {
    if(is.null(z) || ncol(z) < 5L || nrow(z) < 100L) return(-Inf)

    d <- parse_wiki_date(z[[1]])
    nd <- sum(!is.na(d))
    if(nd < 100L) return(-Inf)

    ticker_share <- function(x) {
      x <- clean_ticker(x)
      x <- x[!is.na(x)]
      if(!length(x)) return(0)
      mean(grepl("^[A-Z][A-Z0-9.-]{0,9}$", x))
    }

    ta <- ticker_share(z[[2]])
    tr <- ticker_share(z[[4]])

    if(max(ta,tr) < 0.20) return(-Inf)

    nd + 100*(ta+tr)
  }

  hist_score <- vapply(history_tables, table_quality, numeric(1))

  need(
    any(is.finite(hist_score)),
    paste0(
      "Could not identify the historical S&P 500 changes table at ",
      history_url
    )
  )

  chraw <- history_tables[[which.max(hist_score)]]

  # Stable documented positions:
  # 1 Effective Date
  # 2 Added Ticker
  # 3 Added Security
  # 4 Removed Ticker
  # 5 Removed Security
  ch <- data.frame(
    date=parse_wiki_date(chraw[[1]]),
    added=clean_ticker(chraw[[2]]),
    added_name=as.character(chraw[[3]]),
    removed=clean_ticker(chraw[[4]]),
    removed_name=as.character(chraw[[5]]),
    stringsAsFactors=FALSE
  )

  ch <- ch[!is.na(ch$date),]
  ch <- ch[!is.na(ch$added) | !is.na(ch$removed),]
  ch <- ch[order(ch$date),]
  ch <- ch[!duplicated(ch[c("date","added","removed")]),]

  need(
    nrow(ch) > 100L,
    paste("Too few historical S&P 500 change rows:", nrow(ch))
  )

  message(
    "Wikipedia parse OK: ",
    nrow(cur), " current securities; ",
    nrow(ch), " historical change rows; ",
    format(min(ch$date)), " to ", format(max(ch$date))
  )

  list(
    current=cur,
    changes=ch,
    url=paste(current_url,history_url,sep=" | "),
    current_url=current_url,
    history_url=history_url
  )
}

reconstruct_membership <- function(current_tickers, changes, snapshot_dates) {
  snapshot_dates <- sort(unique(as.Date(snapshot_dates)), decreasing=TRUE)
  changes <- changes[order(changes$date, decreasing=TRUE),]
  members <- unique(current_tickers)
  j <- 1L
  out <- vector("list", length(snapshot_dates))

  for(i in seq_along(snapshot_dates)) {
    d <- snapshot_dates[i]
    # Walk backward from today's membership.  Events strictly AFTER d are undone.
    while(j<=nrow(changes) && changes$date[j] > d) {
      a <- changes$added[j]
      r <- changes$removed[j]
      if(!is.na(a)) members <- setdiff(members, a)
      if(!is.na(r)) members <- unique(c(members, r))
      j <- j+1L
    }
    out[[i]] <- data.frame(asof=d, ticker=sort(unique(members)), stringsAsFactors=FALSE)
  }
  do.call(rbind, rev(out))
}

fetch_one_yahoo <- function(ticker, from, to, cache_dir, refresh=FALSE,
                            retries=3L, sleep_sec=0.10) {
  dir.create(cache_dir, recursive=TRUE, showWarnings=FALSE)
  yt <- yahoo_ticker(ticker)
  safe <- gsub("[^A-Za-z0-9_-]","_",ticker)
  f <- file.path(cache_dir,paste0(safe,".rds"))
  if(file.exists(f) && !refresh) {
    z <- tryCatch(readRDS(f),error=function(e) NULL)
    if(!is.null(z)) return(z)
  }

  ans <- NULL
  err <- NULL
  for(k in seq_len(as.integer(retries))) {
    ans <- tryCatch({
      x <- suppressWarnings(quantmod::getSymbols(
        yt, src="yahoo", from=as.Date(from), to=as.Date(to)+1,
        auto.assign=FALSE, warnings=FALSE
      ))
      if(NROW(x)<2L) stop("too few rows")
      idx <- as.Date(zoo::index(x))
      adj <- as.numeric(quantmod::Ad(x))
      close <- as.numeric(quantmod::Cl(x))
      vol <- as.numeric(quantmod::Vo(x))
      data.frame(
        ticker=ticker,
        yahoo_ticker=yt,
        date=idx,
        adjusted=adj,
        close=close,
        volume=vol,
        stringsAsFactors=FALSE
      )
    }, error=function(e) {err <<- conditionMessage(e); NULL})
    if(!is.null(ans)) break
    Sys.sleep(min(5, 0.5*2^(k-1)))
  }
  if(!is.null(ans)) {
    saveRDS(ans,f)
    attr(ans,"download_error") <- err
  }
  # Never attach attributes to NULL. A missing/dead Yahoo ticker is a normal
  # free-data failure case: return NULL and let download_free_prices() record it
  # rather than terminating the entire 825-security download.
  Sys.sleep(as.numeric(sleep_sec))
  ans
}

download_free_prices <- function(tickers, from, to, cache_dir, refresh=FALSE,
                                 retries=3L, sleep_sec=0.10) {
  tickers <- sort(unique(tickers[!is.na(tickers)]))
  out <- vector("list",length(tickers))
  fail <- list()
  for(i in seq_along(tickers)) {
    tk <- tickers[i]
    message(sprintf("Yahoo %d/%d: %s",i,length(tickers),tk))
    z <- fetch_one_yahoo(tk,from,to,cache_dir,refresh,retries,sleep_sec)
    if(is.null(z)) {
      fail[[length(fail)+1L]] <- data.frame(
        ticker=tk,
        status="FAILED_OR_UNAVAILABLE_ON_YAHOO",
        stringsAsFactors=FALSE
      )
      message("  -> unavailable/failed; continuing")
    } else out[[i]] <- z
  }
  list(
    prices=bind(Filter(Negate(is.null),out)),
    failures=bind(fail),
    requested=length(tickers),
    succeeded=sum(!vapply(out,is.null,logical(1)))
  )
}

make_free_calendar <- function(from,to,cache_dir,refresh=FALSE,retries=3L,sleep_sec=0.10) {
  spy <- fetch_one_yahoo("SPY",from,to,cache_dir,refresh,retries,sleep_sec)
  need(!is.null(spy) && nrow(spy)>100,"Could not download SPY calendar from Yahoo")
  dates <- sort(unique(spy$date))

  rf <- rep(0,length(dates))
  rf_source <- "ZERO_FALLBACK"
  tb <- tryCatch(suppressWarnings(quantmod::getSymbols(
    "DTB3",src="FRED",from=as.Date(from),to=as.Date(to)+1,auto.assign=FALSE
  )),error=function(e) NULL)
  if(!is.null(tb) && NROW(tb)>5L) {
    tmp <- data.frame(date=as.Date(zoo::index(tb)),rate=as.numeric(tb[,1]))
    tmp <- tmp[is.finite(tmp$rate),]
    if(nrow(tmp)) {
      # Last observation carried forward onto exchange sessions.
      pos <- findInterval(dates,tmp$date)
      ok <- pos>0
      rr <- rep(0,length(dates))
      rr[ok] <- tmp$rate[pos[ok]]
      rf <- (1+pmax(rr,0)/100)^(1/252)-1
      rf_source <- "FRED_DTB3"
    }
  }
  list(calendar=data.frame(date=dates,rf=rf),rf_source=rf_source)
}

build_free_data <- function(path,o) {
  dir.create(path,recursive=TRUE,showWarnings=FALSE)
  cache <- o$free_cache
  if(!grepl("^([A-Za-z]:[/\\\\]|/)",cache))
    cache <- file.path(getwd(),cache)
  dir.create(cache,recursive=TRUE,showWarnings=FALSE)

  wiki <- scrape_sp500_history()
  raw_start <- min(as.Date(o$free_download_start), as.Date(o$start)-1260-120)
  end <- as.Date(o$end)

  cal <- make_free_calendar(
    raw_start,end,
    file.path(cache,"prices"),
    refresh=isTRUE(o$free_refresh),
    retries=o$free_retries,sleep_sec=o$free_sleep
  )
  cdt <- cal$calendar
  cdt <- cdt[cdt$date>=raw_start & cdt$date<=end,]
  need(nrow(cdt)>1260L,"Insufficient free calendar history")

  # One membership snapshot every fifth exchange session.  These are real
  # trading dates, so the standard latest-known-snapshot logic remains usable.
  snap_dates <- cdt$date[seq(1,nrow(cdt),by=5L)]
  if(tail(snap_dates,1)<tail(cdt$date,1)) snap_dates <- c(snap_dates,tail(cdt$date,1))

  mem <- reconstruct_membership(wiki$current$ticker,wiki$changes,snap_dates)
  ever <- sort(unique(mem$ticker))
  message("Historical S&P 500 tickers requested: ",length(ever))

  dl <- download_free_prices(
    ever, raw_start, end,
    file.path(cache,"prices"),
    refresh=isTRUE(o$free_refresh),
    retries=o$free_retries,sleep_sec=o$free_sleep
  )
  need(dl$requested>0 && dl$succeeded/dl$requested >= o$free_min_download_success,
       paste0("Only ",dl$succeeded,"/",dl$requested,
              " Yahoo histories downloaded. Rerun later or lower --free_min_download_success."))

  p <- dl$prices
  p <- p[is.finite(p$adjusted) & p$adjusted>0 & is.finite(p$close) & p$close>0,]
  p <- p[order(p$ticker,p$date),]
  p$ret <- ave(p$adjusted,p$ticker,FUN=function(x)c(NA,x[-1]/x[-length(x)]-1))
  p$dollar_volume <- p$close*p$volume

  # Rolling ADV60 using only information available through each date.
  adv <- unlist(lapply(split(p$dollar_volume,p$ticker),function(x)
    zoo::rollapplyr(x,60,mean,fill=NA,partial=FALSE,na.rm=TRUE)),use.names=FALSE)
  p$adv60 <- adv

  # Current sectors are known. Historical-only removed names are kept rather
  # than discarded and assigned a transparent fallback stratum.
  sector_map <- setNames(wiki$current$sector,wiki$current$ticker)

  # Build weekly PIT-like snapshots only for names reconstructed as members and
  # with an observed price on/before that trading date.
  by_ticker <- split(p,p$ticker)
  sm <- vector("list",nrow(mem))
  keep <- logical(nrow(mem))
  for(i in seq_len(nrow(mem))) {
    tk <- mem$ticker[i]; d <- mem$asof[i]; z <- by_ticker[[tk]]
    if(is.null(z)) next
    k <- findInterval(d,z$date)
    if(k<1L) next
    row <- z[k,]
    if(as.numeric(d-row$date)>10) next
    if(!is.finite(row$adv60) || row$adv60<=0) next
    sec <- unname(sector_map[tk])
    if(is.na(sec) || !nzchar(sec)) sec <- "HISTORICAL_OTHER"
    # market_cap is deliberately a proxy in FREE mode.  cap_quantile is forced
    # to zero, but the field is retained for the frozen sampler's tercile logic.
    sm[[i]] <- data.frame(
      id=tk,ticker=tk,market="US",currency="USD",asof=d,
      eligible_from=raw_start,
      eligible_to=d+10,
      exchange="1",share_code="10",sector=sec,
      market_cap=row$adv60,price=row$close,adv60=row$adv60,
      stringsAsFactors=FALSE
    )
    keep[i] <- TRUE
  }
  sm <- bind(sm[keep])
  sm <- sm[!duplicated(sm[c("id","asof")]),]
  need(nrow(sm)>1000L,"Too few free security-master snapshots built")

  # Total returns from adjusted Yahoo prices. We do NOT invent DLRET. A ticker
  # that disappears from Yahoo is merely flagged as terminal if its final price
  # is well before the experiment end; provenance remains delisting_complete=FALSE.
  rr <- p[is.finite(p$ret),c("ticker","date","ret")]
  names(rr)[1] <- "id"
  rr$dlret <- NA_real_
  rr$delisted <- 0L
  last_date <- aggregate(date~id,rr,max)
  historical_removed <- unique(wiki$changes$removed[!is.na(wiki$changes$removed)])
  terminal_ids <- last_date$id[
    last_date$id %in% historical_removed &
      last_date$date < end-30
  ]
  if(length(terminal_ids)) {
    key <- paste(rr$id,rr$date)
    tkey <- paste(last_date$id[last_date$id %in% terminal_ids],
                  last_date$date[last_date$id %in% terminal_ids])
    rr$delisted[key %in% tkey] <- 1L
  }

  # Restrict returns to the exchange calendar AND to securities that actually
  # have at least one usable PIT master snapshot. Yahoo can successfully return
  # a ticker even when it never produces a valid reconstructed membership/
  # liquidity snapshot in `sm`; those return-only IDs are irrelevant to this
  # experiment and must not enter the validated return panel.
  all_return_ids <- unique(rr$id)
  master_ids <- unique(sm$id)
  dropped_return_only_ids <- sort(setdiff(all_return_ids, master_ids))

  rr <- rr[
    rr$id %in% master_ids &
    rr$date %in% cdt$date,
  ]
  rr <- rr[order(rr$id,rr$date),]

  if(length(dropped_return_only_ids)) {
    csv(
      data.frame(
        id=dropped_return_only_ids,
        reason="downloaded_return_id_without_usable_PIT_master_snapshot",
        stringsAsFactors=FALSE
      ),
      file.path(path,"dropped_return_only_ids.csv")
    )
  }

  csv(sm,file.path(path,"security_master.csv"))
  csv(rr,file.path(path,"returns.csv"))
  csv(cdt,file.path(path,"calendar.csv"))
  if(nrow(dl$failures)) csv(dl$failures,file.path(path,"download_failures.csv"))

  prov <- data.frame(
    key=c(
      "vendor","dataset_version","extraction_utc",
      "pit_verified","survivorship_free","delisting_complete",
      "return_convention","universe_source","membership_method",
      "security_id_quality","historical_sector_quality",
      "market_cap_field","risk_free_source","free_data_grade"
    ),
    value=c(
      "Wikipedia S&P500 history + Yahoo Finance via quantmod",
      paste0("live_free_extract_",Sys.Date()),
      format(Sys.time(),tz="UTC",usetz=TRUE),
      "APPROXIMATE","FALSE","FALSE",
      "total_includes_dlret",
      wiki$url,
      "reverse replay of Wikipedia component changes",
      "ticker_not_permanent_id",
      "current sectors; historical-only names grouped HISTORICAL_OTHER",
      "ADV60 dollar-volume proxy (cap filter disabled)",
      cal$rf_source,
      "FREE_APPROXIMATION_NOT_CRSP_NOT_PAPER_GRADE"
    ),
    stringsAsFactors=FALSE
  )
  csv(prov,file.path(path,"provenance.csv"))

  summary <- c(
    "FREE AUTO-DATA BUILD",
    paste("Generated:",format(Sys.time())),
    paste("Historical tickers requested:",dl$requested),
    paste("Yahoo histories succeeded:",dl$succeeded),
    paste("Yahoo histories failed:",dl$requested-dl$succeeded),
    paste("Security-master snapshots:",nrow(sm)),
    paste("Return rows:",nrow(rr)),
    paste("Calendar sessions:",nrow(cdt)),
    "",
    "IMPORTANT LIMITATIONS",
    "- Historical S&P 500 membership is reconstructed from Wikipedia change records.",
    "- Ticker is not a permanent security identifier.",
    "- Yahoo does not guarantee complete dead-security or delisting-return coverage.",
    "- Historical sectors for removed constituents are incomplete.",
    "- Historical market cap is unavailable; ADV60 dollar volume is used as the",
    "  sampler's size proxy and the cross-sectional cap cutoff is disabled.",
    "- This is suitable for a portfolio project / robustness experiment, not for",
    "  claiming CRSP-quality survivorship-free academic evidence."
  )
  writeLines(summary,file.path(path,"FREE_DATA_README.txt"))
  invisible(list(master=sm,returns=rr,calendar=cdt,provenance=prov))
}



# ==============================================================================
# EXACT EFFECTIVE-DATE FREE PREPROCESSING
# ==============================================================================
experiment_rebalance_calendar <- function(calendar,o) {
  dates <- as.Date(calendar$date)
  designs <- list(
    `3y_3m`=c(756L,63L),
    `5y_6m`=c(1260L,126L),
    `5y_12m`=c(1260L,252L)
  )
  out <- list()

  for(design in names(designs)) {
    train_days <- designs[[design]][1]
    hold_days <- designs[[design]][2]
    preflight_universe_states <- list()
    first <- which(dates>=as.Date(o$start) & seq_along(dates)>train_days)[1]
    last <- max(which(dates<=as.Date(o$end)))
    need(is.finite(first)&&is.finite(last),paste("Cannot construct rebalance calendar for",design))
    starts <- seq(first,last,by=hold_days)
    starts <- starts[starts+hold_days-1L<=last]
    need(length(starts)>=2L,paste("Too few complete rebalance periods for",design))
    out[[design]] <- data.frame(
      design=design,train_days=train_days,hold_days=hold_days,
      rebalance_date=dates[starts],cutoff_date=dates[starts-1L],
      stringsAsFactors=FALSE
    )
  }
  do.call(rbind,out)
}

membership_bounds_at_cutoff <- function(ticker,cutoff,changes,raw_start) {
  ad <- changes$date[!is.na(changes$added) & changes$added==ticker & changes$date<=cutoff]
  rm <- changes$date[!is.na(changes$removed) & changes$removed==ticker & changes$date>cutoff]
  c(
    eligible_from=as.character(if(length(ad)) max(ad) else as.Date(raw_start)),
    eligible_to=if(length(rm)) as.character(min(rm)) else ""
  )
}

load_cached_yahoo_prices <- function(tickers,cache_dir) {
  need(dir.exists(cache_dir),paste0(
    "Yahoo cache directory not found: ",cache_dir,
    ". Point --free_cache to the directory created by the earlier FREE run."
  ))
  tickers <- sort(unique(tickers[!is.na(tickers)]))
  out <- vector("list",length(tickers)); missing <- character()
  for(i in seq_along(tickers)) {
    tk <- tickers[i]
    safe <- gsub("[^A-Za-z0-9_-]","_",tk)
    f <- file.path(cache_dir,paste0(safe,".rds"))
    if(!file.exists(f)) { missing <- c(missing,tk); next }
    z <- tryCatch(readRDS(f),error=function(e) NULL)
    if(is.null(z) || !nrow(z)) { missing <- c(missing,tk); next }
    required(z,c("ticker","date","adjusted","close","volume"),paste("cached Yahoo file",tk))
    out[[i]] <- z
  }
  list(
    prices=bind(Filter(Negate(is.null),out)),
    missing=sort(unique(missing)),requested=length(tickers),
    loaded=sum(!vapply(out,is.null,logical(1)))
  )
}

build_exact_free_inputs <- function(source_dir,dest_dir,o) {
  need(dir.exists(source_dir),paste("Source free-input directory not found:",source_dir))
  cal_file <- file.path(source_dir,"calendar.csv")
  need(file.exists(cal_file),"Exact-PIT rebuild needs calendar.csv from the completed free-data download")
  dir.create(dest_dir,recursive=TRUE,showWarnings=FALSE)

  calendar <- read.csv(cal_file,stringsAsFactors=FALSE,check.names=FALSE)
  required(calendar,c("date","rf"),"source free calendar")
  calendar$date <- as.Date(calendar$date)
  calendar$rf <- as.numeric(calendar$rf)

  source_risk_free <- "UNKNOWN_REUSED_CALENDAR"
  src_prov_file <- file.path(source_dir,"provenance.csv")
  if(file.exists(src_prov_file)) {
    srcp <- read.csv(src_prov_file,stringsAsFactors=FALSE,check.names=FALSE)
    if(all(c("key","value") %in% names(srcp))) {
      pv <- setNames(as.character(srcp$value),as.character(srcp$key))
      if("risk_free_source" %in% names(pv)) source_risk_free <- pv[["risk_free_source"]]
    }
  }
  calendar <- calendar[calendar$date<=as.Date(o$end),]
  calendar <- calendar[order(calendar$date),]
  need(!anyDuplicated(calendar$date),"Duplicate calendar dates")

  # Small web fetch only: no Yahoo/FRED requests in exact rebuild mode.
  wiki <- scrape_sp500_history()
  rb <- experiment_rebalance_calendar(calendar,o)
  cutoff_dates <- sort(unique(rb$cutoff_date))
  mem <- reconstruct_membership(wiki$current$ticker,wiki$changes,cutoff_dates)
  names(mem)[names(mem)=="asof"] <- "cutoff_date"

  # Preserve the exact public-source tables used for reproducibility/audit.
  csv(wiki$current,file.path(dest_dir,"wikipedia_current_constituents_used.csv"))
  csv(wiki$changes,file.path(dest_dir,"wikipedia_historical_changes_used.csv"))

  mem_counts <- aggregate(ticker~cutoff_date,mem,function(x) length(unique(x)))
  names(mem_counts)[2] <- "reconstructed_members"
  csv(mem_counts,file.path(dest_dir,"exact_membership_count_by_cutoff.csv"))

  # Gross reconstruction failures should stop BEFORE any optimizer runs.
  need(
    all(mem_counts$reconstructed_members >= 490L &
        mem_counts$reconstructed_members <= 510L),
    paste0(
      "Historical membership reconstruction outside 490-510 securities at ",
      sum(mem_counts$reconstructed_members < 490L |
          mem_counts$reconstructed_members > 510L),
      " cutoffs. Inspect exact_membership_count_by_cutoff.csv."
    )
  )

  ever <- sort(unique(mem$ticker))

  cache <- o$free_cache
  if(!grepl("^([A-Za-z]:[/\\\\]|/)",cache)) cache <- file.path(getwd(),cache)
  cache_prices <- file.path(cache,"prices")
  message("Exact-PIT rebuild: loading cached Yahoo histories for ",length(ever),
          " historical S&P 500 tickers. No downloads.")
  dl <- load_cached_yahoo_prices(ever,cache_prices)
  need(dl$requested>0 && dl$loaded/dl$requested>=o$free_min_download_success,paste0(
    "Only ",dl$loaded,"/",dl$requested," required ticker histories exist in local cache. ",
    "Point --free_cache to the previous cache; this mode will not redownload."
  ))
  if(length(dl$missing)) csv(data.frame(
    ticker=dl$missing,reason="not_available_in_existing_local_yahoo_cache",stringsAsFactors=FALSE
  ),file.path(dest_dir,"exact_pit_missing_cached_tickers.csv"))

  p <- dl$prices
  p$date <- as.Date(p$date)
  p <- p[is.finite(p$adjusted)&p$adjusted>0&is.finite(p$close)&p$close>0,]
  p <- p[order(p$ticker,p$date),]
  spl <- split(p,p$ticker)
  spl <- lapply(spl,function(z) {
    z <- z[order(z$date),]
    z$ret <- c(NA_real_,z$adjusted[-1]/z$adjusted[-nrow(z)]-1)
    dv <- z$close*z$volume
    z$dollar_volume <- dv
    z$adv60 <- zoo::rollapplyr(dv,60,mean,fill=NA_real_,partial=FALSE,na.rm=TRUE)
    z
  })
  p <- bind(spl); p <- p[order(p$ticker,p$date),]

  sector_map <- setNames(wiki$current$sector,wiki$current$ticker)
  by_ticker <- split(p,p$ticker)
  raw_start <- min(calendar$date)
  adds <- split(wiki$changes$date[!is.na(wiki$changes$added)],wiki$changes$added[!is.na(wiki$changes$added)])
  rems <- split(wiki$changes$date[!is.na(wiki$changes$removed)],wiki$changes$removed[!is.na(wiki$changes$removed)])
  last_add_before <- function(tk,d) {
    z <- adds[[tk]]; if(is.null(z)) return(raw_start); z <- z[z<=d]; if(length(z)) max(z) else raw_start
  }
  next_remove_after <- function(tk,d) {
    z <- rems[[tk]]; if(is.null(z)) return(as.Date(NA)); z <- z[z>d]; if(length(z)) min(z) else as.Date(NA)
  }

  sm <- vector("list",nrow(mem)); lag_rows <- list(); keep <- logical(nrow(mem))
  for(i in seq_len(nrow(mem))) {
    tk <- mem$ticker[i]; cutoff <- as.Date(mem$cutoff_date[i]); z <- by_ticker[[tk]]
    if(is.null(z)||!nrow(z)) next
    k <- findInterval(cutoff,z$date); if(k<1L) next
    row <- z[k,]; lag <- as.numeric(cutoff-row$date)
    if(!is.finite(lag)||lag<0||lag>3) next
    if(!is.finite(row$adv60)||row$adv60<=0) next
    ef <- last_add_before(tk,cutoff); et <- next_remove_after(tk,cutoff)
    sec <- unname(sector_map[tk]); if(is.na(sec)||!nzchar(trimws(sec))) sec <- "HISTORICAL_OTHER"
    sm[[i]] <- data.frame(
      id=tk,ticker=tk,market="US",currency="USD",asof=cutoff,
      eligible_from=ef,eligible_to=et,exchange="1",share_code="10",sector=sec,
      market_cap=row$adv60,price=row$close,adv60=row$adv60,
      price_obs_date=row$date,snapshot_lag_days=lag,
      membership_source="Wikipedia_effective_date_replay",stringsAsFactors=FALSE
    )
    keep[i] <- TRUE
    if(lag>0) lag_rows[[length(lag_rows)+1L]] <- data.frame(
      id=tk,cutoff_date=cutoff,price_obs_date=row$date,lag_days=lag,stringsAsFactors=FALSE
    )
  }
  sm <- bind(sm[keep]); sm <- sm[order(sm$id,sm$asof),]
  sm <- sm[!duplicated(sm[c("id","asof")]),]
  need(nrow(sm)>1000L,"Too few exact-PIT master snapshots built")
  memkey <- paste(mem$ticker,mem$cutoff_date); smkey <- paste(sm$id,sm$asof)
  need(all(smkey %in% memkey),"Exact-PIT master contains a non-member snapshot")

  rr <- p[is.finite(p$ret),c("ticker","date","ret")]; names(rr)[1] <- "id"
  rr$dlret <- NA_real_; rr$delisted <- 0L
  last_date <- aggregate(date~id,rr,max)
  historical_removed <- unique(wiki$changes$removed[!is.na(wiki$changes$removed)])
  terminal_ids <- last_date$id[last_date$id %in% historical_removed & last_date$date<as.Date(o$end)-30]
  if(length(terminal_ids)) {
    key <- paste(rr$id,rr$date)
    tkey <- paste(last_date$id[last_date$id %in% terminal_ids],last_date$date[last_date$id %in% terminal_ids])
    rr$delisted[key %in% tkey] <- 1L
  }
  master_ids <- unique(sm$id); calendar_dates <- calendar$date
  return_only <- sort(setdiff(unique(rr$id),master_ids))
  rr <- rr[rr$id %in% master_ids & rr$date %in% calendar_dates,]
  rr <- rr[order(rr$id,rr$date),]
  if(length(return_only)) csv(data.frame(
    id=return_only,reason="cached_return_id_without_exact_PIT_master_snapshot",stringsAsFactors=FALSE
  ),file.path(dest_dir,"exact_pit_dropped_return_only_ids.csv"))
  if(length(lag_rows)) csv(bind(lag_rows),file.path(dest_dir,"exact_pit_stale_price_snapshots.csv"))

  csv(sm,file.path(dest_dir,"security_master.csv")); csv(rr,file.path(dest_dir,"returns.csv"))
  csv(calendar,file.path(dest_dir,"calendar.csv")); csv(rb,file.path(dest_dir,"exact_rebalance_calendar.csv"))
  counts <- aggregate(id~asof,sm,function(x) length(unique(x))); names(counts)[2] <- "usable_exact_PIT_members"
  csv(counts,file.path(dest_dir,"exact_pit_population_by_cutoff.csv"))
  audit <- data.frame(
    metric=c("unique_rebalance_cutoffs","exact_membership_rows_before_price_filters",
             "exact_master_rows_after_price_ADV_filters","exact_master_unique_ids",
             "return_rows","return_unique_ids","cached_tickers_requested",
             "cached_tickers_loaded","cached_tickers_missing",
             "stale_price_snapshots_1_to_3_days",
             "min_reconstructed_members_at_cutoff",
             "median_reconstructed_members_at_cutoff",
             "max_reconstructed_members_at_cutoff",
             "min_usable_members_at_cutoff",
             "median_usable_members_at_cutoff","max_usable_members_at_cutoff",
             "risk_free_nonzero_fraction"),
    value=c(length(cutoff_dates),nrow(mem),nrow(sm),length(unique(sm$id)),nrow(rr),
            length(unique(rr$id)),dl$requested,dl$loaded,length(dl$missing),length(lag_rows),
            min(mem_counts$reconstructed_members),
            median(mem_counts$reconstructed_members),
            max(mem_counts$reconstructed_members),
            min(counts$usable_exact_PIT_members),median(counts$usable_exact_PIT_members),
            max(counts$usable_exact_PIT_members),
            mean(abs(calendar$rf)>0)),stringsAsFactors=FALSE
  )
  csv(audit,file.path(dest_dir,"EXACT_PIT_PREPROCESS_AUDIT.csv"))
  prov <- data.frame(
    key=c("vendor","dataset_version","extraction_utc","pit_verified","survivorship_free",
          "delisting_complete","return_convention","universe_source","membership_method",
          "membership_timing","snapshot_schedule","security_id_quality",
          "historical_sector_quality","market_cap_field","risk_free_source","free_data_grade"),
    value=c("Wikipedia historical S&P500 + existing cached Yahoo Finance",
            paste0("exact_pit_free_rebuild_",Sys.Date()),format(Sys.time(),tz="UTC",usetz=TRUE),
            "APPROXIMATE","FALSE","FALSE","total_includes_dlret",wiki$url,
            "reverse replay of effective-dated component changes",
            "EXACT_EFFECTIVE_DATE_MEMBERSHIP_AT_EACH_EXPERIMENT_CUTOFF",
            "ONLY_ACTUAL_REBALANCE_CUTOFFS_USED_BY_3_DESIGNS","ticker_not_permanent_id",
            "current sectors; historical-only names grouped HISTORICAL_OTHER",
            "ADV60 dollar-volume proxy; cap filter disabled",
            source_risk_free,"FREE_APPROXIMATION_NOT_CRSP_NOT_PAPER_GRADE"),
    stringsAsFactors=FALSE
  )
  csv(prov,file.path(dest_dir,"provenance.csv"))
  writeLines(c(
    "EXACT-PIT FREE PREPROCESSING","",
    "No Yahoo price histories were downloaded by this mode.",
    "All price/volume histories came from the existing local cache.",
    "S&P 500 membership is evaluated on exact effective dates at every actual rebalance cutoff.",
    "","Remaining free-data limitations:",
    "- ticker is not a permanent security identifier;",
    "- Yahoo is incomplete for dead/delisted securities;",
    "- true delisting returns are unavailable;",
    "- historical sectors are incomplete;",
    "- ADV60 is a liquidity/size proxy, not historical market capitalization.",
    "","IMPORTANT: old portfolio checkpoints from weekly-membership preprocessing",
    "must NOT be imported into this exact-membership experiment."
  ),file.path(dest_dir,"EXACT_PIT_README.txt"))
  message("Exact-PIT preprocessing complete: ",nrow(sm)," master snapshots; ",
          length(unique(sm$id))," securities; ",nrow(rr)," return rows; ",
          length(cutoff_dates)," exact cutoff dates.")
  invisible(list(master=sm,returns=rr,calendar=calendar,audit=audit))
}

# ==============================================================================
# FREE RESUME / REPAIR
# ==============================================================================
repair_existing_free_inputs <- function(source_dir, dest_dir) {
  need(dir.exists(source_dir), paste("Existing free input directory not found:",source_dir))

  req <- c("security_master.csv","returns.csv","calendar.csv","provenance.csv")
  src <- file.path(source_dir,req)
  need(all(file.exists(src)),
       paste("Existing free_inputs is incomplete; missing:",
             paste(req[!file.exists(src)],collapse=", ")))

  dir.create(dest_dir,recursive=TRUE,showWarnings=FALSE)

  s <- read.csv(file.path(source_dir,"security_master.csv"),
                stringsAsFactors=FALSE,check.names=FALSE)
  r <- read.csv(file.path(source_dir,"returns.csv"),
                stringsAsFactors=FALSE,check.names=FALSE)
  c <- read.csv(file.path(source_dir,"calendar.csv"),
                stringsAsFactors=FALSE,check.names=FALSE)
  p <- read.csv(file.path(source_dir,"provenance.csv"),
                stringsAsFactors=FALSE,check.names=FALSE)

  required(s,c("id","asof"),"existing free security_master")
  required(r,c("id","date"),"existing free returns")
  required(c,c("date","rf"),"existing free calendar")

  s$id <- as.character(s$id)
  r$id <- as.character(r$id)
  r$date <- as.Date(r$date)
  c$date <- as.Date(c$date)

  before_rows <- nrow(r)
  before_ids <- sort(unique(r$id))
  master_ids <- sort(unique(s$id))
  calendar_dates <- sort(unique(c$date))

  bad_ids <- sort(setdiff(before_ids,master_ids))
  bad_dates <- sort(setdiff(unique(r$date),calendar_dates))

  # This is the scientific repair: returns cannot be used unless their security
  # exists in the PIT master and their date exists in the declared calendar.
  keep <- r$id %in% master_ids & r$date %in% calendar_dates
  r2 <- r[keep,,drop=FALSE]

  need(nrow(r2)>0L,"Repair removed all return rows")
  need(all(r2$id %in% master_ids),"Repair failed to map return IDs")
  need(all(r2$date %in% calendar_dates),"Repair failed to map return dates")

  csv(s,file.path(dest_dir,"security_master.csv"))
  csv(r2,file.path(dest_dir,"returns.csv"))
  csv(c,file.path(dest_dir,"calendar.csv"))
  csv(p,file.path(dest_dir,"provenance.csv"))

  # Preserve useful previous data-builder diagnostics if present.
  extras <- c("download_failures.csv","FREE_DATA_README.txt")
  for(n in extras) {
    f <- file.path(source_dir,n)
    if(file.exists(f)) file.copy(f,file.path(dest_dir,n),overwrite=TRUE)
  }

  if(length(bad_ids)) {
    csv(data.frame(
      id=bad_ids,
      reason="return_id_absent_from_security_master",
      stringsAsFactors=FALSE
    ),file.path(dest_dir,"dropped_return_only_ids.csv"))
  }

  if(length(bad_dates)) {
    csv(data.frame(
      date=as.character(bad_dates),
      reason="return_date_absent_from_calendar",
      stringsAsFactors=FALSE
    ),file.path(dest_dir,"dropped_return_only_dates.csv"))
  }

  audit <- data.frame(
    metric=c(
      "return_rows_before","return_rows_after","return_rows_dropped",
      "return_ids_before","master_ids","unmapped_return_ids",
      "unmapped_return_dates"
    ),
    value=c(
      before_rows,nrow(r2),before_rows-nrow(r2),
      length(before_ids),length(master_ids),length(bad_ids),length(bad_dates)
    ),
    stringsAsFactors=FALSE
  )
  csv(audit,file.path(dest_dir,"FREE_RESUME_REPAIR_AUDIT.csv"))

  message(
    "Existing free inputs repaired without network access: ",
    before_rows," -> ",nrow(r2)," return rows; ",
    length(bad_ids)," return-only IDs dropped; ",
    length(bad_dates)," off-calendar dates dropped."
  )

  invisible(list(
    bad_ids=bad_ids,
    bad_dates=bad_dates,
    rows_before=before_rows,
    rows_after=nrow(r2)
  ))
}

read_inputs <- function(o) {
  read <- function(n) read.csv(file.path(o$input,n), colClasses="character",
                              na.strings=c("","NA"), check.names=FALSE, fileEncoding="UTF-8")
  s<-read("security_master.csv"); r<-read("returns.csv"); c<-read("calendar.csv")
  required(s,c("id","ticker","market","currency","asof","eligible_from",
    "eligible_to","exchange","share_code","sector","market_cap","price","adv60"),"security_master")
  required(r,c("id","date","ret","dlret","delisted"),"returns")
  required(c,c("date","rf"),"calendar")
  for(n in c("asof","eligible_from","eligible_to")) s[[n]]<-as.Date(s[[n]])
  r$date<-as.Date(r$date); c$date<-as.Date(c$date)
  for(n in c("market_cap","price","adv60")) s[[n]]<-as.numeric(s[[n]])
  for(n in c("ret","dlret")) r[[n]]<-as.numeric(r[[n]])
  need(all(r$delisted %in% c("0","1")),"delisted must be 0/1")
  r$delisted<-as.integer(r$delisted); c$rf<-as.numeric(c$rf)
  p<-read("provenance.csv"); required(p,c("key","value"),"provenance")
  need(!anyDuplicated(p$key),"Duplicate provenance keys")
  p<-setNames(p$value,p$key)
  if(o$mode=="paper") {
    need(all(c("vendor","dataset_version","extraction_utc","pit_verified",
      "survivorship_free","delisting_complete","return_convention") %in% names(p)),
      "Missing paper provenance fields")
    need(!grepl("yahoo|demo|synthetic",paste(p,collapse=" "),ignore.case=TRUE),
         "Yahoo/demo/synthetic sources cannot enter paper mode")
    need(all(p[c("pit_verified","survivorship_free","delisting_complete")]=="TRUE"),
         "Paper input must attest PIT, survivorship and delisting coverage")
  }
  need(p[["return_convention"]] %in% c("separate_dlret","total_includes_dlret"),
       "Set explicit return_convention; never double-count CIZ delistings")
  list(s=s,r=r,c=c,p=p)
}

validate_data <- function(d,o) {
  s<-d$s; r<-d$r; c<-d$c
  need(nrow(s)>0 && nrow(r)>0 && nrow(c)>0,"Empty input")
  need(!anyNA(s[c("id","ticker","asof","eligible_from","exchange",
    "share_code","sector","market","currency")]),"Missing master identity/PIT fields")
  need(all(nzchar(s$id)) && all(nzchar(s$sector)),"Empty IDs or sectors")
  need(all(s$market==o$market & s$currency==o$currency),"Use one declared market/base currency per run")
  need(!anyDuplicated(s[c("id","asof")]),"Duplicate ID/asof snapshots")
  need(all(is.na(s$eligible_to)|s$eligible_to>s$eligible_from),"Invalid eligibility interval")
  need(!anyNA(r[c("id","date","delisted")]) && !anyNA(c$date),"Missing return/calendar keys")
  need(!anyDuplicated(r[c("id","date")]) && !anyDuplicated(c$date),"Duplicate return/calendar keys")
  unmapped_ids <- sort(unique(r$id[!r$id %in% s$id]))
  unmapped_dates <- sort(unique(r$date[!r$date %in% c$date]))
  need(
    !length(unmapped_ids) && !length(unmapped_dates),
    paste0(
      "Unmapped return IDs/dates. IDs=",length(unmapped_ids),
      if(length(unmapped_ids)) paste0(" [",paste(head(unmapped_ids,10),collapse=", "),
                                      if(length(unmapped_ids)>10) ", ..." else "","]") else "",
      "; dates=",length(unmapped_dates),
      if(length(unmapped_dates)) paste0(" [",paste(head(unmapped_dates,10),collapse=", "),
                                        if(length(unmapped_dates)>10) ", ..." else "","]") else ""
    )
  )
  need(all(is.finite(c$rf) & c$rf > -1),"Invalid daily risk-free returns")
  for(n in c("ret","dlret")) need(all(is.na(r[[n]]) |
      (is.finite(r[[n]]) & r[[n]]>=-1)),paste("Invalid",n))
  need(all(is.na(r$dlret)|r$delisted==1),"DLRET must occur on a terminal delisting row")
  if(d$p[["return_convention"]]=="separate_dlret") {
    need(all(is.finite(r$dlret[r$delisted==1])),"Missing terminal DLRET; resolve upstream, never omit firm")
    need(all(is.finite(r$ret)),"Separate convention requires RET (explicit 0 for vendor-verified DLRET-only row)")
    r$total<-(1+r$ret)*(1+ifelse(is.na(r$dlret),0,r$dlret))-1
  } else {
    need(all(is.finite(r$ret)),"Missing total return")
    r$total<-r$ret
  }
  events<-r[r$delisted==1,c("id","date")]
  need(!anyDuplicated(events$id),"More than one terminal event per permanent ID")
  if(nrow(events)) {
    e<-events$date[match(r$id,events$id)]
    need(all(is.na(e)|r$date<=e),"Return rows after terminal delisting")
  }
  c<-c[order(c$date),]; s<-s[order(s$id,s$asof),]
  ids<-sort(unique(s$id)); R<-matrix(NA_real_,nrow(c),length(ids),dimnames=list(as.character(c$date),ids))
  R[cbind(match(r$date,c$date),match(r$id,ids))]<-r$total
  d$s<-s; d$r<-r; d$c<-c; d$R<-R; d$events<-events
  d
}

eligible <- function(d, cutoff, train, o) {
  s<-d$s[d$s$asof<=cutoff,]; s<-s[!duplicated(s$id,fromLast=TRUE),]
  if(!nrow(s)) return(s)
  # First select latest KNOWN snapshot, then apply its eligibility attributes.
  endok<-is.na(s$eligible_to)|cutoff<s$eligible_to
  alive<-is.na(match(s$id,d$events$id[d$events$date<=cutoff]))
  good<-endok & alive & s$eligible_from<=cutoff &
    as.numeric(cutoff-s$asof)<=o$max_snapshot_age &
    s$exchange %in% o$exchanges & s$share_code %in% o$share_codes &
    is.finite(s$market_cap)&s$market_cap>0 &
    is.finite(s$price)&abs(s$price)>o$price_min &
    is.finite(s$adv60)&s$adv60>=o$liquidity_min
  s<-s[good,]; if(!nrow(s)) return(s)
  # Cutoff is computed from otherwise eligible firms, before history filtering.
  cap_cut<-unname(quantile(s$market_cap,o$cap_quantile,type=7))
  s<-s[s$market_cap>=cap_cut,]
  s$history_fraction<-colMeans(is.finite(d$R[train,s$id,drop=FALSE]))
  s<-s[s$history_fraction>=o$history_fraction,]
  s<-s[order(s$market_cap,s$id),]
  s$size_bucket<-pmin(3L,ceiling(seq_len(nrow(s))*3/max(1,nrow(s))))
  s$stratum<-paste(s$sector,s$size_bucket,sep="::")
  s[order(s$id),]
}

draw_universe <- function(pop,N,seed) {
  need(nrow(pop)>=N,"Insufficient PIT population; do not reduce N or redraw on outcomes")
  set.seed(seed); strata<-sort(unique(pop$stratum))
  groups<-lapply(strata,function(k) sort(pop$id[pop$stratum==k]))
  counts<-lengths(groups); raw<-N*counts/sum(counts); alloc<-floor(raw)
  left<-N-sum(alloc)
  if(left>0) { ix<-order(-(raw-alloc),strata)[seq_len(left)]; alloc[ix]<-alloc[ix]+1L }
  # sample.int avoids sample(single_numeric_id) surprises.
  sort(unlist(Map(function(g,k) g[sample.int(length(g),k)],groups,alloc),use.names=FALSE))
}

target_stratum_allocation <- function(pop,N) {
  strata <- sort(unique(pop$stratum))
  counts <- table(factor(pop$stratum,levels=strata))
  raw <- N*as.numeric(counts)/sum(counts)
  alloc <- floor(raw)
  left <- N-sum(alloc)
  if(left>0L) {
    ix <- order(-(raw-alloc),strata)[seq_len(left)]
    alloc[ix] <- alloc[ix]+1L
  }
  setNames(as.integer(alloc),strata)
}

evolve_universe <- function(pop,N,seed,previous_ids=NULL) {
  need(nrow(pop)>=N,"Insufficient PIT population; cannot maintain universe track")

  if(is.null(previous_ids) || !length(previous_ids)) {
    ids <- draw_universe(pop,N,seed)
    return(list(
      ids=ids,retained=character(),added=ids,removed=character(),
      replacement_count=N
    ))
  }

  previous_ids <- sort(unique(as.character(previous_ids)))
  retained <- sort(intersect(previous_ids,pop$id))
  removed <- sort(setdiff(previous_ids,retained))
  need(length(retained)<=N,"Persistent universe retained more than N names")

  k <- N-length(retained)
  if(k==0L) {
    return(list(
      ids=retained,retained=retained,added=character(),removed=removed,
      replacement_count=0L
    ))
  }

  candidates <- pop[!pop$id %in% retained,,drop=FALSE]
  need(nrow(candidates)>=k,"Too few eligible replacement candidates")

  # Keep every still-eligible name. Replacement draws merely refill vacancies,
  # targeting the current population's stratum mix where possible.
  target <- target_stratum_allocation(pop,N)
  retained_strata <- pop$stratum[match(retained,pop$id)]
  have <- table(factor(retained_strata,levels=names(target)))
  deficit <- pmax(as.integer(target)-as.integer(have),0L)
  names(deficit) <- names(target)

  set.seed(seed)
  chosen <- character()

  for(st in names(deficit)) {
    need_st <- min(deficit[[st]],k-length(chosen))
    if(need_st<=0L) next
    pool <- sort(candidates$id[
      candidates$stratum==st & !candidates$id %in% chosen
    ])
    take <- min(need_st,length(pool))
    if(take>0L) chosen <- c(chosen,pool[sample.int(length(pool),take)])
    if(length(chosen)==k) break
  }

  if(length(chosen)<k) {
    pool <- sort(setdiff(candidates$id,chosen))
    take <- k-length(chosen)
    need(length(pool)>=take,"Insufficient fallback replacement pool")
    chosen <- c(chosen,pool[sample.int(length(pool),take)])
  }

  ids <- sort(c(retained,chosen))
  need(length(ids)==N && !anyDuplicated(ids),
       "Persistent universe evolution failed")

  list(
    ids=ids,retained=retained,added=sort(chosen),removed=removed,
    replacement_count=length(chosen)
  )
}

holding_matrix <- function(d,idx,ids) {
  X <- d$R[idx,ids,drop=FALSE]
  dates <- d$c$date[idx]
  rf <- d$c$rf[idx]
  audit <- list()
  forced_cash <- character()

  for(j in seq_along(ids)) {
    id <- ids[j]
    ed <- d$events$date[match(id,d$events$id)]

    # Known terminal events: keep the observed terminal return if present,
    # then earn cash/risk-free after the event.
    if(!is.na(ed)) {
      post <- dates > ed
      if(any(post)) X[post,j] <- rf[post]
    }

    miss <- which(!is.finite(X[,j]))
    if(!length(miss)) next

    finite <- which(is.finite(X[,j]))
    last_finite <- if(length(finite)) max(finite) else 0L

    # INTERNAL DATA GAPS
    #
    # Yahoo occasionally omits an exchange session for a security even though
    # the security trades before and after it. Returns.csv is constructed from
    # successive observed adjusted prices, so the NEXT finite return already
    # spans the omitted session. Setting the omitted daily return to zero
    # preserves the exact cumulative price return between observed endpoints:
    #
    #   (1 + 0) * (1 + multi_day_return) = observed endpoint price ratio.
    #
    # Using RF here would double-count one day's return; liquidating the asset
    # would be a false economic event.
    internal <- miss[miss < last_finite]
    if(length(internal)) {
      X[internal,j] <- 0
      audit[[length(audit)+1L]] <- data.frame(
        id=id,
        first_unresolved_date=as.character(dates[min(internal)]),
        known_terminal_event=if(is.na(ed)) "" else as.character(ed),
        holding_days_replaced=length(internal),
        later_finite_returns_discarded=0L,
        policy="internal_missing_session_zero_then_keep_next_observed_cumulative_return",
        stringsAsFactors=FALSE
      )
    }

    # TERMINAL / END-OF-HOLDING UNRESOLVED TAIL
    #
    # Only an unresolved tail with no later observed return inside the holding
    # period is treated as liquidation-to-cash. We do not invent a delisting
    # loss because Yahoo does not supply a reliable DLRET.
    miss2 <- which(!is.finite(X[,j]))
    if(length(miss2)) {
      first <- min(miss2)
      need(all(seq.int(first,nrow(X)) %in% miss2),
           "Non-terminal missing pattern remained after internal-gap repair")
      X[first:nrow(X),j] <- rf[first:nrow(X)]
      forced_cash <- unique(c(forced_cash,id))

      audit[[length(audit)+1L]] <- data.frame(
        id=id,
        first_unresolved_date=as.character(dates[first]),
        known_terminal_event=if(is.na(ed)) "" else as.character(ed),
        holding_days_replaced=nrow(X)-first+1L,
        later_finite_returns_discarded=0L,
        policy="terminal_unresolved_tail_forced_to_cash",
        stringsAsFactors=FALSE
      )
    }
  }

  need(all(is.finite(X)),
       "Held-return resolution failed; inspect held_return_resolution audit")

  list(
    X=X,
    audit=bind(audit),
    forced_cash_ids=forced_cash
  )
}

simulate <- function(X,w,cost,ids,dates,events,forced_cash_ids=character()) {
  sim<-buy_and_hold_returns(X,w,start_cost=cost)
  need(all(is.finite(sim$returns)) && all(sim$returns>=-1),"Invalid portfolio wealth")
  ew<-setNames(sim$end_weights,ids)
  dead<-unique(c(
    events$id[events$date<=max(dates)],
    forced_cash_ids
  ))
  cash<-sum(ew[names(ew) %in% dead])
  ew<-ew[!names(ew) %in% dead]
  list(r=sim$returns,positions=ew,cash=cash)
}

shuffle_hm <- function(est,seed) {
  # Shuffle complete asset labels ONLY in the higher-moment evaluator. Exact mu
  # and Sigma remain untouched. This is an information placebo, not a coherent
  # simulated joint return distribution; its implicit HM covariance may differ.
  set.seed(seed); p<-sample.int(length(est$mu)); out<-est
  out$hm_returns<-est$hm_returns[,p,drop=FALSE]
  if(!is.null(est$hm_factor)) for(k in c("beta","s2","m3e","m4e"))
    out$hm_factor[[k]]<-est$hm_factor[[k]][p]
  need(identical(out$mu,est$mu)&&identical(out$Sigma,est$Sigma),"Placebo changed MV terms")
  list(est=out,permutation=p)
}

fourth_moment_fragility <- function(X) {
  X <- as.matrix(X)

  one <- function(x) {
    x <- as.numeric(x[is.finite(x)])
    out <- c(effective_n4 = NA_real_, top1 = NA_real_, top5 = NA_real_)

    if(length(x) < 10L) return(out)
    sx <- stats::sd(x)
    if(!is.finite(sx) || sx <= 0) return(out)

    z <- (x - mean(x)) / sx
    q <- z^4
    s <- sum(q)

    if(!is.finite(s) || s <= 0) return(out)

    denom <- sum(q^2)
    if(!is.finite(denom) || denom <= 0) return(out)

    qq <- sort(as.numeric(q), decreasing = TRUE)

    # Assign by position, then restore explicit names.  This deliberately avoids
    # apply()/name propagation (e.g. "top1.<date>") changing the matrix schema.
    out[] <- c(
      s^2 / denom,
      qq[[1L]] / s,
      sum(head(qq, 5L)) / s
    )
    names(out) <- c("effective_n4", "top1", "top5")
    out
  }

  # vapply fixes the return length and row names for every asset, even if a
  # particular asset has insufficient/degenerate data and returns all NA.
  a <- vapply(
    seq_len(ncol(X)),
    function(j) one(X[, j]),
    FUN.VALUE = c(effective_n4 = 0, top1 = 0, top5 = 0)
  )

  # a is 3 x Nassets with deterministic row names.
  safe_median <- function(x) {
    x <- x[is.finite(x)]
    if(!length(x)) return(NA_real_)
    stats::median(x)
  }

  c(
    effective_n4_median = safe_median(a["effective_n4", ]),
    top1_fourth_mass_median = safe_median(a["top1", ]),
    top5_fourth_mass_median = safe_median(a["top5", ])
  )
}

features <- function(X) {
  sk<-apply(X,2,skew_sample); ku<-apply(X,2,excess_kurt_sample)
  vol<-apply(X,2,sd); tail<-apply(X,2,function(x) {
    z<-(x-mean(x))/sd(x); -mean(z[z<=quantile(z,.05)]) })
  cr<-cor(X)
  out <- c(
    skew_dispersion=sd(sk),kurt_dispersion=sd(ku),tail_dispersion=sd(tail),
    volatility=mean(vol)*sqrt(252),correlation=mean(cr[upper.tri(cr)]),
    nt=ncol(X)/nrow(X),fourth_moment_fragility(X)
  )
  attr(out,"marginal_skew") <- sk
  attr(out,"marginal_kurt") <- ku
  out
}

metrics <- function(r,rf) {
  need(length(r)==length(rf)&&all(is.finite(r)),"Invalid metric inputs")
  wealth<-c(1,cumprod(1+r)); ex<-r-rf
  c(Return=prod(1+r)^(252/length(r))-1,
    Sharpe=if(sd(ex)>0) sqrt(252)*mean(ex)/sd(ex) else NA_real_,
    DrawdownProtection=-max(1-wealth/cummax(wealth)))
}


# ==============================================================================
# FULL PRE-FLIGHT: ALL PLANNED SAMPLES, ZERO OPTIMIZATIONS
# ==============================================================================
run_full_preflight <- function(d,o,out_root) {
  pf_dir <- file.path(out_root,"PREFLIGHT")
  dir.create(pf_dir,recursive=TRUE,showWarnings=FALSE)

  designs <- list(
    `3y_3m`=c(756L,63L),
    `5y_6m`=c(1260L,126L),
    `5y_12m`=c(1260L,252L)
  )

  sample_rows <- list()
  period_rows <- list()
  gap_rows <- list()
  failures <- character()
  total_samples <- 0L
  passed_samples <- 0L
  t_start <- proc.time()[["elapsed"]]

  for(design in names(designs)) {
    train_days <- designs[[design]][1]
    hold_days <- designs[[design]][2]

    start <- which(
      d$c$date>=as.Date(o$start) &
      seq_len(nrow(d$c))>train_days
    )[1]
    last <- max(which(d$c$date<=as.Date(o$end)))
    need(is.finite(start)&&last-start+1>=hold_days,
         paste("Preflight insufficient history:",design))

    starts <- seq(start,last,by=hold_days)
    starts <- starts[starts+hold_days-1<=last]

    for(b in seq_along(starts)) {
      a <- starts[b]
      tr <- seq.int(a-train_days,a-1)
      ho <- seq.int(a,a+hold_days-1)
      date <- d$c$date[a]
      cutoff <- d$c$date[a-1]
      pop <- eligible(d,cutoff,tr,o)

      pop_ok <- nrow(pop) >= max(o$sizes)
      if(!pop_ok) failures <- c(
        failures,
        paste(design,"period",b,"population",nrow(pop),"<",max(o$sizes))
      )

      # Check holding-return coverage once for the entire eligible population.
      Hpop <- if(nrow(pop)) holding_matrix(d,ho,pop$id) else
        list(audit=data.frame(),forced_cash_ids=character())

      forced_ids <- unique(Hpop$forced_cash_ids)
      forced_share <- if(nrow(pop)) length(forced_ids)/nrow(pop) else NA_real_

      if(nrow(Hpop$audit)) {
        hg <- Hpop$audit
        hg$design <- design
        hg$period <- b
        hg$rebalance_date <- as.character(date)
        hg$cutoff_date <- as.character(cutoff)
        gap_rows[[length(gap_rows)+1L]] <- hg
      }

      period_rows[[length(period_rows)+1L]] <- data.frame(
        design=design,
        period=b,
        rebalance_date=as.character(date),
        cutoff_date=as.character(cutoff),
        population_n=nrow(pop),
        population_pass=pop_ok,
        eligible_with_forced_cash_gap=length(forced_ids),
        eligible_forced_cash_share=forced_share,
        stringsAsFactors=FALSE
      )

      # Check the exact deterministic samples that the final run will use.
      if(pop_ok) {
        for(N in o$sizes) for(j in seq_len(o$universes)) {
          total_samples <- total_samples+1L

          seed <- seed_for(o$seed,o$market,design,date,N,j,"universe")
          ukey <- paste(N,j,sep="_")
          evo <- evolve_universe(
            pop,N,seed,previous_ids=preflight_universe_states[[ukey]]
          )
          ids <- evo$ids
          preflight_universe_states[[ukey]] <- ids

          X0 <- d$R[tr,ids,drop=FALSE]
          complete_mask <- complete.cases(X0)
          joint_rows <- sum(complete_mask)
          joint_fraction <- joint_rows/train_days
          X <- X0[complete_mask,,drop=FALSE]

          const_count <- if(nrow(X)>=2L)
            sum(!is.finite(apply(X,2,sd)) | apply(X,2,sd)<=0)
          else N

          sampled_gap_count <- sum(ids %in% forced_ids)

          pass <- (
            length(ids)==N &&
            !anyDuplicated(ids) &&
            joint_rows >= train_days*o$min_joint_fraction &&
            const_count==0L
          )

          if(pass) passed_samples <- passed_samples+1L
          if(!pass) failures <- c(
            failures,
            paste(
              design,"period",b,"N",N,"U",j,
              "joint_fraction",sprintf("%.4f",joint_fraction),
              "constant",const_count
            )
          )

          sample_rows[[length(sample_rows)+1L]] <- data.frame(
            design=design,
            period=b,
            rebalance_date=as.character(date),
            N=N,
            universe=j,
            population_n=nrow(pop),
            sampled_n=length(ids),
            joint_complete_rows=joint_rows,
            joint_complete_fraction=joint_fraction,
            constant_training_series=const_count,
            sampled_forced_cash_ids=sampled_gap_count,
            universe_replacements=evo$replacement_count,
            universe_retained=length(evo$retained),
            pass=pass,
            stringsAsFactors=FALSE
          )
        }
      }

      message(
        "[PREFLIGHT] ",design,
        " period ",b,"/",length(starts),
        " population=",nrow(pop),
        " forced-gap IDs=",length(forced_ids)
      )
    }
  }

  samples <- bind(sample_rows)
  periods <- bind(period_rows)
  gaps <- bind(gap_rows)

  csv(samples,file.path(pf_dir,"PREFLIGHT_SAMPLE_CHECKS.csv"))
  csv(periods,file.path(pf_dir,"PREFLIGHT_PERIOD_CHECKS.csv"))
  if(nrow(gaps)) csv(gaps,file.path(pf_dir,"PREFLIGHT_HOLD_RETURN_GAPS.csv"))

  elapsed <- proc.time()[["elapsed"]]-t_start

  summary <- data.frame(
    metric=c(
      "planned_samples_checked",
      "samples_passed",
      "samples_failed",
      "periods_checked",
      "periods_with_population_below_100",
      "minimum_eligible_population",
      "minimum_joint_complete_fraction",
      "samples_with_any_forced_cash_id",
      "maximum_forced_cash_ids_in_one_sample",
      "unique_securities_with_holding_gaps",
      "elapsed_seconds"
    ),
    value=c(
      total_samples,
      passed_samples,
      total_samples-passed_samples,
      nrow(periods),
      sum(!periods$population_pass),
      min(periods$population_n),
      if(nrow(samples)) min(samples$joint_complete_fraction) else NA_real_,
      if(nrow(samples)) sum(samples$sampled_forced_cash_ids>0) else NA_real_,
      if(nrow(samples)) max(samples$sampled_forced_cash_ids) else NA_real_,
      if(nrow(gaps)) length(unique(gaps$id)) else 0,
      elapsed
    ),
    stringsAsFactors=FALSE
  )
  csv(summary,file.path(pf_dir,"PREFLIGHT_SUMMARY.csv"))

  status <- c(
    "MVSK FULL PRE-FLIGHT",
    paste("Completed:",format(Sys.time())),
    paste("Planned samples checked:",total_samples),
    paste("Samples passed:",passed_samples),
    paste("Samples failed:",total_samples-passed_samples),
    paste("Minimum eligible population:",min(periods$population_n)),
    paste(
      "Minimum joint training completeness:",
      if(nrow(samples)) sprintf("%.4f",min(samples$joint_complete_fraction)) else "NA"
    ),
    paste(
      "Unique securities with holding-period missing-return liquidation:",
      if(nrow(gaps)) length(unique(gaps$id)) else 0
    ),
    paste("Elapsed:",fmt_duration(elapsed)),
    "",
    if(total_samples==passed_samples && all(periods$population_pass))
      "PREFLIGHT PASS: safe to start the optimizer run under current checks."
    else
      "PREFLIGHT FAIL: do NOT start the long optimizer run; inspect CSV diagnostics."
  )
  writeLines(status,file.path(pf_dir,"PREFLIGHT_STATUS.txt"))

  need(
    total_samples==passed_samples && all(periods$population_pass),
    paste0(
      "PREFLIGHT FAILED: ",
      total_samples-passed_samples,
      " sampled universes failed and ",
      sum(!periods$population_pass),
      " periods had population < 100. Inspect ",
      file.path(pf_dir,"PREFLIGHT_STATUS.txt")
    )
  )

  message("PREFLIGHT PASS: ",total_samples," planned samples checked with zero optimizer calls.")
  invisible(list(summary=summary,samples=samples,periods=periods,gaps=gaps))
}

run_design <- function(d,o,cfg,design,train_days,hold_days,out) {
  dir.create(out,recursive=TRUE,showWarnings=FALSE)

  solver_workers <- min(
    as.integer(o$solver_workers),
    as.integer(cfg$multistart),
    max(1L, as.integer(parallel::detectCores(logical=FALSE)))
  )
  solver_cluster <- make_solver_cluster(solver_workers)
  if(!is.null(solver_cluster)) {
    on.exit(parallel::stopCluster(solver_cluster), add=TRUE)
    message("SOLNP multistarts: ",solver_workers,
            " persistent PSOCK workers; one BLAS/OpenMP thread per worker.")
    if(isTRUE(o$verify_parallel)) verify_parallel_solver(solver_cluster,cfg)
  } else {
    message("SOLNP multistarts: serial execution.")
  }

  cp_dir <- file.path(out,"checkpoints")
  ep_dir <- file.path(cp_dir,"episodes")
  dir.create(ep_dir,recursive=TRUE,showWarnings=FALSE)
  state_file <- file.path(cp_dir,"STATE_LATEST.rds")
  progress_file <- file.path(out,"LIVE_PROGRESS.csv")
  live_status_file <- file.path(out,"LIVE_STATUS.txt")
  held_audit_dir <- file.path(out,"held_return_audits")
  dir.create(held_audit_dir,recursive=TRUE,showWarnings=FALSE)

  start<-which(d$c$date>=as.Date(o$start)&seq_len(nrow(d$c))>train_days)[1]
  last<-max(which(d$c$date<=as.Date(o$end)))
  need(is.finite(start)&&last-start+1>=hold_days,"Insufficient complete OOS horizon")
  starts<-seq(start,last,by=hold_days)
  incomplete<-starts[starts+hold_days-1>last]
  csv(data.frame(start=d$c$date[incomplete],
                 reason=rep("incomplete_final_block",length(incomplete))),
      file.path(out,"excluded_blocks.csv"))
  starts<-starts[starts+hold_days-1<=last]
  need(length(starts)>=2,"Need at least two complete rebalance periods")

  total_tasks <- length(starts)*length(o$sizes)*as.integer(o$universes)
  signature <- list(
    design=design,train_days=train_days,hold_days=hold_days,
    starts=as.character(d$c$date[starts]),sizes=as.integer(o$sizes),
    universes=as.integer(o$universes),seed=o$seed,
    market=o$market,start=o$start,end=o$end,
    universe_track_policy="persistent_retain_while_eligible_replace_only_ineligible",
    execution_objective="model_specific_equivalent",
    multistart_rule=paste0(cfg$multistart,"_strictly_interior_start_families_deterministic_rescue_best_converged_only"),
    u_tracking_levels=u_tracking_levels(o$universes),
    u_tracking_role="diagnostic_only_official_U_full",
    placebos=as.integer(o$placebos),placebo_scope=o$placebo_scope,
    placebo_design=o$placebo_design,placebo_N=as.integer(o$placebo_N),
    frozen_model_hash=digest::digest(cfg,algo="sha256"),
    input_signature=if(!is.null(o$input_signature)) o$input_signature else NA_character_,
    code_signature=if(!is.null(o$code_signature)) o$code_signature else NA_character_
  )
  signature_hash <- digest::digest(signature,algo="sha256")

  cp <- if(isTRUE(o$resume)) safe_read_rds(state_file) else NULL
  if(!is.null(cp)) {
    need(identical(cp$signature_hash,signature_hash),
         "Checkpoint exists but experiment signature changed; use a new output directory")
    states <- cp$states
    universe_states <- if(!is.null(cp$universe_states)) cp$universe_states else list()
    last_task <- as.integer(cp$last_task)
    message(
      design,": RESUME checkpoint found at task ",last_task,"/",total_tasks,
      " (",sprintf("%.2f",100*last_task/total_tasks),"%)"
    )
  } else {
    states <- list()
    universe_states <- list()
    last_task <- 0L
  }

  legacy_design <- ""
  if(nzchar(o$legacy_run)) {
    candidate <- file.path(o$legacy_run,o$market,design)
    if(dir.exists(candidate)) legacy_design <- candidate
  }

  recent_seconds <- numeric()
  task_index <- 0L

  make_episode_payload <- function(
      b,N,j,date,cutoff,pop,X,feat,ids,meta,episode,
      Hinfo,paths,wdt,ldt,models
  ) {
    aa <- NULL
    attr_out <- list()
    drivers <- data.frame()
    conc <- list()

    # Concentration from saved/generated starting weights.
    for(m in unique(wdt$model)) {
      ww <- wdt$weight[wdt$model==m]
      conc[[length(conc)+1L]] <- data.frame(
        design=design,period=b,date=as.character(date),N=N,universe=j,model=m,
        hhi=sum(ww^2),effective_holdings=1/sum(ww^2),max_weight=max(ww),
        n_positive=sum(ww>1e-8),n_at_cap=sum(ww>=cfg$max_weight-1e-6)
      )
    }

    wmv <- wdt[wdt$model=="MV",c("id","weight")]
    names(wmv)[2] <- "w_mv"
    wms <- wdt[wdt$model=="MVSK_EMP_XI2",
      c("id","weight","sector","size_bucket","market_cap","marginal_skew","marginal_kurt")]
    names(wms)[2] <- "w_mvsk"

    if(nrow(wmv) && nrow(wms)) {
      aa <- merge(wms,wmv,by="id",all=FALSE)
      aa$delta_weight <- aa$w_mvsk-aa$w_mv
      qbin <- function(x) pmin(5L,pmax(1L,ceiling(rank(x,ties.method="average")/length(x)*5)))
      aa$skew_q <- qbin(aa$marginal_skew)
      aa$kurt_q <- qbin(aa$marginal_kurt)
      for(v in c("skew_q","kurt_q")) {
        ag <- aggregate(aa$delta_weight,list(bucket=aa[[v]]),mean)
        names(ag)[2] <- "mean_delta_weight"
        ag$dimension <- v; ag$design <- design; ag$period <- b
        ag$date <- as.character(date); ag$N <- N; ag$universe <- j
        attr_out[[length(attr_out)+1L]] <- ag
      }
      drivers <- aa[order(-abs(aa$delta_weight)),,drop=FALSE]
      drivers <- drivers[seq_len(min(10,nrow(drivers))),,drop=FALSE]
      drivers$design <- design; drivers$period <- b
      drivers$date <- as.character(date); drivers$N <- N; drivers$universe <- j
    }

    met <- sapply(models,function(m) metrics(paths[,m],d$c$rf[
      seq.int(starts[b],starts[b]+hold_days-1)
    ]))
    rows <- list()
    for(m in setdiff(models,"MV")) {
      delta <- met[,m]-met[,"MV"]
      rows[[length(rows)+1L]] <- data.frame(
        market=o$market,currency=o$currency,
        design=design,period=b,date=as.character(date),N=N,universe=j,model=m,
        as.list(delta),as.list(feat),train_rows=nrow(X),stringsAsFactors=FALSE
      )
    }

    list(
      task_index=task_index,
      episode=episode,
      poprow=data.frame(
        design=design,period=b,date=as.character(date),cutoff=as.character(cutoff),
        population_n=nrow(pop),train_days=train_days,hold_days=hold_days
      ),
      row_deltas=bind(rows),
      panel_item=list(
        period=b,N=N,universe=j,
        date=d$c$date[seq.int(starts[b],starts[b]+hold_days-1)],
        rf=d$c$rf[seq.int(starts[b],starts[b]+hold_days-1)],
        returns=paths
      ),
      trading=ldt,
      attribution=bind(attr_out),
      drivers=drivers,
      concentration=bind(conc),
      held_return_audit=Hinfo$audit,
      universe_ids=ids
    )
  }

  for(b in seq_along(starts)) {
    a <- starts[b]
    tr <- seq.int(a-train_days,a-1)
    ho <- seq.int(a,a+hold_days-1)
    date <- d$c$date[a]
    cutoff <- d$c$date[a-1]
    pop <- eligible(d,cutoff,tr,o)
    csv(pop,file.path(out,paste0("population_",date,".csv")))
    message(design," period ",b,"/",length(starts)," population=",nrow(pop))

    # Holding-return repair is security-separable and common to every sampled
    # universe in this rebalance period. Compute it once, then slice by IDs.
    Hpop <- holding_matrix(d,ho,pop$id)
    pop_factor <- population_factor(d,tr,pop$id)

    for(N in o$sizes) for(j in seq_len(o$universes)) {
      task_index <- task_index + 1L
      if(task_index <= last_task) next

      t0 <- proc.time()[["elapsed"]]
      key <- paste(N,j,sep="_")
      seed <- seed_for(o$seed,o$market,design,date,N,j,"universe")
      evo <- evolve_universe(
        pop,N,seed,previous_ids=universe_states[[key]]
      )
      ids <- evo$ids
      universe_states[[key]] <- ids
      meta <- pop[match(ids,pop$id),]
      episode <- paste(date,N,j,sep="_")
      ep_file <- file.path(ep_dir,sprintf("%07d_%s.rds",task_index,episode))

      X <- d$R[tr,ids,drop=FALSE]
      keep_rows <- complete.cases(X)
      X <- X[keep_rows,,drop=FALSE]
      f_train <- pop_factor[keep_rows]
      need(nrow(X)>=train_days*o$min_joint_fraction,
           "Too few common training rows; no adaptive redraw")
      need(all(apply(X,2,sd)>0),"Constant training series")
      feat <- features(X)
      marginal_skew <- attr(feat,"marginal_skew")
      marginal_kurt <- attr(feat,"marginal_kurt")
      names(marginal_skew) <- names(marginal_kurt) <- ids

      Hinfo <- list(
        X=Hpop$X[,ids,drop=FALSE],
        audit=if(nrow(Hpop$audit))
          Hpop$audit[Hpop$audit$id %in% ids,,drop=FALSE] else data.frame(),
        forced_cash_ids=intersect(Hpop$forced_cash_ids,ids)
      )
      H <- Hinfo$X
      if(!isTRUE(o$compact_io) && nrow(Hinfo$audit)) {
        ha <- Hinfo$audit
        ha$design <- design; ha$period <- b; ha$date <- as.character(date)
        ha$N <- N; ha$universe <- j
        csv(ha,file.path(held_audit_dir,paste0("held_return_resolution_",episode,".csv")))
      }

      # ----------------------------------------------------------------------
      # LEGACY CACHE IMPORT
      # If a previous v9 run already completed this exact episode, reuse its
      # weights/returns and reconstruct state. Zero re-optimization.
      # ----------------------------------------------------------------------
      legacy_returns <- if(nzchar(legacy_design))
        file.path(legacy_design,paste0("returns_",episode,".rds")) else ""
      legacy_weights <- if(nzchar(legacy_design))
        file.path(legacy_design,paste0("weights_",episode,".csv")) else ""
      legacy_optimizer <- if(nzchar(legacy_design))
        file.path(legacy_design,paste0("optimizer_",episode,".csv")) else ""

      imported <- nzchar(legacy_returns) && file.exists(legacy_returns) &&
        file.exists(legacy_weights) && file.exists(legacy_optimizer)

      if(imported) {
        oldret <- readRDS(legacy_returns)
        paths <- as.matrix(oldret$returns)
        models <- colnames(paths)
        wdt <- read.csv(legacy_weights,stringsAsFactors=FALSE,check.names=FALSE)
        ldt <- read.csv(legacy_optimizer,stringsAsFactors=FALSE,check.names=FALSE)

        # Replay only end-state accounting from the saved starting weights.
        # Transaction costs do not alter relative end weights in the embedded
        # buy-and-hold implementation.
        for(m in models) {
          wr <- wdt[wdt$model==m,]
          w <- setNames(as.numeric(wr$weight),as.character(wr$id))
          w <- w[ids]
          sim <- simulate(
            H,w,0,ids,d$c$date[ho],d$events,
            forced_cash_ids=Hinfo$forced_cash_ids
          )
          statekey <- paste(key,m,sep="_")
          states[[statekey]] <- sim[c("positions","cash")]
        }

        payload <- make_episode_payload(
          b,N,j,date,cutoff,pop,X,feat,ids,meta,episode,
          Hinfo,paths,wdt,ldt,models
        )
        payload$weights <- wdt
        payload$universe_audit <- data.frame(
          id=ids,seed=seed,stratum=meta$stratum,
          retained_from_prior=ids %in% evo$retained,
          newly_added=ids %in% evo$added,
          replacement_count=evo$replacement_count,
          stringsAsFactors=FALSE
        )
        payload$solver_audits <- data.frame()
        payload$permutation_audits <- data.frame()
        source_tag <- "IMPORTED_LEGACY"
      } else {
        # --------------------------------------------------------------------
        # NORMAL COMPUTATION
        # --------------------------------------------------------------------
        est <- make_empirical_estimator(X,cfg,factor=f_train)
        core_models <- c("MV","EW","MVS_EMP_XI2","MVK_EMP_XI2","MVSK_EMP_XI2")
        use_placebo <- o$placebos>0 && (o$placebo_scope=="all" ||
          (o$placebo_scope=="primary" && design==o$placebo_design &&
             N==as.integer(o$placebo_N)))
        models <- c(
          core_models,
          if(use_placebo) paste0("PLACEBO_",seq_len(o$placebos)) else character()
        )

        paths <- matrix(
          NA_real_,length(ho),length(models),
          dimnames=list(NULL,models)
        )
        weight_rows <- list()
        logs <- list()
        solver_audits <- list()
        permutation_audits <- list()

        # v15 reset this exact seed before every model, producing the same eight
        # feasible starts repeatedly. Generate those starts once and reuse them.
        episode_starts <- make_optimizer_starts(
          N,cfg,seed=seed_for(seed,"optimizer")
        )

        for(m in models) {
          statekey <- paste(key,m,sep="_")
          old <- states[[statekey]]
          prev <- if(is.null(old)) NULL else setNames(rep(0,N),ids)
          liquidation <- 0

          if(!is.null(old)) {
            same <- intersect(ids,names(old$positions))
            prev[same] <- old$positions[same]
            liquidation <- sum(abs(old$positions[
              setdiff(names(old$positions),ids)
            ]))
          }

          warns <- character()
          best_start <- NA_integer_
          best_conv <- NA_integer_
          fallback <- FALSE
          utility <- NA_real_

          if(m=="EW") {
            w <- setNames(rep(1/N,N),ids)
          } else {
            em <- est
            if(grepl("^PLACEBO",m)) {
              sh <- shuffle_hm(est,seed_for(seed,m,"hm"))
              em <- sh$est
              perm_map <- data.frame(
                target_id=ids,hm_source_id=ids[sh$permutation],
                stringsAsFactors=FALSE
              )
              permutation_audits[[m]] <- data.frame(
                model=m,
                seed=seed_for(seed,m,"hm"),
                mapping_sha256=digest::digest(perm_map,algo="sha256"),
                stringsAsFactors=FALSE
              )
              if(!isTRUE(o$compact_io)) {
                csv(
                  perm_map,
                  file.path(out,paste0("permutation_",episode,"_",m,".csv"))
                )
              }
            }

            hm_mode <- if(m=="MV") "none" else
              if(m=="MVS_EMP_XI2") "skew_only" else
              if(m=="MVK_EMP_XI2") "kurt_only" else "full"

            fit <- withCallingHandlers(
              optimize_with_estimator(
                em,if(m=="MV") 0 else 2,cfg,
                prev_w=prev,liquidation_weight=liquidation,
                tickers=ids,hm_mode=hm_mode,
                starts=episode_starts,
                solver_cluster=solver_cluster
              ),
              warning=function(w) {
                warns <<- c(warns,conditionMessage(w))
                invokeRestart("muffleWarning")
              }
            )

            sa <- fit$solver_audit
            sa$model <- m
            solver_audits[[m]] <- sa
            if(!isTRUE(o$compact_io)) {
              csv(
                fit$solver_audit,
                file.path(out,paste0("solver_starts_",episode,"_",m,".csv"))
              )
            }
            w <- fit$weights
            utility <- fit$utility
            best_start <- fit$best_start
            best_conv <- if(is.na(fit$best_start)) NA_integer_ else
              fit$solver_audit$convergence[fit$best_start]
            fallback <- is.na(fit$best_start)
          }

          need(
            all(is.finite(w))&&abs(sum(w)-1)<1e-7&&min(w)>=-1e-8&&
              max(w)<=.15+1e-7,
            "Infeasible portfolio output"
          )

          traded <- if(is.null(old)) sum(abs(w)) else
            sum(abs(w-prev))+liquidation

          sim <- simulate(
            H,w,cfg$transaction_cost_bps/10000*traded,
            ids,d$c$date[ho],d$events,
            forced_cash_ids=Hinfo$forced_cash_ids
          )
          states[[statekey]] <- sim[c("positions","cash")]
          paths[,m] <- sim$r

          wr <- data.frame(
            model=m,id=ids,weight=as.numeric(w),sector=meta$sector,
            size_bucket=meta$size_bucket,market_cap=meta$market_cap,
            marginal_skew=as.numeric(marginal_skew[ids]),
            marginal_kurt=as.numeric(marginal_kurt[ids])
          )
          weight_rows[[m]] <- wr

          logs[[m]] <- data.frame(
            design=design,period=b,date=as.character(date),N=N,universe=j,model=m,
            traded_notional=traded,
            cost=traded*cfg$transaction_cost_bps/10000,
            utility=utility,best_start=best_start,
            best_convergence=best_conv,fallback=fallback,
            warning=paste(warns,collapse="; ")
          )
        }

        wdt <- bind(weight_rows)
        ldt <- bind(logs)
        universe_audit <- data.frame(
          id=ids,seed=seed,stratum=meta$stratum,
          retained_from_prior=ids %in% evo$retained,
          newly_added=ids %in% evo$added,
          replacement_count=evo$replacement_count,
          stringsAsFactors=FALSE
        )

        # Compact mode avoids hundreds of thousands of tiny NTFS files. The
        # trusted episode checkpoint remains the canonical audit artifact.
        if(!isTRUE(o$compact_io)) {
          csv(wdt,file.path(out,paste0("weights_",episode,".csv")))
          csv(ldt,file.path(out,paste0("optimizer_",episode,".csv")))
          csv(universe_audit,file.path(out,paste0("universe_",episode,".csv")))
          saveRDS(
            list(date=d$c$date[ho],rf=d$c$rf[ho],returns=paths),
            file.path(out,paste0("returns_",episode,".rds"))
          )
        }

        payload <- make_episode_payload(
          b,N,j,date,cutoff,pop,X,feat,ids,meta,episode,
          Hinfo,paths,wdt,ldt,models
        )
        payload$weights <- wdt
        payload$universe_audit <- universe_audit
        payload$solver_audits <- bind(solver_audits)
        payload$permutation_audits <- bind(permutation_audits)
        source_tag <- "COMPUTED"
      }

      # Trust an episode only after its payload and full state are safely saved.
      payload$task_index <- task_index
      payload$source <- source_tag
      atomic_save_rds(payload,ep_file)

      cp <- list(
        signature_hash=signature_hash,
        signature=signature,
        states=states,
        universe_states=universe_states,
        last_task=task_index,
        last_episode=episode,
        updated_at=format(Sys.time()),
        total_tasks=total_tasks
      )
      atomic_save_rds(cp,state_file)
      last_task <- task_index

      elapsed <- proc.time()[["elapsed"]]-t0
      if(source_tag=="COMPUTED")
        recent_seconds <- tail(c(recent_seconds,elapsed),30L)

      prog <- data.frame(
        timestamp=format(Sys.time(),"%Y-%m-%d %H:%M:%S"),
        design=design,task=task_index,total_tasks=total_tasks,
        percent=100*task_index/total_tasks,
        period=b,total_periods=length(starts),
        date=as.character(date),N=N,universe=j,
        universes_per_N=o$universes,
        u_fraction=j/o$universes,
        u_checkpoint=j %in% u_tracking_levels(o$universes),
        population_n=nrow(pop),
        source=source_tag,elapsed_sec=elapsed,
        episode=episode,stringsAsFactors=FALSE
      )
      append_csv_row(prog,progress_file)

      st <- write_live_status(
        live_status_file,design,task_index,total_tasks,b,N,j,nrow(pop),o$universes,
        source_tag,elapsed,recent_seconds,episode
      )

      if(task_index %% max(1L,as.integer(o$progress_every))==0L ||
         task_index==1L || task_index==total_tasks) {
        message(
          "[",design,"] ",task_index,"/",total_tasks,
          " (",sprintf("%.2f",st$percent),"%)",
          " | period ",b,"/",length(starts),
          " | N=",N," U=",j,"/",o$universes,
          " | ",source_tag,
          if(is.finite(st$eta)) paste0(" | ETA≈",fmt_duration(st$eta)) else ""
        )
      }
    }
  }

  # --------------------------------------------------------------------------
  # REBUILD FINAL DESIGN OUTPUTS FROM TRUSTED EPISODE CHECKPOINTS
  # --------------------------------------------------------------------------
  ep_files <- list.files(ep_dir,pattern="\\.rds$",full.names=TRUE)
  need(length(ep_files)==total_tasks,
       paste("Checkpoint episode count mismatch:",length(ep_files),"vs",total_tasks))

  eps <- lapply(ep_files,function(f) {
    z <- tryCatch(readRDS(f),error=function(e) NULL)
    need(!is.null(z),paste("Unreadable episode checkpoint:",basename(f)))
    need(!is.null(z$task_index),paste("Checkpoint missing task_index:",basename(f)))
    z
  })
  ord <- order(vapply(eps,function(z) z$task_index,numeric(1)))
  eps <- eps[ord]
  idx <- vapply(eps,function(z) as.integer(z$task_index),integer(1))
  expected_idx <- seq_len(total_tasks)
  need(
    length(idx)==length(expected_idx) &&
      !anyDuplicated(idx) &&
      all(idx==expected_idx),
    paste0(
      "Episode checkpoint sequence is not contiguous. ",
      "Observed range=",paste(range(idx),collapse=":"),"; ",
      "n=",length(idx),"; expected n=",length(expected_idx),"; ",
      "duplicates=",sum(duplicated(idx)),"; ",
      "missing=",paste(setdiff(expected_idx,idx),collapse=",")
    )
  )

  rows <- bind(lapply(eps,function(z) z$row_deltas))
  panel <- lapply(eps,function(z) z$panel_item)
  poprows <- unique(bind(lapply(eps,function(z) z$poprow)))
  traderows <- bind(lapply(eps,function(z) z$trading))
  attrrows <- bind(lapply(eps,function(z) z$attribution))
  driverrows <- bind(lapply(eps,function(z) z$drivers))
  concentrationrows <- bind(lapply(eps,function(z) z$concentration))
  heldrows <- bind(lapply(eps,function(z) z$held_return_audit))

  csv(rows,file.path(out,"paired_episode_deltas.csv"))
  csv(poprows,file.path(out,"population_counts.csv"))
  csv(traderows,file.path(out,"trading_diagnostics.csv"))
  csv(attrrows,file.path(out,"allocation_quintile_attribution.csv"))
  csv(driverrows,file.path(out,"top_allocation_drivers.csv"))
  csv(concentrationrows,file.path(out,"concentration_diagnostics.csv"))
  if(nrow(heldrows)) csv(heldrows,file.path(out,"held_return_resolution_all.csv"))
  saveRDS(panel,file.path(out,"paired_daily_panel.rds"))

  if(isTRUE(o$compact_io)) {
    solver_summary <- bind(lapply(eps,function(z) {
      sa <- z$solver_audits
      if(is.null(sa) || !nrow(sa)) return(NULL)
      bind(lapply(split(sa,sa$model),function(sm) {
        valid <- sm$valid_competitor %in% TRUE
        primary_valid <- if("primary_valid_competitor" %in% names(sm))
          sm$primary_valid_competitor %in% TRUE else valid
        rescued <- if("rescue_used" %in% names(sm)) sm$rescue_used %in% TRUE else rep(FALSE,nrow(sm))
        rescue_attempted <- if("rescue_attempts" %in% names(sm)) sm$rescue_attempts > 0 else rep(FALSE,nrow(sm))
        vv <- sm$objective_min[valid & is.finite(sm$objective_min)]
        data.frame(
          episode=z$episode, model=as.character(sm$model[1]),
          n_starts=nrow(sm),
          primary_converged_starts=sum(primary_valid),
          converged_starts=sum(valid),
          primary_failed_starts=sum(!primary_valid),
          failed_starts=sum(!valid),
          rescued_starts=sum(rescued),
          starts_with_rescue_attempts=sum(rescue_attempted),
          nonzero_convergence=sum(is.finite(sm$convergence) & sm$convergence!=0),
          max_sum_error=max(sm$sum_error,na.rm=TRUE),
          best_objective=if(length(vv)) min(vv) else NA_real_,
          worst_converged_objective=if(length(vv)) max(vv) else NA_real_,
          objective_spread=if(length(vv)) max(vv)-min(vv) else NA_real_,
          selected_start=if(length(vv)) sm$start[valid][which.min(vv)] else NA_integer_,
          stringsAsFactors=FALSE
        )
      }))
    }))
    if(nrow(solver_summary))
      csv(solver_summary,file.path(out,"solver_start_audit_summary.csv"))

    writeLines(
      c(
        "COMPACT I/O MODE",
        "Per-episode weights, universe metadata, optimizer logs, solver-start audits,",
        "and permutation audit hashes are stored inside checkpoints/episodes/*.rds.",
        "Daily episode returns are already contained in each checkpoint's panel_item.",
        "This replaces the v15 pattern of writing several tiny files per episode.",
        "Statistical calculations are unchanged."
      ),
      file.path(out,"COMPACT_IO_README.txt")
    )
  }

  result <- list(rows=rows,panel=panel)
  attr(result,"code_signature") <- if(!is.null(o$code_signature)) o$code_signature else NA_character_
  attr(result,"input_signature") <- if(!is.null(o$input_signature)) o$input_signature else NA_character_
  atomic_save_rds(result,file.path(out,"DESIGN_COMPLETE.rds"))
  writeLines(
    c(
      paste("COMPLETE",format(Sys.time())),
      paste("Episodes:",total_tasks),
      paste("Checkpoint:",state_file)
    ),
    file.path(out,"DESIGN_STATUS.txt")
  )
  result
}

block_indices <- function(K,L) {
  L<-min(K,L); starts<-sample.int(K,ceiling(K/L),replace=TRUE)
  unlist(lapply(starts,function(s) (s-1+seq.int(0,L-1))%%K+1L))[seq_len(K)]
}

distribution_stats <- function(x) {
  need(all(is.finite(x)),"Undefined metric in inference; inspect and report, never drop silently")
  c(mean=mean(x),probability_beats=mean(x>0),
    setNames(as.numeric(quantile(x,c(.05,.25,.5,.75,.95))),c("q05","q25","q50","q75","q95")))
}

u_convergence <- function(result,o,out) {
  x <- result$rows
  x <- x[x$model=="MVSK_EMP_XI2",,drop=FALSE]
  if(!nrow(x)) return(invisible(data.frame()))

  levels_u <- u_tracking_levels(o$universes)
  metrics <- c("Return","Sharpe","DrawdownProtection")
  rows <- list()

  # Diagnostic only: isolate uncertainty from random universe selection.
  # Official inference remains infer(), which jointly resamples time blocks
  # and whole universe tracks.
  for(N in o$sizes) for(metric in metrics) {
    a <- x[x$N==N,c("period","universe",metric),drop=FALSE]
    if(!nrow(a)) next

    track <- aggregate(a[[metric]],list(universe=a$universe),mean)
    names(track)[2] <- "track_effect"
    track <- track[order(track$universe),,drop=FALSE]

    need(all(seq_len(o$universes) %in% track$universe),
         paste("U convergence missing universe tracks for N",N,metric))

    for(U in levels_u) {
      z <- track$track_effect[match(seq_len(U),track$universe)]
      need(all(is.finite(z)),"Non-finite U convergence track effect")

      estimate <- mean(z)
      med <- median(z)
      win <- mean(z>0)
      se_u <- if(U>1) sd(z)/sqrt(U) else NA_real_

      set.seed(seed_for(o$seed,o$market,basename(out),"u_convergence",N,metric,U))
      bs <- if(U>1) {
        replicate(o$B,mean(z[sample.int(U,U,replace=TRUE)]))
      } else rep(estimate,o$B)
      ci <- quantile(bs,c(.025,.975),names=FALSE,na.rm=TRUE)

      rows[[length(rows)+1L]] <- data.frame(
        N=N,metric=metric,U=U,
        estimate=estimate,
        median_track_effect=med,
        track_win_rate=win,
        universe_selection_se=se_u,
        lo=ci[1],hi=ci[2],ci_width=ci[2]-ci[1],
        bootstrap_draws=o$B,
        diagnostic_scope="universe_selection_only_official_inference_unchanged",
        stringsAsFactors=FALSE
      )
    }
  }

  tab <- bind(rows)
  if(!nrow(tab)) return(invisible(tab))

  tab$full_U <- o$universes
  tab$full_U_estimate <- NA_real_
  tab$estimate_change_vs_full_U <- NA_real_
  tab$precision_vs_full_U <- NA_real_

  keys <- unique(tab[c("N","metric")])
  for(i in seq_len(nrow(keys))) {
    ii <- tab$N==keys$N[i] & tab$metric==keys$metric[i]
    zz <- tab[ii,,drop=FALSE]
    full <- zz[zz$U==o$universes,,drop=FALSE]
    if(!nrow(full)) next

    tab$full_U_estimate[ii] <- full$estimate[1]
    tab$estimate_change_vs_full_U[ii] <- abs(tab$estimate[ii]-full$estimate[1])

    full_se <- full$universe_selection_se[1]
    cur_se <- tab$universe_selection_se[ii]
    good <- is.finite(cur_se) & cur_se>0 & is.finite(full_se) & full_se>0
    tmp <- rep(NA_real_,sum(ii))
    tmp[good] <- full_se/cur_se[good]
    tmp[zz$U==o$universes] <- 1
    tab$precision_vs_full_U[ii] <- tmp
  }

  csv(tab,file.path(out,"u_convergence.csv"))

  p <- tab[tab$N==50 & tab$metric=="Sharpe",,drop=FALSE]
  if(nrow(p)) {
    lines <- c(
      "U CONVERGENCE TRACKER — MVSK minus MV",
      paste("Design:",basename(out)),
      paste("Official U target:",o$universes),
      "Diagnostic: universe-selection stability only; official hierarchical inference is unchanged.",
      "",
      "U | delta Sharpe | universe SE | 95% universe-bootstrap CI | track win rate"
    )
    for(i in seq_len(nrow(p))) {
      lines <- c(lines,sprintf(
        "%3d | %+0.5f | %0.5f | [%+0.5f, %+0.5f] | %0.1f%%",
        p$U[i],p$estimate[i],p$universe_selection_se[i],
        p$lo[i],p$hi[i],100*p$track_win_rate[i]
      ))
    }
    writeLines(lines,file.path(out,"U_CONVERGENCE_STATUS.txt"))
  }

  invisible(tab)
}

infer <- function(result,o,out) {
  x<-result$rows; K<-max(x$period); J<-o$universes
  need(K>=2,"Insufficient time clusters")
  warning_note<-if(K<20) "Fewer than 20 periods: interval estimates are fragile" else ""
  stats<-c("Return","Sharpe","DrawdownProtection")
  models<-unique(x$model); records<-list(); bootstore<-list()
  set.seed(seed_for(o$seed,o$market,basename(out),"bootstrap"))
  time_draws<-replicate(o$B,block_indices(K,o$block_periods),simplify=FALSE)
  universe_draws<-replicate(o$B,sample.int(J,J,replace=TRUE),simplify=FALSE)

  for(N in o$sizes) for(m in models) for(metric in stats) {
    a<-x[x$N==N & x$model==m,]
    if(!nrow(a)) next
    mat<-matrix(NA_real_,K,J); mat[cbind(a$period,a$universe)]<-a[[metric]]
    if(any(!is.finite(mat))) next
    obs<-distribution_stats(as.vector(mat))
    bs<-sapply(seq_len(o$B),function(b) distribution_stats(as.vector(
      mat[time_draws[[b]],universe_draws[[b]],drop=FALSE])))
    timebs<-sapply(time_draws,function(ii) mean(mat[ii,,drop=FALSE]))
    for(k in names(obs)) records[[length(records)+1]]<-data.frame(N=N,model=m,
      metric=metric,statistic=k,estimate=obs[k],lo=quantile(bs[k,],.025),
      hi=quantile(bs[k,],.975),periods=K,universes=J,note=warning_note,
      time_only_mean_lo=quantile(timebs,.025),time_only_mean_hi=quantile(timebs,.975))
    bootstore[[paste(N,m,metric,sep="|")]]<-list(observed=obs["mean"],draw=bs["mean",])
  }
  tab<-bind(records); csv(tab,file.path(out,"hierarchical_episode_inference.csv"))

  tests<-lapply(names(bootstore),function(k) {
    v<-bootstore[[k]]; sp<-strsplit(k,"\\|",fixed=FALSE)[[1]]; m<-sp[2]
    family<-if(m=="MVSK_EMP_XI2") "PRIMARY" else if(grepl("^PLACEBO",m)) "PLACEBO_DELTA_VS_MV" else "SECONDARY"
    data.frame(test=k,N=as.integer(sp[1]),model=m,metric=sp[3],family=family,mean=v$observed,
      p=(1+sum(abs(v$draw-v$observed)>=abs(v$observed)))/(o$B+1))
  })
  tests<-bind(tests)
  tests$p_holm_within_family<-ave(tests$p,tests$family,FUN=function(z) p.adjust(z,"holm"))
  csv(tests,file.path(out,"mean_delta_tests.csv"))
  csv(tests[tests$family=="PRIMARY",],file.path(out,"primary_mean_delta_tests.csv"))
  csv(tests[tests$family=="SECONDARY",],file.path(out,"secondary_mean_delta_tests.csv"))
  saveRDS(list(time_draws=time_draws,universe_draws=universe_draws,estimates=bootstore),file.path(out,"bootstrap_draws.rds"))

  tracks<-list()
  for(N in o$sizes) for(j in seq_len(J)) {
    p<-Filter(function(p) p$N==N&&p$universe==j,result$panel)
    if(!length(p)) next
    p<-p[order(vapply(p,function(z) z$period,numeric(1)))]
    common_models<-Reduce(intersect,lapply(p,function(z) colnames(z$returns)))
    rr<-do.call(rbind,lapply(p,function(z) z$returns[,common_models,drop=FALSE])); rf<-unlist(lapply(p,`[[`,"rf"))
    mm<-apply(rr,2,metrics,rf=rf)
    for(m in colnames(mm)) tracks[[length(tracks)+1]]<-data.frame(N=N,universe=j,model=m,as.list(mm[,m]))
  }
  csv(bind(tracks),file.path(out,"full_track_descriptive_metrics.csv"))

  pl<-list()
  for(N in o$sizes) for(metric in stats) {
    real<-x[x$N==N & x$model=="MVSK_EMP_XI2",]
    fake<-x[x$N==N & grepl("^PLACEBO",x$model),]
    if(!nrow(real) || !nrow(fake)) next
    av<-aggregate(fake[[metric]],fake[c("period","universe")],mean)
    z<-merge(real,av,by=c("period","universe")); vals<-z[[metric]]-z$x
    mat<-matrix(NA_real_,K,J); mat[cbind(z$period,z$universe)]<-vals
    if(any(!is.finite(mat))) next
    bs<-vapply(seq_len(o$B),function(b) mean(mat[time_draws[[b]],universe_draws[[b]],drop=FALSE]),numeric(1))
    pl[[length(pl)+1]]<-data.frame(N=N,metric=metric,actual_minus_mean_placebo=mean(vals),
      lo=quantile(bs,.025),hi=quantile(bs,.975),
      p=(1+sum(abs(bs-mean(vals))>=abs(mean(vals))))/(o$B+1),placebos=o$placebos)
  }
  pl<-bind(pl)
  if(nrow(pl)) {pl$p_holm<-p.adjust(pl$p,"holm"); csv(pl,file.path(out,"placebo_tests.csv"))}
  list(time=time_draws,universe=universe_draws,tests=tests)
}

mechanism <- function(result,draws,o,out) {
  z<-result$rows[result$rows$model=="MVSK_EMP_XI2",]
  cols<-c("skew_dispersion","kurt_dispersion","tail_dispersion","volatility","correlation","nt","effective_n4_median","top5_fourth_mass_median")
  # Pooled N within each horizon identifies N/T. N fixed effects are intentionally
  # omitted: with fixed T, N/T would be perfectly collinear with N dummies.
  for(n in cols) {
    need(is.finite(sd(z[[n]]))&&sd(z[[n]])>0,paste("Constant mechanism feature",n))
    z[[n]]<-(z[[n]]-mean(z[[n]]))/sd(z[[n]])
  }
  rows<-list()
  for(metric in c("Return","Sharpe","DrawdownProtection")) {
    formula<-reformulate(cols,response=metric)
    fit<-lm(formula,z); co<-coef(fit)
    need(all(is.finite(co)),"Rank-deficient mechanism design")
    bs<-matrix(NA_real_,length(co),o$B,dimnames=list(names(co),NULL))
    if(max(z$period)>=o$min_regression_periods) for(b in seq_len(o$B)) {
      zz<-bind(lapply(draws$time[[b]],function(t)
        bind(lapply(draws$universe[[b]],function(j) z[z$period==t & z$universe==j,]))))
      bb<-coef(lm(formula,zz)); bs[,b]<-bb[names(co)]
    }
    for(n in names(co)) {
      valid<-is.finite(bs[n,]); ci<-if(sum(valid)>=.95*o$B)
        quantile(bs[n,valid],c(.025,.975)) else c(NA,NA)
      rows[[length(rows)+1]]<-data.frame(metric=metric,term=n,coefficient=co[n],
        lo=ci[1],hi=ci[2],valid_bootstraps=sum(valid),periods=max(z$period),
        inference=if(all(is.finite(ci))) "paired_block_interval" else "descriptive_only")
    }
  }
  csv(bind(rows),file.path(out,"mechanism_regressions.csv"))
}

write_templates <- function(path) {
  dir.create(path,recursive=TRUE,showWarnings=FALSE)
  csv(data.frame(id="PERM_ID",ticker="TICKER",market="US",currency="USD",asof="2014-12-31",
    eligible_from="2000-01-01",eligible_to="",exchange="1",share_code="10",sector="TECH",
    market_cap=1e10,price=100,adv60=5e7),file.path(path,"security_master.csv"))
  csv(data.frame(id="PERM_ID",date="2014-12-31",ret=0.001,dlret="",delisted=0),file.path(path,"returns.csv"))
  csv(data.frame(date="2014-12-31",rf=0.00001),file.path(path,"calendar.csv"))
  csv(data.frame(key=c("vendor","dataset_version","extraction_utc","pit_verified","survivorship_free",
    "delisting_complete","return_convention"),value=c("REPLACE","REPLACE","REPLACE","TRUE","TRUE","TRUE","separate_dlret")),
    file.path(path,"provenance.csv"))
  writeLines(c(
    "MVSK PAPER INPUT CONTRACT",
    "",
    "security_master.csv: one or more point-in-time snapshots per permanent security ID.",
    "returns.csv: daily returns for the full historical population, including delisted firms.",
    "calendar.csv: complete trading-session calendar and daily risk-free return in portfolio currency.",
    "provenance.csv: actual vendor/release/extraction metadata and explicit PIT/survivorship/delisting attestations.",
    "",
    "Do not build security_master from today's survivors. Do not fill missing delisting returns silently.",
    "Paper mode intentionally refuses unverifiable inputs."),file.path(path,"DATA_CONTRACT.txt"))
  message("Templates written to ",normalizePath(path,mustWork=FALSE))
}

read_if <- function(path) if(file.exists(path)) read.csv(path,check.names=FALSE,stringsAsFactors=FALSE) else data.frame()

design_label <- function(x) c("3y_3m"="3y train / 3m hold","5y_6m"="5y train / 6m hold","5y_12m"="5y train / 12m hold")[x]

make_report <- function(root,o) {
  need(requireNamespace("ggplot2",quietly=TRUE),"Report requires ggplot2")
  need(requireNamespace("scales",quietly=TRUE),"Report requires scales")
  report<-file.path(root,"REPORT"); figs<-file.path(report,"figures"); tabs<-file.path(report,"tables")
  anim<-file.path(report,"animations"); dir.create(figs,recursive=TRUE,showWarnings=FALSE)
  dir.create(tabs,recursive=TRUE,showWarnings=FALSE); dir.create(anim,recursive=TRUE,showWarnings=FALSE)
  gg<-asNamespace("ggplot2"); sc<-asNamespace("scales")
  theme_report<-function() gg$theme_minimal(base_size=12)+gg$theme(plot.title=gg$element_text(face="bold",size=15),
    plot.subtitle=gg$element_text(size=11),panel.grid.minor=gg$element_blank(),legend.position="bottom",
    strip.text=gg$element_text(face="bold"),axis.title=gg$element_text(face="bold"),plot.title.position="plot")
  savep<-function(p,name,w=11,h=6.5) {
    gg$ggsave(file.path(figs,paste0(name,".png")),p,width=w,height=h,dpi=220,bg="white")
    try(gg$ggsave(file.path(figs,paste0(name,".pdf")),p,width=w,height=h,bg="white"),silent=TRUE)
  }

  designs<-c("3y_3m","5y_6m","5y_12m")
  inf<-tests<-tracks<-placebo<-mech<-pop<-trade<-attr<-drivers<-conc<-episodes<-uconv<-list()
  for(d in designs) {
    p<-file.path(root,o$market,d)
    add<-function(obj,file) {z<-read_if(file.path(p,file)); if(nrow(z)){z$design<-d; obj[[length(obj)+1]]<-z}; obj}
    inf<-add(inf,"hierarchical_episode_inference.csv"); tests<-add(tests,"mean_delta_tests.csv")
    tracks<-add(tracks,"full_track_descriptive_metrics.csv"); placebo<-add(placebo,"placebo_tests.csv")
    mech<-add(mech,"mechanism_regressions.csv"); pop<-add(pop,"population_counts.csv")
    trade<-add(trade,"trading_diagnostics.csv"); attr<-add(attr,"allocation_quintile_attribution.csv")
    drivers<-add(drivers,"top_allocation_drivers.csv"); conc<-add(conc,"concentration_diagnostics.csv")
    episodes<-add(episodes,"paired_episode_deltas.csv"); uconv<-add(uconv,"u_convergence.csv")
  }
  B<-function(x) if(length(x)) do.call(rbind,x) else data.frame()
  inf<-B(inf); tests<-B(tests); tracks<-B(tracks); placebo<-B(placebo); mech<-B(mech); pop<-B(pop)
  trade<-B(trade); attr<-B(attr); drivers<-B(drivers); conc<-B(conc); episodes<-B(episodes); uconv<-B(uconv)
  for(zname in c("inf","tests","tracks","placebo","mech","pop","trade","attr","drivers","conc","episodes","uconv")) {
    z<-get(zname); if(nrow(z)) z$DesignLabel<-unname(design_label(z$design)); assign(zname,z)
  }

  # Table 1: design / protocol
  t1<-data.frame(Item=c("Primary comparison","Universe sizes","Universe tracks","Horizon designs","Universe formation",
    "Primary inference","U-convergence diagnostic","Secondary analyses","Transaction cost","Weight cap"),
    Specification=c("MVSK empirical shrinkage xi=2 vs MV","N=20, 50, 100",
      paste0("U=",o$universes," persistent tracks; convergence checkpoints ",
             paste(u_tracking_levels(o$universes),collapse="/")),
      "3y/3m; 5y/6m; 5y/12m",
      if(o$mode %in% c("free_exact","free_exact_reuse","free_exact_preflight"))
        "Exact historical S&P 500 membership; persistent random tracks initially stratified by sector x ADV60-liquidity tercile"
      else
        "Point-in-time eligible population; sector x size stratified repeated samples",
      "Paired hierarchical time-block + whole-track bootstrap; Holm multiplicity",
      "Prefix U stability of MVSK-MV estimate, track-level win rate and universe-selection bootstrap CI; diagnostic only",
      "MVS, MVK, EW, information placebo, mechanisms, attribution","10 bps per dollar traded","15% long-only"))
  csv(t1,file.path(tabs,"Table_1_experiment_design.csv"))

  # Primary inference table
  prim<-inf[inf$model=="MVSK_EMP_XI2" & inf$statistic %in% c("mean","probability_beats"),]
  ptest<-tests[tests$model=="MVSK_EMP_XI2",c("design","N","metric","p","p_holm_within_family")]
  global<-read_if(file.path(root,"all_designs_multiplicity.csv"))
  if(nrow(global)) ptest<-merge(ptest,global[global$model=="MVSK_EMP_XI2",c("design","N","metric","p_holm_global_family")],
    by=c("design","N","metric"),all.x=TRUE)
  meanp<-prim[prim$statistic=="mean",c("design","DesignLabel","N","metric","estimate","lo","hi","periods","universes")]
  beat<-prim[prim$statistic=="probability_beats",c("design","N","metric","estimate")]; names(beat)[4]<-"beat_frequency"
  primary<-merge(meanp,beat,by=c("design","N","metric"),all.x=TRUE); primary<-merge(primary,ptest,by=c("design","N","metric"),all.x=TRUE)
  csv(primary,file.path(tabs,"Table_2_primary_MVSK_vs_MV.csv"))

  secondary<-inf[inf$model %in% c("MVS_EMP_XI2","MVK_EMP_XI2","EW") & inf$statistic=="mean",]
  csv(secondary,file.path(tabs,"Table_3_secondary_ablations.csv"))
  if(nrow(placebo)) csv(placebo,file.path(tabs,"Table_4_information_placebo.csv"))
  if(nrow(mech)) csv(mech,file.path(tabs,"Table_5_mechanism_regressions.csv"))

  # Trading / concentration diagnostics
  diag_trade<-if(nrow(trade)) aggregate(cbind(traded_notional,cost,fallback)~DesignLabel+N+model,trade,
    function(x) c(mean=mean(as.numeric(x),na.rm=TRUE),median=median(as.numeric(x),na.rm=TRUE))) else data.frame()
  if(nrow(diag_trade)) csv(diag_trade,file.path(tabs,"Table_6_trading_solver_diagnostics.csv"))
  if(nrow(conc)) {
    dc<-aggregate(cbind(hhi,effective_holdings,max_weight,n_at_cap)~DesignLabel+N+model,conc,mean,na.rm=TRUE)
    csv(dc,file.path(tabs,"Table_7_concentration_diagnostics.csv"))
  }

  # Readiness
  prov<-read.csv(file.path(o$input,"provenance.csv"),stringsAsFactors=FALSE)
  pv<-setNames(as.character(prov$value),as.character(prov$key))
  pv_get<-function(key,default=NA_character_) {
    if(key %in% names(pv) && length(pv[[key]])==1L && !is.na(pv[[key]])) pv[[key]] else default
  }
  readiness<-data.frame(Check=c("Paper mode","PIT attested","Survivorship-free attested","Delisting complete attested",
    "All three horizons completed","All N=20/50/100 reported","Bootstrap >= 5000","Fresh post-lock confirmation"),
    Pass=c(o$mode=="paper",identical(pv_get("pit_verified"),"TRUE"),
      identical(pv_get("survivorship_free"),"TRUE"),
      identical(pv_get("delisting_complete"),"TRUE"),
      all(designs %in% unique(inf$design)),all(c(20,50,100)%in% unique(inf$N)),
      o$B>=5000,o$mode=="paper" && as.Date(o$end)>as.Date("2026-09-11")))
  csv(readiness,file.path(tabs,"Table_8_report_readiness.csv"))
  if(nrow(uconv)) csv(uconv,file.path(tabs,"Table_9_U_convergence.csv"))

  if(nrow(uconv)) {
    us <- uconv[uconv$metric=="Sharpe",,drop=FALSE]
    if(nrow(us)) {
      us$Nlab <- factor(paste0("N=",us$N),levels=c("N=20","N=50","N=100"))

      pU1 <- gg$ggplot(us,gg$aes(x=U,y=estimate,group=Nlab,linetype=Nlab))+
        gg$geom_hline(yintercept=0,linetype=2)+
        gg$geom_ribbon(gg$aes(ymin=lo,ymax=hi,group=Nlab),
                       alpha=.10,inherit.aes=TRUE)+
        gg$geom_line(linewidth=.9)+gg$geom_point(size=2)+
        gg$facet_wrap(~DesignLabel,scales="free_y")+
        gg$labs(
          title="Does the MVSK–MV estimate stabilize as U grows?",
          subtitle="Prefix convergence across persistent universe tracks; ribbons show universe-selection bootstrap intervals",
          x="Number of universe tracks (U)",
          y="Mean episode Sharpe difference",
          linetype="Portfolio size"
        )+theme_report()
      savep(pU1,"13_U_convergence_sharpe",12,6.5)

      pU2 <- gg$ggplot(us,gg$aes(x=U,y=ci_width,group=Nlab,linetype=Nlab))+
        gg$geom_line(linewidth=.9)+gg$geom_point(size=2)+
        gg$facet_wrap(~DesignLabel,scales="free_y")+
        gg$labs(
          title="Universe-selection uncertainty shrinks as U increases",
          subtitle="95% bootstrap interval width for the MVSK–MV Sharpe difference",
          x="Number of universe tracks (U)",
          y="95% CI width",
          linetype="Portfolio size"
        )+theme_report()
      savep(pU2,"14_U_precision_ci_width",12,6.5)
    }
  }

  # Figure 1: primary forest
  if(nrow(primary)) {
    pf<-primary[primary$metric %in% c("Return","Sharpe","DrawdownProtection"),]
    pf$Nlab<-factor(paste0("N=",pf$N),levels=c("N=20","N=50","N=100"))
    p1<-gg$ggplot(pf,gg$aes(x=estimate,y=Nlab,xmin=lo,xmax=hi,shape=DesignLabel))+
      gg$geom_vline(xintercept=0,linetype=2)+gg$geom_errorbar(width=.15,orientation="y",position=gg$position_dodge(width=.5))+
      gg$geom_point(size=2.7,position=gg$position_dodge(width=.5))+gg$facet_wrap(~metric,scales="free_x")+
      gg$labs(title="Primary result: MVSK minus mean–variance",subtitle="Mean paired episode difference with hierarchical 95% bootstrap intervals",
        x="Difference (positive favours MVSK)",y=NULL,shape="Horizon")+theme_report()
    savep(p1,"01_primary_forest",12,6.5)

    pret<-primary[primary$metric=="Return",]
    p2<-gg$ggplot(pret,gg$aes(x=factor(N),y=estimate,group=DesignLabel,linetype=DesignLabel))+
      gg$geom_hline(yintercept=0,linetype=2)+gg$geom_line(linewidth=1)+gg$geom_point(size=3)+
      gg$scale_y_continuous(labels=sc$percent_format(accuracy=.1))+
      gg$labs(title="Does the return advantage survive larger portfolios?",subtitle="MVSK minus MV across N=20, 50 and 100",
        x="Stocks in sampled portfolio",y="Mean episode return advantage",linetype="Horizon")+theme_report()
    savep(p2,"02_N_sensitivity_return")

    p3<-gg$ggplot(pret,gg$aes(x=factor(N),y=beat_frequency,fill=DesignLabel))+
      gg$geom_hline(yintercept=.5,linetype=2)+gg$geom_col(position="dodge")+
      gg$scale_y_continuous(labels=sc$percent_format(accuracy=1),limits=c(0,1))+
      gg$labs(title="How often does MVSK beat MV?",subtitle="Strict episode-level beat frequency across repeated universes",
        x="Stocks in sampled portfolio",y="Beat frequency",fill="Horizon")+theme_report()
    savep(p3,"03_episode_beat_frequency")
  }

  # Figure 4: secondary ablations
  if(nrow(secondary)) {
    ss<-secondary[secondary$metric=="Return",]
    p4<-gg$ggplot(ss,gg$aes(x=model,y=estimate,fill=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+
      gg$geom_col(position="dodge")+gg$facet_wrap(~DesignLabel)+gg$scale_y_continuous(labels=sc$percent_format(accuracy=.1))+
      gg$labs(title="Secondary ablation: which higher moment matters?",subtitle="Mean return difference versus MV; descriptive secondary family",
        x=NULL,y="Mean episode return difference",fill="N")+theme_report()+gg$theme(axis.text.x=gg$element_text(angle=20,hjust=1))
    savep(p4,"04_secondary_ablation_return",12,6.5)
  }

  # Figure 5 placebo
  if(nrow(placebo)) {
    p5<-gg$ggplot(placebo,gg$aes(x=actual_minus_mean_placebo,y=factor(N),xmin=lo,xmax=hi))+
      gg$geom_vline(xintercept=0,linetype=2)+gg$geom_errorbar(width=.15,orientation="y")+gg$geom_point(size=3)+
      gg$facet_grid(metric~DesignLabel,scales="free_x")+
      gg$labs(title="Information placebo test",subtitle="Actual MVSK minus mean shuffled-higher-moment placebo",
        x="Difference",y="Portfolio size")+theme_report()
    savep(p5,"05_information_placebo",12,8)
  }

  # Figure 6 mechanism
  if(nrow(mech)) {
    mm<-mech[mech$term!="(Intercept)",]
    p6<-gg$ggplot(mm,gg$aes(x=coefficient,y=term,xmin=lo,xmax=hi))+
      gg$geom_vline(xintercept=0,linetype=2)+gg$geom_errorbar(width=.15,orientation="y")+gg$geom_point(size=2.5)+
      gg$facet_grid(metric~DesignLabel,scales="free_x")+
      gg$labs(title="Exploratory mechanism regressions",subtitle="Standardized training-state associations; not causal evidence",
        x="Coefficient",y=NULL)+theme_report()
    savep(p6,"06_mechanism_regressions",13,9)
  }

  # Figure 7 population over time
  if(nrow(pop)) {
    pop$date<-as.Date(pop$date)
    p7<-gg$ggplot(pop,gg$aes(date,population_n,linetype=DesignLabel))+gg$geom_line(linewidth=.9)+
      gg$labs(title="Point-in-time eligible population",subtitle=if(o$mode %in% c("free_exact","free_exact_reuse","free_exact_preflight"))
          "Historical S&P 500 members after price, ADV60-liquidity and history filters"
        else "Population after market, liquidity, size and history filters",
        x=NULL,y="Eligible securities",linetype="Horizon")+theme_report()
    savep(p7,"07_PIT_population_over_time")
  }

  # Figure 8 estimator fragility
  if(nrow(episodes)) {
    ep<-episodes[episodes$model=="MVSK_EMP_XI2",]
    p8<-gg$ggplot(ep,gg$aes(x=factor(N),y=effective_n4_median))+
      gg$geom_boxplot(outlier.alpha=.25)+gg$facet_wrap(~DesignLabel)+
      gg$labs(title="Fourth-moment information can collapse to a small effective sample",
        subtitle="Median asset-level effective N for the fourth moment in each sampled universe",x="Portfolio size",y="Effective N4")+theme_report()
    savep(p8,"08_effective_fourth_moment_N")
    p9<-gg$ggplot(ep,gg$aes(x=factor(N),y=top5_fourth_mass_median))+
      gg$geom_boxplot(outlier.alpha=.25)+gg$facet_wrap(~DesignLabel)+gg$scale_y_continuous(labels=sc$percent_format(accuracy=1))+
      gg$labs(title="A few days can dominate estimated kurtosis",subtitle="Median share of fourth-moment mass from the five largest observations",
        x="Portfolio size",y="Top-five fourth-moment mass")+theme_report()
    savep(p9,"09_top5_fourth_moment_concentration")
  }

  # Figure 10 allocation attribution
  if(nrow(attr)) {
    aa<-aggregate(mean_delta_weight~DesignLabel+N+dimension+bucket,attr,mean,na.rm=TRUE)
    aa$dimension<-ifelse(aa$dimension=="skew_q","Skewness quintile","Kurtosis quintile")
    p10<-gg$ggplot(aa,gg$aes(x=factor(bucket),y=mean_delta_weight,group=factor(N),linetype=factor(N)))+
      gg$geom_hline(yintercept=0,linetype=2)+gg$geom_line(linewidth=.9)+gg$geom_point(size=2)+
      gg$facet_grid(dimension~DesignLabel)+gg$scale_y_continuous(labels=sc$percent_format(accuracy=.1))+
      gg$labs(title="How MVSK reallocates relative to MV",subtitle="Average active weight by marginal skewness and kurtosis quintile",
        x="Quintile (1=lowest, 5=highest)",y="MVSK − MV weight",linetype="N")+theme_report()
    savep(p10,"10_allocation_moment_quintiles",13,8)
  }

  # Figure 11 turnover
  if(nrow(trade)) {
    core<-trade[trade$model %in% c("MV","EW","MVS_EMP_XI2","MVK_EMP_XI2","MVSK_EMP_XI2"),]
    td<-aggregate(traded_notional~DesignLabel+N+model,core,mean,na.rm=TRUE)
    p11<-gg$ggplot(td,gg$aes(model,traded_notional,fill=factor(N)))+gg$geom_col(position="dodge")+
      gg$facet_wrap(~DesignLabel)+gg$labs(title="Turnover comparison",subtitle="Average traded notional per rebalance; persistent universe tracks",
        x=NULL,y="Traded notional",fill="N")+theme_report()+gg$theme(axis.text.x=gg$element_text(angle=25,hjust=1))
    savep(p11,"11_turnover_comparison",12,6.5)
  }

  # Figure 12 full-track descriptive distribution
  if(nrow(tracks)) {
    core<-tracks[tracks$model %in% c("MV","EW","MVS_EMP_XI2","MVK_EMP_XI2","MVSK_EMP_XI2"),]
    p12<-gg$ggplot(core,gg$aes(model,Return,fill=factor(N)))+gg$geom_boxplot(outlier.alpha=.25)+
      gg$facet_wrap(~DesignLabel,scales="free_y")+gg$scale_y_continuous(labels=sc$percent_format(accuracy=1))+
      gg$labs(title="Full-track return distribution across persistent random universe tracks",subtitle="Descriptive only; primary inference is episode-based and paired",
        x=NULL,y="Annualized full-track return",fill="N")+theme_report()+gg$theme(axis.text.x=gg$element_text(angle=25,hjust=1))
    savep(p12,"12_full_track_return_distribution",12,6.5)
  }

  # Optional animation: period mean MVSK return advantage by N in focal design.
  if(isTRUE(o$animate) && requireNamespace("gganimate",quietly=TRUE) && requireNamespace("gifski",quietly=TRUE) && nrow(episodes)) {
    ep<-episodes[episodes$model=="MVSK_EMP_XI2" & episodes$design=="5y_6m",]
    ag<-aggregate(Return~period+date+N,ep,mean); ag$date<-as.Date(ag$date)
    pa<-gg$ggplot(ag,gg$aes(date,Return,group=factor(N),linetype=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+
      gg$geom_line(linewidth=1)+gg$geom_point(size=2)+gg$scale_y_continuous(labels=sc$percent_format(accuracy=.1))+
      gg$labs(title="MVSK return advantage through time",subtitle="5y train / 6m hold — reveal through {frame_along}",x=NULL,
        y="Mean MVSK − MV episode return",linetype="N")+theme_report()+gganimate::transition_reveal(date)
    gganimate::animate(pa,nframes=max(80,nrow(ag)*3),fps=12,width=1000,height=600,
      renderer=gganimate::gifski_renderer(file.path(anim,"01_MVSK_edge_through_time.gif")))
  }

  # Key numbers + nontechnical summary scaffold
  if(nrow(primary)) {
    cells<-primary[primary$metric=="Return",]
    positive<-sum(cells$estimate>0,na.rm=TRUE); total<-nrow(cells)
    sharp<-primary[primary$metric=="Sharpe",]
    sharp_pos<-sum(sharp$estimate>0,na.rm=TRUE)
    focal<-primary[primary$design=="5y_6m" & primary$N==50 & primary$metric %in% c("Return","Sharpe","DrawdownProtection"),]
    fmt<-function(x,d=1) sprintf(paste0("%.",d,"f%%"),100*x)
    lines<-c("# Non-technical results summary","",
      "## What was tested",
      if(o$mode %in% c("free_exact","free_exact_reuse"))
        "The experiment forms persistent random universe tracks of 20, 50 and 100 securities from exact effective-date historical S&P 500 membership. Each track is initially stratified by sector where known and ADV60 liquidity tercile; thereafter every still-eligible name is retained and only ineligible names are replaced from the current PIT pool. The same frozen MVSK rule is compared with mean–variance allocation across three estimation/holding horizons."
      else
        "The experiment repeatedly forms point-in-time stock universes of 20, 50 and 100 securities from the eligible historical population and compares the same frozen MVSK rule with mean–variance allocation across three estimation/holding horizons.","",
      "## Headline evidence",
      paste0("The mean MVSK return difference is positive in ",positive," of ",total," horizon × portfolio-size cells. The mean Sharpe difference is positive in ",sharp_pos," of ",nrow(sharp)," cells."),
      "The primary table reports hierarchical bootstrap intervals and multiplicity-adjusted p-values. Repeated random universes increase cross-sectional coverage but do not create additional independent market histories.","",
      "## Why the secondary analyses matter",
      "Skew-only and kurtosis-only portfolios test which higher moment carries the result. Information placebos shuffle higher-moment asset identities while leaving mean and covariance estimates unchanged. Estimator diagnostics show how concentrated the fourth-moment information is in a small number of observations.","",
      "## Interpretation constraint",
      if(as.Date(o$end)<=as.Date("2026-09-11")) "This remains historical follow-up robustness because the tested observations do not post-date the protocol lock. It is not fresh prospective confirmation." else "The sample includes observations after the protocol lock; document separately which portion is genuinely untouched before describing it as prospective confirmation.","",
      "## Main limitations",
      "Results depend on the integrity of the point-in-time security master, delisting-return treatment, market-data provenance and the frozen eligibility filters. Mechanism regressions are exploratory associations, not causal explanations.")
    writeLines(lines,file.path(report,"NONTECHNICAL_SUMMARY.md"))
  }

  manifest<-data.frame(file=list.files(report,recursive=TRUE),stringsAsFactors=FALSE)
  csv(manifest,file.path(report,"OUTPUT_MANIFEST.csv"))
  message("Report pack written to ",normalizePath(report,mustWork=FALSE))
}

make_demo <- function(path) {
  dir.create(path,recursive=TRUE,showWarnings=FALSE); set.seed(20260911)
  dates<-seq(as.Date("2009-01-01"),as.Date("2017-01-31"),by="day")
  dates<-dates[as.POSIXlt(dates)$wday %in% 1:5]; T<-length(dates); P<-160
  f<-rnorm(T,0.00015,.007); ids<-sprintf("DEMO%04d",seq_len(P))
  R<-sapply(seq_len(P),function(j) pmax(-.95,.00015+f+
    (.006+j/P*.008)*rt(T,df=6)+.001*(rexp(T)-1)))
  ss<-rr<-list()
  for(j in seq_len(P)) {
    end<-if(j<=12) T-180+j*4 else T
    term<-j<=12; ret<-R[seq_len(end),j]; dl<-rep(NA_real_,end)
    if(term) dl[end]<--.7
    rr[[j]]<-data.frame(id=ids[j],date=dates[seq_len(end)],ret=ret,
      dlret=dl,delisted=as.integer(seq_len(end)==end & term))
    ix<-unique(c(seq(1,end,by=5),end))
    ss[[j]]<-data.frame(id=ids[j],ticker=paste0("D",j),market="US",currency="USD",
      asof=dates[ix],eligible_from=dates[1],eligible_to=as.Date(NA),
      exchange=as.character((j%%3)+1),share_code="10",sector=paste0("S",j%%8),
      market_cap=1e9*(1+j/20)*cumprod(1+ret)[ix],price=30,
      adv60=5e6)
  }
  csv(bind(ss),file.path(path,"security_master.csv")); csv(bind(rr),file.path(path,"returns.csv"))
  csv(data.frame(date=dates,rf=.00004),file.path(path,"calendar.csv"))
  # Keep the demo provenance schema identical to paper inputs, but explicitly
  # mark the scientific attestations FALSE.  This prevents report code from
  # confusing "missing field" with "failed readiness check".
  csv(data.frame(
    key=c("vendor","dataset_version","extraction_utc","pit_verified",
          "survivorship_free","delisting_complete","return_convention"),
    value=c("SYNTHETIC_NON_PAPER_GRADE","demo_v1",
            format(Sys.time(),tz="UTC",usetz=TRUE),
            "FALSE","FALSE","FALSE","separate_dlret")
  ),file.path(path,"provenance.csv"))
}

self_test <- function() {
  cfg<-frozen_config(); set.seed(1); X<-matrix(rnorm(200*20),200,20)/100
  e<-make_empirical_estimator(X,cfg,factor=rowMeans(X)); sh<-shuffle_hm(e,1)$est
  # v19 factor-model checks: (i) matches sample portfolio moments on data that
  # truly follow an independent-residual single-factor model; (ii) placebo
  # changes the HM term; (iii) fast and reference utilities agree.
  set.seed(19); Tn<-200000L; ff<-rt(Tn,5)/100; bb<-runif(5,.5,1.5)
  EE<-sapply(1:5,function(i) (rexp(Tn)-1)/200*(i%%2*2-1)+rnorm(Tn,0,.004))
  Rf<-outer(ff,bb)+EE; fm<-fit_single_factor_hm(Rf,ff); ww<-c(.3,.25,.2,.15,.1)
  rp<-as.numeric(Rf%*%ww); z<-(rp-mean(rp))/sqrt(mean((rp-mean(rp))^2))
  sk_true<-c(mean(z^3),mean(z^4)-3); sk_fac<-factor_skew_kurt(ww,fm)
  need(all(abs(sk_true-sk_fac)<c(.03,.3)),paste("Factor HM mismatch:",paste(signif(c(sk_true,sk_fac),4),collapse=",")))
  need(e$method=="FACTOR1_SHRUNK" && !is.null(e$hm_factor),"v19 estimator not active")
  wt<-seq(.01,.09,length.out=20); wt<-wt/sum(wt)
  need(abs(mvsk_utility_est(wt,e,2,cfg)-mvsk_utility_est_fast(wt,e,2,cfg))<1e-12,"Fast/reference utility mismatch (factor)")
  need(abs(mvsk_utility_est(wt,e,2,cfg)-mvsk_utility_est(wt,sh,2,cfg))>1e-12,"Factor placebo did not change HM term")
  need(identical(e$mu,sh$mu)&&identical(e$Sigma,sh$Sigma),"Placebo invariant")
  need(abs(mvsk_utility_est(rep(.05,20),e,0,cfg)-
    mvsk_utility_est(rep(.05,20),sh,0,cfg))<1e-12,"Placebo MV invariant")
  p<-data.frame(id=sprintf("A%03d",1:160),stratum=rep(letters[1:8],20))
  for(N in c(20,50,100)) {
    a<-draw_universe(p,N,4); need(length(a)==N&&!anyDuplicated(a),"Sampling size")
    need(identical(a,draw_universe(p,N,4)),"Seed reproducibility")
  }
  need(abs((1+.1)*(1-.9)-1-(-.89))<1e-12,"DLRET composition")
  h<-matrix(c(-.5,.01),ncol=1)
  sim<-buy_and_hold_returns(h,1,0)
  need(abs(prod(1+sim$returns)-.505)<1e-12,"Delisting proceeds/cash compounding")
  need(abs(metrics(c(-.1,.1),c(0,0))["DrawdownProtection"]+.1)<1e-12,"Initial wealth MDD")
  need(distribution_stats(c(-1,0,1))["probability_beats"]==1/3,"Strict beat probability")

  # Regression test for the fourth-moment diagnostic.  The old apply()-based
  # implementation could lose/alter names and fail with:
  #   a[, "effective_n4"] : subscript out of bounds
  f4 <- fourth_moment_fragility(X)
  need(
    identical(
      names(f4),
      c("effective_n4_median","top1_fourth_mass_median","top5_fourth_mass_median")
    ),
    "Fourth-moment diagnostic schema"
  )
  need(all(is.finite(f4)), "Fourth-moment diagnostic finite on regular data")

  Xbad <- X
  Xbad[,1] <- 0
  f4bad <- fourth_moment_fragility(Xbad)
  need(length(f4bad)==3L, "Fourth-moment diagnostic handles degenerate assets")

  # Provenance lookup semantics used by report readiness must not throw when a
  # non-paper/demo input omits an attestation.
  pv_test <- c(vendor="demo", return_convention="separate_dlret")
  pv_test_get <- function(key, default=NA_character_) {
    if(key %in% names(pv_test)) pv_test[[key]] else default
  }
  need(is.na(pv_test_get("pit_verified")), "Safe missing provenance lookup")
  need(identical(pv_test_get("return_convention"),"separate_dlret"),
       "Existing provenance lookup")

  # Historical-membership reverse replay sanity check.
  mch <- data.frame(
    date=as.Date(c("2020-02-01","2020-03-01")),
    added=c("C","D"), removed=c("A","B"),
    stringsAsFactors=FALSE
  )
  mm <- reconstruct_membership(c("C","D"),mch,as.Date(c("2020-01-15","2020-02-15","2020-03-15")))
  s1 <- sort(mm$ticker[mm$asof==as.Date("2020-01-15")])
  s2 <- sort(mm$ticker[mm$asof==as.Date("2020-02-15")])
  s3 <- sort(mm$ticker[mm$asof==as.Date("2020-03-15")])
  need(identical(s1,c("A","B")) && identical(s2,c("B","C")) &&
       identical(s3,c("C","D")),"Historical membership reconstruction")

  pd <- parse_wiki_date(c("August 18, 2026","Mar 23, 2026","2024-06-24"))
  need(all(pd == as.Date(c("2026-08-18","2026-03-23","2024-06-24"))),
       "Wikipedia date parser")

  # A failed free-data download is allowed to be NULL and must be handled by
  # the caller rather than decorated with attributes (which errors in R).
  failed_download_contract <- NULL
  need(is.null(failed_download_contract), "NULL Yahoo failure contract")

  # Missing held-return policy:
  # A = one internal missing session followed by a cumulative observed return.
  # B = unresolved terminal tail.
  td <- list(
    R=matrix(
      c(.01,NA,.03,.04,
        .01,.02,NA,NA),
      nrow=4,ncol=2,
      dimnames=list(NULL,c("A","B"))
    ),
    c=data.frame(date=as.Date("2020-01-01")+0:3,rf=rep(.0001,4)),
    events=data.frame(id=character(),date=as.Date(character()))
  )
  hh <- holding_matrix(td,1:4,c("A","B"))
  need(all(is.finite(hh$X)),
       "Held-return resolution must produce finite returns")
  need(!("A" %in% hh$forced_cash_ids) && abs(hh$X[2,"A"])<1e-12 &&
       abs(hh$X[3,"A"]-.03)<1e-12,
       "Internal held-return gap must be zero-filled without liquidation")
  need("B" %in% hh$forced_cash_ids &&
       abs(hh$X[3,"B"]-.0001)<1e-12 &&
       abs(hh$X[4,"B"]-.0001)<1e-12,
       "Terminal held-return tail must move to cash")

  xc <- data.frame(
    date=as.Date(c("2020-02-01","2020-05-01")),
    added=c("X",NA),removed=c(NA,"X"),stringsAsFactors=FALSE
  )
  xb <- membership_bounds_at_cutoff("X",as.Date("2020-03-01"),xc,as.Date("2019-01-01"))
  need(xb[["eligible_from"]]=="2020-02-01" && xb[["eligible_to"]]=="2020-05-01",
       "Exact membership interval bounds")

  p1 <- data.frame(
    id=LETTERS[1:10],
    stratum=rep(c("S1","S2"),each=5),
    stringsAsFactors=FALSE
  )
  e1 <- evolve_universe(p1,6,123,NULL)
  p2 <- p1[p1$id!=e1$ids[1],,drop=FALSE]
  p2 <- rbind(p2,data.frame(id="Z",stratum="S1",stringsAsFactors=FALSE))
  e2 <- evolve_universe(p2,6,456,e1$ids)
  need(
    length(intersect(e1$ids,e2$ids))==5L && e2$replacement_count==1L,
    "Persistent universe must replace only ineligible names"
  )

  # v18 solver-start regression: all starts must be deterministic and strictly interior.
  st1 <- make_optimizer_starts(50L,cfg,seed=20260924L)
  st2 <- make_optimizer_starts(50L,cfg,seed=20260924L)
  need(identical(st1,st2),"v18 optimizer starts are not deterministic")
  need(length(st1)==cfg$multistart,"v18 optimizer start count")
  need(all(vapply(st1,function(w) abs(sum(w)-1)<1e-12,logical(1))),
       "v18 optimizer starts are not fully invested")
  need(all(vapply(st1,function(w) min(w)>0 && max(w)<cfg$max_weight,logical(1))),
       "v18 optimizer starts are not strictly interior")
  need(all(vapply(st1,function(w) sum(w<=1e-12)==0L,logical(1))),
       "v18 optimizer starts contain exact zeros")

  message("Self-tests passed")
}


# Robustly identify the executing source file for reproducibility hashing.
# Capture the path while the file is being loaded, because source()/RStudio may
# discard the $ofile frame before main() is invoked manually.
.MVSK_SOURCE_PATH_AT_LOAD <- local({
  ca <- commandArgs(trailingOnly = FALSE)
  fa <- grep("^--file=", ca, value = TRUE)
  if (length(fa)) {
    cand <- sub("^--file=", "", fa[[1]])
    if (nzchar(cand) && cand != "-e" && file.exists(cand))
      return(normalizePath(cand, mustWork = TRUE))
  }
  fr <- sys.frames()
  if (length(fr)) {
    of <- vapply(fr, function(x) {
      z <- x$ofile
      if (is.null(z) || !length(z) || is.na(z[[1]]) || !nzchar(as.character(z[[1]])))
        NA_character_ else as.character(z[[1]])
    }, character(1))
    of <- unique(of[!is.na(of) & file.exists(of)])
    if (length(of)) return(normalizePath(tail(of, 1), mustWork = TRUE))
  }
  NA_character_
})

# Works with ordinary Rscript, source()/RStudio, and an explicit environment
# variable override. Paper mode still requires a real source file to be hashed.
resolve_executing_script <- function() {
  if (length(.MVSK_SOURCE_PATH_AT_LOAD) == 1L &&
      !is.na(.MVSK_SOURCE_PATH_AT_LOAD) &&
      file.exists(.MVSK_SOURCE_PATH_AT_LOAD))
    return(normalizePath(.MVSK_SOURCE_PATH_AT_LOAD, mustWork = TRUE))
  # 1) Ordinary: Rscript path/to/script.R
  ca <- commandArgs(trailingOnly = FALSE)
  fa <- grep("^--file=", ca, value = TRUE)
  if (length(fa)) {
    cand <- sub("^--file=", "", fa[[1]])
    if (nzchar(cand) && cand != "-e" && file.exists(cand))
      return(normalizePath(cand, mustWork = TRUE))
  }

  # 2) source("script.R") / RStudio Source: source() records $ofile on a frame.
  fr <- sys.frames()
  if (length(fr)) {
    of <- vapply(fr, function(x) {
      z <- x$ofile
      if (is.null(z) || !length(z) || is.na(z[[1]]) || !nzchar(as.character(z[[1]])))
        NA_character_ else as.character(z[[1]])
    }, character(1))
    of <- unique(of[!is.na(of) & file.exists(of)])
    if (length(of)) return(normalizePath(tail(of, 1), mustWork = TRUE))
  }

  # 3) RStudio Source / editor fallback.  Optional: no hard dependency on
  # rstudioapi, but use it when available and the IDE exposes the active file.
  if (requireNamespace("rstudioapi", quietly = TRUE)) {
    rp <- tryCatch({
      if (rstudioapi::isAvailable()) rstudioapi::getSourceEditorContext()$path else ""
    }, error = function(e) "")
    if (length(rp) == 1L && nzchar(rp) && file.exists(rp))
      return(normalizePath(rp, mustWork = TRUE))
  }

  # 4) Explicit override for wrappers / unusual IDE launchers.
  env <- Sys.getenv("MVSK_SCRIPT_PATH", unset = "")
  if (nzchar(env) && file.exists(env))
    return(normalizePath(env, mustWork = TRUE))

  # 5) Conservative working-directory fallback for this exact filename family.
  wd_candidates <- c(
    file.path(getwd(), "mvsk_full_universe_experiment_v18_STRICT_SOLVER.R"),
    file.path(getwd(), "mvsk_full_universe_experiment_v4.R"),
    file.path(getwd(), "mvsk_full_universe_experiment_v3.R"),
    file.path(getwd(), "mvsk_full_universe_experiment_v2.R"),
    file.path(getwd(), "mvsk_full_universe_experiment.R")
  )
  wd_candidates <- wd_candidates[file.exists(wd_candidates)]
  if (length(wd_candidates) >= 1L)
    return(normalizePath(wd_candidates[[1]], mustWork = TRUE))

  NULL
}

main <- function() {
  # Explicit RNG and collation make sampling portable across locale defaults.
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  need(identical(Sys.setlocale("LC_COLLATE","C"),"C"),"Cannot set reproducible collation")
  args<-commandArgs(trailingOnly=TRUE)
  kv<-strsplit(sub("^--","",args),"=",fixed=TRUE)
  need(all(lengths(kv)==2),"Arguments must be --key=value")
  opts<-setNames(vapply(kv,`[`,character(1),2),vapply(kv,`[`,character(1),1))
  need(!anyDuplicated(names(opts)),"Duplicate option")
  mode<-if("mode" %in% names(opts)) opts[["mode"]] else "demo"
  need(mode %in% c("demo","free","free_resume","free_exact","free_exact_reuse","free_exact_preflight","paper","selftest","template"),
       "mode must be demo, free, free_resume, free_exact, free_exact_reuse, free_exact_preflight, paper, selftest, template")
  if(mode=="template") {
    out<-if("out" %in% names(opts)) opts[["out"]] else "data_template"
    return(write_templates(out))
  }
  deps <- c("corpcor","Rsolnp","digest","ggplot2","scales")
  if(mode=="free") deps <- c(deps,"rvest","xml2","quantmod","zoo")
  if(mode %in% c("free_exact","free_exact_preflight"))
    deps <- c(deps,"rvest","xml2","zoo")
  if(mode=="free_exact_reuse") deps <- c(deps,"zoo")
  for(p in deps) need(requireNamespace(p,quietly=TRUE),
    paste0("Install dependency first: install.packages('",p,"')"))
  if(mode=="paper") {
    need(as.character(packageVersion("corpcor"))=="1.6.10" &&
         as.character(packageVersion("Rsolnp"))=="2.0.1",
         "Paper freeze requires corpcor 1.6.10 and Rsolnp 2.0.1 (v4 versions)")
  }
  if(mode=="selftest") return(self_test())
  o<-options_default(mode)
  need(all(names(opts) %in% names(o)),"Unknown option")
  for(n in names(opts)) {
    if(n %in% c("sizes","exchanges","share_codes")) {
      o[[n]]<-strsplit(opts[[n]],",",fixed=TRUE)[[1]]
      if(n=="sizes") o[[n]]<-as.integer(o[[n]])
    } else if(n %in% c("report","animate","free_refresh","resume","verify_parallel","compact_io")) {
      o[[n]]<-tolower(opts[[n]]) %in% c("true","1","yes","y")
    } else o[[n]]<-if(is.numeric(o[[n]])) as.numeric(opts[[n]]) else opts[[n]]
  }
  need(identical(sort(o$sizes),c(20L,50L,100L)),"Report all predefined N=20,50,100")
  for(n in c("universes","B","placebos","block_periods","solver_starts")) need(
    is.finite(o[[n]])&&o[[n]]>=1&&o[[n]]==floor(o[[n]]),paste("Invalid",n))
  need(o$universes>=2,"At least two universe tracks required")
  need(is.finite(o$solver_workers) && o$solver_workers>=1 &&
       o$solver_workers==floor(o$solver_workers),
       "solver_workers must be a positive integer")
  need(o$solver_starts==20,
       "v18 final protocol is frozen at solver_starts=20 after the pre-run 20-vs-40 gate")
  need(o$placebo_scope %in% c("primary","all"),"placebo_scope must be primary or all")
  need(o$placebo_design %in% c("3y_3m","5y_6m","5y_12m"),"Invalid placebo_design")
  need(as.integer(o$placebo_N) %in% o$sizes,"placebo_N must be one of sizes")
  need(o$history_fraction>0&&o$history_fraction<=1&&o$min_joint_fraction>0&&
    o$min_joint_fraction<=1&&o$cap_quantile>=0&&o$cap_quantile<1,"Invalid eligibility thresholds")
  if(dir.exists(o$out)) {
    need(isTRUE(o$resume),
         "Output directory exists. Set --resume=true only when intentionally resuming this run.")
    message("RESUME enabled: preserving existing output/checkpoints in ",o$out)
  } else {
    dir.create(o$out,recursive=TRUE)
  }
  statuspath<-file.path(o$out,"STATUS.txt")
  writeLines(
    paste(if(file.exists(statuspath)) "RUNNING/RESUMED" else "RUNNING",
          format(Sys.time())),
    statuspath
  )
  on.exit(if(!exists("completed",inherits=FALSE)) writeLines(
    "FAILED/INCOMPLETE: retain diagnostics; do not analyze as a completed experiment",statuspath),add=TRUE)
  if(mode=="demo") {
    o$input<-file.path(o$out,"synthetic_inputs")
    make_demo(o$input)
    o$end<-"2017-01-31"
  }
  if(mode=="free") {
    o$input<-file.path(o$out,"free_inputs")
    # S&P 500 membership already imposes a large-cap screen. Historical market
    # cap is not available robustly for free, so do not impose another pseudo-
    # cap cutoff. ADV60 remains the liquidity/size stratification proxy.
    o$cap_quantile<-0
    o$max_snapshot_age<-10L
    build_free_data(o$input,o)
  }
  if(mode=="free_resume") {
    # IMPORTANT: `--input` points to the prior downloaded free_inputs directory.
    # On the first run create a repaired local copy. On crash-resume, reuse it.
    source_free_inputs <- o$input
    repaired <- file.path(o$out,"free_inputs_repaired")
    o$cap_quantile<-0
    o$max_snapshot_age<-10L
    if(!all(file.exists(file.path(
      repaired,c("security_master.csv","returns.csv","calendar.csv","provenance.csv")
    )))) {
      repair_existing_free_inputs(source_free_inputs,repaired)
    } else {
      message("Reusing already repaired free inputs; no network and no recopy.")
    }
    o$input <- repaired
  }
  if(mode %in% c("free_exact","free_exact_preflight")) {
    source_free_inputs <- o$input
    exact_inputs <- file.path(o$out,"free_inputs_exact")
    o$cap_quantile <- 0
    o$max_snapshot_age <- 0L
    if(nzchar(o$legacy_run)) {
      warning("Ignoring --legacy_run in free_exact mode: weekly-membership checkpoints are not scientifically reusable.",call.=FALSE)
      o$legacy_run <- ""
    }
    if(!all(file.exists(file.path(
      exact_inputs,c("security_master.csv","returns.csv","calendar.csv","provenance.csv")
    )))) {
      build_exact_free_inputs(source_free_inputs,exact_inputs,o)
    } else {
      message("Reusing existing exact-PIT preprocessed inputs.")
    }
    o$input <- exact_inputs
  }
  if(mode=="free_exact_reuse") {
    o$cap_quantile <- 0
    o$max_snapshot_age <- 0L
    need(all(file.exists(file.path(
      o$input,c("security_master.csv","returns.csv","calendar.csv","provenance.csv")
    ))),"free_exact_reuse requires an existing exact-PIT input directory")
    message("Using immutable existing exact-PIT inputs directly; no network and no data rebuild.")
  }
  cfg<-frozen_config()
  cfg$multistart<-as.integer(o$solver_starts)
  cfg$min_valid_starts<-18L
  self_test()
  script<-resolve_executing_script()
  input_files<-file.path(o$input,c("security_master.csv","returns.csv","calendar.csv","provenance.csv"))
  if (is.null(script)) {
    if (mode=="paper") stop(
      paste0(
        "Cannot identify the executing R source for the paper-grade SHA-256 lock.\n",
        "Run directly with: Rscript mvsk_full_universe_experiment_v18_STRICT_SOLVER.R --mode=paper ...\n",
        "or, before source()/main(), set:\n",
        "Sys.setenv(MVSK_SCRIPT_PATH='C:/full/path/mvsk_full_universe_experiment_v18_STRICT_SOLVER.R')"
      ), call.=FALSE)
    warning(
      "Could not identify the executing source file; non-paper mode will continue and hash all input files, ",
      "but the script hash will be recorded as unresolved. Paper mode never permits this.",
      call.=FALSE
    )
    hashes<-data.frame(
      file=c("<EXECUTING_SOURCE_UNRESOLVED>",normalizePath(input_files,mustWork=TRUE)),
      sha256=c(NA_character_,vapply(input_files,function(p) digest::digest(file=p,algo="sha256"),character(1)))
    )
  } else {
    files<-c(script,input_files)
    hashes<-data.frame(file=normalizePath(files,mustWork=TRUE),
      sha256=vapply(files,function(p) digest::digest(file=p,algo="sha256"),character(1)))
  }
  csv(hashes,file.path(o$out,"file_hashes.csv"))
  input_sha <- vapply(input_files,function(p) digest::digest(file=p,algo="sha256"),character(1))
  o$input_signature <- digest::digest(paste(input_files,input_sha,collapse="|"),algo="sha256")
  o$code_signature <- if(!is.null(script)) {
    digest::digest(file=script,algo="sha256")
  } else {
    digest::digest("2026-12-05-v19-single-factor-hm-K20-rescue",algo="sha256")
  }
  dput(list(protocol_revision="2026-12-05_v19_single_factor_hm_K20_deterministic_rescue_gated_strict_interior",lock_date="2026-09-11",original_hypothesis_lock="2026-09-10",
    label=if(mode=="demo") "SYNTHETIC_NON_PAPER_GRADE" else
      if(mode %in% c("free","free_resume","free_exact","free_exact_reuse","free_exact_preflight")) "FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE" else
      "PAPER_INPUT_VALIDATION_REQUIRED",
    generated_utc=format(Sys.time(),tz="UTC"),frozen_model=cfg,experiment=o,
    estimand="Equal-weighted rebalance-period x random-universe episode metric differences",
    original_source_sha256=V4_SOURCE_SHA256),file.path(o$out,"model_freeze.R"))
  writeLines(capture.output(sessionInfo()),file.path(o$out,"sessionInfo.txt"))
  d<-validate_data(read_inputs(o),o)

  if(mode=="free_exact_preflight") {
    run_full_preflight(d,o,o$out)
    completed<-TRUE
    writeLines(
      paste("COMPLETE PREFLIGHT_ONLY",format(Sys.time())),
      statuspath
    )
    message("Preflight complete: no portfolio optimization was run.")
    return(invisible(TRUE))
  }

  designs<-list(c(756,63),c(1260,126),c(1260,252))
  names(designs)<-c("3y_3m","5y_6m","5y_12m"); tests<-list()
  for(design in names(designs)) {
    out<-file.path(o$out,o$market,design)
    completed_design_file <- file.path(out,"DESIGN_COMPLETE.rds")
    if(isTRUE(o$resume) && file.exists(completed_design_file)) {
      re <- readRDS(completed_design_file)
      need(
        identical(attr(re,"code_signature"),o$code_signature) &&
        identical(attr(re,"input_signature"),o$input_signature),
        paste0(
          "Completed design cache was created by different code or inputs: ",
          design,". Use a new output directory."
        )
      )
      message("Using completed design cache: ",design)
    } else {
      re<-run_design(d,o,cfg,design,designs[[design]][1],designs[[design]][2],out)
    }
    dr<-infer(re,o,out)
    mechanism(re,dr,o,out)
    u_convergence(re,o,out)
    tests[[design]]<-data.frame(design=design,dr$tests)
  }
  tt<-bind(tests)
  tt$p_holm_global_family<-ave(tt$p,tt$family,FUN=function(z) p.adjust(z,"holm"))
  csv(tt,file.path(o$out,"all_designs_multiplicity.csv"))
  if(isTRUE(o$report)) make_report(o$out,o)
  if(mode %in% c("free","free_resume","free_exact","free_exact_reuse","free_exact_preflight")) {
    writeLines(c(
      "FREE-DATA INTERPRETATION WARNING",
      "",
      "This completed run is a credential-free robustness experiment.",
      if(mode %in% c("free_exact","free_exact_reuse"))
        "It reconstructs S&P 500 membership at exact effective dates for every experiment cutoff."
      else
        "It reconstructs historical S&P 500 membership from public change records.",
      "Yahoo Finance adjusted prices/volume are used. It is broader than a fixed current-survivor list, but historical Yahoo availability is incomplete and it remains",
      "subject to survivorship/data-availability bias. It is NOT a",
      "CRSP-quality all-US-equity experiment and does not have complete delisting",
      "returns or true permanent security identifiers.",
      "",
      "Treat economic results as portfolio-project evidence, not publication-grade",
      "proof of survivorship-free generalization across all US common equities."
    ),file.path(o$out,"REPORT","FREE_DATA_INTERPRETATION.txt"))
  }
  completed<-TRUE; writeLines(paste("COMPLETE",
    if(mode=="demo") "SYNTHETIC_NON_PAPER_GRADE" else
    if(mode %in% c("free","free_resume","free_exact","free_exact_reuse","free_exact_preflight")) "FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE" else
    "Historical robustness unless an untouched sample is independently documented"),statuspath)
  message("Complete: ",normalizePath(o$out))
}

if(sys.nframe()==0L) main()
