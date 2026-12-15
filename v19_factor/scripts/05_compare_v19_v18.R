# Secondary, exploratory comparison from FROZEN_SPEC_v19.md:
#   MVSK_factor (v19) - MVSK_sample (v18) on the identical episodes.
# Both runs report every model as a delta vs MV on the same universes. MV does not use
# higher moments, so it is the same portfolio in both runs (checked below). Hence
#   delta_v19(MVSK) - delta_v18(MVSK) = MVSK_factor - MVSK_sample, episode by episode.
# Inference reuses the v19 run's own bootstrap draws (time blocks x whole universes),
# so the resampling matches the primary tests. Holm is applied across all available tests.
#
# Rscript 05_compare_v19_v18.R --v19=<mvsk_v19_FINAL_FACTOR> --v18=<mvsk_v18_FINAL_RESCUE> --out=<folder>
args <- commandArgs(trailingOnly = TRUE)
kv <- setNames(sub("^--[^=]+=", "", args), sub("^--([^=]+)=.*", "\\1", args))
v19 <- kv[["v19"]]; v18 <- kv[["v18"]]; out <- kv[["out"]]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
designs <- c("3y_3m", "5y_6m", "5y_12m"); metrics <- c("Return", "Sharpe", "DrawdownProtection")
key <- c("design", "period", "N", "universe")
tests <- list(); checks <- list(); desc <- list()

for (d in designs) {
  f19 <- file.path(v19, "US", d); f18 <- file.path(v18, "US", d)
  if (!file.exists(file.path(f19, "DESIGN_COMPLETE.rds")) || !file.exists(file.path(f19, "bootstrap_draws.rds"))) {
    message("skip ", d, ": v19 design not complete"); next }
  a <- read.csv(file.path(f19, "paired_episode_deltas.csv")); b <- read.csv(file.path(f18, "paired_episode_deltas.csv"))
  # Pairing check 1: identical episode keys. Pairing check 2: models that ignore
  # higher moments (EW, and therefore the MV baseline) give identical deltas.
  ka <- unique(a[key]); kb <- unique(b[key])
  same_keys <- nrow(ka) == nrow(kb) && nrow(merge(ka, kb)) == nrow(ka)
  ew <- merge(a[a$model == "EW", c(key, metrics)], b[b$model == "EW", c(key, metrics)], by = key)
  ew_gap <- max(abs(as.matrix(ew[paste0(metrics, ".x")]) - as.matrix(ew[paste0(metrics, ".y")])))
  checks[[d]] <- data.frame(design = d, episodes = nrow(ka), same_episode_keys = same_keys,
                            ew_delta_max_abs_gap = ew_gap, pass = same_keys && ew_gap < 1e-10)
  if (!checks[[d]]$pass) stop("Pairing check failed for ", d, ": episodes do not pair one-to-one")

  m <- merge(a[a$model == "MVSK_EMP_XI2", c(key, metrics)], b[b$model == "MVSK_EMP_XI2", c(key, metrics)], by = key,
             suffixes = c(".v19", ".v18"))
  dr <- readRDS(file.path(f19, "bootstrap_draws.rds")); K <- max(m$period); J <- max(m$universe)
  B <- length(dr$time_draws)
  for (N in sort(unique(m$N))) for (met in metrics) {
    z <- m[m$N == N, ]; diff <- z[[paste0(met, ".v19")]] - z[[paste0(met, ".v18")]]
    mat <- matrix(NA_real_, K, J); mat[cbind(z$period, z$universe)] <- diff
    stopifnot(all(is.finite(mat)))
    obs <- mean(mat)
    bs <- vapply(seq_len(B), function(i) mean(mat[dr$time_draws[[i]], dr$universe_draws[[i]], drop = FALSE]), numeric(1))
    tests[[length(tests) + 1]] <- data.frame(design = d, N = N, metric = met,
      v19_factor_minus_mv = mean(z[[paste0(met, ".v19")]]), v18_sample_minus_mv = mean(z[[paste0(met, ".v18")]]),
      factor_minus_sample = obs, lo = unname(quantile(bs, .025)), hi = unname(quantile(bs, .975)),
      factor_beats_sample_share = mean(diff > 0), episode_correlation = cor(z[[paste0(met, ".v19")]], z[[paste0(met, ".v18")]]),
      p = (1 + sum(abs(bs - obs) >= abs(obs))) / (B + 1), periods = K, universes = J, B = B)
  }
}
if (!length(tests)) stop("No completed v19 design found")
tab <- do.call(rbind, tests); tab$p_holm <- p.adjust(tab$p, "holm")
chk <- do.call(rbind, checks)
write.csv(tab, file.path(out, "secondary_factor_vs_sample.csv"), row.names = FALSE)
write.csv(chk, file.path(out, "pairing_checks.csv"), row.names = FALSE)
writeLines(c("SECONDARY (exploratory): MVSK_factor (v19) - MVSK_sample (v18), identical episodes",
  paste("Designs included:", paste(chk$design, collapse = ", ")),
  paste("Tests:", nrow(tab), " Holm across these tests"),
  if (nrow(chk) < 3) "INCOMPLETE: not all designs finished; rerun when v19 completes" else "All 3 designs included",
  paste("Generated", format(Sys.time()))), file.path(out, "STATUS.txt"))
print(chk); print(format(tab[c("design","N","metric","factor_minus_sample","lo","hi","p","p_holm","episode_correlation")], digits = 3))
