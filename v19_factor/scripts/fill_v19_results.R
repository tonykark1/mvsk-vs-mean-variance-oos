# Finish-day script for v19. Copies the evidence into v19_factor/results/ and writes
# v19_factor/README.md from v19_factor/README_TEMPLATE.md, filling every {{TOKEN}}.
# Run from the repo root once v19 has finished and 05_compare_v19_v18.R has been rerun:
#   Rscript v19_factor/scripts/fill_v19_results.R --v19=<mvsk_v19_FINAL_FACTOR> \
#     --v18=<mvsk_v18_FINAL_RESCUE> --gate=<mvsk_v19_SOLVER_GATE_20v40> \
#     --pilot=<mvsk_v19_SMOKE_K20/PILOT_GATE> --compare=<mvsk_v19_COMPARE_V18> [--allow_incomplete=true]
args <- commandArgs(trailingOnly = TRUE)
kv <- setNames(sub("^--[^=]+=", "", args), sub("^--([^=]+)=.*", "\\1", args))
g <- function(k, d = NULL) if (k %in% names(kv)) kv[[k]] else d
v19 <- g("v19"); v18 <- g("v18"); gate <- g("gate"); pilot <- g("pilot"); cmp <- g("compare")
allow_incomplete <- tolower(g("allow_incomplete", "false")) == "true"
status <- paste(readLines(file.path(v19, "STATUS.txt"), warn = FALSE), collapse = " ")
complete <- grepl("COMPLETE", status) && !grepl("FAILED", status)
if (!complete && !allow_incomplete) stop("v19 run is not COMPLETE: ", status)
dst <- "v19_factor/results"; dir.create(dst, recursive = TRUE, showWarnings = FALSE)

# ---- copy evidence (small files only) ----
cp <- function(from, to) { dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(from)) invisible(file.copy(from, to, overwrite = TRUE)) else message("missing: ", from) }
for (f in list.files(file.path(v19, "REPORT", "tables"), full.names = TRUE)) cp(f, file.path(dst, "report/tables", basename(f)))
for (f in list.files(file.path(v19, "REPORT", "figures"), pattern = "\\.png$", full.names = TRUE)) cp(f, file.path(dst, "report/figures", basename(f)))
cp(file.path(v19, "REPORT", "NONTECHNICAL_SUMMARY.md"), file.path(dst, "report/NONTECHNICAL_SUMMARY.md"))
for (f in c("FINAL_AUDIT.txt", list.files(file.path(v19, "FINAL_AUDIT"), pattern = "\\.csv$")))
  cp(file.path(v19, "FINAL_AUDIT", f), file.path(dst, "audit", f))
for (f in c("all_designs_multiplicity.csv", "model_freeze.R", "sessionInfo.txt", "file_hashes.csv")) cp(file.path(v19, f), file.path(dst, "audit", f))
for (f in c("SOLVER_GATE_STATUS.txt", "SOLVER_GATES.csv", "FINAL_NUMERICAL_PROTOCOL.txt")) cp(file.path(gate, f), file.path(dst, "gates/solver_gate_20v40", f))
cp(file.path(pilot, "PILOT_GATE_STATUS.txt"), file.path(dst, "gates/pilot_gate/PILOT_GATE_STATUS.txt"))
for (f in list.files(cmp, full.names = TRUE)) cp(f, file.path(dst, "secondary_vs_v18", basename(f)))
big <- list.files(dst, recursive = TRUE, full.names = TRUE); big <- big[file.size(big) > 5e6]
if (length(big)) warning("files over 5 MB copied, check before committing: ", paste(big, collapse = ", "))

# ---- numbers ----
t2 <- read.csv(file.path(v19, "REPORT/tables/Table_2_primary_MVSK_vs_MV.csv"))
o2 <- read.csv(file.path(v18, "REPORT/tables/Table_2_primary_MVSK_vs_MV.csv"))
lab <- c("3y_3m" = "3y train / 3m hold", "5y_6m" = "5y train / 6m hold", "5y_12m" = "5y train / 12m hold")
pp <- function(x) sprintf("%+.2f pp", 100 * x); sh <- function(x) sprintf("%+.3f", x)
pv <- function(p) if (p < 0.001) "<0.001" else if (p < 0.1) sprintf("%.3f", p) else sprintf("%.2f", p)
bold <- function(s, p) if (p < 0.05) paste0("**", s, "**") else s
cell <- function(t, d, n, m) t[t$design == d & t$N == n & t$metric == m, ]
rows <- c("| Design | N | Return | p_global | Sharpe | p_global | Drawdown | p_global | v18 drawdown |", "|---|---|---|---|---|---|---|---|---|")
for (d in names(lab)) for (n in c(20, 50, 100)) {
  r <- cell(t2, d, n, "Return"); s <- cell(t2, d, n, "Sharpe"); w <- cell(t2, d, n, "DrawdownProtection"); w0 <- cell(o2, d, n, "DrawdownProtection")
  if (!nrow(r)) next
  rows <- c(rows, sprintf("| %s | %d | %s | %s | %s | %s | %s | %s | %s |", lab[[d]], n,
    bold(pp(r$estimate), r$p_holm_global_family), bold(pv(r$p_holm_global_family), r$p_holm_global_family),
    bold(sh(s$estimate), s$p_holm_global_family), bold(pv(s$p_holm_global_family), s$p_holm_global_family),
    bold(pp(w$estimate), w$p_holm_global_family), bold(pv(w$p_holm_global_family), w$p_holm_global_family),
    pp(w0$estimate)))
}
sig <- t2[t2$p_holm_global_family < 0.05, ]
sig_txt <- if (!nrow(sig)) "none of the 27 primary tests is significant after global Holm adjustment" else
  paste(sprintf("%s, N = %d, %s (%s, p_global = %s)", lab[sig$design], sig$N, sub("DrawdownProtection", "drawdown", sig$metric),
                ifelse(sig$metric == "Sharpe", sh(sig$estimate), pp(sig$estimate)), sapply(sig$p_holm_global_family, pv)), collapse = "; ")
cnt <- function(m, f) sum(f(t2$estimate[t2$metric == m]))

pl <- read.csv(file.path(v19, "REPORT/tables/Table_4_information_placebo.csv"))
pl_rows <- c("| Metric | Real − mean placebo | 95% interval | p | p_holm |", "|---|---|---|---|---|")
for (i in seq_len(nrow(pl))) { f <- if (pl$metric[i] == "Sharpe") sh else pp
  pl_rows <- c(pl_rows, sprintf("| %s | %s | [%s, %s] | %s | %s |", sub("DrawdownProtection", "Drawdown", pl$metric[i]),
    f(pl$actual_minus_mean_placebo[i]), f(pl$lo[i]), f(pl$hi[i]), pv(pl$p[i]), pv(pl$p_holm[i]))) }

sc <- read.csv(file.path(cmp, "secondary_factor_vs_sample.csv"))
sc_rows <- c("| Design | N | Metric | Factor − sample | 95% interval | p_holm | Episode correlation |", "|---|---|---|---|---|---|---|")
for (i in seq_len(nrow(sc))) { f <- if (sc$metric[i] == "Sharpe") sh else pp
  sc_rows <- c(sc_rows, sprintf("| %s | %d | %s | %s | [%s, %s] | %s | %.2f |", lab[[sc$design[i]]], sc$N[i],
    sub("DrawdownProtection", "Drawdown", sc$metric[i]), bold(f(sc$factor_minus_sample[i]), sc$p_holm[i]),
    f(sc$lo[i]), f(sc$hi[i]), bold(pv(sc$p_holm[i]), sc$p_holm[i]), sc$episode_correlation[i])) }
sc_sig <- sc[sc$p_holm < 0.05, ]
sc_txt <- if (!nrow(sc_sig)) "no difference between the factor and sample estimators survives Holm adjustment" else
  paste(sprintf("%s, N = %d, %s (%s)", lab[sc_sig$design], sc_sig$N, sub("DrawdownProtection", "drawdown", sc_sig$metric),
                ifelse(sc_sig$metric == "Sharpe", sh(sc_sig$factor_minus_sample), pp(sc_sig$factor_minus_sample))), collapse = "; ")
pc <- read.csv(file.path(cmp, "pairing_checks.csv"))

sa <- do.call(rbind, lapply(names(lab), function(d) { f <- file.path(v19, "US", d, "solver_start_audit_summary.csv"); if (file.exists(f)) read.csv(f) }))
gs <- paste(readLines(file.path(gate, "SOLVER_GATE_STATUS.txt"), warn = FALSE), collapse = "\n")
num <- function(rx) { m <- regmatches(gs, regexpr(rx, gs, perl = TRUE)); if (!length(m)) NA else as.numeric(sub("^.*[ =]", "", m)) }
au <- readLines(file.path(v19, "FINAL_AUDIT/FINAL_AUDIT.txt"), warn = FALSE)
sci <- function(x) { e <- floor(log10(abs(x))); sprintf("%.1f \u00d7 10<sup>%d</sup>", x / 10^e, e) }

tok <- list(
  GENERATED = format(Sys.Date()), RUN_STATUS = status,
  MAIN_TABLE = paste(rows, collapse = "\n"),
  RETURN_WINS = cnt("Return", function(x) x > 0), SHARPE_WINS = cnt("Sharpe", function(x) x > 0),
  DD_WORSE = cnt("DrawdownProtection", function(x) x < 0), N_CELLS = sum(t2$metric == "Return"),
  SIG_LIST = sig_txt, PLACEBO_TABLE = paste(pl_rows, collapse = "\n"),
  SECONDARY_TABLE = paste(sc_rows, collapse = "\n"), SECONDARY_SIG = sc_txt,
  PAIRED_EPISODES = format(sum(pc$episodes), big.mark = ","), PAIRING_PASS = if (all(pc$pass)) "pass" else "FAIL",
  TOTAL_FITS = format(nrow(sa), big.mark = ","), RESCUED_FITS = sum(sa$rescued_starts > 0),
  MIN_VALID = min(sa$converged_starts), MAX_SUM_ERR = sci(max(sa$max_sum_error)),
  GATE_GAP = sci(num("max gap=\\s*[0-9.eE+-]+")), QP_GAP = sci(num("max QP gain\\s*[0-9.eE+-]+")),
  AUDIT_VERDICT = sub("CRITICAL VERDICT: ", "", grep("CRITICAL VERDICT", au, value = TRUE)[1]))
for (pair in list(c("v19_factor/README_TEMPLATE.md", "v19_factor/README.md"),
                  c("v19_factor/ROOT_SECTION_TEMPLATE.md", "v19_factor/ROOT_SECTION_FILLED.md"))) {
  txt <- paste(readLines(pair[1], warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  for (k in names(tok)) txt <- gsub(paste0("{{", k, "}}"), as.character(tok[[k]]), txt, fixed = TRUE)
  left <- regmatches(txt, gregexpr("\\{\\{[A-Z_]+\\}\\}", txt))[[1]]
  if (length(left)) stop("unfilled tokens in ", pair[1], ": ", paste(unique(left), collapse = ", "))
  con <- file(pair[2], "w", encoding = "UTF-8"); writeLines(txt, con); close(con)
}
cat("Wrote v19_factor/README.md and v19_factor/ROOT_SECTION_FILLED.md (paste into the root README)\n"); cat("Significant primary tests:", sig_txt, "\n"); cat("Secondary:", sc_txt, "\n")
cat("Now write the [WRITE] paragraphs by hand.\n")
