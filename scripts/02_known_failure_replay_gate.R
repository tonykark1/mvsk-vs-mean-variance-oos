#!/usr/bin/env Rscript
options(stringsAsFactors=FALSE)

parse_args <- function() {
  a <- commandArgs(trailingOnly=TRUE); out <- list()
  for(x in a) {
    z <- strsplit(sub('^--','',x),'=',fixed=TRUE)[[1]]
    if(length(z)!=2) stop('Arguments must be --key=value',call.=FALSE)
    out[[z[1]]] <- z[2]
  }
  out
}
A <- parse_args()
getarg <- function(n,d) if(n %in% names(A)) A[[n]] else d

project <- normalizePath(getarg('project','C:/Users/tonyk/Desktop/work/gemi'),winslash='/',mustWork=TRUE)
package_arg <- getarg('package','')
if(!nzchar(package_arg)) stop('--package=<unzipped package directory> is required',call.=FALSE)
package <- normalizePath(package_arg,winslash='/',mustWork=TRUE)
source_file <- normalizePath(getarg('source',file.path(package,'scripts','mvsk_full_universe_experiment_v18_STRICT_SOLVER.R')),winslash='/',mustWork=TRUE)
v17_root <- normalizePath(getarg('v17',file.path(project,'mvsk_v17_FINAL')),winslash='/',mustWork=TRUE)
out <- getarg('out',file.path(project,'mvsk_v18_KNOWN_FAILURE_REPLAY_RESCUE'))
workers <- as.integer(getarg('workers','8'))
dir.create(out,recursive=TRUE,showWarnings=FALSE)

for(p in c('Rsolnp','corpcor','digest')) if(!requireNamespace(p,quietly=TRUE))
  stop('Install required package: ',p,call.=FALSE)

source(source_file,local=.GlobalEnv)

freeze <- dget(file.path(v17_root,'model_freeze.R'))
o <- freeze$experiment
o$out <- v17_root
if(!dir.exists(o$input)) o$input <- file.path(v17_root,'free_inputs_exact')
d <- validate_data(read_inputs(o),o)

# Economic model is inherited from v17. Only numerical rescue fields are changed.
base_cfg <- freeze$frozen_model
rescue_cfg <- frozen_config()
base_cfg$solver_rescue_enabled <- TRUE
base_cfg$solver_rescue_returned_mix <- rescue_cfg$solver_rescue_returned_mix
base_cfg$solver_rescue_start_mix <- rescue_cfg$solver_rescue_start_mix
base_cfg$min_valid_starts <- 18L

cfg20 <- base_cfg; cfg20$multistart <- 20L
cfg40 <- base_cfg; cfg40$multistart <- 40L; cfg40$min_valid_starts <- 36L

# The prior full run printed 245/13800 then failed before the next progress line.
# Progress is printed every 5 episodes, so the failing universe must be U=46..50
# in 3y_3m, period 1, N=100. Replay those exact deterministic episode/model
# combinations until the original <18/20 primary-convergence case is found.
design <- '3y_3m'; period <- 1L; N <- 100L; candidate_U <- 46:50
train <- 756L; hold <- 63L
first <- which(d$c$date>=as.Date(o$start) & seq_len(nrow(d$c))>train)[1]
last <- max(which(d$c$date<=as.Date(o$end)))
starts_ix <- seq(first,last,by=hold); starts_ix <- starts_ix[starts_ix+hold-1L<=last]
a <- starts_ix[period]
date <- as.character(d$c$date[a])
ix <- seq.int(a-train,a-1L)

# v17 checkpoint gives the exact persistent universe IDs. At period 1 there is
# no previous portfolio state, so replay does not depend on v17 optimized weights.
task_index <- function(period,N,U)
  (period-1L)*length(o$sizes)*as.integer(o$universes)+(match(N,as.integer(o$sizes))-1L)*as.integer(o$universes)+U
checkpoint <- function(U) file.path(
  v17_root,o$market,design,'checkpoints','episodes',
  sprintf('%07d_%s.rds',task_index(period,N,U),paste(date,N,U,sep='_'))
)

models <- data.frame(
  model=c('MV','MVS_EMP_XI2','MVK_EMP_XI2','MVSK_EMP_XI2'),
  xi=c(0,2,2,2),
  hm_mode=c('none','skew_only','kurt_only','full'),
  stringsAsFactors=FALSE
)

cl <- make_solver_cluster(min(workers,8L,parallel::detectCores(logical=FALSE)))
on.exit(if(!is.null(cl)) try(parallel::stopCluster(cl),silent=TRUE),add=TRUE)
verify_parallel_solver(cl,cfg20)

rows <- list(); audits <- list(); found <- FALSE; hit <- NULL
for(U in candidate_U) {
  cp <- checkpoint(U)
  if(!file.exists(cp)) stop('Required v17 replay checkpoint missing: ',cp,call.=FALSE)
  z <- readRDS(cp); ids <- as.character(z$universe_ids)
  X <- d$R[ix,ids,drop=FALSE]; X <- X[complete.cases(X),,drop=FALSE]
  est <- make_empirical_estimator(X,cfg20)
  epseed <- seed_for(o$seed,o$market,design,date,N,U,'universe')
  s20 <- make_optimizer_starts(N,cfg20,seed=seed_for(epseed,'optimizer'))
  s40 <- make_optimizer_starts(N,cfg40,seed=seed_for(epseed,'optimizer'))
  prefix_ok <- all(vapply(seq_len(20L),function(k) max(abs(s20[[k]]-s40[[k]]))<=1e-15,logical(1)))

  for(ii in seq_len(nrow(models))) {
    m <- models$model[ii]; xi <- models$xi[ii]; hm <- models$hm_mode[ii]
    message('[KNOWN FAILURE REPLAY] U=',U,' model=',m)
    f20 <- optimize_with_estimator(est,xi,cfg20,prev_w=NULL,liquidation_weight=0,
                                   tickers=ids,hm_mode=hm,starts=s20,solver_cluster=cl)
    sa <- f20$solver_audit
    primary_valid <- sum(sa$primary_valid_competitor %in% TRUE)
    final_valid <- sum(sa$valid_competitor %in% TRUE)
    rescued <- sum(sa$rescue_used %in% TRUE)
    audits[[length(audits)+1L]] <- transform(sa,U=U,model=m,K=20L)

    rr <- data.frame(
      U=U,model=m,primary_valid_20=primary_valid,final_valid_20=final_valid,
      rescued_starts=rescued,utility_20=f20$utility,best_start_20=f20$best_start,
      prefix_identity=prefix_ok,utility_40=NA_real_,final_valid_40=NA_integer_,
      gap_40_minus_20=NA_real_,material_miss=NA,stringsAsFactors=FALSE
    )

    if(primary_valid < 18L) {
      # This is the exact failure class that stopped the old full run. Validate
      # the repaired K=20 result against a K=40 reference before authorizing full.
      f40 <- optimize_with_estimator(est,xi,cfg40,prev_w=NULL,liquidation_weight=0,
                                     tickers=ids,hm_mode=hm,starts=s40,solver_cluster=cl)
      sa40 <- f40$solver_audit
      audits[[length(audits)+1L]] <- transform(sa40,U=U,model=m,K=40L)
      gap <- f40$utility-f20$utility
      rr$utility_40 <- f40$utility
      rr$final_valid_40 <- sum(sa40$valid_competitor %in% TRUE)
      rr$gap_40_minus_20 <- gap
      rr$material_miss <- is.finite(gap) && gap > 1e-5
      rows[[length(rows)+1L]] <- rr
      found <- TRUE; hit <- rr
      break
    }

    rows[[length(rows)+1L]] <- rr
  }
  if(found) break
}

R <- do.call(rbind,rows)
AUS <- do.call(rbind,audits)
write.csv(R,file.path(out,'KNOWN_FAILURE_REPLAY_SUMMARY.csv'),row.names=FALSE)
write.csv(AUS,file.path(out,'KNOWN_FAILURE_REPLAY_PER_START.csv'),row.names=FALSE)

if(found) {
  gates <- data.frame(
    gate=c(
      'reproduced the prior <18/20 primary-convergence failure class',
      'deterministic rescue restored at least 18/20 valid starts',
      'at least one failed primary start was actually rescued',
      '20-start production is exact prefix of 40-start reference',
      '40-start reference retains at least 36/40 valid starts',
      'best-of-40 does not materially beat repaired best-of-20',
      'selected repaired production solution has convergence 0'
    ),
    pass=c(
      hit$primary_valid_20 < 18L,
      hit$final_valid_20 >= 18L,
      hit$rescued_starts >= 1L,
      isTRUE(hit$prefix_identity),
      hit$final_valid_40 >= 36L,
      is.finite(hit$gap_40_minus_20) && hit$gap_40_minus_20 <= 1e-5,
      AUS$convergence[AUS$U==hit$U & AUS$model==hit$model & AUS$K==20L & AUS$start==hit$best_start_20][1] == 0L
    ),
    detail=c(
      paste('U=',hit$U,'model=',hit$model,'primary=',hit$primary_valid_20,'/20'),
      paste('final=',hit$final_valid_20,'/20'),
      paste('rescued=',hit$rescued_starts),
      as.character(hit$prefix_identity),
      paste('final=',hit$final_valid_40,'/40'),
      paste('gap=',format(hit$gap_40_minus_20,scientific=TRUE)),
      paste('best_start=',hit$best_start_20)
    ),stringsAsFactors=FALSE
  )
} else {
  gates <- data.frame(
    gate='reproduced the prior <18/20 primary-convergence failure class',
    pass=FALSE,
    detail='No primary <18/20 case found in U=46..50; do not authorize full run until replay target is resolved.',
    stringsAsFactors=FALSE
  )
}
write.csv(gates,file.path(out,'KNOWN_FAILURE_REPLAY_GATES.csv'),row.names=FALSE)
verdict <- if(all(gates$pass)) 'PASS' else 'FAIL'
writeLines(c(
  'MVSK v18 KNOWN-FAILURE REPLAY / DETERMINISTIC-RESCUE GATE',
  paste('VERDICT:',verdict),'',
  apply(gates,1,function(x)paste(if(as.logical(x[['pass']]))'[PASS]'else'[FAIL]',x[['gate']],'-',x[['detail']])),
  '',
  'This gate does not lower the 18/20 rule. It verifies that the exact failure class',
  'that stopped the previous full run is repaired by deterministic polishing within',
  'the same 20 start families, and that a 40-start reference does not reveal a',
  'materially better basin on the repaired episode.'
),file.path(out,'KNOWN_FAILURE_REPLAY_STATUS.txt'))
cat(readLines(file.path(out,'KNOWN_FAILURE_REPLAY_STATUS.txt')),sep='\n')
if(verdict!='PASS') quit(status=25L)
