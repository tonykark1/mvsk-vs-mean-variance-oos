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
source_file <- normalizePath(getarg('source',file.path(package,'scripts','mvsk_full_universe_experiment_v19_FACTOR.R')),winslash='/',mustWork=TRUE)
v17_root <- normalizePath(getarg('v17',file.path(project,'mvsk_v17_FINAL')),winslash='/',mustWork=TRUE)
challenge_file <- normalizePath(getarg('challenge',file.path(package,'validation_reference','selected_episodes.csv')),winslash='/',mustWork=TRUE)
prior_holdout_file <- normalizePath(getarg('prior_holdout',file.path(package,'validation_reference','prior_adaptive_holdout_episodes.csv')),winslash='/',mustWork=TRUE)
out <- getarg('out',file.path(project,'mvsk_v19_SOLVER_GATE_20v40'))
workers <- as.integer(getarg('workers','8'))
resume <- tolower(getarg('resume','true')) %in% c('true','1','yes','y')

if(dir.exists(out) && !resume) stop('Solver-gate output exists; set --resume=true or use a fresh --out=',call.=FALSE)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,'episode_cache'),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,'figures'),recursive=TRUE,showWarnings=FALSE)

for(p in c('Rsolnp','corpcor','digest','quadprog','ggplot2','scales'))
  if(!requireNamespace(p,quietly=TRUE)) stop('Install required package: ',p,call.=FALSE)

source(source_file,local=.GlobalEnv)

freeze <- dget(file.path(v17_root,'model_freeze.R'))
o <- freeze$experiment
o$out <- v17_root
if(!dir.exists(o$input)) o$input <- file.path(v17_root,'free_inputs_exact')
d <- validate_data(read_inputs(o),o)

cfg40 <- freeze$frozen_model
# Keep the v17 economic objective exactly fixed, but install the v18 deterministic
# rescue fields from the patched numerical protocol.
rescue_cfg <- frozen_config()
cfg40$solver_rescue_enabled <- TRUE
cfg40$solver_rescue_returned_mix <- rescue_cfg$solver_rescue_returned_mix
cfg40$solver_rescue_start_mix <- rescue_cfg$solver_rescue_start_mix
cfg40$hm_estimator <- rescue_cfg$hm_estimator  # v19 structured single-factor HM
cfg40$multistart <- 40L
# The gate itself measures the valid-start counts rather than letting the production
# 18/20 rule abort a 40-start reference before diagnostics can be written.
cfg40$min_valid_starts <- 1L
cfg20 <- cfg40
cfg20$multistart <- 20L

challenge <- read.csv(challenge_file,check.names=FALSE,stringsAsFactors=FALSE)
prior_holdout <- read.csv(prior_holdout_file,check.names=FALSE,stringsAsFactors=FALSE)
stopifnot(nrow(challenge)==20L,nrow(prior_holdout)==18L)

# ---------------------------------------------------------------------------
# PREDECLARED FINAL NUMERICAL PROTOCOL
# ---------------------------------------------------------------------------
PRODUCTION_K <- 20L
REFERENCE_K <- 40L
MIN_VALID_PROD <- 18L
MIN_VALID_REF <- 36L
MATERIAL_GAP <- 1e-5       # unchanged after the earlier 8-vs-20 and 12-vs-20 failures
BASIN_TOL <- 1e-6          # descriptive rediscovery neighborhood, not a pass/fail threshold
EXACTISH_TOL <- 1e-8       # descriptive only
LOCAL_TOL <- 1e-6
QP_TOL <- 1e-5
FRESH_PER_CELL <- 3L       # 3 x 3 horizons x 3 N values = 27 fresh episodes
K_GRID <- seq_len(REFERENCE_K)

writeLines(c(
  'MVSK v19 (single-factor HM) 20-vs-40 NUMERICAL GATE WITH DETERMINISTIC RESCUE (PREDECLARED)',
  '',
  paste('Production starts:',PRODUCTION_K),
  paste('Reference starts:',REFERENCE_K),
  paste('Fresh validation episodes:',FRESH_PER_CELL,'per design x N cell =',FRESH_PER_CELL*9L),
  paste('Minimum valid production starts:',MIN_VALID_PROD,'/',PRODUCTION_K),
  paste('Minimum valid reference starts:',MIN_VALID_REF,'/',REFERENCE_K),
  paste('Material best-of-40 minus best-of-20 utility threshold:',format(MATERIAL_GAP,scientific=TRUE)),
  paste('Descriptive basin rediscovery tolerance:',format(BASIN_TOL,scientific=TRUE)),
  paste('Local perturbation tolerance:',format(LOCAL_TOL,scientific=TRUE)),
  paste('MV-vs-QP tolerance:',format(QP_TOL,scientific=TRUE)),
  '',
  'Fresh-set rule:',
  '  * Exclude all 20 original challenge episodes and all 18 episodes used in the adaptive-start holdout.',
  '  * Deterministically sample 3 new episodes from every horizon x N cell.',
  '  * The first 20 starts must be exactly the production prefix of the 40-start reference.',
  '',
  'Hard PASS requires:',
  '  * all 40 starts strictly interior;',
  '  * failed primary starts are deterministically polished within the same start family;',
  '  * nonconverged solutions never compete and the >=18/20 final-validity rule is unchanged;',
  '  * >=18/20 valid converged production starts in every fresh episode;',
  '  * >=36/40 valid converged reference starts in every fresh episode;',
  '  * zero fresh episodes with best-of-40 minus best-of-20 utility gap > 1e-5;',
  '  * reference solution locally stable under the predeclared perturbation test;',
  '  * SOLNP mean-variance agrees with independent convex quadprog;',
  '  * deterministic serial/parallel verification passes.',
  '',
  'Rediscovery counts and the full U_1...U_40 discovery curve are reported as diagnostics.',
  'Passing is evidence of empirical numerical saturation under this stress test.',
  'It is NOT a mathematical proof of the global optimum of the nonconvex MVSK objective.'
),file.path(out,'FINAL_NUMERICAL_PROTOCOL.txt'))

# Cache signature prevents stale episode reuse after any code/protocol/input change.
ca_all <- commandArgs(trailingOnly=FALSE)
ff <- grep('^--file=',ca_all,value=TRUE)
this_gate <- if(length(ff) && file.exists(sub('^--file=','',ff[1])))
  normalizePath(sub('^--file=','',ff[1]),winslash='/',mustWork=TRUE) else NA_character_
gate_code_hash <- if(is.na(this_gate)) digest::digest('unresolved_gate_source',algo='sha256') else digest::digest(file=this_gate,algo='sha256')
gate_signature <- digest::digest(c(
  gate_code_hash,
  digest::digest(file=source_file,algo='sha256'),
  digest::digest(file=challenge_file,algo='sha256'),
  digest::digest(file=prior_holdout_file,algo='sha256'),
  digest::digest(file=file.path(v17_root,'model_freeze.R'),algo='sha256'),
  paste(PRODUCTION_K,REFERENCE_K,MIN_VALID_PROD,MIN_VALID_REF,MATERIAL_GAP,BASIN_TOL,LOCAL_TOL,QP_TOL,FRESH_PER_CELL,sep='|')
),algo='sha256')
sigfile <- file.path(out,'GATE_CACHE_SIGNATURE.txt')
if(file.exists(sigfile)) {
  old_sig <- trimws(readLines(sigfile,warn=FALSE)[1])
  if(!identical(old_sig,gate_signature))
    stop('Existing final solver-gate cache belongs to different code/protocol inputs; use a new --out directory.',call.=FALSE)
} else writeLines(gate_signature,sigfile)

design_spec <- list(`3y_3m`=c(train=756L,hold=63L),`5y_6m`=c(train=1260L,hold=126L),`5y_12m`=c(train=1260L,hold=252L))
make_schedule <- function(design) {
  sp<-design_spec[[design]]; tr<-as.integer(sp[['train']]); ho<-as.integer(sp[['hold']])
  first<-which(d$c$date>=as.Date(o$start)&seq_len(nrow(d$c))>tr)[1]
  last<-max(which(d$c$date<=as.Date(o$end)))
  s<-seq(first,last,by=ho); s<-s[s+ho-1L<=last]
  list(train=tr,hold=ho,starts=as.integer(s))
}
schedules <- lapply(names(design_spec),make_schedule)
names(schedules) <- names(design_spec)

task_index <- function(period,N,U)
  (period-1L)*length(o$sizes)*as.integer(o$universes)+(match(N,as.integer(o$sizes))-1L)*as.integer(o$universes)+U

checkpoint <- function(design,period,N,U) {
  sch<-schedules[[design]]
  date<-as.character(d$c$date[sch$starts[period]])
  file.path(v17_root,o$market,design,'checkpoints','episodes',
            sprintf('%07d_%s.rds',task_index(period,N,U),paste(date,N,U,sep='_')))
}
read_ep <- function(design,period,N,U) readRDS(checkpoint(design,period,N,U))

weights_model <- function(z,m,ids=z$universe_ids) {
  x<-z$weights[z$weights$model==m,c('id','weight'),drop=FALSE]
  w<-setNames(as.numeric(x$weight),as.character(x$id))
  w[ids]
}

reconstruct_prev <- function(design,period,N,U,ids,model) {
  if(period<=1L) return(list(prev=NULL,liquidation=0))
  sch<-schedules[[design]]
  z<-read_ep(design,period-1L,N,U)
  oldids<-as.character(z$universe_ids)
  w0<-weights_model(z,model,oldids)
  a0<-sch$starts[period-1L]
  hi<-seq.int(a0,a0+sch$hold-1L)
  H0<-holding_matrix(d,hi,oldids)
  sim0<-simulate(H0$X,w0,0,oldids,d$c$date[hi],d$events,forced_cash_ids=H0$forced_cash_ids)
  prev<-setNames(rep(0,length(ids)),ids)
  same<-intersect(ids,names(sim0$positions))
  prev[same]<-sim0$positions[same]
  removed<-setdiff(names(sim0$positions),ids)
  list(prev=prev,liquidation=if(length(removed))sum(abs(sim0$positions[removed]))else 0)
}

reconstruct_est <- function(design,period,ids) {
  sch<-schedules[[design]]
  a<-sch$starts[period]
  ix<-seq.int(a-sch$train,a-1L)
  X<-d$R[ix,ids,drop=FALSE]
  keep<-complete.cases(X)
  X<-X[keep,,drop=FALSE]
  pop<-eligible(d,d$c$date[a-1L],ix,o)
  f<-population_factor(d,ix,pop$id)[keep]
  list(X=X,est=make_empirical_estimator(X,cfg40,factor=f))
}

# Correct the turnover-QP inequalities to t_i >= |w_i-prev_i|.
# Independent convex control for the mean-variance objective.
solve_mv_qp <- function(est,cfg,prev=NULL) {
  n<-length(est$mu)
  lo<-if(cfg$long_only)max(0,cfg$min_weight)else cfg$min_weight
  up<-cfg$max_weight
  ann<-cfg$annualization
  tc<-cfg$objective_turnover_penalty_bps/10000
  H<-2*cfg$lambda_var*ann*as.matrix(est$Sigma);H<-(H+t(H))/2
  eigmin<-min(eigen(H,symmetric=TRUE,only.values=TRUE)$values)
  if(eigmin<=1e-10)diag(H)<-diag(H)+(1e-10-eigmin)
  if(is.null(prev)) {
    D<-H;dv<-ann*est$mu;cols<-list(rep(1,n));bv<-1;meq<-1L
    for(i in seq_len(n)) {
      a<-rep(0,n);a[i]<-1;cols[[length(cols)+1]]<-a;bv<-c(bv,lo)
      a<-rep(0,n);a[i]<--1;cols[[length(cols)+1]]<-a;bv<-c(bv,-up)
    }
  } else {
    D<-matrix(0,2*n,2*n);D[1:n,1:n]<-H;diag(D)[(n+1):(2*n)]<-1e-12
    dv<-c(ann*est$mu,rep(-tc,n));cols<-list(c(rep(1,n),rep(0,n)));bv<-1;meq<-1L
    for(i in seq_len(n)) {
      a<-rep(0,2*n);a[i]<-1;cols[[length(cols)+1]]<-a;bv<-c(bv,lo)
      a<-rep(0,2*n);a[i]<--1;cols[[length(cols)+1]]<-a;bv<-c(bv,-up)
      a<-rep(0,2*n);a[n+i]<-1;cols[[length(cols)+1]]<-a;bv<-c(bv,0)
      # t_i - w_i >= -prev_i  -> t_i >= w_i-prev_i
      a<-rep(0,2*n);a[i]<--1;a[n+i]<-1;cols[[length(cols)+1]]<-a;bv<-c(bv,-prev[i])
      # t_i + w_i >= prev_i   -> t_i >= prev_i-w_i
      a<-rep(0,2*n);a[i]<-1;a[n+i]<-1;cols[[length(cols)+1]]<-a;bv<-c(bv,prev[i])
    }
  }
  fit<-quadprog::solve.QP(D,dv,do.call(cbind,cols),bv,meq=meq)
  project_box_simplex(as.numeric(fit$solution[1:n]),lo,up)
}

local_test <- function(w,obj,cfg,B=60L,seed=1L) {
  set.seed(seed);base<-obj(w);best<- -Inf
  for(b in seq_len(B)) {
    z<-rnorm(length(w));z<-z-mean(z);z<-z/sd(z)
    sc<-c(1e-5,1e-4,1e-3)[1+((b-1)%%3)]
    q<-project_box_simplex(w+sc*z,0,cfg$max_weight)
    best<-max(best,base-obj(q))
  }
  best
}

key <- function(x) paste(x$design,as.integer(x$period),as.integer(x$N),as.integer(x$universe),sep='|')
used_keys <- unique(c(key(challenge),key(prior_holdout)))

make_fresh <- function() {
  L<-list();ii<-0L
  for(design in names(design_spec)) for(N in c(20L,50L,100L)) {
    P<-length(schedules[[design]]$starts)
    cand<-expand.grid(period=seq_len(P),universe=seq_len(as.integer(o$universes)))
    cand$design<-design;cand$N<-N
    cand<-cand[!key(cand)%in%used_keys,,drop=FALSE]
    set.seed(seed_for(20260925L,design,N,'final_20v40_fresh_gate'))
    take<-cand[sample.int(nrow(cand),FRESH_PER_CELL),,drop=FALSE]
    for(j in seq_len(nrow(take))) {
      ii<-ii+1L
      p<-as.integer(take$period[j]);u<-as.integer(take$universe[j])
      L[[ii]]<-data.frame(
        validation_id=ii,design=design,period=p,
        date=as.character(d$c$date[schedules[[design]]$starts[p]]),
        N=N,universe=u,stringsAsFactors=FALSE
      )
    }
  }
  do.call(rbind,L)
}
fresh <- make_fresh()
stopifnot(nrow(fresh)==FRESH_PER_CELL*9L,!any(key(fresh)%in%used_keys))
write.csv(fresh,file.path(out,'fresh_validation_episodes.csv'),row.names=FALSE)

cl <- make_solver_cluster(min(workers,8L,parallel::detectCores(logical=FALSE)))
verify_parallel_solver(cl,cfg40)

rows<-list();sat<-list();geom<-list();audits<-list();qp<-list()
for(ii in seq_len(nrow(fresh))) {
  r<-fresh[ii,]
  design<-as.character(r$design);period<-as.integer(r$period);N<-as.integer(r$N);U<-as.integer(r$universe)
  cache_file<-file.path(out,'episode_cache',sprintf('fresh_%03d.rds',ii))
  if(resume && file.exists(cache_file)) {
    x<-readRDS(cache_file)
    rows[[ii]]<-x$row;sat[[ii]]<-x$saturation;geom[[ii]]<-x$geometry;audits[[ii]]<-x$audit;qp[[ii]]<-x$qp
    message('[20v40 FRESH] ',ii,'/',nrow(fresh),' ',design,' period=',period,' N=',N,' U=',U,' | CACHED')
    next
  }

  message('[20v40 FRESH] ',ii,'/',nrow(fresh),' ',design,' period=',period,' N=',N,' U=',U,' | COMPUTED')
  z<-read_ep(design,period,N,U)
  ids<-as.character(z$universe_ids)
  re<-reconstruct_est(design,period,ids);est<-re$est
  pr<-reconstruct_prev(design,period,N,U,ids,'MVSK_EMP_XI2')

  epseed<-seed_for(o$seed,o$market,design,as.character(r$date),N,U,'universe')
  s40<-make_optimizer_starts(N,cfg40,seed=seed_for(epseed,'v18_interior'))
  s20<-make_optimizer_starts(N,cfg20,seed=seed_for(epseed,'v18_interior'))
  prefix_identity<-all(vapply(seq_len(PRODUCTION_K),function(k)
    max(abs(s20[[k]]-s40[[k]]))<=1e-15,logical(1)))

  g<-data.frame(
    validation_id=ii,design=design,period=period,N=N,universe=U,
    start=seq_along(s40),
    min_weight=vapply(s40,min,numeric(1)),
    max_weight=vapply(s40,max,numeric(1)),
    n_zero=vapply(s40,function(w)sum(w<=1e-12),integer(1)),
    n_at_cap=vapply(s40,function(w)sum(w>=cfg40$max_weight-1e-8),integer(1)),
    effective_holdings=vapply(s40,function(w)1/sum(w^2),numeric(1))
  )

  f40<-optimize_with_estimator(est,2,cfg40,prev_w=pr$prev,liquidation_weight=pr$liquidation,
                               tickers=ids,hm_mode='full',starts=s40,solver_cluster=cl)
  sa<-f40$solver_audit
  sa$validation_id<-ii;sa$design<-design;sa$period<-period;sa$N<-N;sa$universe<-U

  valid<-sa$valid_competitor%in%TRUE & is.finite(sa$utility)
  primary_valid<-sa$primary_valid_competitor%in%TRUE & is.finite(sa$primary_utility)
  valid_prod<-valid & sa$start<=PRODUCTION_K
  primary_valid_prod<-primary_valid & sa$start<=PRODUCTION_K
  nvalid20<-sum(valid_prod);nvalid40<-sum(valid)
  nprimary20<-sum(primary_valid_prod);nprimary40<-sum(primary_valid)
  nrescued20<-sum(sa$rescue_used%in%TRUE & sa$start<=PRODUCTION_K)
  nrescued40<-sum(sa$rescue_used%in%TRUE)
  u40<-if(any(valid))max(sa$utility[valid])else NA_real_
  u20<-if(any(valid_prod))max(sa$utility[valid_prod])else NA_real_
  gap<-u40-u20

  cum_best<-rep(NA_real_,REFERENCE_K)
  for(K in K_GRID) {
    ok<-valid & sa$start<=K
    if(any(ok))cum_best[K]<-max(sa$utility[ok])
  }
  gapK<-u40-cum_best
  first_material<-if(any(is.finite(gapK)&gapK<=MATERIAL_GAP))min(which(is.finite(gapK)&gapK<=MATERIAL_GAP))else NA_integer_
  first_basin<-if(any(is.finite(gapK)&gapK<=BASIN_TOL))min(which(is.finite(gapK)&gapK<=BASIN_TOL))else NA_integer_
  first_exactish<-if(any(is.finite(gapK)&gapK<=EXACTISH_TOL))min(which(is.finite(gapK)&gapK<=EXACTISH_TOL))else NA_integer_

  basin40<-sum(valid & (u40-sa$utility)<=BASIN_TOL)
  basin20<-sum(valid_prod & (u40-sa$utility)<=BASIN_TOL)
  exact40<-sum(valid & (u40-sa$utility)<=EXACTISH_TOL)
  exact20<-sum(valid_prod & (u40-sa$utility)<=EXACTISH_TOL)

  ps<-data.frame(
    validation_id=ii,design=design,period=period,date=as.character(r$date),N=N,universe=U,
    K=K_GRID,utility_K=cum_best,utility_40=u40,gap_40_minus_K=gapK,
    material_gap=is.finite(gapK)&gapK>MATERIAL_GAP,
    within_basin=is.finite(gapK)&gapK<=BASIN_TOL,
    valid_prefix=vapply(K_GRID,function(K)sum(valid & sa$start<=K),integer(1))
  )

  obj<-function(w)-mvsk_utility_est_fast(w,est,2,cfg40,prev_w=pr$prev,
                                         liquidation_weight=pr$liquidation,hm_mode='full')
  localgain<-local_test(f40$weights,obj,cfg40,60L,seed_for(20260925L,ii,'20v40_local'))

  pmv<-reconstruct_prev(design,period,N,U,ids,'MV')
  mvstarts<-s40[seq_len(PRODUCTION_K)]
  mvfit<-optimize_with_estimator(est,0,cfg20,prev_w=pmv$prev,liquidation_weight=pmv$liquidation,
                                 tickers=ids,hm_mode='none',starts=mvstarts,solver_cluster=cl)
  qpw<-setNames(solve_mv_qp(est,cfg20,pmv$prev),ids)
  qu<-mvsk_utility_est_fast(qpw,est,0,cfg20,prev_w=pmv$prev,
                            liquidation_weight=pmv$liquidation,hm_mode='none')
  qq<-data.frame(
    validation_id=ii,design=design,period=period,N=N,universe=U,
    solnp_utility=mvfit$utility,qp_utility=qu,qp_gain=qu-mvfit$utility,
    max_abs_weight_delta=max(abs(qpw-mvfit$weights)),
    l1_weight_delta=sum(abs(qpw-mvfit$weights))
  )

  rr<-data.frame(
    validation_id=ii,design=design,period=period,date=as.character(r$date),N=N,universe=U,
    prefix_identity=prefix_identity,
    primary_valid_20=nprimary20,primary_valid_40=nprimary40,
    rescued_20=nrescued20,rescued_40=nrescued40,
    valid_20=nvalid20,valid_40=nvalid40,
    utility_20=u20,utility_40=u40,gap_40_minus_20=gap,
    material_miss=is.finite(gap)&&gap>MATERIAL_GAP,
    best_start_40=f40$best_start,
    first_K_within_material=first_material,
    first_K_within_basin=first_basin,
    first_K_exactish=first_exactish,
    basin_rediscoveries_20=basin20,basin_rediscoveries_40=basin40,
    exactish_rediscoveries_20=exact20,exactish_rediscoveries_40=exact40,
    local_best_objective_improvement=localgain
  )

  saveRDS(list(row=rr,saturation=ps,geometry=g,audit=sa,qp=qq),cache_file)
  rows[[ii]]<-rr;sat[[ii]]<-ps;geom[[ii]]<-g;audits[[ii]]<-sa;qp[[ii]]<-qq
}

if(!is.null(cl)){parallel::stopCluster(cl);cl<-NULL}

R<-do.call(rbind,rows);S<-do.call(rbind,sat);G<-do.call(rbind,geom)
AUS<-do.call(rbind,audits);QP<-do.call(rbind,qp)

write.csv(R,file.path(out,'fresh_episode_summary.csv'),row.names=FALSE)
write.csv(S,file.path(out,'start_count_saturation_by_episode.csv'),row.names=FALSE)
write.csv(G,file.path(out,'interior_start_geometry.csv'),row.names=FALSE)
write.csv(AUS,file.path(out,'per_start_solver_audit.csv'),row.names=FALSE)
write.csv(QP,file.path(out,'mv_qp_gate.csv'),row.names=FALSE)

SAT<-do.call(rbind,lapply(K_GRID,function(K) {
  x<-S[S$K==K,,drop=FALSE]
  data.frame(
    K=K,
    max_gap=max(x$gap_40_minus_K,na.rm=TRUE),
    median_gap=median(x$gap_40_minus_K,na.rm=TRUE),
    q95_gap=as.numeric(quantile(x$gap_40_minus_K,.95,na.rm=TRUE)),
    mean_gap=mean(x$gap_40_minus_K,na.rm=TRUE),
    episodes_material=sum(x$gap_40_minus_K>MATERIAL_GAP,na.rm=TRUE),
    fraction_material=mean(x$gap_40_minus_K>MATERIAL_GAP,na.rm=TRUE),
    episodes_within_basin=sum(x$gap_40_minus_K<=BASIN_TOL,na.rm=TRUE),
    fraction_within_basin=mean(x$gap_40_minus_K<=BASIN_TOL,na.rm=TRUE),
    median_valid_prefix=median(x$valid_prefix,na.rm=TRUE),
    relative_solver_compute_vs_K20=K/PRODUCTION_K,
    n=nrow(x)
  )
}))
write.csv(SAT,file.path(out,'start_count_saturation_summary.csv'),row.names=FALSE)

firstK<-data.frame(
  validation_id=R$validation_id,design=R$design,N=R$N,
  first_K_within_material=R$first_K_within_material,
  first_K_within_basin=R$first_K_within_basin,
  first_K_exactish=R$first_K_exactish,
  basin_rediscoveries_20=R$basin_rediscoveries_20,
  basin_rediscoveries_40=R$basin_rediscoveries_40
)
write.csv(firstK,file.path(out,'basin_discovery_diagnostics.csv'),row.names=FALSE)

# Per-start convergence profile: useful for spotting a bad deterministic start index.
conv_profile<-do.call(rbind,lapply(seq_len(REFERENCE_K),function(k) {
  x<-AUS[AUS$start==k,,drop=FALSE]
  data.frame(
    start=k,attempts=nrow(x),
    primary_valid=sum(x$primary_valid_competitor%in%TRUE),
    primary_valid_rate=mean(x$primary_valid_competitor%in%TRUE),
    rescued=sum(x$rescue_used%in%TRUE),
    rescue_rate=mean(x$rescue_used%in%TRUE),
    valid=sum(x$valid_competitor%in%TRUE),
    valid_rate=mean(x$valid_competitor%in%TRUE),
    median_utility=median(x$utility[x$valid_competitor%in%TRUE],na.rm=TRUE)
  )
}))
write.csv(conv_profile,file.path(out,'convergence_by_start_index.csv'),row.names=FALSE)

# ---------- figures ----------
gg<-asNamespace('ggplot2')
theme<-function()gg$theme_minimal(base_size=12)+gg$theme(
  plot.title=gg$element_text(face='bold',size=14),
  legend.position='bottom',panel.grid.minor=gg$element_blank(),plot.title.position='plot')
savep<-function(p,n,w=10,h=6) {
  gg$ggsave(file.path(out,'figures',paste0(n,'.png')),p,width=w,height=h,dpi=220,bg='white')
  try(gg$ggsave(file.path(out,'figures',paste0(n,'.pdf')),p,width=w,height=h,bg='white'),silent=TRUE)
}

plotSAT<-SAT;plotSAT$plot_gap<-pmax(plotSAT$max_gap,1e-12)
p<-gg$ggplot(plotSAT,gg$aes(K,plot_gap))+gg$geom_hline(yintercept=MATERIAL_GAP,linetype=2)+
  gg$geom_line(linewidth=.9)+gg$geom_point()+gg$scale_y_log10()+
  gg$labs(title='20-vs-40 numerical saturation curve',
          subtitle='Fresh episodes only; dashed line is the unchanged 1e-5 materiality threshold',
          x='Number of interior starts K',y='Maximum best-of-40 minus best-of-K utility gap (log scale)')+theme()
savep(p,'01_20v40_saturation_curve')

p<-gg$ggplot(SAT,gg$aes(K,fraction_material))+gg$geom_line(linewidth=.9)+gg$geom_point()+
  gg$scale_y_continuous(labels=scales::percent_format(accuracy=1))+
  gg$labs(title='Probability of a material miss as search depth increases',
          subtitle='Empirical fraction of fresh validation episodes with gap > 1e-5',
          x='Number of starts K',y='Fresh episodes with a material miss')+theme()
savep(p,'02_material_miss_rate')

p<-gg$ggplot(R,gg$aes(first_K_within_material))+gg$geom_histogram(binwidth=1,boundary=.5)+
  gg$geom_vline(xintercept=PRODUCTION_K,linetype=2)+
  gg$labs(title='How many starts were needed before the answer became immaterial?',
          subtitle='First K within 1e-5 of best-of-40; dashed line is production K=20',
          x='First K within material threshold',y='Episodes')+theme()
savep(p,'03_first_sufficient_K')

p<-gg$ggplot(R,gg$aes(basin_rediscoveries_20))+gg$geom_histogram(binwidth=1,boundary=.5)+
  gg$labs(title='Was the best basin rediscovered within production search?',
          subtitle='Count of first-20 valid starts within 1e-6 of best-of-40',
          x='Basin rediscoveries among first 20 starts',y='Episodes')+theme()
savep(p,'04_basin_rediscovery_K20')

p<-gg$ggplot(conv_profile,gg$aes(start,valid_rate))+gg$geom_hline(yintercept=.9,linetype=2)+
  gg$geom_line(linewidth=.8)+gg$geom_point()+gg$scale_y_continuous(labels=scales::percent_format(accuracy=1),limits=c(0,1))+
  gg$labs(title='Convergence health by deterministic start index',
          subtitle='A systematic weak start would appear as a repeated dip',
          x='Start index',y='Valid convergence rate')+theme()
savep(p,'05_convergence_by_start')

# ---------- hard gates ----------
gates<-data.frame(
  gate=c(
    '27 fresh validation episodes present',
    'fresh episodes exclude all prior 20 calibration + 18 holdout episodes',
    'first 20 starts are exact prefix of 40-start reference',
    'all 40 generated starts strictly interior',
    'no exact-zero starts',
    'no at-cap starts',
    'deterministic rescue protocol is active',
    'at least 18/20 valid production starts in every episode',
    'at least 36/40 valid reference starts in every episode',
    'best-of-40 never materially beats best-of-20',
    '40-start reference locally stable under perturbations',
    'MV SOLNP agrees with convex QP'
  ),
  pass=c(
    nrow(R)==FRESH_PER_CELL*9L,
    !any(key(fresh)%in%used_keys),
    all(R$prefix_identity),
    all(G$min_weight>0 & G$max_weight<cfg40$max_weight),
    all(G$n_zero==0),
    all(G$n_at_cap==0),
    isTRUE(cfg20$solver_rescue_enabled) && identical(as.numeric(cfg20$solver_rescue_start_mix),c(.90,.75,.50)),
    all(R$valid_20>=MIN_VALID_PROD),
    all(R$valid_40>=MIN_VALID_REF),
    all(R$gap_40_minus_20<=MATERIAL_GAP),
    max(R$local_best_objective_improvement,na.rm=TRUE)<=LOCAL_TOL,
    max(QP$qp_gain,na.rm=TRUE)<=QP_TOL
  ),
  detail=c(
    as.character(nrow(R)),
    paste('excluded prior keys=',length(used_keys)),
    paste(sum(R$prefix_identity),'of',nrow(R)),
    sprintf('min start weight=%.4g; max start weight=%.4g',min(G$min_weight),max(G$max_weight)),
    as.character(sum(G$n_zero)),
    as.character(sum(G$n_at_cap)),
    paste('returned_mix=',cfg20$solver_rescue_returned_mix,'start_mix=',paste(cfg20$solver_rescue_start_mix,collapse=',')),
    paste('primary min=',min(R$primary_valid_20),'final min=',min(R$valid_20),'rescued total=',sum(R$rescued_20)),
    paste('min=',min(R$valid_40),'median=',median(R$valid_40)),
    paste('max gap=',format(max(R$gap_40_minus_20),scientific=TRUE),
          'material misses=',sum(R$material_miss)),
    sprintf('max local improvement %.6g',max(R$local_best_objective_improvement,na.rm=TRUE)),
    sprintf('max QP gain %.6g',max(QP$qp_gain,na.rm=TRUE))
  ),
  stringsAsFactors=FALSE
)
write.csv(gates,file.path(out,'SOLVER_GATES.csv'),row.names=FALSE)

verdict<-if(all(gates$pass))'PASS'else'FAIL'
writeLines(as.character(PRODUCTION_K),file.path(out,'SELECTED_PRODUCTION_STARTS.txt'))
writeLines(c(
  'MVSK v19 (single-factor HM) 20-vs-40 SOLVER GATE',
  paste('VERDICT:',verdict),
  paste('FROZEN PRODUCTION K:',PRODUCTION_K),
  paste('REFERENCE K:',REFERENCE_K),
  '',
  apply(gates,1,function(x)paste(if(as.logical(x[['pass']]))'[PASS]'else'[FAIL]',x[['gate']],'-',x[['detail']])),
  '',
  paste('Production primary-valid minimum:',min(R$primary_valid_20)),
  paste('Production post-rescue valid minimum:',min(R$valid_20)),
  paste('Total rescued production start families:',sum(R$rescued_20)),
  paste('Median first K within material threshold:',median(R$first_K_within_material,na.rm=TRUE)),
  paste('Maximum first K within material threshold:',max(R$first_K_within_material,na.rm=TRUE)),
  paste('Median best-basin rediscoveries among first 20:',median(R$basin_rediscoveries_20,na.rm=TRUE)),
  paste('Episodes where production found the reference basin at least twice:',
        sum(R$basin_rediscoveries_20>=2),'/',nrow(R)),
  '',
  'Passing means the corrected 20-start production search is empirically saturated',
  'against a 40-start search on episodes not used in either previous solver gate.',
  'It does NOT prove global optimality.'
),file.path(out,'SOLVER_GATE_STATUS.txt'))

# Reproducibility manifest for the gate itself.
files<-list.files(out,recursive=TRUE,full.names=TRUE)
files<-files[file.info(files)$isdir%in%FALSE & !grepl('GATE_MANIFEST.csv$',files)]
baseout<-paste0(normalizePath(out,winslash='/'),'/')
nf<-normalizePath(files,winslash='/')
rel<-ifelse(startsWith(nf,baseout),substring(nf,nchar(baseout)+1L),basename(nf))
man<-data.frame(file=rel,bytes=file.info(files)$size,
                sha256=vapply(files,function(f)digest::digest(file=f,algo='sha256'),character(1)))
write.csv(man,file.path(out,'GATE_MANIFEST.csv'),row.names=FALSE)

cat(readLines(file.path(out,'SOLVER_GATE_STATUS.txt')),sep='\n')
if(verdict!='PASS') quit(status=20L)
