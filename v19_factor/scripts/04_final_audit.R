#!/usr/bin/env Rscript
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE);kv<-strsplit(sub('^--','',a),'=',fixed=TRUE);A<-setNames(vapply(kv,`[`,character(1),2),vapply(kv,`[`,character(1),1));getarg<-function(n,d)if(n%in%names(A))A[[n]]else d
root<-normalizePath(getarg('root',''),winslash='/',mustWork=TRUE);out<-file.path(root,'FINAL_AUDIT');dir.create(out,recursive=TRUE,showWarnings=FALSE)
read_if<-function(p)if(file.exists(p))read.csv(p,check.names=FALSE,stringsAsFactors=FALSE)else data.frame();designs<-c('3y_3m','5y_6m','5y_12m')
status<-if(file.exists(file.path(root,'STATUS.txt')))paste(readLines(file.path(root,'STATUS.txt')),collapse=' ')else'';freeze<-dget(file.path(root,'model_freeze.R'))
tr<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(root,'US',d,'trading_diagnostics.csv'));if(nrow(z))z$design<-d;z}));ss<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(root,'US',d,'solver_start_audit_summary.csv'));if(nrow(z))z$design<-d;z}));uc<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(root,'US',d,'u_convergence.csv'));if(nrow(z))z$design<-d;z}));prim<-read_if(file.path(root,'REPORT','tables','Table_2_primary_MVSK_vs_MV.csv'));plus<-read_if(file.path(root,'REPORT_PLUS','tables','solver_basin_diagnostics_by_episode.csv'))
solver<-ss[ss$model!='EW',,drop=FALSE];production_K<-as.integer(freeze$frozen_model$multistart);pctall<-if(nrow(solver))mean(solver$converged_starts==production_K)else 0;minconv<-if(nrow(solver))min(solver$converged_starts)else 0;minprimary<-if(nrow(solver)&&'primary_converged_starts'%in%names(solver))min(solver$primary_converged_starts)else NA_real_;rescued_total<-if(nrow(solver)&&'rescued_starts'%in%names(solver))sum(solver$rescued_starts)else NA_real_;fits_rescued<-if(nrow(solver)&&'rescued_starts'%in%names(solver))sum(solver$rescued_starts>0)else NA_real_
critical<-data.frame(
  check=c(
    'full run COMPLETE','U=100 frozen','B=5000 frozen','placebos=19 frozen',
    'production K is frozen at 20','deterministic rescue protocol frozen',
    'every solver fit used frozen production K','all three designs complete',
    'no fallback portfolios','all selected non-EW solutions convergence 0',
    'every solver fit has at least 18 valid converged starts',
    'primary inference table exists','U-convergence reaches U=100','REPORT_PLUS generated'
  ),
  pass=c(
    grepl('COMPLETE',status)&&!grepl('FAILED',status),
    as.numeric(freeze$experiment$universes)==100,
    as.numeric(freeze$experiment$B)==5000,
    as.numeric(freeze$experiment$placebos)==19,
    production_K==20L,
    isTRUE(freeze$frozen_model$solver_rescue_enabled) &&
      identical(as.numeric(freeze$frozen_model$solver_rescue_start_mix),c(.90,.75,.50)),
    nrow(solver)>0&&all(solver$n_starts==production_K),
    all(file.exists(file.path(root,'US',designs,'DESIGN_COMPLETE.rds'))),
    nrow(tr)>0&&!any(tr$fallback%in%TRUE),
    nrow(tr)>0&&!any(tr$model!='EW'&tr$best_convergence!=0,na.rm=TRUE),
    nrow(solver)>0&&minconv>=18,
    nrow(prim)>=27,
    nrow(uc)>0&&max(uc$U,na.rm=TRUE)>=100,
    nrow(plus)>0
  ),
  detail=c(
    status,as.character(freeze$experiment$universes),as.character(freeze$experiment$B),
    as.character(freeze$experiment$placebos),as.character(production_K),
    paste('returned_mix=',freeze$frozen_model$solver_rescue_returned_mix,
          'start_mix=',paste(freeze$frozen_model$solver_rescue_start_mix,collapse=',')),
    if(nrow(solver))paste('unique n_starts=',paste(sort(unique(solver$n_starts)),collapse=','))else'missing',
    paste(designs,collapse=', '),paste('fallbacks=',sum(tr$fallback%in%TRUE)),
    paste('bad selected=',sum(tr$model!='EW'&tr$best_convergence!=0,na.rm=TRUE)),
    paste('primary min=',minprimary,'post-rescue min=',minconv,'rescued starts=',rescued_total,'fits rescued=',fits_rescued),
    paste('rows=',nrow(prim)),paste('max U=',if(nrow(uc))max(uc$U)else NA),paste('solver episodes=',nrow(plus))
  ),stringsAsFactors=FALSE
)
write.csv(critical,file.path(out,'FINAL_CRITICAL_CHECKS.csv'),row.names=FALSE)
# Quality diagnostics are reported, not silently converted into hard publication claims.
quality<-data.frame(
  metric=c(
    'solver fits','production start count K','share with all K converged starts',
    'minimum primary converged starts','minimum post-rescue converged starts',
    'total rescued start families','solver fits using rescue',
    'nonzero final convergence codes','max feasibility sum error',
    'primary MVSK episodes in REPORT_PLUS'
  ),
  value=c(
    nrow(solver),production_K,pctall,minprimary,minconv,rescued_total,fits_rescued,
    if(nrow(solver))sum(solver$nonzero_convergence)else NA,
    if(nrow(solver))max(solver$max_sum_error,na.rm=TRUE)else NA,nrow(plus)
  )
)
write.csv(quality,file.path(out,'FINAL_SOLVER_QUALITY.csv'),row.names=FALSE)
verdict<-if(all(critical$pass))'PASS'else'FAIL';qual<-if(pctall>=.99&&minconv>=max(1,production_K-1))'EXCELLENT'else if(pctall>=.95&&minconv>=ceiling(production_K/2))'ACCEPTABLE_WITH_DISCLOSURE'else'REVIEW_REQUIRED'
writeLines(c('MVSK V19 (FACTOR) FINAL AUDIT',paste('CRITICAL VERDICT:',verdict),paste('SOLVER QUALITY:',qual),'',apply(critical,1,function(x)paste(if(as.logical(x[['pass']]))'[PASS]'else'[FAIL]',x[['check']],'-',x[['detail']])), '',paste('Frozen production K:',production_K),paste('All-K convergence rate:',sprintf('%.3f%%',100*pctall)),paste('Minimum primary converged starts:',minprimary),paste('Minimum post-rescue converged starts:',minconv),paste('Total rescued start families:',rescued_total),paste('Solver fits using rescue:',fits_rescued),'','A PASS means the run obeyed the frozen corrected protocol and produced the required evidence pack. It is not a claim of global optimality or external validity.'),file.path(out,'FINAL_AUDIT.txt'))
cat(readLines(file.path(out,'FINAL_AUDIT.txt')),sep='\n')
if(verdict!='PASS')quit(status=40L)
