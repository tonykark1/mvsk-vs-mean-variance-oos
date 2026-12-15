#!/usr/bin/env Rscript
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE); kv<-strsplit(sub('^--','',a),'=',fixed=TRUE); A<-setNames(vapply(kv,`[`,character(1),2),vapply(kv,`[`,character(1),1))
getarg<-function(n,d) if(n%in%names(A))A[[n]] else d
pilot<-normalizePath(getarg('pilot',''),winslash='/',mustWork=TRUE)
v17<-normalizePath(getarg('v17','C:/Users/tonyk/Desktop/work/gemi/mvsk_v17_FINAL'),winslash='/',mustWork=TRUE)
out<-getarg('out',file.path(pilot,'PILOT_GATE'))
expected_starts<-as.integer(getarg('expected_starts','20'))
if(expected_starts!=20L)stop('Final v18 protocol requires --expected_starts=20',call.=FALSE)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
read_if<-function(p) if(file.exists(p)) read.csv(p,check.names=FALSE,stringsAsFactors=FALSE) else data.frame()
designs<-c('3y_3m','5y_6m','5y_12m')

status<-if(file.exists(file.path(pilot,'STATUS.txt'))) paste(readLines(file.path(pilot,'STATUS.txt'),warn=FALSE),collapse=' ') else ''
freeze<-dget(file.path(pilot,'model_freeze.R'))
tr<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(pilot,'US',d,'trading_diagnostics.csv'));if(nrow(z))z$design<-d;z}))
ss<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(pilot,'US',d,'solver_start_audit_summary.csv'));if(nrow(z))z$design<-d;z}))
uc<-do.call(rbind,lapply(designs,function(d){z<-read_if(file.path(pilot,'US',d,'u_convergence.csv'));if(nrow(z))z$design<-d;z}))

cpfiles<-unlist(lapply(designs,function(d) list.files(file.path(pilot,'US',d,'checkpoints','episodes'),pattern='\\.rds$',full.names=TRUE)))
expected_cp<-(46+23+11)*3*2
geom_ok<-TRUE; selected_ok<-TRUE; audit_rows<-list()
for(i in seq_along(cpfiles)) {
  z<-readRDS(cpfiles[i]); sa<-z$solver_audits
  if(!is.null(sa)&&nrow(sa)) {
    geom_ok<-geom_ok && all(sa$start_min_weight>0 & sa$start_max_weight<freeze$frozen_model$max_weight & sa$start_n_zero==0 & sa$start_n_at_cap==0)
    audit_rows[[length(audit_rows)+1]]<-data.frame(file=basename(cpfiles[i]),model=sa$model,start=sa$start,primary_convergence=if('primary_convergence'%in%names(sa))sa$primary_convergence else sa$convergence,primary_valid=if('primary_valid_competitor'%in%names(sa))sa$primary_valid_competitor else sa$valid_competitor,rescue_attempts=if('rescue_attempts'%in%names(sa))sa$rescue_attempts else 0,rescue_used=if('rescue_used'%in%names(sa))sa$rescue_used else FALSE,convergence=sa$convergence,valid=sa$valid_competitor,objective=sa$objective_min,start_min=sa$start_min_weight,start_max=sa$start_max_weight)
  }
  lg<-z$trading
  if(!is.null(lg)&&nrow(lg)) selected_ok<-selected_ok && all(lg$best_convergence[lg$model!='EW']==0,na.rm=TRUE)
}
aud<-if(length(audit_rows))do.call(rbind,audit_rows) else data.frame()
write.csv(aud,file.path(out,'pilot_per_start_audit.csv'),row.names=FALSE)

# Same exact input bytes as v17 is a strong guard against accidentally changing the data while fixing the solver.
h18<-read_if(file.path(pilot,'file_hashes.csv')); h17<-read_if(file.path(v17,'file_hashes.csv'))
input_hash18<-h18$sha256[grepl('security_master|returns.csv|calendar.csv|provenance.csv',h18$file)]
input_hash17<-h17$sha256[grepl('security_master|returns.csv|calendar.csv|provenance.csv',h17$file)]
same_inputs<-length(input_hash18)==4 && length(input_hash17)==4 && setequal(input_hash18,input_hash17)

report_required<-c('Table_1_experiment_design.csv','Table_2_primary_MVSK_vs_MV.csv','Table_3_secondary_ablations.csv','Table_6_trading_solver_diagnostics.csv','Table_7_concentration_diagnostics.csv','Table_9_U_convergence.csv')
report_ok<-all(file.exists(file.path(pilot,'REPORT','tables',report_required)))
primary<-read_if(file.path(pilot,'REPORT','tables','Table_2_primary_MVSK_vs_MV.csv'))

solver_models<-if(nrow(ss))ss$model!='EW' else logical()
gates<-data.frame(
 gate=c('experiment completed','all three designs completed','all 480 pilot episode checkpoints exist','same exact input hashes as v17','strict v18 selected multistart rule frozen','deterministic rescue protocol frozen','no portfolio fallback','every selected non-EW solution has convergence 0','every saved start is strictly interior','at least 18/20 starts converged in every saved solver fit','solver feasibility residual <= 1e-6','U-convergence output exists for all designs','report pack generated','primary report table populated for 3 designs x 3 N x 3 metrics'),
 pass=c(grepl('COMPLETE',status)&&!grepl('FAILED',status),all(file.exists(file.path(pilot,'US',designs,'DESIGN_COMPLETE.rds'))),length(cpfiles)==expected_cp,same_inputs,identical(freeze$experiment$universes,2) && freeze$frozen_model$multistart==expected_starts && as.integer(freeze$experiment$solver_starts)==expected_starts && grepl('strict|interior|rescue',freeze$protocol_revision,ignore.case=TRUE),isTRUE(freeze$frozen_model$solver_rescue_enabled) && identical(as.numeric(freeze$frozen_model$solver_rescue_start_mix),c(.90,.75,.50)),nrow(tr)>0 && !any(tr$fallback %in% TRUE),selected_ok,geom_ok,nrow(ss)>0 && all(ss$converged_starts[solver_models]>=18),nrow(ss)>0 && max(ss$max_sum_error,na.rm=TRUE)<=1e-6,nrow(uc)>0 && all(designs%in%unique(uc$design)),report_ok,nrow(primary)>=27),
 detail=c(status,paste(basename(dirname(file.path(pilot,'US',designs,'DESIGN_COMPLETE.rds'))),collapse=', '),paste(length(cpfiles),'/',expected_cp),paste('v18 hashes:',paste(input_hash18,collapse=';')),freeze$protocol_revision,paste('returned_mix=',freeze$frozen_model$solver_rescue_returned_mix,'start_mix=',paste(freeze$frozen_model$solver_rescue_start_mix,collapse=',')),paste('fallbacks=',sum(tr$fallback%in%TRUE)),paste('bad selected=',sum(tr$model!='EW' & tr$best_convergence!=0,na.rm=TRUE)),paste('per-start rows=',nrow(aud)),if(nrow(ss))paste('K=',expected_starts,'min converged=',min(ss$converged_starts[solver_models])) else 'missing',if(nrow(ss))sprintf('max %.3g',max(ss$max_sum_error,na.rm=TRUE)) else 'missing',paste('rows=',nrow(uc)),paste('required tables=',sum(file.exists(file.path(pilot,'REPORT','tables',report_required))),'/',length(report_required)),paste('rows=',nrow(primary)))
)
write.csv(gates,file.path(out,'PILOT_GATES.csv'),row.names=FALSE)
verdict<-if(all(gates$pass))'PASS' else 'FAIL'
writeLines(c('V19 (single-factor HM) END-TO-END PILOT GATE',paste('VERDICT:',verdict),'',apply(gates,1,function(x)paste(if(as.logical(x[['pass']]))'[PASS]' else '[FAIL]',x[['gate']],'-',x[['detail']])),'','This gate proves the corrected solver, exact input reuse, checkpoint/resume machinery, inference code and report generation work together on a small run. It does not establish the economic result and does not prove global optimality.'),file.path(out,'PILOT_GATE_STATUS.txt'))
cat(readLines(file.path(out,'PILOT_GATE_STATUS.txt')),sep='\n')
if(verdict!='PASS') quit(status=30L)
