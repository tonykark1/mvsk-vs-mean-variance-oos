#!/usr/bin/env Rscript
# MVSK v18 one-command pipeline: self-test -> fresh 20-vs-40 numerical gate ->
# replay the exact 17/20 failure class with deterministic rescue -> U=2 pilot ->
# FULL U=100 -> report-plus -> final audit.
options(stringsAsFactors=FALSE)

script_path <- function() {
  a<-commandArgs(trailingOnly=FALSE);f<-grep('^--file=',a,value=TRUE)
  if(length(f))return(normalizePath(sub('^--file=','',f[1]),winslash='/',mustWork=TRUE))
  fr<-sys.frames();of<-vapply(fr,function(x)if(is.null(x$ofile))NA_character_ else as.character(x$ofile[1]),character(1));of<-of[!is.na(of)&file.exists(of)];if(length(of))return(normalizePath(tail(of,1),winslash='/',mustWork=TRUE))
  stop('Run this file with Rscript or RStudio Source.',call.=FALSE)
}
package_dir<-dirname(script_path())
project_dir<-Sys.getenv('MVSK_PROJECT_DIR',unset='C:/Users/tonyk/Desktop/work/gemi')
if(!dir.exists(project_dir)) project_dir<-dirname(package_dir)
project_dir<-normalizePath(project_dir,winslash='/',mustWork=TRUE)

v18<-file.path(package_dir,'scripts','mvsk_full_universe_experiment_v18_STRICT_SOLVER.R')
solver_gate<-file.path(package_dir,'scripts','01_solver_gate.R')
known_failure_gate<-file.path(package_dir,'scripts','02_known_failure_replay_gate.R')
pilot_gate<-file.path(package_dir,'scripts','02_pilot_gate.R')
report_plus<-file.path(package_dir,'scripts','03_report_plus.R')
final_audit<-file.path(package_dir,'scripts','04_final_audit.R')
v17<-file.path(project_dir,'mvsk_v17_FINAL')
if(!dir.exists(v17))stop('Required audited v17 directory not found: ',v17,call.=FALSE)
exact<-file.path(v17,'free_inputs_exact')
free_source<-file.path(project_dir,'mvsk_free_results_v8','free_inputs')
if(dir.exists(exact)) {mode<-'free_exact_reuse';input<-exact} else if(dir.exists(free_source)) {mode<-'free_exact';input<-free_source} else stop('Need either v17 exact inputs or mvsk_free_results_v8/free_inputs.',call.=FALSE)

rscript<-file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe'else'Rscript')
if(!file.exists(rscript))stop('Rscript not found: ',rscript,call.=FALSE)

required<-c('corpcor','Rsolnp','digest','ggplot2','scales','zoo','quadprog')
missing<-required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) {message('Installing missing required packages: ',paste(missing,collapse=', '));install.packages(missing,repos='https://cloud.r-project.org')}
optional<-c('gganimate','gifski');missopt<-optional[!vapply(optional,requireNamespace,logical(1),quietly=TRUE)]
if(length(missopt)) {
  message('Attempting to install optional animation packages: ',paste(missopt,collapse=', '))
  try(install.packages(missopt,repos='https://cloud.r-project.org'),silent=TRUE)
  still<-optional[!vapply(optional,requireNamespace,logical(1),quietly=TRUE)]
  if(length(still)) message('Animation packages still unavailable; static PNG/PDF report continues: ',paste(still,collapse=', '))
}

run <- function(script,args,logfile) {
  dir.create(dirname(logfile),recursive=TRUE,showWarnings=FALSE)
  cmd<-c(shQuote(script),args)
  message('\n>>> ',basename(script),' ',paste(args,collapse=' '))
  status<-system2(rscript,cmd,stdout=logfile,stderr=logfile,wait=TRUE)
  if(!identical(as.integer(status),0L)) {
    tailtxt<-if(file.exists(logfile))tail(readLines(logfile,warn=FALSE),80)else character()
    cat(paste(tailtxt,collapse='\n'),'\n')
    stop('Stage failed with exit status ',status,'. See ',logfile,call.=FALSE)
  }
  invisible(TRUE)
}

ts<-format(Sys.time(),'%Y%m%d_%H%M%S')
runlog<-file.path(project_dir,'mvsk_v18_RUN_LOGS',ts);dir.create(runlog,recursive=TRUE,showWarnings=FALSE)
writeLines(c(paste('Started',Sys.time()),paste('Package',package_dir),paste('Project',project_dir),paste('Input mode',mode),paste('Input',input),paste('v17',v17)),file.path(runlog,'RUN_CONTEXT.txt'))

# 0. Built-in deterministic unit/self tests.
run(v18,c('--mode=selftest'),file.path(runlog,'00_selftest.log'))

# 1. Final numerical gate: K=20 vs K=40 on 27 fresh episodes.
sgout<-file.path(project_dir,'mvsk_v18_SOLVER_GATE_20v40_RESCUE')
run(solver_gate,c(paste0('--project=',project_dir),paste0('--package=',package_dir),paste0('--v17=',v17),paste0('--out=',sgout),'--workers=8','--resume=true'),file.path(runlog,'01_solver_gate.log'))

# The final numerical protocol is frozen before this run: K=20 production starts
# benchmarked against K=40 on 27 fresh episodes.
kfile<-file.path(sgout,'SELECTED_PRODUCTION_STARTS.txt')
if(!file.exists(kfile)) stop('Solver gate did not write SELECTED_PRODUCTION_STARTS.txt',call.=FALSE)
production_K<-as.integer(trimws(readLines(kfile,warn=FALSE)[1]))
if(!identical(production_K,20L)) stop('Final protocol requires production K=20; gate returned ',production_K,call.=FALSE)
message('Frozen production multistart count: K=',production_K)
writeLines(c(
  'FINAL NUMERICAL PROTOCOL',
  'production_K=20',
  'reference_K=40',
  'minimum_valid_production=18',
  'minimum_valid_reference=36',
  'material_gap_threshold=1e-5',
  'deterministic_rescue=true',
  'rescue_returned_mix=0.85',
  'rescue_start_mix=0.90,0.75,0.50',
  paste('solver_gate=',sgout)
),file.path(runlog,'FROZEN_NUMERICAL_PROTOCOL.txt'))

# 2. Replay the exact failure class that stopped the previous full run.
# The old run printed 245/13800 and then failed with 17/20 valid starts.
# Because progress was printed every five episodes, the failing U must be 46..50
# for 3y_3m / period 1 / N=100. This gate searches only those deterministic
# episode/model combinations, requires the primary <18 case to be reproduced,
# verifies rescue restores >=18/20, and checks the repaired K=20 result against K=40.
replay_out<-file.path(project_dir,'mvsk_v18_KNOWN_FAILURE_REPLAY_RESCUE')
run(known_failure_gate,c(paste0('--project=',project_dir),paste0('--package=',package_dir),
    paste0('--v17=',v17),paste0('--out=',replay_out),'--workers=8'),
    file.path(runlog,'02_known_failure_replay.log'))
replay_pass<-grepl('VERDICT: PASS',paste(readLines(file.path(replay_out,'KNOWN_FAILURE_REPLAY_STATUS.txt')),collapse=' '))
if(!replay_pass) stop('Known 17/20 failure replay did not PASS. Full run blocked.',call.=FALSE)

# 3. End-to-end U=2 pilot. This tests the whole pipeline, not just isolated optimizer calls.
pilot<-file.path(project_dir,'mvsk_v18_SMOKE_K20_RESCUE')
pilot_reusable<-FALSE
if(file.exists(file.path(pilot,'STATUS.txt'))&&file.exists(file.path(pilot,'model_freeze.R'))){
  ps<-paste(readLines(file.path(pilot,'STATUS.txt'),warn=FALSE),collapse=' ');pf<-tryCatch(dget(file.path(pilot,'model_freeze.R')),error=function(e)NULL)
  current_code_hash<-digest::digest(file=v18,algo='sha256')
  pilot_reusable<-grepl('COMPLETE',ps)&&!grepl('FAILED',ps)&&!is.null(pf)&&as.integer(pf$frozen_model$multistart)==production_K&&identical(as.character(pf$experiment$code_signature),as.character(current_code_hash))
}
if(!pilot_reusable){
  run(v18,c(paste0('--mode=',mode),paste0('--input=',input),paste0('--out=',pilot),'--universes=2','--B=199','--placebos=1',paste0('--solver_starts=',production_K),'--solver_workers=8','--verify_parallel=true','--compact_io=true','--resume=true','--animate=false'),file.path(runlog,'03_end_to_end_pilot.log'))
}else message('Reusing completed smoke pilot with matching code hash and production K.')
run(pilot_gate,c(paste0('--pilot=',pilot),paste0('--v17=',v17),paste0('--expected_starts=',production_K),paste0('--out=',file.path(pilot,'PILOT_GATE'))),file.path(runlog,'04_pilot_gate.log'))

# Explicit gate marker. The full run cannot be launched by this wrapper unless
# the 20-vs-40 gate, the known-failure replay, and the U=2 integration pilot PASS.
sgpass<-grepl('VERDICT: PASS',paste(readLines(file.path(sgout,'SOLVER_GATE_STATUS.txt')),collapse=' '))
pgpass<-grepl('VERDICT: PASS',paste(readLines(file.path(pilot,'PILOT_GATE','PILOT_GATE_STATUS.txt')),collapse=' '))
if(!sgpass||!replay_pass||!pgpass)stop('All three numerical/integration gates must PASS. Full run blocked.',call.=FALSE)
writeLines(c(
  'FULL RUN AUTHORIZED',
  paste('production K:',production_K),
  paste('solver gate:',sgout),
  paste('known failure replay:',replay_out),
  paste('pilot gate:',file.path(pilot,'PILOT_GATE')),
  paste('authorized at:',Sys.time()),
  'The 18/20 rule was NOT lowered. Failed start families are deterministically polished',
  'from interior points, nonconverged solutions remain ineligible, and the exact prior',
  '17/20 failure class must be resolved and benchmarked against K=40 before full launch.',
  'This does not prove global optimality.'
),file.path(runlog,'FULL_RUN_AUTHORIZATION.txt'))

# 3. Full frozen experiment. Resume is safe: v18 hashes code+inputs and rejects incompatible checkpoints.
full<-file.path(project_dir,'mvsk_v18_FINAL_RESCUE')
full_complete<-FALSE
if(file.exists(file.path(full,'STATUS.txt'))&&file.exists(file.path(full,'model_freeze.R'))) {
  fs<-paste(readLines(file.path(full,'STATUS.txt'),warn=FALSE),collapse=' ')
  ff<-tryCatch(dget(file.path(full,'model_freeze.R')),error=function(e)NULL)
  current_code_hash<-digest::digest(file=v18,algo='sha256')
  full_complete<-grepl('COMPLETE',fs)&&!grepl('FAILED',fs)&&!is.null(ff)&&
    as.integer(ff$frozen_model$multistart)==20L&&
    as.integer(ff$frozen_model$min_valid_starts)==18L&&
    isTRUE(ff$frozen_model$solver_rescue_enabled)&&
    identical(as.numeric(ff$frozen_model$solver_rescue_start_mix),c(.90,.75,.50))&&
    identical(as.character(ff$experiment$code_signature),as.character(current_code_hash))
  if(grepl('COMPLETE',fs)&&!grepl('FAILED',fs)&&!full_complete)
    stop('An existing COMPLETE mvsk_v18_FINAL_RESCUE belongs to a different numerical protocol/code version. Rename/archive it before this final run; it will not be silently reused.',call.=FALSE)
}
if(!full_complete) {
  run(v18,c(paste0('--mode=',mode),paste0('--input=',input),paste0('--out=',full),'--universes=100','--B=5000','--placebos=19',paste0('--solver_starts=',production_K),'--solver_workers=8','--verify_parallel=true','--compact_io=true','--resume=true','--animate=true'),file.path(runlog,'05_FULL_U100.log'))
} else message('Existing mvsk_v18_FINAL is COMPLETE and matches the exact K=20 / min-valid=18 / deterministic-rescue code freeze; skipping optimizer rerun.')

# 4. Extract the maximum useful reporting/audit surface, including v17-v18 correction impact.
run(report_plus,c(paste0('--root=',full),paste0('--v17=',v17),paste0('--solver_gate=',sgout),paste0('--replay_gate=',replay_out)),file.path(runlog,'06_report_plus.log'))
run(final_audit,c(paste0('--root=',full)),file.path(runlog,'07_final_audit.log'))

writeLines(c('PIPELINE COMPLETE',paste('Completed',Sys.time()),paste('Full results:',full),paste('Standard report:',file.path(full,'REPORT')),paste('Extended report:',file.path(full,'REPORT_PLUS')),paste('Final audit:',file.path(full,'FINAL_AUDIT','FINAL_AUDIT.txt')),paste('Run logs:',runlog)),file.path(runlog,'PIPELINE_COMPLETE.txt'))
cat('\n============================================================\n')
cat('MVSK v18 PIPELINE COMPLETE\n')
cat('Full results: ',full,'\n',sep='')
cat('Standard report: ',file.path(full,'REPORT'),'\n',sep='')
cat('Extended report: ',file.path(full,'REPORT_PLUS'),'\n',sep='')
cat('Final audit: ',file.path(full,'FINAL_AUDIT','FINAL_AUDIT.txt'),'\n',sep='')
cat('Logs: ',runlog,'\n',sep='')
cat('============================================================\n')
