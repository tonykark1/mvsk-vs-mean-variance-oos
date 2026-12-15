#!/usr/bin/env Rscript
options(stringsAsFactors=FALSE)
a<-commandArgs(trailingOnly=TRUE);kv<-strsplit(sub('^--','',a),'=',fixed=TRUE);A<-setNames(vapply(kv,`[`,character(1),2),vapply(kv,`[`,character(1),1))
getarg<-function(n,d)if(n%in%names(A))A[[n]]else d
root<-normalizePath(getarg('root',''),winslash='/',mustWork=TRUE)
v17<-getarg('v17',''); if(nzchar(v17)&&dir.exists(v17))v17<-normalizePath(v17,winslash='/',mustWork=TRUE) else v17<-''
solver_gate<-getarg('solver_gate',''); if(nzchar(solver_gate)&&dir.exists(solver_gate))solver_gate<-normalizePath(solver_gate,winslash='/',mustWork=TRUE) else solver_gate<-''
replay_gate<-getarg('replay_gate',''); if(nzchar(replay_gate)&&dir.exists(replay_gate))replay_gate<-normalizePath(replay_gate,winslash='/',mustWork=TRUE) else replay_gate<-''
freeze<-dget(file.path(root,'model_freeze.R')); production_K<-as.integer(freeze$frozen_model$multistart)
out<-file.path(root,'REPORT_PLUS');tabs<-file.path(out,'tables');figs<-file.path(out,'figures');anim<-file.path(out,'animations');dir.create(tabs,recursive=TRUE,showWarnings=FALSE);dir.create(figs,recursive=TRUE,showWarnings=FALSE);dir.create(anim,recursive=TRUE,showWarnings=FALSE)
for(p in c('ggplot2','scales','digest'))if(!requireNamespace(p,quietly=TRUE))stop('Install required package: ',p,call.=FALSE)
gg<-asNamespace('ggplot2');sc<-asNamespace('scales')
read_if<-function(p)if(file.exists(p))read.csv(p,check.names=FALSE,stringsAsFactors=FALSE)else data.frame()
bind<-function(x)if(length(x))do.call(rbind,x)else data.frame()
designs<-c('3y_3m','5y_6m','5y_12m'); lab<-c(`3y_3m`='3y train / 3m hold',`5y_6m`='5y train / 6m hold',`5y_12m`='5y train / 12m hold')
combine<-function(file,base=root){L<-list();for(d in designs){z<-read_if(file.path(base,'US',d,file));if(nrow(z)){z$design<-d;L[[length(L)+1]]<-z}};bind(L)}
ep<-combine('paired_episode_deltas.csv');tr<-combine('trading_diagnostics.csv');conc<-combine('concentration_diagnostics.csv');uc<-combine('u_convergence.csv');inf<-combine('hierarchical_episode_inference.csv');tracks<-combine('full_track_descriptive_metrics.csv');mech<-combine('mechanism_regressions.csv');attr<-combine('allocation_quintile_attribution.csv');drivers<-combine('top_allocation_drivers.csv');pop<-combine('population_counts.csv');placebo<-combine('placebo_tests.csv');ssa<-combine('solver_start_audit_summary.csv')
for(nm in c('ep','tr','conc','uc','inf','tracks','mech','attr','drivers','pop','placebo','ssa')){z<-get(nm);if(nrow(z))z$DesignLabel<-unname(lab[z$design]);assign(nm,z)}

# FIX_REPORT_PLUS_SSA_N
# solver_start_audit_summary.csv stores date/N/universe inside episode
# as YYYY-MM-DD_N_UNIVERSE. Recover those fields for report aggregation.
if(nrow(ssa) && !('N' %in% names(ssa))) {
  if(!('episode' %in% names(ssa))) stop('ssa is missing both N and episode', call.=FALSE)
  mm <- strcapture(
    '^(.+)_([0-9]+)_([0-9]+)$',
    as.character(ssa$episode),
    proto=list(date=character(), N=integer(), universe=integer())
  )
  if(anyNA(mm$N) || anyNA(mm$universe))
    stop('Could not recover N/universe from solver audit episode IDs', call.=FALSE)
  ssa$N <- mm$N
  ssa$universe <- mm$universe
  ssa$date <- mm$date
}

write.csv(ep,file.path(tabs,'all_episode_deltas.csv'),row.names=FALSE);write.csv(tr,file.path(tabs,'all_trading_diagnostics.csv'),row.names=FALSE);write.csv(conc,file.path(tabs,'all_concentration_diagnostics.csv'),row.names=FALSE)

# ---------- pre-run final 20-vs-40 numerical saturation evidence ----------
SAT<-data.frame(); FRESH<-data.frame(); BASIN<-data.frame(); CONVSTART<-data.frame()
if(nzchar(solver_gate)){
  SAT<-read_if(file.path(solver_gate,'start_count_saturation_summary.csv'))
  FRESH<-read_if(file.path(solver_gate,'fresh_episode_summary.csv'))
  BASIN<-read_if(file.path(solver_gate,'basin_discovery_diagnostics.csv'))
  CONVSTART<-read_if(file.path(solver_gate,'convergence_by_start_index.csv'))
  gate_files<-c(
    'FINAL_NUMERICAL_PROTOCOL.txt','SOLVER_GATE_STATUS.txt','SOLVER_GATES.csv',
    'fresh_validation_episodes.csv','fresh_episode_summary.csv',
    'start_count_saturation_summary.csv','start_count_saturation_by_episode.csv',
    'basin_discovery_diagnostics.csv','convergence_by_start_index.csv',
    'interior_start_geometry.csv','per_start_solver_audit.csv','mv_qp_gate.csv','GATE_MANIFEST.csv'
  )
  for(f in gate_files){
    src<-file.path(solver_gate,f)
    if(file.exists(src))file.copy(src,file.path(tabs,paste0('pre_run_',f)),overwrite=TRUE)
  }
}

# ---------- exact prior 17/20 failure replay / rescue evidence ----------
if(nzchar(replay_gate)){
  replay_files<-c(
    'KNOWN_FAILURE_REPLAY_STATUS.txt','KNOWN_FAILURE_REPLAY_GATES.csv',
    'KNOWN_FAILURE_REPLAY_SUMMARY.csv','KNOWN_FAILURE_REPLAY_PER_START.csv'
  )
  for(f in replay_files){
    src<-file.path(replay_gate,f)
    if(file.exists(src))file.copy(src,file.path(tabs,paste0('known_failure_',f)),overwrite=TRUE)
  }
}

# ---------- solver landscape from canonical checkpoints ----------
solver_ep<-list();solver_start<-list();correction<-list();kk<-0L;ss<-0L;cc<-0L
for(design in designs){
  cpdir<-file.path(root,'US',design,'checkpoints','episodes');fs<-list.files(cpdir,pattern='\\.rds$',full.names=TRUE)
  for(f in fs){
    z<-readRDS(f);sa<-z$solver_audits
    if(!is.null(sa)&&nrow(sa)){
      sm<-sa[sa$model=='MVSK_EMP_XI2',,drop=FALSE]
      if(nrow(sm)){
        ss<-ss+1L;sm$episode<-z$episode;sm$design<-design;sm$period<-z$panel_item$period;sm$N<-z$panel_item$N;sm$universe<-z$panel_item$universe;solver_start[[ss]]<-sm
        v<-sm$objective_min[sm$valid_competitor%in%TRUE & is.finite(sm$objective_min)];sv<-sort(v)
        tol<-1e-6;clusters<-if(length(v))length(unique(round(v/tol)))else NA_integer_
        kk<-kk+1L;solver_ep[[kk]]<-data.frame(
          design=design,period=z$panel_item$period,date=as.character(z$panel_item$date[1]),
          N=z$panel_item$N,universe=z$panel_item$universe,
          primary_converged=if('primary_valid_competitor'%in%names(sm))sum(sm$primary_valid_competitor%in%TRUE)else sum(sm$valid_competitor%in%TRUE),
          converged=sum(sm$valid_competitor%in%TRUE),
          rescued_starts=if('rescue_used'%in%names(sm))sum(sm$rescue_used%in%TRUE)else 0L,
          rescue_attempted_starts=if('rescue_attempts'%in%names(sm))sum(sm$rescue_attempts>0)else 0L,
          selected_start=z$trading$best_start[z$trading$model=='MVSK_EMP_XI2'][1],
          selected_was_rescued=if('rescue_used'%in%names(sm))isTRUE(sm$rescue_used[sm$start==z$trading$best_start[z$trading$model=='MVSK_EMP_XI2'][1]][1])else FALSE,
          best_objective=if(length(sv))sv[1]else NA_real_,
          second_best_gap=if(length(sv)>=2)sv[2]-sv[1]else NA_real_,
          objective_spread=if(length(sv))max(sv)-min(sv)else NA_real_,
          objective_clusters=clusters
        )
      }
    }
    if(nzchar(v17)){
      oldf<-file.path(v17,'US',design,'checkpoints','episodes',basename(f))
      if(file.exists(oldf)){
        zo<-readRDS(oldf);wn<-z$weights[z$weights$model=='MVSK_EMP_XI2',c('id','weight')];wo<-zo$weights[zo$weights$model=='MVSK_EMP_XI2',c('id','weight')]
        names(wn)[2]<-'new';names(wo)[2]<-'old';wm<-merge(wo,wn,by='id',all=TRUE);wm$old[is.na(wm$old)]<-0;wm$new[is.na(wm$new)]<-0
        tn<-z$trading[z$trading$model=='MVSK_EMP_XI2',];to<-zo$trading[zo$trading$model=='MVSK_EMP_XI2',]
        cc<-cc+1L;correction[[cc]]<-data.frame(design=design,period=z$panel_item$period,date=as.character(z$panel_item$date[1]),N=z$panel_item$N,universe=z$panel_item$universe,same_universe=setequal(z$universe_ids,zo$universe_ids),utility_v17=if(nrow(to))to$utility[1]else NA,utility_v18=if(nrow(tn))tn$utility[1]else NA,utility_change=if(nrow(to)&&nrow(tn))tn$utility[1]-to$utility[1]else NA,max_abs_weight_change=max(abs(wm$new-wm$old)),l1_weight_change=sum(abs(wm$new-wm$old)))
      }
    }
  }
}
SE<-bind(solver_ep);SS<-bind(solver_start);COR<-bind(correction)
write.csv(SE,file.path(tabs,'solver_basin_diagnostics_by_episode.csv'),row.names=FALSE)
write.csv(SS,file.path(tabs,'primary_MVSK_per_start_solver_audit.csv'),row.names=FALSE)
if(nrow(COR))write.csv(COR,file.path(tabs,'v17_v18_portfolio_correction.csv'),row.names=FALSE)

# Solver health summary
if(nrow(SE)){
  H<-aggregate(cbind(converged,objective_spread,second_best_gap,objective_clusters)~design+N,SE,function(x)c(mean=mean(x,na.rm=TRUE),median=median(x,na.rm=TRUE),min=min(x,na.rm=TRUE),max=max(x,na.rm=TRUE)))
  write.csv(H,file.path(tabs,'solver_health_by_design_N.csv'),row.names=FALSE)
  S<-as.data.frame(table(SE$design,SE$N,SE$selected_start));names(S)<-c('design','N','selected_start','episodes');write.csv(S,file.path(tabs,'selected_start_frequency.csv'),row.names=FALSE)
}
if(nrow(ssa) && all(c('primary_converged_starts','converged_starts','rescued_starts')%in%names(ssa))){
  RES<-aggregate(
    cbind(primary_converged_starts,converged_starts,rescued_starts,starts_with_rescue_attempts)~design+N+model,
    ssa,
    function(x)c(mean=mean(x,na.rm=TRUE),median=median(x,na.rm=TRUE),min=min(x,na.rm=TRUE),max=max(x,na.rm=TRUE))
  )
  write.csv(RES,file.path(tabs,'deterministic_rescue_usage_by_design_N_model.csv'),row.names=FALSE)
  FITRES<-data.frame(
    solver_fits=nrow(ssa),
    fits_with_rescue=sum(ssa$rescued_starts>0,na.rm=TRUE),
    share_fits_with_rescue=mean(ssa$rescued_starts>0,na.rm=TRUE),
    total_rescued_start_families=sum(ssa$rescued_starts,na.rm=TRUE),
    minimum_primary_valid=min(ssa$primary_converged_starts,na.rm=TRUE),
    minimum_post_rescue_valid=min(ssa$converged_starts,na.rm=TRUE)
  )
  write.csv(FITRES,file.path(tabs,'deterministic_rescue_global_summary.csv'),row.names=FALSE)
}

# ---------- v17-v18 OOS correction impact ----------
if(nzchar(v17)){
  oldep<-combine('paired_episode_deltas.csv',v17);oldtr<-combine('trading_diagnostics.csv',v17)
  if(nrow(oldep)&&nrow(ep)){
    keys<-c('design','period','date','N','universe','model');M<-merge(oldep,ep,by=keys,suffixes=c('_v17','_v18'))
    for(m in c('Return','Sharpe','DrawdownProtection'))if(all(c(paste0(m,'_v17'),paste0(m,'_v18'))%in%names(M)))M[[paste0(m,'_change')]]<-M[[paste0(m,'_v18')]]-M[[paste0(m,'_v17')]]
    if(all(c('Return_v17','Return_v18')%in%names(M)))M$return_winner_reversal<-sign(M$Return_v17)!=sign(M$Return_v18)
    if(all(c('Sharpe_v17','Sharpe_v18')%in%names(M)))M$sharpe_winner_reversal<-sign(M$Sharpe_v17)!=sign(M$Sharpe_v18)
    write.csv(M,file.path(tabs,'v17_v18_episode_outcome_comparison.csv'),row.names=FALSE)
    C<-M[M$model=='MVSK_EMP_XI2',]
    if(nrow(C)){
      sumc<-aggregate(cbind(Return_change,Sharpe_change,return_winner_reversal,sharpe_winner_reversal)~design+N,C,mean,na.rm=TRUE);write.csv(sumc,file.path(tabs,'v17_v18_correction_impact_summary.csv'),row.names=FALSE)
    }
  }
}

# ---------- mechanism/state maps ----------
P<-ep[ep$model=='MVSK_EMP_XI2',]
if(nrow(P)){
  # State quintiles: when does MVSK help?
  vars<-intersect(c('skew_dispersion','kurt_dispersion','tail_dispersion','volatility','correlation','effective_n4_median','top5_fourth_mass_median'),names(P));L<-list();i<-0L
  for(v in vars)for(dn in designs)for(N in sort(unique(P$N))){x<-P[P$design==dn&P$N==N,];if(nrow(x)<10)next;q<-unique(quantile(x[[v]],probs=seq(0,1,.2),na.rm=TRUE));if(length(q)<3)next;x$bucket<-cut(x[[v]],breaks=q,include.lowest=TRUE,labels=FALSE);for(b in sort(unique(x$bucket))){y<-x[x$bucket==b,];i<-i+1L;L[[i]]<-data.frame(design=dn,N=N,state_variable=v,quintile=b,n=nrow(y),mean_return_delta=mean(y$Return,na.rm=TRUE),mean_sharpe_delta=mean(y$Sharpe,na.rm=TRUE),beat_return=mean(y$Return>0,na.rm=TRUE),beat_sharpe=mean(y$Sharpe>0,na.rm=TRUE))}}
  STATE<-bind(L);write.csv(STATE,file.path(tabs,'state_conditional_MVSK_edge.csv'),row.names=FALSE)
  # Episode stability / concentration of the headline edge.
  ST<-aggregate(cbind(Return,Sharpe,DrawdownProtection)~design+N,P,function(x)c(mean=mean(x),median=median(x),sd=sd(x),q10=quantile(x,.1),q90=quantile(x,.9),positive=mean(x>0),top10_share=sum(sort(pmax(x,0),decreasing=TRUE)[seq_len(max(1,ceiling(.1*length(x))))])/max(sum(pmax(x,0)),1e-12)))
  write.csv(ST,file.path(tabs,'episode_edge_stability.csv'),row.names=FALSE)
}

# ---------- rolling rebalance-date evidence ----------
if(nrow(P)){
  AG<-aggregate(cbind(Return,Sharpe,DrawdownProtection)~design+date+N,P,mean,na.rm=TRUE);AG$date<-as.Date(AG$date);AG<-AG[order(AG$design,AG$N,AG$date),];AG$DesignLabel<-unname(lab[AG$design])
  AG$cum_mean_return_edge<-ave(AG$Return,AG$design,AG$N,FUN=cumsum)
  AG$rolling4_return_edge<-ave(AG$Return,AG$design,AG$N,FUN=function(x)stats::filter(x,rep(1/4,4),sides=1))
  AG$rolling4_sharpe_edge<-ave(AG$Sharpe,AG$design,AG$N,FUN=function(x)stats::filter(x,rep(1/4,4),sides=1))
  write.csv(AG,file.path(tabs,'edge_through_time.csv'),row.names=FALSE)
}

# ---------- cost/concentration decomposition ----------
if(nrow(tr)){
  T<-tr[tr$model%in%c('MV','MVS_EMP_XI2','MVK_EMP_XI2','MVSK_EMP_XI2'),]
  TC<-aggregate(cbind(traded_notional,cost)~design+N+model,T,function(x)c(mean=mean(x,na.rm=TRUE),median=median(x,na.rm=TRUE),q90=quantile(x,.9,na.rm=TRUE)));write.csv(TC,file.path(tabs,'turnover_cost_decomposition.csv'),row.names=FALSE)
}
if(nrow(conc)){
  C<-conc[conc$model%in%c('MV','MVS_EMP_XI2','MVK_EMP_XI2','MVSK_EMP_XI2'),]
  CS<-aggregate(cbind(hhi,effective_holdings,max_weight,n_at_cap)~design+N+model,C,function(x)c(mean=mean(x,na.rm=TRUE),median=median(x,na.rm=TRUE),q90=quantile(x,.9,na.rm=TRUE)));write.csv(CS,file.path(tabs,'portfolio_concentration_decomposition.csv'),row.names=FALSE)
}

# ---------- figures ----------
theme<-function()gg$theme_minimal(base_size=12)+gg$theme(plot.title=gg$element_text(face='bold',size=15),plot.subtitle=gg$element_text(size=10),legend.position='bottom',panel.grid.minor=gg$element_blank(),strip.text=gg$element_text(face='bold'),plot.title.position='plot')
savep<-function(p,n,w=11,h=6.5){gg$ggsave(file.path(figs,paste0(n,'.png')),p,width=w,height=h,dpi=240,bg='white');try(gg$ggsave(file.path(figs,paste0(n,'.pdf')),p,width=w,height=h,bg='white'),silent=TRUE)}
if(nrow(P)){
  p<-gg$ggplot(P,gg$aes(x=Return))+gg$geom_histogram(bins=50)+gg$geom_vline(xintercept=0,linetype=2)+gg$facet_grid(factor(N)~DesignLabel,scales='free_y')+gg$scale_x_continuous(labels=sc$percent_format(accuracy=.1))+gg$labs(title='Distribution of episode-level MVSK return advantage',subtitle='Every persistent universe episode; positive values favor MVSK',x='MVSK - MV annualized return metric',y='Episodes')+theme();savep(p,'01_episode_return_edge_distribution',13,8)
  if(exists('AG')){p<-gg$ggplot(AG,gg$aes(date,rolling4_return_edge,linetype=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+gg$geom_line(linewidth=.9)+gg$facet_wrap(~DesignLabel,scales='free_y')+gg$scale_y_continuous(labels=sc$percent_format(accuracy=.1))+gg$labs(title='Is the MVSK edge persistent or episodic?',subtitle='Four-rebalance rolling mean of the cross-universe return difference',x=NULL,y='Rolling MVSK - MV return difference',linetype='N')+theme();savep(p,'02_rolling_edge_through_time',12,7)}
  if(all(c('skew_dispersion','kurt_dispersion')%in%names(P))){p<-gg$ggplot(P,gg$aes(skew_dispersion,kurt_dispersion))+gg$geom_point(gg$aes(size=abs(Return),shape=Return>0),alpha=.45)+gg$facet_grid(factor(N)~DesignLabel,scales='free')+gg$labs(title='Where in higher-moment state space does MVSK win?',subtitle='Point size is absolute return advantage; shape indicates sign',x='Cross-sectional skewness dispersion',y='Cross-sectional kurtosis dispersion',shape='MVSK wins',size='|Return edge|')+theme();savep(p,'03_higher_moment_state_map',13,8)}
}
if(nrow(SE)){
  p<-gg$ggplot(SE,gg$aes(factor(N),objective_spread))+gg$geom_boxplot(outlier.alpha=.2)+gg$facet_wrap(~design,scales='free_y')+gg$scale_y_log10()+gg$labs(title='How multimodal is the solved MVSK objective?',subtitle='Range of objective values across converged interior starts; log scale',x='Portfolio size',y='Converged-start objective spread')+theme();savep(p,'04_solver_objective_spread',11,6.5)
  p<-gg$ggplot(SE,gg$aes(factor(selected_start)))+gg$geom_bar()+gg$facet_grid(factor(N)~design)+gg$labs(title='Which interior start wins?',subtitle='A healthy multistart search should not mechanically select equal weights every time',x='Selected start index',y='Episodes')+theme();savep(p,'05_selected_start_frequency',12,8)
  if('rescued_starts'%in%names(SE)){
    p<-gg$ggplot(SE,gg$aes(rescued_starts))+gg$geom_histogram(binwidth=1,boundary=-.5)+gg$facet_grid(factor(N)~design,scales='free_y')+gg$labs(title='How often did deterministic rescue repair failed start families?',subtitle='MVSK fits only; rescue never licenses a nonconverged solution',x='Rescued starts within K=20',y='Episodes')+theme();savep(p,'05b_deterministic_rescue_usage',12,8)
  }
}
if(nrow(uc)){
  us<-uc[uc$metric=='Sharpe',];p<-gg$ggplot(us,gg$aes(U,estimate,linetype=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+gg$geom_ribbon(gg$aes(ymin=lo,ymax=hi,group=factor(N)),alpha=.1)+gg$geom_line(linewidth=.9)+gg$geom_point()+gg$facet_wrap(~DesignLabel,scales='free_y')+gg$labs(title='Universe-track convergence of the Sharpe result',subtitle='Does the conclusion stabilize as U approaches 100?',x='Universe tracks U',y='MVSK - MV Sharpe',linetype='N')+theme();savep(p,'06_U_convergence_sharpe',12,7)
}
if(nrow(COR)){
  p<-gg$ggplot(COR,gg$aes(l1_weight_change,utility_change))+gg$geom_hline(yintercept=0,linetype=2)+gg$geom_point(alpha=.35)+gg$facet_grid(factor(N)~design,scales='free')+gg$labs(title='How much did the v18 numerical correction change portfolios?',subtitle='In-sample selected utility is path-dependent after the first rebalance; interpret as protocol impact, not a pure basin test',x='L1 change in MVSK weights: v17 to v18',y='Selected utility change')+theme();savep(p,'07_v17_v18_portfolio_correction',13,8)
}
if(nrow(placebo)){p<-gg$ggplot(placebo,gg$aes(actual_minus_mean_placebo))+gg$geom_histogram(bins=30)+gg$geom_vline(xintercept=0,linetype=2)+gg$facet_grid(metric~DesignLabel,scales='free')+gg$labs(title='Information-placebo advantage distribution',x='Actual MVSK minus mean placebo',y='Cells')+theme();savep(p,'08_placebo_advantage_distribution',12,8)}
if(nrow(conc)){C<-conc[conc$model%in%c('MV','MVSK_EMP_XI2'),];p<-gg$ggplot(C,gg$aes(effective_holdings,linetype=model))+gg$geom_density()+gg$facet_grid(factor(N)~DesignLabel,scales='free')+gg$labs(title='Does MVSK buy performance by concentrating more?',x='Effective holdings (1 / HHI)',y='Density',linetype=NULL)+theme();savep(p,'09_effective_holdings_density',12,8)}
if(nrow(SAT)){
  SAT$plot_max_gap<-pmax(SAT$max_gap,1e-12)
  p<-gg$ggplot(SAT,gg$aes(K,plot_max_gap))+gg$geom_hline(yintercept=1e-5,linetype=2)+
    gg$geom_line(linewidth=.9)+gg$geom_point()+gg$scale_y_log10()+
    gg$labs(title='Fresh 20-vs-40 numerical saturation',
            subtitle='Dashed line is the unchanged 1e-5 materiality threshold; production K=20',
            x='Number of starts K',y='Maximum objective gap vs best-of-40 (log scale)')+theme()
  savep(p,'10_start_count_saturation',10,6.5)
}
if(nrow(BASIN)){
  p<-gg$ggplot(BASIN,gg$aes(first_K_within_material))+gg$geom_histogram(binwidth=1,boundary=.5)+
    gg$geom_vline(xintercept=20,linetype=2)+
    gg$labs(title='How deep did the fresh numerical search need to go?',
            subtitle='First K within 1e-5 of best-of-40; dashed line is production K=20',
            x='First sufficient K',y='Episodes')+theme()
  savep(p,'11_first_sufficient_K_distribution',9,6)
}
if(nrow(FRESH)){
  p<-gg$ggplot(FRESH,gg$aes(gap_40_minus_20))+gg$geom_histogram(bins=max(8,min(27,nrow(FRESH))))+
    gg$geom_vline(xintercept=1e-5,linetype=2)+
    gg$labs(title='Independent 20-vs-40 solver stress test',
            subtitle='27 fresh episodes unused by either previous numerical gate',
            x='Best-of-40 utility minus best-of-20 utility',y='Episodes')+theme()
  savep(p,'12_solver_20v40_gap_distribution',9,6)
}
if(nrow(CONVSTART)){
  p<-gg$ggplot(CONVSTART,gg$aes(start,valid_rate))+gg$geom_hline(yintercept=.9,linetype=2)+
    gg$geom_line(linewidth=.8)+gg$geom_point()+gg$scale_y_continuous(labels=sc$percent_format(accuracy=1),limits=c(0,1))+
    gg$labs(title='Convergence health by deterministic start index',
            subtitle='Repeated weak start indices would indicate a start-generator or solver pathology',
            x='Start index',y='Valid convergence rate')+theme()
  savep(p,'13_gate_convergence_by_start',10,6)
}

# Optional animations. They are presentation aids, never evidence.
if(requireNamespace('gganimate',quietly=TRUE)&&requireNamespace('gifski',quietly=TRUE)&&exists('AG')&&nrow(AG)){
  pa<-gg$ggplot(AG,gg$aes(date,Return,group=factor(N),linetype=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+gg$geom_line(linewidth=1)+gg$geom_point()+gg$facet_wrap(~DesignLabel,scales='free_y')+gg$labs(title='MVSK return edge through time: {frame_along}',x=NULL,y='Cross-universe mean MVSK - MV return',linetype='N')+theme()+gganimate::transition_reveal(date)
  try(gganimate::animate(pa,nframes=max(100,nrow(AG)),fps=12,width=1100,height=650,renderer=gganimate::gifski_renderer(file.path(anim,'01_edge_through_time.gif'))),silent=TRUE)
}
if(requireNamespace('gganimate',quietly=TRUE)&&requireNamespace('gifski',quietly=TRUE)&&nrow(uc)){
  us<-uc[uc$metric=='Sharpe',];pa<-gg$ggplot(us,gg$aes(U,estimate,group=factor(N),linetype=factor(N)))+gg$geom_hline(yintercept=0,linetype=2)+gg$geom_line(linewidth=1)+gg$geom_point()+gg$facet_wrap(~DesignLabel,scales='free_y')+gg$labs(title='Precision as universe coverage grows: U={frame_along}',x='U',y='MVSK - MV Sharpe',linetype='N')+theme()+gganimate::transition_reveal(U)
  try(gganimate::animate(pa,nframes=100,fps=12,width=1100,height=650,renderer=gganimate::gifski_renderer(file.path(anim,'02_U_convergence.gif'))),silent=TRUE)
}

# ---------- machine-readable headline / report scaffold ----------
primary<-read_if(file.path(root,'REPORT','tables','Table_2_primary_MVSK_vs_MV.csv'))
solver_health<-if(nrow(SE))c(total_episodes=nrow(SE),production_starts=production_K,min_converged=min(SE$converged),median_converged=median(SE$converged),pct_all_selected=mean(SE$converged==production_K),median_objective_spread=median(SE$objective_spread,na.rm=TRUE),max_objective_spread=max(SE$objective_spread,na.rm=TRUE))else numeric()
headline<-data.frame(metric=names(solver_health),value=as.numeric(solver_health));write.csv(headline,file.path(tabs,'solver_headline.csv'),row.names=FALSE)
lines<-c('# MVSK v19 (single-factor higher moments) report-plus scaffold','', '## Numerical credibility',if(length(solver_health))paste0('- Primary MVSK episodes: ',solver_health[['total_episodes']],'. Frozen production starts K=',production_K,'. Minimum converged starts: ',solver_health[['min_converged']], '/',production_K,'; median: ',solver_health[['median_converged']], '/',production_K,'; share with all K converged: ',sprintf('%.2f%%',100*solver_health[['pct_all_selected']]),'.') else '- Solver diagnostics unavailable.','- v18 selects only finite, feasible `convergence == 0` solutions. Production K=20 is frozen in advance and independently benchmarked against a 40-start reference on 27 fresh episodes excluded from both earlier numerical gates.','', '## What to report first','1. Primary MVSK-vs-MV inference with confidence intervals and multiplicity-adjusted p-values.','2. U-convergence: show whether estimates and precision stabilize by U=100.','3. Numerical correction impact: show how v18 differs from v17 rather than hiding the failed protocol.','4. Economic relevance: return, Sharpe, drawdown protection, turnover/cost and concentration together.','5. Mechanism: state-conditional edge, skew-vs-kurtosis ablations, information placebo and fourth-moment fragility.','', '## Interpretation cautions','- Free Yahoo/Wikipedia exact-PIT reconstruction is not CRSP-quality survivorship-free evidence.','- Repeated universe tracks improve cross-sectional coverage; they do not create independent market histories.','- Better in-sample optimizer utility does not guarantee better out-of-sample returns.','- Solver convergence is necessary for credibility but does not prove global optimality of a nonconvex objective.')
writeLines(lines,file.path(out,'REPORT_PLUS_README.md'))

# Checksummed manifest of report outputs.
files<-list.files(out,recursive=TRUE,full.names=TRUE);files<-files[file.info(files)$isdir%in%FALSE];base<-paste0(normalizePath(out,winslash='/'),'/');nf<-normalizePath(files,winslash='/');rel<-ifelse(startsWith(nf,base),substring(nf,nchar(base)+1L),basename(nf));man<-data.frame(file=rel,bytes=file.info(files)$size,sha256=vapply(files,function(f)digest::digest(file=f,algo='sha256'),character(1)));write.csv(man,file.path(out,'REPORT_PLUS_MANIFEST.csv'),row.names=FALSE)
message('REPORT_PLUS written to ',normalizePath(out,winslash='/',mustWork=TRUE))
