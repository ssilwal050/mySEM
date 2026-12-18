sources <- c(sources,list(
 c('Little (1988). A test of missing completely at random for multivariate data.','https://doi.org/10.1080/01621459.1988.10478722'),
 c('Bartlett (1950). Tests of significance in factor analysis.','https://doi.org/10.1111/j.2044-8317.1950.tb00285.x'),
 c('Mardia (1970). Measures of multivariate skewness and kurtosis with applications.','https://doi.org/10.1093/biomet/57.3.519'),
 c('MASS. Robust estimation of multivariate location and scatter.','https://stat.ethz.ch/R-manual/R-devel/library/MASS/html/cov.rob.html'),
 c('MacCallum et al. (1993). Equivalent models in covariance structure analysis.','https://doi.org/10.1037/0033-2909.114.1.185'),
 c('lavaan. Likelihood ratio tests and adjusted difference tests.','https://search.r-project.org/CRAN/refmans/lavaan/html/lavTestLRT.html'),
 c('lavaan. Categorical data and exogenous covariates.','https://lavaan.ugent.be/tutorial/cat.html'),
 c('Henze & Zirkler (1990). Multivariate normality tests.','https://doi.org/10.1080/03610929008830400'),
 c('Bollen (1989). Political Democracy, lavaan structural equation modeling example.','https://lavaan.ugent.be/tutorial/sem.html')
))
# Only compare fits from this session, with the same data and estimation settings.
compare_models <- function(a,data,syntax,nested=FALSE){
  bspec <- parse_model(syntax)
  check(setequal(a$spec$ov,bspec$ov),'Use exactly the same observed variables in A and B so the sample and fit measures are comparable.')
  check(!identical(a$spec$text,bspec$text),'Edit Model B to test a different hypothesis.')
  if(a$fixed)check(setequal(a$spec$x,bspec$x),'Use the same conditional predictors for both categorical models.')
  b <- fit_model(data,syntax,a$est,a$missing,a$ordered)
  check(identical(a$fixed,b$fixed) && a$n==b$n && identical(sort(lavaan::lavInspect(a$fit,'case.idx')),sort(lavaan::lavInspect(b$fit,'case.idx'))),
        'Models differ in their cases or predictor treatment. Check the specifications.')
  row <- function(z) data.frame(N=z$n,Parameters=as.integer(z$npar),df=as.integer(z$df),ChiSq=z$chisq,Calculation=z$family,
             as.list(z$values),AIC=z$aic,BIC=z$bic)
  tab <- data.frame(Model=c('A','B'),rbind(row(a),row(b)),row.names=NULL)
  notes <- c(paste('Both models used',a$est,'with',a$n,'matching cases. A is your current fit. B uses the same estimator without repeating any case bootstrap.'))
  tie <- a$df==b$df && isTRUE(abs(a$chisq-b$chisq)<.001)
  if(tie)notes<-c(notes,'Nearly identical fit. These models have the same degrees of freedom and nearly the same test statistic. This sample cannot distinguish the explanations by fit alone. Similar fit does not prove mathematical equivalence or establish causal direction. [28]')
  if(!tie && a$family==b$family && all(is.finite(c(a$values,b$values))))notes<-c(notes,
    sprintf('B minus A gives ΔCFI %+.4f and ΔRMSEA %+.4f. Higher CFI and lower RMSEA favor closer fit. Consider uncertainty, simplicity and theory together.',b$values[1]-a$values[1],b$values[3]-a$values[3]))
  if(a$family!=b$family) notes<-c(notes,'Different fit calculations were available. Avoid direct comparisons of robust and scaled indices.')
  if(!tie && is.finite(a$aic) && is.finite(b$aic))notes<-c(notes,sprintf('B minus A gives ΔAIC %+.2f and ΔBIC %+.2f. Negative differences favor B on that criterion. These are relative penalties for complexity.',b$aic-a$aic,b$bic-a$bic))
  if(nested){
    check(a$df!=b$df,'A nested test needs different degrees of freedom. Clear the nested option to compare fit descriptively.')
    check(!a$boot,'Use a fit without bootstrap standard errors for the nested test.')
    test <- lavaan::lavTestLRT(a$fit,b$fit)
    p<-test[2,'Pr(>Chisq)'];stat<-test[2,'Chisq diff']
    check(is.finite(p) && is.finite(stat) && stat>=0,'Difference test unavailable. Confirm nesting and identification.')
    notes<-c(notes,sprintf('Assuming the nesting you confirmed, %s has more restrictions. %s difference χ²(%d) = %.3f, p %s. %s [29]',
      if(a$df>b$df)'A' else 'B',if(a$est=='ML')'Conventional' else 'Adjusted',abs(a$df-b$df),stat,pval(p),
      if(p<.05)'The restrictions reduce fit at the 5% level.' else 'The test found insufficient evidence of worse fit. This cannot establish equivalence.'))
  } else notes<-c(notes,'A difference test requires nested models. Do not subtract scaled chi-square statistics directly. [29]')
  list(table=tab,notes=notes,warnings=unique(c(a$warnings,b$warnings)))
}
fit_story <- function(z){
  d<-z$pe; a<-d[d$op=='~',];r<-d[d$op=='r2' & d$lhs %in% a$lhs,]
  notes<-character()
  if(nrow(r))notes<-c(notes,paste('Estimated in-sample variation explained for modeled outcomes',
       paste(sprintf('%s (%.1f%%)',r$lhs,100*r$est),collapse=', '),if(length(z$ordered))'using an underlying response scale for ordered outcomes.'))
  if(length(z$spec$lv)==3 && nrow(a)==3 && all(c(a$lhs,a$rhs) %in% z$spec$lv) && length(unique(apply(a[c('lhs','rhs')],1,function(v)paste(sort(v),collapse='/'))))==3)
    notes<-c(notes,'All three factors are connected. A correlated-factor model or a different ordering may fit equally well. Use Compare to test a competing explanation. Timing and subject knowledge must justify the arrows. [28]')
  if(sum(d$op=='=~' & d$rhs %in% z$spec$lv)==3)
    notes<-c(notes,'With three lower-level factors a single higher-order factor can reproduce the same correlations. Check theory and compare a correlated-factor alternative. [28]')
  if(z$df>0 && NROW(z$residual)){
    v<-z$residual[1,]
    notes<-c(notes,sprintf('The largest absolute residual involves %s and %s (%+.3f). The model %s their association. Review shared wording or omitted structure before changing the model.',v$First,v$Second,v$Residual,if(v$Residual>0)'underestimates' else 'overestimates'))
  }
  if(NROW(z$extra$pairs) && any(z$extra$pairs$Review=='Yes',na.rm=TRUE)) notes<-c(notes,'Some factor correlations reach a square root of AVE. Review discriminant validity under Diagnostics.')
  if(z$rows>z$n)notes<-c(notes,sprintf('%d rows were excluded from this fit. Compare the retained cases with the original sample.',z$rows-z$n))
  if(length(z$ordered))notes<-c(notes,'Effects on ordered outcomes refer to latent response scores. A slope or indirect effect is not a percentage-point change in probability.')
  notes
}
read_parameter <- function(x,z,level){
  if(level=='research' && x$op %in% c('~','=~',':=','~~') && !(x$op=='~~' && x$lhs==x$rhs))return(interpret(x))
  if(level=='technical')return(sprintf('%s %s %s · B = %s · SE = %s · standardized = %s · z = %s · p %s · 95%% CI [%s, %s] · %s',
    x$lhs,x$op,x$rhs,fmt(x$est),fmt(x$se),fmt(x$std.all),fmt(x$z),pval(x$pvalue),fmt(x$ci.lower),fmt(x$ci.upper),z$est))
  v<-fmt(x$est)
  q<-switch(x$op,
   '~'=paste('For a one-unit increase in',x$rhs,', the estimated change in',x$lhs,if(x$lhs %in% z$ordered)'on its underlying scale','is',v,'with other predictors held constant.'),
   '=~'=paste(x$rhs,'has a standardized loading of',fmt(x$std.all),'on',x$lhs,'. Its sign depends on the coding and factor orientation.'),
   ':='=paste('The combination',x$rhs,'gives',v,'for',x$lhs,'. Check the path labels before interpreting this as an indirect or total effect.'),
   '~~'=if(x$lhs==x$rhs)paste('The estimated variance is',v,'. For a predicted variable this is the variation left unexplained.') else paste('The covariance is',v,'. For predicted variables it refers to their remaining variation.'),
   '~1'=paste('The expected value at zero on all predictors, or the mean without predictors, is',v,'.'),
   '|'=paste('The boundary between adjacent response categories is',v,'on the underlying scale.'),
   'r2'=sprintf('The model explains %.1f%% of variation in %s in this sample.',100*x$est,x$lhs),
   paste('Estimate',v))
  if(x$op=='r2')return(q)
  paste(q,if(!is.finite(x$se)||x$se==0)'This value is fixed or lacks an uncertainty estimate.' else if(is.finite(x$ci.lower*x$ci.upper))
    sprintf('The 95%% interval [%s, %s] %s.',fmt(x$ci.lower),fmt(x$ci.upper),
      if(x$ci.lower*x$ci.upper<=0)'includes zero' else 'excludes zero') else 'No interval is available.')
}
tool_story <- function(z,mode){
  a<-z$sections[[1]]$table;b<-z$sections[[2]]$table
  switch(mode,
    groups={
      i<-match('Scalar',b$Model); j<-match('Paths',b$Model)
      paste(sprintf('Equal intercepts change CFI by %+.3f and RMSEA by %+.3f.',b$DeltaCFI[i],b$DeltaRMSEA[i]),
        if(anyNA(c(b$DeltaCFI[i],b$DeltaRMSEA[i])))'Some fit indices were unavailable. Review estimation warnings.' else if(b$DeltaCFI[i]< -.01 || b$DeltaRMSEA[i]>.015)'This raises a practical concern about comparing group means. Investigate item differences before interpreting group contrasts.' else 'Inspect each step and the group sizes before comparing group means.',
        'Changes of −.010 in CFI or +.015 in RMSEA are rough prompts, not universal rules. [19]',
        if(!is.na(j))paste('The separate path-equality test against Scalar gives p',b$p[j],'. Interpret it only if the measurement assumptions are defensible.'))
    },
    efa={
      m<-abs(as.matrix(b[,2:(ncol(b)-1),drop=FALSE]))
      hits<-b$Item[rowSums(m>=.3)>1]
      paste('Items with absolute pattern coefficients of at least .30 on several factors include',if(length(hits))paste(hits,collapse=', ') else 'none',
        '. This descriptive flag can identify ambiguous items. Review content before excluding any.')
    },
    pls=paste('Estimated in-sample explained variation',paste(sprintf('%s %.1f%%',b$Outcome,100*b$R2),collapse=', '),'. These sample estimates have no bootstrap intervals.'),
    mod=sprintf('Moving from one SD below to one SD above the moderator mean changes the estimated %s from %.3f to %.3f. Use the intervals to assess uncertainty.',if(nrow(b)==4)'indirect effect' else 'slope',b$B[1],b$B[3]),
    power=sprintf('Estimated power ranges from %.1f%% to %.1f%% over these tested sizes. Try weaker paths to see how sensitive the plan is.',min(a$Power)*100,max(a$Power)*100))
}
