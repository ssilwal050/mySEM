# Interpretations are deterministic and use only the fitted model.
sources <- list(
 c('Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. Journal of Statistical Software, 48(2), 1–36.','https://doi.org/10.18637/jss.v048.i02'),
 c('lavaan project. Estimators, robust tests, missing values and bootstrap inference.','https://lavaan.ugent.be/tutorial/est.html'),
 c('Li, C.-H. (2016). Confirmatory factor analysis with ordinal data. Behavior Research Methods, 48, 936–949.','https://doi.org/10.3758/s13428-015-0619-7'),
 c('Enders, C. K. & Bandalos, D. L. (2001). The relative performance of full information maximum likelihood estimation for missing data.','https://doi.org/10.1207/S15328007SEM0803_5'),
 c('Hu, L. & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis.','https://doi.org/10.1080/10705519909540118'),
 c('Groskurth, K., Bluemke, M. & Lechner, C. M. (2024). Why we need to abandon fixed cutoffs for goodness-of-fit indices.','https://doi.org/10.3758/s13428-023-02193-3'),
 c('Jorgensen, T. D. et al. semTools. Composite reliability and average variance extracted.','https://cran.r-project.org/package=semTools'),
 c('Fornell, C. & Larcker, D. F. (1981). Evaluating structural equation models with unobservable variables and measurement error.','https://doi.org/10.1177/002224378101800104'),
 c('MacKinnon, D. P., Lockwood, C. M. & Williams, J. (2004). Confidence limits for the indirect effect.','https://doi.org/10.1207/s15327906mbr3901_4'),
 c('lavaan project. Mediation syntax and parameter definitions.','https://lavaan.ugent.be/tutorial/mediation.html'),
 c('Chang, W. et al. Shiny. Web application framework for R.','https://doi.org/10.32614/CRAN.package.shiny'),
 c('Holzinger, K. J. & Swineford, F. (1939). A study in factor analysis. Cognitive test scores distributed with lavaan.','https://lavaan.ugent.be/tutorial/cfa.html'),
 c('Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data.','https://doi.org/10.1080/00273171.2020.1717922')
)
refs <- function() tagList(h3('Methods & references'),p('Numbers in the guide point to these sources.'),
 tags$ol(lapply(sources,function(s) tags$li(tags$a(href=s[2],target='_blank',rel='noopener noreferrer',s[1])))),
 p(paste('Runtime',R.version.string,'·',paste(sapply(c('shiny','lavaan','semTools'),function(x) paste(x,packageVersion(x))),collapse=' · '))))
show_table <- function(d) {
 if(!NROW(d)) return(p('No applicable parameters.'))
 div(class='scroll',tags$table(tags$thead(tags$tr(lapply(names(d),tags$th))),
   tags$tbody(lapply(seq_len(nrow(d)),function(i) tags$tr(lapply(d,function(x) tags$td(if(is.numeric(x) && !is.integer(x)) fmt(x[i]) else as.character(x[i]))))))))
}
method_note <- function(z) paste(switch(z$est,
 MLR='MLR fits continuous outcomes by maximum likelihood with sandwich standard errors and a scaled test. It allows some departure from normality, but does not correct dependence or misspecification. [1, 2]',
 ML='ML fits a continuous joint model. Conventional tests rely on multivariate normality. [1, 2]',
 WLSMV=paste('WLSMV estimates thresholds and uses diagonally weighted least squares with robust errors and an adjusted test. Coefficients for ordered items refer to underlying continuous responses. Ordered variables include',paste(z$ordered,collapse=', '),'. Check for sparse categories. [2, 3, 13]')),
 if(z$missing=='fiml') 'Full information ML uses available observations assuming ignorable missingness (MAR given modeled data) and a correctly specified likelihood. [4]' else 'Listwise deletion excludes incomplete cases. It can bias results if missingness is systematic. [4]',
 if(isTRUE(z$fixed)) 'Observed exogenous predictors are conditioned on as fixed covariates. [30]',
 z$cleaning,
 sprintf('Used %d of %d rows.',z$n,z$rows),
 if(z$boot>0) paste(z$boot,'case resamples provide bootstrap standard errors and percentile intervals. Use more resamples for final inference and check failed draws. [9]') else 'Intervals use normal approximations and the delta method for defined effects. Indirect effects can be skewed. [9, 10]')
global_note <- function(z) {
 if(z$df==0) return('Zero degrees of freedom. This model has no overidentifying restrictions to test. Global fit indices would be uninformative, so they are hidden. Interpret estimates cautiously.')
 if(!is.finite(z$p)) return('The exact-fit test is unavailable. Check warnings and identification before interpreting estimates.')
 paste(if(z$est=='ML') 'Conventional' else 'Adjusted',sprintf('χ²(%d) = %s, p %s.',as.integer(z$df),fmt(z$chisq),if(z$p<.001) '< .001' else paste('=',pval(z$p))),
 if(z$p<.05) 'The data show evidence against exact fit at the 5% level. Inspect the largest residuals before revising the theory.' else 'The test does not reject exact fit at the 5% level. Limited power can hide misspecification, and alternative models may fit equally well.')
}
guide <- function(z) {
 v <- z$values
 tagList(h3('Reading the fit'),p(global_note(z)),
 if(z$df>0) tagList(
 p(sprintf('CFI %s and TLI %s compare the model with an independence baseline. Values nearer 1 indicate greater improvement. TLI penalizes complexity and can exceed 1. Both use the %s calculation. [5, 6]',fmt(v[1]),fmt(v[2]),z$family)),
 p(sprintf('RMSEA %s estimates approximate error per degree of freedom. The 90%% interval spans %s to %s. Smaller is better, but estimates can be unstable with few degrees of freedom. [5, 6]',fmt(v[3]),fmt(z$ci[1]),fmt(z$ci[2]))),
 p(sprintf('SRMR %s summarizes standardized residual size. Smaller values mean closer average reproduction, yet a few poorly fitted pairs can remain. No single cutoff validates a model. [5, 6]',fmt(v[4])))),
 if(is.finite(z$aic)) p(sprintf('AIC %s and BIC %s balance likelihood and complexity. Compare lower values only among models fitted to the same cases, variables and likelihood.',fmt(z$aic,1),fmt(z$bic,1))),
 h3('Identification and sample size'),
 p(sprintf('%d cases for %d free parameters with %d degrees of freedom.',z$n,z$npar,z$df),
   if(length(z$rank))paste('Local derivative rank',z$rank[1],'of',z$rank[2],'.',
    if(z$rank[1]<z$rank[2])'Check redundant parameters and equality constraints before interpreting results.' else 'Full local rank alone cannot establish global identification.'),
   'There is no universal cases-per-parameter rule. Use a simulation for your specific model. The Power tab covers only simple observed mediation. [21]'),
 h3('Estimation choices'),p(method_note(z)),
 p('Rows are assumed independent. In continuous SEM, observed predictors are modeled as random. The first loading fixes each factor’s scale. Check sampling, coding, timing and confounding. A fitted arrow alone cannot establish causality. [1]'))
}
label_path <- function(d) {
 ifelse(d$op=='~',paste(d$rhs,'→',d$lhs),ifelse(d$op=='=~',paste(d$lhs,'→',d$rhs),
 ifelse(d$op=='~~' & d$lhs!=d$rhs,paste(d$lhs,'↔',d$rhs),ifelse(d$op==':=',paste(d$lhs,'=',d$rhs),
 ifelse(d$op=='|',paste(d$lhs,d$rhs),d$lhs)))))
}
interpret <- function(x) {
 interval <- if(!is.finite(x$se)||x$se==0) 'This parameter is fixed or has no sampling error estimate.' else if(!all(is.finite(c(x$ci.lower,x$ci.upper)))) 'Interval unavailable.' else paste0('95% interval for the unstandardized estimate [',fmt(x$ci.lower),', ',fmt(x$ci.upper),'] ',if(x$ci.lower*x$ci.upper>0) 'excludes zero.' else 'includes zero. The sign remains uncertain.')
 paste(switch(x$op,
 '~'=sprintf('A one standard deviation increase in %s corresponds to a %s SD change in %s, holding its other modeled predictors constant.',x$rhs,fmt(x$std.all),x$lhs),
 '=~'=sprintf('%s has a standardized loading of %s on %s. Magnitude reflects association and the sign depends on factor orientation.',x$rhs,fmt(x$std.all),x$lhs),
 ':='=paste('The defined effect',x$lhs,'uses',x$rhs,'and equals',fmt(x$est),'on the original scale.'),
 '~~'=paste('The estimated covariance is',fmt(x$est),'. For endogenous variables this concerns their residuals.'),
 paste('Estimate',fmt(x$est))),interval)
}
estimates <- function(z,level='research') {
 d <- z$pe
 groups <- list('Structural paths'=d$op=='~','Defined effects'=d$op==':=','Factor loadings'=d$op=='=~',
 'Covariances'=d$op=='~~' & d$lhs!=d$rhs,'Variances'=d$op=='~~' & d$lhs==d$rhs,
 'Means and intercepts'=d$op=='~1','Thresholds'=d$op=='|','Explained variance'=d$op=='r2')
 tagList(h3('Parameter estimates'),
 p('B is the original-scale estimate. Std. uses standardized variables. SE measures uncertainty in B, z divides B by SE and p tests a zero coefficient with a two-sided normal reference. The 95% limits apply to B. A dash means unavailable. [1, 2]'),
 if(length(z$ordered))p('A fitted path to an ordered outcome is on a latent response scale. It is not a change in probability.'),
 p('A fixed first loading of 1 sets a scale. A threshold separates adjacent ordered categories. Intercepts are expected responses at zero predictors. Variances of endogenous variables describe unexplained variation.'),
 lapply(names(groups),function(n) {
  a <- d[groups[[n]],,drop=FALSE]
  if(!nrow(a)) return(NULL)
  tagList(h4(n),show_table(data.frame(Parameter=label_path(a),B=a$est,Std.=a$std.all,SE=a$se,z=a$z,p=pval(a$pvalue),Lower=a$ci.lower,Upper=a$ci.upper)),
   tags$details(tags$summary('Explain each estimate'),lapply(seq_len(nrow(a)),function(i) p(strong(label_path(a[i,]),' · '),read_parameter(a[i,],z,level)))))
 }))
}
diagnostics <- function(z) {
 r <- subset(z$pe,op=='r2')
 tagList(h3('Explained variance'),p('R² is the share of outcome variation explained within this sample. Indicator R² concerns measurement, while outcome R² concerns prediction. High R² does not establish causality.'),
 show_table(data.frame(Variable=r$lhs,'R²'=r$est,check.names=FALSE)),h3('Measurement quality'),
 if(is.null(z$rel)) p('Reliability and AVE require eligible first-order factors without cross-loadings.') else tagList(
 show_table(z$rel),p('Omega estimates model-based reliability of a unit-weighted composite. AVE summarizes variance captured by a factor across indicators. For ordinal items, omega uses the observed scale and AVE uses the underlying response scale. Inspect loadings and content before removing items. [7, 8]')),
 h3('Largest residuals'),p('These are observed minus implied associations on a standardized scale. Positive values mean the model underpredicts the association. Explore omitted structure using theory and validate revisions on new data.'),
 show_table(z$residual),
 h3('Discriminant validity'),
 if(is.null(z$extra$pairs)) p('HTMT requires two or more eligible first-order factors, unique indicators and usable complete cases.') else tagList(
  p(sprintf('HTMT uses absolute item correlations from %d complete cases. Larger ratios suggest more overlap. AbsR is the absolute fitted factor correlation. Review flags pairs where AbsR reaches either square root of AVE. Examine item content and uncertainty before merging factors. [8, 22]',z$extra$n)),
  show_table(z$extra$pairs)),
 h3('Modification indices'),
 if(!NROW(z$extra$mi)) p('No indices available. This screen is limited to overidentified continuous models with at most 20 measured variables.') else tagList(
  p('MI approximates the decrease in conventional chi-square if one fixed parameter were freed. EPC gives its expected change, and StdEPC puts it on a standardized scale. These exploratory scores are not robust difference tests. Justify changes substantively and cross-validate them. [23]'),
  show_table(z$extra$mi)))
}
