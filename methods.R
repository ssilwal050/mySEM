# Each tool returns printable sections with its analysis sample and method.
section <- function(title, text, table=NULL) list(title=title,text=text,table=table)
study <- function(title, note, ..., refs) list(title=title,note=note,sections=list(...),refs=refs)

complete_data <- function(d,vars) {
  check(length(vars)>1 && length(vars)<=30 && !anyDuplicated(vars) && all(vars %in% names(d)),
        'Choose distinct columns from the current data (2–30 variables).')
  x <- d[,vars,drop=FALSE]
  check(all(vapply(x,is.numeric,logical(1))),'Use continuous numeric variables for this analysis.')
  x <- x[complete.cases(x),,drop=FALSE]
  check(nrow(x)>max(9,ncol(x)) && all(is.finite(as.matrix(x))) &&
          all(vapply(x,sd,numeric(1))>0),'Check for insufficient complete cases, constant variables or infinite values.')
  x
}
sample_note <- function(x,d) sprintf('%d of %d cases have complete data for these variables. Check whether exclusions could bias results.',nrow(x),nrow(d))

efa_study <- function(data,items,k,rotation) {
  x <- complete_data(data,items)
  n <- nrow(x); p <- ncol(x)
  check(k %in% 1:10 && k<p && ((p-k)^2-p-k)>=0,'Too many factors for this item count. Reduce the number of factors or add indicators.')
  check(rotation %in% c('promax','varimax','none'),'Choose an available rotation.')
  r <- cor(x)
  eig <- function(m) eigen(m,symmetric=TRUE,only.values=TRUE)$values
  ev <- eig(r)
  check(min(ev)>1e-7,'The item correlation matrix is singular. Check for duplicate columns and linear combinations.')
  partial <- cov2cor(solve(r))
  diag(partial) <- diag(r) <- 0
  kmo <- sum(r^2)/(sum(r^2)+sum(partial^2))
  # Horn-style parallel analysis, PCA eigenvalues with a 95th percentile null.
  null <- withr::with_seed(72,apply(rWishart(200,n-1,diag(p)),3,function(w) eig(cov2cor(w))))
  threshold <- apply(null,1,quantile,probs=.95)
  retained <- which(c(ev<=threshold,TRUE))[1]-1
  if(k==1) rotation <- 'none'
  fit <- withr::with_seed(42,stats::factanal(x,k,rotation=rotation,control=list(nstart=3)))
  load <- unclass(fit$loadings)
  patterns <- data.frame(Item=names(x),load,Uniqueness=fit$uniquenesses,check.names=FALSE)
  study('Exploratory factor analysis',sample_note(x,data),
    section('Selecting dimensions',sprintf('KMO = %.3f. Values closer to 1 mean small partial correlations relative to the item correlations. The first %d consecutive eigenvalues exceed the 95th percentile from 200 independent normal samples of this size. This component-based screen informs but does not determine your factor count. [14, 15]',kmo,retained),
            data.frame(Rank=seq_len(p),Observed=ev,Null95=threshold)),
    section('Pattern loadings',paste('Maximum likelihood with',k,'factor(s) and',rotation,'rotation.',
        switch(rotation,promax='Promax permits correlated factors. Pattern coefficients adjust for the other factors.',
               varimax='Varimax keeps the rotated factors orthogonal.',none='No rotation was applied.'),
        'Uniqueness is variance outside the common factors. Inspect cross-loadings and very low uniqueness. Confirm the structure on independent data. [16]'), patterns),
    section('Model test',if(fit$dof>0) sprintf('The exact-fit test gives χ²(%d) = %.2f, p %s. Small p values suggest the factors leave systematic residual covariance. The ML test assumes multivariate normality.',fit$dof,fit$STATISTIC,if(fit$PVAL<.001) '< .001' else paste('=',fmt(fit$PVAL))) else 'No degrees of freedom remain for a model test.'),
    refs=c(14,15,16))
}

# Extract a first-order measurement and structural model, excluding defined effects.
blocks_of <- function(d,model) {
  s <- parse_model(model)
  check(all(s$ov %in% names(d)) && !any(s$lv %in% names(d)),'Check factor and indicator names against the current dataset.')
  pt <- lavaan::lavaanify(s$text,auto=FALSE)
  check(!any(pt$op=='~~' & pt$user==1),'Remove explicit covariance terms for this tool.')
  a <- pt[pt$op=='=~',]
  blocks <- split(a$rhs,factor(a$lhs,levels=s$lv))
  p <- pt[pt$op=='~',]
  check(length(blocks)>0 && all(lengths(blocks)>=2) && !anyDuplicated(a$rhs) &&
    all(a$rhs %in% s$ov) && all(c(p$lhs,p$rhs) %in% s$lv),
    'Use distinct first-order factors with at least two unique indicators each and paths between factors only.')
  list(s=s,blocks=blocks,paths=p,syntax=paste(c(paste(a$lhs,'=~',a$rhs),if(nrow(p)) paste(p$lhs,'~',p$rhs)),collapse='\n'))
}

pls_study <- function(data,model) {
  b <- blocks_of(data,model)
  p <- b$paths
  check(nrow(p)>0 && setequal(c(p$rhs,p$lhs),b$s$lv),'Add directed paths so every factor is connected.')
  # plspm requires a lower-triangular structural matrix.
  remaining <- b$s$lv
  ord <- character()
  while(length(remaining)){
    next_nodes <- setdiff(remaining,p$lhs[p$rhs %in% remaining])
    check(length(next_nodes)>0,'PLS requires a recursive model. Remove circular paths.')
    ord <- c(ord,next_nodes)
    remaining <- setdiff(remaining,next_nodes)
  }
  x <- complete_data(data,b$s$ov)
  mat <- matrix(0,length(ord),length(ord),dimnames=list(ord,ord))
  mat[cbind(p$lhs,p$rhs)] <- 1
  fit <- plspm::plspm(x,mat,b$blocks[ord],modes=rep('A',length(ord)),scheme='path',scaled=TRUE,maxiter=300)
  path <- fit$path_coefs[cbind(p$lhs,p$rhs)]
  check(all(is.finite(path)) && all(is.finite(fit$outer_model$loading)),'Unstable composite solution. Inspect collinearity and coding.')
  r2 <- fit$inner_summary[unique(p$lhs),'R2']
  study('Partial least squares SEM',sample_note(x,data),
    section('Structural paths','These standardized paths describe associations between estimated composite scores, adjusting for other predictors of each outcome. This analysis uses reflective Mode A blocks and path weighting. Labels, defined effects and equality constraints are not used. These are descriptive estimates without significance tests. [17]',
            data.frame(From=p$rhs,To=p$lhs,Coefficient=path)),
    section('Explained variance','R² measures variation in each outcome score explained in this sample. Test prediction on held-out observations before claiming generalizability.',
            data.frame(Outcome=unique(p$lhs),R2=r2)),
    section('Indicator model','Weights combine standardized items into scores. Loadings measure item–score correlations. Check direction and content, especially for reverse-coded items.',
            fit$outer_model[,c('block','name','weight','loading','communality')]),refs=17)
}

groups_study <- function(data,model,group) {
  b <- blocks_of(data,model)
  check(length(group)==1 && group %in% names(data) && !group %in% b$s$ov,'Choose a grouping column outside the model.')
  keep <- complete.cases(data[c(group,b$s$ov)])
  x <- complete_data(data[keep,,drop=FALSE],b$s$ov)
  x$groupID_internal <- as.character(data[[group]][keep])
  sizes <- table(x$groupID_internal)
  check(length(sizes) %in% 2:6 && all(sizes>max(9,length(b$s$ov))),
        'Use 2–6 groups with more complete cases per group than modeled items and at least 10 each.')
  levels <- list(Configural=character(),Metric='loadings',Scalar=c('loadings','intercepts'),
                 Strict=c('loadings','intercepts','residuals'))
  if(nrow(b$paths)) levels$Paths <- c('loadings','intercepts','regressions')
  fitted <- lapply(names(levels),function(stage){
    fit <- lavaan::sem(b$syntax,data=x,group='groupID_internal',group.equal=levels[[stage]],estimator='ML',meanstructure=TRUE)
    check(lavaan::lavInspect(fit,'converged') && isTRUE(lavaan::lavInspect(fit,'post.check')) &&
       all(is.finite(diag(lavaan::vcov(fit)))) && lavaan::fitMeasures(fit,'df')>0,
       paste(stage,'model failed checks. Review group sizes, scaling and identification.'))
    fit
  })
  names(fitted) <- names(levels)
  parent <- c('','Configural','Metric','Scalar','Scalar')[seq_along(levels)]
  indices <- t(vapply(fitted,function(f) as.numeric(lavaan::fitMeasures(f,c('chisq','df','cfi','rmsea','srmr'))),numeric(5)))
  colnames(indices) <- c('Chisq','df','CFI','RMSEA','SRMR')
  prev <- indices[match(parent,rownames(indices)),,drop=FALSE]
  change <- indices-prev
  delta_p <- pchisq(change[,1],change[,2],lower.tail=FALSE)
  pe <- lavaan::parameterEstimates(fitted$Scalar,standardized=TRUE)
  paths <- any(pe$op=='~')
  params <- pe[pe$op==if(paths) '~' else '=~',]
  groups <- lavaan::lavInspect(fitted$Scalar,'group.label')
  study('Multigroup SEM and invariance',paste(sample_note(x,data),'Grouping by',group,'·',paste(names(sizes),sizes,collapse=' / ')),
    section('Measurement invariance','Continuous ML fits share the factor pattern, then constrain loadings (metric), intercepts (scalar) and item residual variances (strict). If structural paths exist, Paths tests equal regressions against Scalar independently of Strict. Labels are released and defined effects omitted. [18, 19]',
            data.frame(Model=names(levels),indices)),
    section('Nested comparisons','Changes equal the candidate minus the named reference. Negative ΔCFI and positive ΔRMSEA indicate deterioration. The p column tests the added restrictions using the ML chi-square difference. Consider sample sizes and practical changes before comparing group means or paths.',
            data.frame(Model=names(levels)[-1],Reference=parent[-1],DeltaCFI=change[-1,3],DeltaRMSEA=change[-1,4],DeltaChi=change[-1,1],DeltaDF=change[-1,2],p=pval(delta_p[-1]))),
    section('Group estimates under scalar invariance','Read these estimates only if the scalar model is defensible. B is on the model scale. Standardized estimates also reflect group-specific dispersions. A difference in significance between groups alone does not demonstrate a difference in coefficients.',
            data.frame(Group=groups[params$group],Term=label_path(params),B=params$est,SE=params$se,Std=params$std.all)),refs=c(1,18,19))
}

moderation_study <- function(data,x,y,w,m='') {
  vars <- c(x,y,w,if(nzchar(m))m)
  d <- complete_data(data,vars)
  raw <- d
  names(d) <- c('X','Y','W','M')[seq_along(vars)]
  d$W <- as.numeric(scale(d$W))
  d$X <- d$X-mean(d$X)
  d$XW <- d$X*d$W
  mediated <- nzchar(m)
  text <- if(mediated) 'M ~ a*X + u*W + h*XW
Y ~ b*M + direct*X + v*W
low := a*b-h*b
meanW := a*b
high := a*b+h*b
index := h*b' else 'Y ~ a*X + u*W + h*XW
low := a-h
meanW := a
high := a+h'
  z <- fit_model(d,text,est='MLR',missing='listwise',fixed=TRUE)
  check(!length(z$warnings),paste(z$warnings,collapse=' '))
  tab <- function(op){
    a <- z$pe[z$pe$op==op,]
    data.frame(Term=label_path(a),B=a$est,SE=a$se,Lower=a$ci.lower,Upper=a$ci.upper,p=pval(a$pvalue))
  }
  params <- tab(':=')
  target <- if(mediated) tail(params,1) else tab('~')[tab('~')$Term=='XW → Y',]
  study(if(mediated)'First-stage moderated mediation' else 'Moderation',
    paste(sample_note(raw,data),paste(paste(names(d)[seq_along(vars)],vars,sep=' = '),collapse=' · ')),
    section('Regression paths',paste('X is centered, W is standardized and XW is their product. The interaction estimates the change in the slope of X for each SD increase in W. MLR supplies robust standard errors. [2, 20]'),tab('~')),
    section('Conditional estimates',paste('Low, mean and high refer to W at −1, 0 and +1 SD.',
      if(mediated) 'The first three rows give conditional indirect effects. The index is the change in the indirect effect per SD of W.' else 'The rows show the simple slopes of X on Y.',
      sprintf('The %s is %.3f with a 95%% interval [%.3f, %.3f], which %s zero.',if(mediated)'index' else 'interaction',target$B,target$Lower,target$Upper,if(target$Lower*target$Upper>0)'excludes' else 'includes'),
      'These are large-sample intervals. Check support at the probe values and consider bootstrap intervals for products. No causal direction follows from the analysis alone.'),params),refs=c(2,9,20))
}

# Monte Carlo planning for an observed Gaussian mediation model.
# Wishart draws of the centered sums of squares are equivalent to sampling N normal rows.
power_study <- function(a,b,direct,n0,step,reps,goal,seed) {
  check(all(is.finite(c(a,b,direct,n0,step,reps,goal,seed))) &&
    all(abs(c(a,b,direct))<1) && n0>=20 && n0<=10000 && step>=1 && step<=2000 &&
    reps %in% c(500,2000,5000) && goal>.5 && goal<1 && seed>=1 && seed<=1e7 &&
    all(c(n0,step,seed)==floor(c(n0,step,seed))),'Check planning values. Use whole positive sample sizes and seed.')
  cov_xy <- direct+a*b; cov_my <- b+direct*a
  sigma <- matrix(c(1,a,cov_xy,a,1,cov_my,cov_xy,cov_my,1),3)
  check(min(eigen(sigma,symmetric=TRUE)$values)>1e-6,'The assumed paths leave no positive residual variance. Reduce their magnitudes.')
  one <- function(n){
    s <- rWishart(reps,n-1,sigma)
    ahat <- s[1,2,]/s[1,1,]
    residual_m <- s[2,2,]-ahat*s[1,2,]
    bhat <- (s[2,3,]-ahat*s[1,3,])/residual_m
    residual_y <- s[3,3,]-s[1,3,]^2/s[1,1,]-bhat^2*residual_m
    var_a <- residual_m/((n-2)*s[1,1,])
    var_b <- residual_y/((n-3)*residual_m)
    sobel <- ahat*bhat/sqrt(bhat^2*var_a+ahat^2*var_b)
    rate <- mean(abs(sobel)>qnorm(.975))
    data.frame(N=as.integer(n),Power=rate,MonteCarloSE=sqrt(rate*(1-rate)/reps))
  }
  results <- withr::with_seed(seed,do.call(rbind,lapply(n0+step*(0:7),one)))
  reached <- results$N[results$Power>=goal]
  study('Monte Carlo power for mediation',
    sprintf('X → M = %.3f, M → Y = %.3f, direct path = %.3f, indirect effect = %.3f. %d draws per size, seed %d.',a,b,direct,a*b,reps,seed),
    section('Sample size grid',paste(if(length(reached)) sprintf('The first tested size reaching %.0f%% estimated power is N = %d.',100*goal,reached[1]) else 'No tested size reached the target. Try a larger range.',
      'Monte Carlo SE describes simulation uncertainty. Compare a range of plausible effects and allow for attrition.'),results),
    section('Scope of the simulation','This planner assumes independent, complete observations of three jointly normal variables with unit population variances. It simulates their scatter matrices and tests the product with a two-sided Sobel test at α = .05. This approximation can be conservative near zero. Use model-specific simulation for latent measures, ordinal items or bootstrap inference. [9, 21]'),refs=c(9,21))
}

# Supplementary diagnostics for eligible fitted lavaan models.
extra_checks <- function(fit,pe,spec,d,ordered,df,rel) {
  pairs <- NULL; mi <- NULL; n <- 0
  if(length(spec$lv)>1 && !is.null(rel)) {
    a <- pe[pe$op=='=~',]
    syntax <- paste(paste(a$lhs,'=~',a$rhs),collapse='\n')
    clean <- d[complete.cases(d),,drop=FALSE]
    n <- nrow(clean)
    pairs <- tryCatch({
      check(n>ncol(clean),'Not enough complete cases.')
      ht <- semTools::htmt(syntax,data=clean,ordered=if(length(ordered)) ordered else NULL,htmt2=FALSE)
      rho <- lavaan::lavInspect(fit,'cor.lv')
      ave <- setNames(rel$AVE,rel$Factor)
      nm <- Reduce(intersect,list(names(ave),rownames(ht),rownames(rho)))
      comb <- t(combn(nm,2))
      x <- comb[,1]; y <- comb[,2]
      r <- abs(rho[comb])
      data.frame(First=x,Second=y,HTMT=as.numeric(ht[comb]),AbsR=as.numeric(r),
                 RootAVE1=unname(sqrt(ave[x])),RootAVE2=unname(sqrt(ave[y])),
                 Review=ifelse(r>=pmin(sqrt(ave[x]),sqrt(ave[y])),'Yes','No'),row.names=NULL)
    },error=function(e)NULL)
  }
  if(is.finite(df) && df>0 && !length(ordered) && length(spec$ov)<=20) {
    mi <- tryCatch({
      m <- lavaan::modindices(fit,sort.=TRUE,maximum.number=10)
      data.frame(Term=paste(m$lhs,m$op,m$rhs),MI=m$mi,EPC=m$epc,StdEPC=m$sepc.all)
    },error=function(e)NULL)
  }
  list(pairs=pairs,mi=mi,n=n)
}

sources <- c(sources,list(
 c('Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis.','https://doi.org/10.1007/BF02289447'),
 c('Kaiser, H. F. (1970). A second generation little jiffy.','https://doi.org/10.1007/BF02291817'),
 c('R Core Team. Maximum likelihood factor analysis and rotation.','https://stat.ethz.ch/R-manual/R-devel/library/stats/html/factanal.html'),
 c('Sanchez, G., Trinchera, L., Russolillo, G., & Bertrand, F. (2025). Partial least squares path modeling.','https://doi.org/10.32614/CRAN.package.plspm'),
 c('Meredith, W. (1993). Measurement invariance, factor analysis and factorial invariance.','https://doi.org/10.1007/BF02294825'),
 c('Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance.','https://doi.org/10.1080/10705510701301834'),
 c('Hayes, A. F. (2015). An index and test of linear moderated mediation.','https://doi.org/10.1080/00273171.2014.962683'),
 c('Muthén, L. K., & Muthén, B. O. (2002). How to use a Monte Carlo study to decide on sample size and determine power.','https://doi.org/10.1207/S15328007SEM0904_8'),
 c('Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for assessing discriminant validity.','https://doi.org/10.1007/s11747-014-0403-8'),
 c('lavaan project. Modification indices and expected parameter change.','https://lavaan.ugent.be/tutorial/modindices.html')
))
