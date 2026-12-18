# Data review is descriptive. Never infer constructs or delete rows from a profile.
recode_study <- function(d,codes,cols){
  if(length(codes) && length(cols)) for(v in intersect(names(d),cols)){
    x <- d[[v]]
    hit <- if(is.numeric(x)) x %in% suppressWarnings(as.numeric(codes)) else trimws(as.character(x)) %in% codes
    d[[v]][hit & !is.na(x)] <- NA
  }
  d
}
profile_data <- function(d){
  original <- attr(d,'original')
  if(is.null(original))original <- names(d)
  do.call(rbind,lapply(seq_along(d),function(i){
    v <- names(d)[i]; x <- d[[i]]; a <- x[!is.na(x)]
    k <- length(unique(a)); numeric <- is.numeric(x)
    valid <- numeric && all(is.finite(a))
    id <- grepl('(^|[._])(id|uuid|identifier|serial|rownum|index)($|[._])|^(respondent|participant|case|student|record|subject|person|patient|user|survey|sample|household)id$',v,ignore.case=TRUE) ||
      (valid && k>9 && k==length(a) && all(a==floor(a)) && (all(diff(a)==1)||all(diff(a)== -1)))
    kind <- if(id)'Possible ID' else if(k<2)'No variation' else if(!numeric)'Category / text' else if(!valid)'Non-finite' else if(k==2)'Binary' else if(k<=10 && all(a==floor(a))) 'Possible ordinal' else 'Continuous'
    codes <- intersect(c('-9999','-999','-99','-88','-77','9999','999','N/A','NULL','missing','NK'),as.character(a))
    flags <- c(if(length(codes))paste('Check code',paste(codes,collapse=', ')),
      if(k>1 && k<=10 && min(table(a))<5)'Sparse level (<5)')
    sk<-ku<-mu<-sig<-NA_real_
    if(valid && k>=2){
      mu <- mean(a);sig <- sd(a); t <- (a-mu)/sqrt(mean((a-mu)^2))
      sk<-mean(t^3);ku<-mean(t^4)-3
      if(any(abs(t)>4)) flags<-c(flags,paste(sum(abs(t)>4),'beyond 4 SD'))
    }
    data.frame(Name=v,Screen=kind,Missing=sum(is.na(x)),Distinct=k,Review=paste(flags,collapse=' · '),
      Mean=mu,SD=sig,Skew=sk,Excess=ku,Original=original[i],stringsAsFactors=FALSE)
  }))
}
flagged_items <- function(prof) prof$Name[prof$Screen %in% c('Possible ordinal','Binary')]
id_items <- function(prof) prof$Name[prof$Screen=='Possible ID']
analysis_data <- function(d,exclude){
  keep <- !names(d) %in% exclude
  out <- d[,keep,drop=FALSE]
  attr(out,'original') <- attr(d,'original')[keep]
  out
}
goals <- c('Test a factor or path model'='model','Explore item groups'='efa','Estimate composite paths'='pls',
  'Compare groups'='groups','Test an interaction'='mod','Plan a mediation study'='power')
designs <- c('Independent rows'='independent','Clustered or repeated observations'='cluster','Survey weights or complex sampling'='survey')
suggest_method <- function(d,prof,syntax,continuous=character(),design='independent',goal='model'){
  spec <- tryCatch(suppressWarnings(parse_model(syntax)),error=function(e)NULL)
  vars <- if(is.null(spec)) names(d) else intersect(spec$ov,names(d))
  ord <- setdiff(intersect(flagged_items(prof),vars),c(continuous,spec$x))
  missing <- sum(!complete.cases(d[vars]))
  fit <- !is.null(spec) && all(spec$ov %in% names(d)) && all(vapply(d[vars],is.numeric,logical(1)))
  cautions <- c(if(is.null(spec))'Build a model to refine this suggestion. The screen currently covers all included variables.',
    if(!is.null(spec) && !fit)'Check that every modeled column is included and coded numerically.',
    if(length(intersect(vars,id_items(prof))))'Possible identifiers are included. Check their purpose before proceeding.',
    if(any(prof$Name %in% vars & grepl('Check code',prof$Review)))'Verify possible missing codes against the questionnaire.',
    if(length(intersect(spec$x,flagged_items(prof))))'Observed predictors are numeric. Dummy-code unordered categories and check the assumed spacing of numeric predictors.',
    if(length(ord))'Confirm the natural order of categories. Use dummy codes for nominal predictors. Nominal outcomes with more than two categories require another model.')
  why <- switch(goal,
    model=if(length(ord)) paste('Possible ordered outcomes or indicators include',paste0(paste(ord,collapse=', '),'.'),'WLSMV models the category boundaries. Check sparse levels before fitting. [2, 3]')
      else paste('For continuous outcomes, MLR uses robust standard errors.',if(any(abs(prof$Skew[prof$Name %in% vars])>1,na.rm=TRUE))'Some variables show marked skew. Inspect extremes.' else 'Conventional ML is an alternative under multivariate normality.',if(grepl(':=',syntax,fixed=TRUE))'Consider ML case bootstrap intervals for indirect effects. [9]'),
    efa='Explore continuous items with parallel analysis and ML factor analysis. Confirm any structure on separate data.',
    pls='Choose this for reflective composite scores and descriptive paths. Use held-out data to assess prediction.',
    groups='Use a grouping column outside the continuous model. Establish measurement invariance before comparing paths or means.',
    mod='Use continuous scores and an interaction term. Add a mediator only if the proposed time order is defensible.',
    power='The planner generates new samples for three continuous mediation variables. It does not estimate power for a general SEM.')
  if(goal=='power') return(list(title='Power',text=why,can=FALSE))
  if(design!='independent')return(list(title='Specialized design needed',text=if(design=='cluster')
    'Rows may be dependent. Use a multilevel, longitudinal or cluster-adjusted analysis. These workspaces assume independent rows.' else
    'For weighted or complex surveys, use a design-aware estimator with the correct sampling information. These workspaces assume independent unweighted cases.',can=FALSE))
  if(goal!='model' && length(ord)) cautions<-c(cautions,'This workspace requires continuous measures. Review category codes, exclude grouping columns from the item list or use an ordinal method elsewhere.')
  est <- if(length(ord))'WLSMV' else 'MLR'
  note <- if(missing>0)paste(missing,'rows are incomplete across these columns.',
    if(goal=='model' && !length(ord))'FIML uses available information under a correctly specified model with ignorable missingness. [4]' else 'Check exclusions. This method requires complete cases on its selected variables.') else 'No missing cells in the screened columns.'
  list(title=if(goal=='model')paste('Consider',est) else names(modes)[match(goal,modes)],est=est,ord=ord,
       text=why,notes=c(note,cautions),can=goal=='model' && fit && length(vars)>1)
}
# Little's MCAR statistic from unrestricted ML moments and observed patterns.
little_test <- function(x){
  x<-x[rowSums(!is.na(x))>0,,drop=FALSE]
  groups<-split(seq_len(nrow(x)),apply(is.na(x),1,paste0,collapse=''))
  if(length(groups)<2 || length(groups)>60 || min(lengths(groups))<5 || ncol(x)>15)return(NULL)
  m <- lavaan::lavInspect(lavaan::lavCor(x,missing='fiml',output='fit'),'h1')
  df <- -ncol(x); stat <- 0
  for(i in groups){
    j <- !is.na(x[i[1],]); delta <- colMeans(x[i,j,drop=FALSE])-m$mean[j]
    df <- df+sum(j)
    stat <- stat+length(i)*sum(delta*solve(m$cov[j,j,drop=FALSE],delta))
  }
  if(df>0 && is.finite(stat) && stat>=0)c(stat,df,pchisq(stat,df,lower.tail=FALSE))
}
# Joint diagnostics use exactly the selected columns and list their denominator.
joint_screen <- function(d,vars,method){
  check(length(vars)>=2 && length(vars)<=30 && all(vars %in% names(d)),'Select 2–30 numeric variables.')
  a<-d[vars];x<-complete_data(d,vars); n<-nrow(x);p<-ncol(x)
  notes<-character()
  warn<-function(w){notes<<-c(notes,conditionMessage(w));invokeRestart('muffleWarning')}
  ans <- withCallingHandlers({
    r<-if(method=='polychoric'){
      check(all(vapply(x,function(v)length(unique(v))<=10,logical(1))),'Select ordered items with at most ten levels for a polychoric matrix.')
      as.matrix(lavaan::lavCor(x,ordered=vars,output='cor'))
    } else cor(x,method=method)
    ev<-eigen(r,symmetric=TRUE,only.values=TRUE)$values
    check(min(ev)>1e-8,'Matrix is singular or indefinite. Check duplicate items, empty cells and linear combinations.')
    inv<-solve(r);partial<-cov2cor(inv);ii<-lower.tri(r)
    kmo<-sum(r[ii]^2)/(sum(r[ii]^2)+sum(partial[ii]^2))
    info<-c(sprintf('%d of %d complete rows · %s correlations · KMO %.3f. Values nearer one suggest the items share common variation. [15]',n,nrow(a),method,kmo))
    dist<-NULL
    if(method=='pearson'){
      chi<- -(n-1-(2*p+5)/6)*sum(log(ev))
      info<-c(info,sprintf('Bartlett χ²(%d) = %.2f, p %s. Small p argues against an identity matrix. Condition index %.2f. Large VIFs indicate overlapping predictors when each column is regressed on the others. Use predictor-only sets to assess collinearity. [25]',p*(p-1)/2,chi,pval(pchisq(chi,p*(p-1)/2,lower.tail=FALSE)),sqrt(max(ev)/min(ev))))
      z<-scale(as.matrix(x))*sqrt(n/(n-1)); w<-z%*%solve(chol(r))
      md<-rowSums(w^2)
      info<-c(info,hz_screen(w))
      # Sum squared third moments avoids forming an n by n Gram matrix.
      b1<-sum(vapply(seq_len(p),function(j)sum((crossprod(w,w*w[,j])/n)^2),numeric(1)))
      b2<-mean(md^2)
      info<-c(info,sprintf('Mardia skewness %.3f (p %s), kurtosis %.3f (p %s). Small p suggests departures from multivariate normality. These are large-sample screens for continuous data. [26]',b1,pval(pchisq(n*b1/6,p*(p+1)*(p+2)/6,lower.tail=FALSE)),b2,pval(2*pnorm(-abs((b2-p*(p+2))/sqrt(8*p*(p+2)/n))))))
      if(n<=1500 && p<=15 && n>2*p){
        rob<-tryCatch(withr::with_seed(123,MASS::cov.rob(z,method='mcd',nsamp=100)),error=function(e)NULL)
        if(!is.null(rob))dist<-tryCatch(mahalanobis(z,rob$center,rob$cov),error=function(e)NULL)
      }
      cut<-qchisq(.999,p)
      info<-c(info,paste(sum(md>cut),'classical and',if(is.null(dist))'unavailable' else sum(dist>cut),'robust squared distances above the 99.9% chi-square reference. Review unusual rows in context. No observations were deleted. Robust MCD requires a stable subset, at most 1,500 cases and 15 columns. [27]'))
      if(anyNA(a)){
        test<-tryCatch(withCallingHandlers(little_test(a),warning=function(w)stop(conditionMessage(w))),error=function(e)NULL)
        info<-c(info,if(length(test))sprintf('Little’s MCAR test χ²(%d) = %.2f, p %s. Small p challenges completely random missingness. This test cannot establish MAR or rule out nonignorable missingness. [24]',test[2],test[1],pval(test[3])) else 'Little’s test unavailable. It needs estimable normal moments, 2–60 nonempty patterns with at least five rows per pattern and at most 15 variables.')
      }
      rowtab<-data.frame(Row=which(complete.cases(a)),Distance2=md,Robust2=if(is.null(dist))NA_real_ else dist)
      rowtab<-head(rowtab[order(-pmax(rowtab$Distance2,rowtab$Robust2,na.rm=TRUE)),],10)
    }
    list(info=info,matrix=data.frame(Item=vars,r,check.names=FALSE),
         vif=if(method=='pearson')data.frame(Variable=vars,VIF=diag(inv)),
         rows=if(method=='pearson')rowtab)
  },warning=warn)
  ans$warnings<-unique(notes)
  ans
}
review_flags<-function(prof,vars,cfg,known=character()){
  v<-prof[prof$Name %in% vars,]
  ord<-setdiff(flagged_items(v),c(known,cfg$continuous))
  codes<-v$Name[grepl('Check code',v$Review)]
  c(if(length(ord))paste('Check the scale of',paste(ord,collapse=', '),'. These have few levels and are being treated as continuous. For ordered outcomes consider WLSMV in SEM & CFA.'),
    if(length(codes))paste('Check possible missing-value codes in',paste(codes,collapse=', '),'before interpreting results.'),
    if(length(id_items(v)))'Possible ID included. Confirm that the selected variable is a measurement.')
}
# Lognormal large-sample reference for the Henze–Zirkler test. Columns of
# w have mean zero and identity ML covariance. Bound quadratic distance work.
hz_screen <- function(w){
  n<-nrow(w);p<-ncol(w)
  if(n>1500)return('Henze–Zirkler omitted above 1,500 cases to limit pairwise distance calculations.')
  t<-0.5*((2*p+1)*n/4)^(2/(p+4))
  a<-1+2*t;v<-(1+t)*(1+3*t)
  pair<-(n+2*sum(exp(-0.5*t*as.numeric(dist(w))^2)))/n^2
  hz<-n*(pair-2*(1+t)^(-p/2)*mean(exp(-t*rowSums(w^2)/(2*(1+t))))+a^(-p/2))
  mu<-1-a^(-p/2)*(1+p*t/a+p*(p+2)*t^2/(2*a^2))
  variance<-2*(1+4*t)^(-p/2)+2*a^(-p)*(1+2*p*t^2/a^2+3*p*(p+2)*t^4/(4*a^4))-
    4*v^(-p/2)*(1+3*p*t^2/(2*v)+p*(p+2)*t^4/(2*v^2))
  if(variance<=0 || hz<0 || mu<=0)return('Henze–Zirkler reference unavailable at this dimension.')
  scale<-log1p(variance/mu^2)
  prob<-plnorm(hz,log(mu)-scale/2,sqrt(scale),lower.tail=FALSE)
  sprintf('Henze–Zirkler %.3f, approximate p %s. A small value of p also suggests a departure from joint normality. [31]',hz,pval(prob))
}
