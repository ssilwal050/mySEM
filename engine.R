# Covariance-based SEM. Rosseel (2012), doi:10.18637/jss.v048.i02
# Reproducible teaching example, not survey results.
simulate_study <- function(n=450, seed=76) {
  withr::with_seed(seed, {
    s <- rnorm(n)
    m <- .62*s + sqrt(1-.62^2)*rnorm(n)
    y <- .24*s + .53*m + sqrt(1-.24^2-.53^2-2*.24*.53*.62)*rnorm(n)
    items <- function(z,p) {
      a <- sapply(c(.86,.77,.72),function(l) l*z + sqrt(1-l^2)*rnorm(n))
      colnames(a) <- paste0(p,1:3)
      a
    }
    data.frame(items(s,'s'),items(m,'e'),items(y,'p'))
  })
}
measurement <- 'Support =~ s1 + s2 + s3
Engagement =~ e1 + e2 + e3
Performance =~ p1 + p2 + p3'
templates <- list(
  study=paste(measurement,'Engagement ~ a*Support
Performance ~ b*Engagement + c*Support
indirect := a*b
total := c + a*b',sep='\n'),
  cfa='Visual =~ x1 + x2 + x3
Verbal =~ x4 + x5 + x6
Speed =~ x7 + x8 + x9',
  higher=paste(measurement,'Experience =~ Support + Engagement + Performance',sep='\n'),
  ordinal=measurement,
  path='engage ~ a*support
score ~ b*engage + c*support
indirect := a*b
total := c + a*b',
  democracy='ind60 =~ x1 + x2 + x3
dem60 =~ y1 + y2 + y3 + y4
dem65 =~ y5 + y6 + y7 + y8
dem60 ~ a*ind60
dem65 ~ c*ind60 + b*dem60
y1 ~~ y5
y2 ~~ y4 + y6
y3 ~~ y7
y4 ~~ y8
y6 ~~ y8
indirect := a*b
total := c + a*b',
  upload=''
)
example_data <- function(k) {
  if(k=='democracy') return(as.data.frame(lavaan::PoliticalDemocracy))
  if(k=='cfa') return(lavaan::HolzingerSwineford1939[c(paste0('x',1:9),'school')])
  d <- simulate_study()
  if(k=='ordinal') return(as.data.frame(lapply(d,function(x) as.integer(cut(x,c(-Inf,-1,-.3,.3,1,Inf))))))
  if(k=='path') return(data.frame(support=rowMeans(d[1:3]),engage=rowMeans(d[4:6]),score=rowMeans(d[7:9])))
  if(k=='study') {
    d$cohort <- rep(c('A','B'),length.out=nrow(d))
    d$context <- withr::with_seed(502,rnorm(nrow(d)))
  }
  d
}
check <- function(x,msg) if(!isTRUE(x)) stop(msg,call.=FALSE)
read_study <- function(path,name) {
  ext <- tolower(tools::file_ext(name))
  d <- switch(ext,csv=read.csv(path,na.strings=c('','NA'),check.names=FALSE,nrows=20001),
    xlsx=readxl::read_xlsx(path,n_max=20001,.name_repair='minimal'),
    sav=haven::read_sav(path,n_max=20001),dta=haven::read_dta(path,n_max=20001),
    stop('Choose CSV, XLSX, SAV or DTA.'))
  check(nrow(d)>0 && nrow(d)<=20000 && ncol(d)<=200,'Use 1–20,000 rows and at most 200 columns.')
  check(all(nzchar(names(d))) && !anyDuplicated(names(d)),'Use unique, nonempty column names.')
  d <- as.data.frame(d)
  original <- names(d)
  # Keep names compatible with the syntax parser, including non-Latin headers.
  clean <- gsub('[^A-Za-z0-9._]', '.', original, perl=TRUE)
  clean <- ifelse(grepl('^[A-Za-z]',clean),clean,paste0('X',clean))
  names(d) <- make.unique(substr(make.names(clean),1,35))
  d[] <- lapply(d,function(x) {
    if(inherits(x,'haven_labelled')) x <- haven::zap_labels(x)
    if(is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
    x
  })
  attr(d,'original') <- original
  d
}
# Allow only an explicit subset of lavaan. No free-form R, calls, or arbitrary constraints.
parse_model <- function(model) {
  check(is.character(model) && length(model)==1 && nchar(model)<=4000,'Limit syntax to 4,000 characters.')
  lines <- trimws(sub('#.*','',strsplit(model,'\n',fixed=TRUE)[[1]]))
  lines <- lines[nzchar(lines)]
  check(length(lines)>0 && length(lines)<=60,'Enter 1–60 model statements, one per line.')
  id <- '[A-Za-z][A-Za-z0-9._]{0,39}'
  term <- paste0('(?:',id,'\\s*\\*\\s*)?',id)
  eq <- paste0('^',id,'\\s*(?:=~|~~|~)\\s*',term,'(?:\\s*\\+\\s*',term,')*$')
  def <- paste0('^',id,'\\s*:=\\s*',id,'(?:\\s*[+*-]\\s*',id,')*$')
  bad <- which(!grepl(eq,lines,perl=TRUE) & !grepl(def,lines,perl=TRUE))
  check(!length(bad),paste('Check statement',bad[1],'. Use =~, ~, ~~ or := and plain names starting with a letter.'))
  text <- paste(lines,collapse='\n')
  pt <- lavaan::lavaanify(text,auto=TRUE,model.type='sem')
  ov <- lavaan::lavNames(pt,'ov')
  lv <- lavaan::lavNames(pt,'lv')
  check(length(ov)>=2 && length(ov)<=30 && length(lv)<=10,'Use 2–30 observed variables and at most 10 factors.')
  list(text=text,ov=ov,lv=lv,x=lavaan::lavNames(pt,'ov.x'))
}
fmt <- function(x,d=3) ifelse(is.finite(x),formatC(x,format='f',digits=d),'—')
pval <- function(x) ifelse(is.na(x),'—',ifelse(x<.001,'<.001',fmt(x)))
fit_model <- function(data,model,est='MLR',missing='fiml',ordered=character(),boot=0,fixed=FALSE) {
  spec <- parse_model(model)
  absent <- setdiff(spec$ov,names(data))
  check(!length(absent),paste('Missing columns',paste(absent,collapse=', ')))
  check(!any(spec$lv %in% names(data)),'Rename factors that match data columns.')
  check(est %in% c('ML','MLR','WLSMV') && missing %in% c('fiml','listwise'),'Check estimator and missing data options.')
  d <- data[spec$ov]
  bad <- names(d)[!vapply(d,function(x) is.numeric(x) && all(is.finite(x)|is.na(x)) &&
       length(unique(na.omit(x)))>=2,logical(1))]
  check(!length(bad),paste('Use finite numeric columns with variation. Check',paste(bad,collapse=', ')))
  if(est=='WLSMV') {
    check(!length(intersect(ordered,spec$x)),paste('Remove observed predictors from Ordered items.',paste(intersect(ordered,spec$x),collapse=', '),'Use numeric predictors or dummy codes.'))
    # lavaan conditions on observed exogenous predictors for categorical responses.
    fixed <- length(spec$x)>0
    check(length(ordered)>0 && all(ordered %in% spec$ov),'Select the ordered indicators or outcomes used by the model.')
    check(all(vapply(d[ordered],function(x) length(unique(na.omit(x)))<=10,logical(1))),'Ordered indicators must have 2–10 distinct scores.')
    missing <- 'listwise'
  } else ordered <- character()
  check(boot %in% c(0,500,2000) && (boot==0 || est=='ML'),'Bootstrap requires ML.')
  used <- if(missing=='listwise') d[complete.cases(d),,drop=FALSE] else d[rowSums(!is.na(d))>0,,drop=FALSE]
  check(nrow(used)>ncol(d) && nrow(used)>=10,'Too few usable cases. Check missingness or reduce the model.')
  check(all(vapply(used,function(x) length(unique(na.omit(x)))>1,logical(1))),'A variable is constant after exclusions.')
  if(length(ordered)) for(nm in ordered){
    freq <- table(used[[nm]])
    check(length(freq)==length(unique(na.omit(d[[nm]]))),paste('A category of',nm,'disappears after excluding incomplete rows. Check category counts and missing data.'))
  }
  if(ncol(used)>1 && !anyNA(used)){
    corr <- cor(used)
    hits <- which(abs(corr) > 1-1e-12 & lower.tri(corr),arr.ind=TRUE)
    if(nrow(hits))stop(paste('Perfect linear relationship between',names(used)[hits[1,1]],'and',names(used)[hits[1,2]],'– check for duplicate items.'),call.=FALSE)
  }
  if(length(spec$lv)==1 && length(spec$ov)==2 && !grepl('~~',model,fixed=TRUE) &&
      sum(grepl('=~',strsplit(spec$text,'\n')[[1]]))>0 && !grepl('*',model,fixed=TRUE) &&
      !grepl('(?<!=)~',spec$text,perl=TRUE))
    stop('A standalone two-item factor needs an additional identifying restriction or another indicator.',call.=FALSE)
  msgs <- character()
  collect <- function(w) {
    msgs <<- unique(c(msgs,conditionMessage(w)))
    invokeRestart('muffleWarning')
  }
  args <- list(model=spec$text,data=d,estimator=est,missing=missing,
               fixed.x=fixed,meanstructure=TRUE)
  if(length(ordered)) args$ordered <- ordered
  if(boot>0) { args$se <- 'bootstrap'; args$bootstrap <- boot }
  out <- withCallingHandlers({
    fit <- withr::with_seed(147,do.call(lavaan::sem,args))
    check(lavaan::lavInspect(fit,'converged'),'Estimation failed to converge. Check scaling, identification and the specified paths.')
    f <- lavaan::fitMeasures(fit)
    check(is.finite(f['df']) && f['df']>=0,'Underidentified model. Add justified constraints or reduce free paths.')
    check(isTRUE(lavaan::lavInspect(fit,'post.check')),'Improper solution. Check for negative variances and non-positive definite matrices.')
    pe <- lavaan::parameterEstimates(fit,standardized=TRUE,rsquare=TRUE,boot.ci.type='perc')
    check(all(is.finite(pe$se[pe$op %in% c('=~','~','~~')])), 'Standard errors unavailable. Check identification and redundant predictors.')
    check(all(is.finite(diag(lavaan::vcov(fit)))),'Singular uncertainty estimates. Check identification.')
    suffix <- if(est=='ML') '' else '.scaled'
    pick <- function(k) unname(f[paste0(k,suffix)])
    family <- if(est=='ML') '' else if(all(is.finite(f[paste0(c('cfi','tli','rmsea','rmsea.ci.lower','rmsea.ci.upper'),'.robust')]))) '.robust' else '.scaled'
    ix <- function(k) unname(f[paste0(k,family)])
    values <- c(CFI=ix('cfi'),TLI=ix('tli'),RMSEA=ix('rmsea'),SRMR=unname(f['srmr']))
    df <- pick('df')
    if(!is.finite(df))df <- unname(f['df'])
    if(df==0) values[] <- NA_real_
    rel <- NULL
    if(length(spec$lv) && !anyDuplicated(pe$rhs[pe$op=='=~']) && all(pe$rhs[pe$op=='=~'] %in% spec$ov)) {
      rel <- tryCatch({
        omega <- semTools::compRelSEM(fit)
        ave <- semTools::AVE(fit)
        nm <- intersect(names(omega),names(ave))
        if(length(nm)) data.frame(Factor=nm,Omega=as.numeric(omega[nm]),AVE=as.numeric(ave[nm]))
      },error=function(e) NULL)
    }
    residual <- tryCatch({
      r <- lavaan::lavResiduals(fit,type='cor.bentler',summary=FALSE,zstat=FALSE)$cov
      i <- which(lower.tri(r) & is.finite(r),arr.ind=TRUE)
      rr <- data.frame(First=rownames(r)[i[,1]],Second=colnames(r)[i[,2]],Residual=r[i])
      head(rr[order(-abs(rr$Residual)),],8)
    },error=function(e) NULL)
    # A rank deficiency is a warning, especially with equality constraints.
    rank_info <- tryCatch({
      delta <- lavaan::lavInspect(fit,'delta')
      if(is.matrix(delta))c(rank=qr(delta,tol=1e-8)$rank,columns=ncol(delta))
    },error=function(e)NULL)
    list(rank=rank_info,fixed=fixed, fit=fit, npar=unname(f['npar']),extra=extra_checks(fit,pe,spec,d,ordered,df,rel),spec=spec,est=est,missing=missing,ordered=ordered,boot=boot,n=sum(lavaan::lavInspect(fit,'nobs')),
      rows=nrow(d),pe=pe,rel=rel,residual=residual,values=values,df=df,chisq=pick('chisq'),p=pick('pvalue'),
      ci=c(ix('rmsea.ci.lower'),ix('rmsea.ci.upper')),family=if(family=='') 'conventional' else substring(family,2),
      aic=unname(f['aic']),bic=unname(f['bic']),syntax=model)
  },warning=collect)
  out$warnings <- unique(c(msgs,unlist(lapply(ordered,function(nm){
    n <- min(table(used[[nm]]))
    if(n<5) paste(nm,'has a category with only',n,'usable observations. Check thresholds and stability.')
  }))))
  out
}
