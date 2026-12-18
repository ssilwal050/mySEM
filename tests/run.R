library(shiny)
source('engine.R')
source('explain.R')
source('methods.R')
source('screening.R')
source('insights.R')
reject <- function(expr) stopifnot(inherits(try(expr,silent=TRUE),'try-error'))
d <- example_data('study')
fit <- fit_model(d,templates$study)
stopifnot(fit$df==24, fit$n==450,nrow(fit$rel)==3,nrow(fit$residual)==8,all(is.finite(fit$values)))
b <- setNames(fit$pe$est,fit$pe$label)
stopifnot(abs(b['indirect'] - b['a']*b['b']) < 1e-9,abs(b['total']-b['indirect']-b['c'])<1e-9)
# Published lavaan CFA tutorial benchmark, normal ML
cfa <- fit_model(example_data('cfa'),templates$cfa,'ML','listwise')
stopifnot(abs(cfa$chisq-85.306)<.01,cfa$df==24,abs(cfa$values['CFI']-.931)<.001)
ordinal <- example_data('ordinal')
o <- fit_model(ordinal,templates$ordinal,'WLSMV',ordered=names(ordinal))
stopifnot(o$missing=='listwise',o$df==24,any(o$pe$op=='|'))
paths <- example_data('path')
m <- fit_model(paths,templates$path)
stopifnot(m$df==0,all(is.na(m$values)))
d[1:20,1] <- NA_real_
stopifnot(fit_model(d,templates$study)$n==450,fit_model(d,templates$study,missing='listwise')$n==430)
reject(fit_model(d,'Y ~ X'))
reject(fit_model(d,'F =~ s1 + s2'))
reject(fit_model(d,'s1 ~ s2\na := system(1)'))
reject(fit_model(d,'s1 ~ s2\na := log(s1)'))
reject(fit_model(d,templates$study,'WLSMV'))
reject(fit_model(transform(d,s1=42),templates$study))
for(z in list(fit,o,cfa,m)){
 text <- as.character(tagList(guide(z),estimates(z),diagnostics(z),refs()))
 stopifnot(nchar(text)>1000,!grepl('NaN',text))
}
if(Sys.getenv('LONG_TEST')=='true'){
 boot <- fit_model(paths,templates$path,'ML','listwise',boot=500)
 stopifnot(all(is.finite(boot$pe$ci.lower[boot$pe$op==':='])))
}
source('reports.R')
d <- example_data('study')
# Original HTMT with arithmetic means, absolute Pearson correlations.
cross <- abs(cor(d[1:3],d[4:6]))
within_block <- function(x) {a <- abs(cor(x));mean(a[lower.tri(a)])}
expected <- mean(cross)/sqrt(within_block(d[1:3])*within_block(d[4:6]))
stopifnot(abs(fit$extra$pairs$HTMT[1]-expected)<1e-5,
          all(diff(fit$extra$mi$MI)<=0),is.null(o$extra$mi))
higher <- fit_model(d,templates$higher)
stopifnot('Experience' %in% higher$spec$lv, higher$df==24, is.null(higher$extra$pairs))
e <- efa_study(d,names(d)[1:9],3,'promax')
stopifnot(nrow(e$sections[[2]]$table)==9)
reject(efa_study(d,names(d)[1:3],3,'promax'))
pls <- pls_study(d,templates$study)
stopifnot(abs(pls$sections[[1]]$table$Coefficient[1]-.52357)<.001)
reject(pls_study(d,paste(templates$study,'Support ~ Performance',sep='\n')))
g <- groups_study(example_data('cfa'),templates$cfa,'school')
stopifnot(abs(g$sections[[2]]$table$DeltaChi[1]-8.192)<.01)
gs <- groups_study(d,templates$study,'cohort')
stopifnot(tail(gs$sections[[2]]$table$DeltaDF,1)==3)
simple <- moderation_study(d,'s1','p1','context')
mod <- moderation_study(d,'s1','p1','context','e1')
slope <- coef(lm(p1~s1*context,d))['s1:context']*sd(d$context)
stopifnot(abs(slope-simple$sections[[1]]$table$B[3])<1e-6)
ind <- mod$sections[[2]]$table$B
stopifnot(abs(ind[3]-ind[1]-2*ind[4])<1e-6)
reject(moderation_study(d,'s1','s1','context'))
power <- power_study(.3,.4,.1,50,50,500,.8,21)
stopifnot(identical(power,power_study(.3,.4,.1,50,50,500,.8,21)),power$sections[[1]]$table$Power[8]>.95)
reject(power_study(.9,.9,.9,50,50,500,.8,21))
z <- model_summary(fit,'Simulated')
for(s in list(z,e,pls,g,gs,simple,mod,power)){
 stopifnot(length(report_parts(s))>5)
}
pdf <- tempfile(fileext='.pdf'); doc <- tempfile(fileext='.docx')
pdf_report(z,pdf);word_report(z,doc)
stopifnot('word/document.xml' %in% unzip(doc,list=TRUE)$Name,file.size(pdf)>1000)
source("guides.R")
stopifnot(length(lessons)==13,all(vapply(lessons,function(x)length(x$steps)==3 && length(x$checks)>=2,logical(1))))
for(k in names(templates))stopifnot(grepl(lessons[[k]]$title,as.character(guide_panel(list(mode='model',kind=k,est='MLR',miss='fiml'))),fixed=TRUE))
for(k in c('efa','pls','groups','mod','power')) stopifnot(grepl('What to check first',as.character(guide_panel(list(mode=k,mediator='')))))
stopifnot(grepl(lessons$mediated$title,as.character(guide_panel(list(mode='mod',mediator='e1'))),fixed=TRUE))
stopifnot(grepl('test your own model',as.character(guide_panel(list(mode='model',kind='study',syntax='Trust =~ s1 + s2 + s3',est='MLR',miss='fiml'))),fixed=TRUE))
# Audit regressions and external benchmarks. All inputs are public or generated.
ratings <- data.frame(id=1:450,ordinal)
pr <- profile_data(ratings)
stopifnot(identical(id_items(pr),'id'),length(flagged_items(pr))==9)
ad <- suggest_method(ratings,pr,measurement)
stopifnot(ad$can,ad$est=='WLSMV',setequal(ad$ord,names(ordinal)))
stopifnot(!suggest_method(ratings,pr,measurement,design='cluster')$can)
ratings[1,c('s1','s2')]<- -99
clean <- recode_study(ratings,'-99','s1')
stopifnot(is.na(clean$s1[1]),clean$s2[1]== -99,ratings$s1[1]== -99)
stopifnot(grepl('Check code',profile_data(ratings)$Review[2]))
binary<-paths
binary$score<-as.integer(binary$score>0)
binaryFit<-fit_model(binary,templates$path,'WLSMV',ordered='score')
ref<-lavaan::sem(templates$path,data=binary,estimator='WLSMV',ordered='score',fixed.x=TRUE)
stopifnot(binaryFit$fixed,abs(binaryFit$pe$est[binaryFit$pe$label=='b']-lavaan::coef(ref)['b'])<1e-5)
reject(fit_model(binary,templates$path,'WLSMV',ordered=c('score','support')))
reject(fit_model(transform(d,s1=s2),measurement))
sparse<-ordinal;sparse$s2[sparse$s1==1]<-NA
reject(fit_model(sparse,measurement,'WLSMV',ordered=names(sparse)))
desc<-joint_screen(example_data('cfa'),paste0('x',1:9),'pearson')
stopifnot(grepl('KMO 0.752',desc$info[1]),all(desc$vif$VIF>=1))
stopifnot(nrow(joint_screen(ordinal,names(ordinal),'polychoric')$matrix)==9)
incomplete<-example_data('cfa')[1:4];incomplete$x1[1:25]<-NA
stopifnot(little_test(incomplete)[2]==3)
b<-compare_models(fit,d,templates$higher)
stopifnot(any(grepl('Nearly identical',b$notes)))
nested<-compare_models(fit,d,paste(measurement,'Engagement ~ Support\nPerformance ~ Engagement',sep='\n'),TRUE)
stopifnot(any(grepl('difference',nested$notes)),diff(nested$table$df)==1)
reject(compare_models(fit,d,'F =~ s1+s2+s3'))
reject(compare_models(fit,d,templates$higher,TRUE))
for(mode in c('efa','groups','pls','mod','power')){
 obj<-switch(mode,efa=e,groups=g,pls=pls,mod=mod,power=power)
 stopifnot(nchar(tool_story(obj,mode))>30)
}
for(level in c('plain','research','technical'))stopifnot(nchar(as.character(estimates(o,level)))>3000)
path<-tempfile(fileext='.sav')
haven::write_sav(data.frame(item=1:30,group=haven::labelled(rep(c('a','b'),15),c(first='a',second='b'))),path)
stopifnot(is.character(read_study(path,'groups.sav')$group))
csv<-tempfile(fileext='.csv')
write.csv(lavaan::PoliticalDemocracy,csv,row.names=FALSE)
bollen<-fit_model(read_study(csv,'democracy.csv'),
  'ind60 =~ x1+x2+x3
  dem60 =~ y1+y2+y3+y4
  dem65 =~ y5+y6+y7+y8
  dem60 ~ a*ind60
  dem65 ~ c*ind60+b*dem60
  y1 ~~ y5
  y2 ~~ y4+y6
  y3 ~~ y7
  y4 ~~ y8
  y6 ~~ y8
  indirect := a*b','ML','listwise')
stopifnot(abs(bollen$chisq-38.125)<.01,bollen$df==35,abs(bollen$pe$est[bollen$pe$op==':=']-1.242)<.001)
stopifnot(abs(fit_model(example_data('democracy'),templates$democracy,'ML')$chisq-38.125)<.01)
cat('SEM Studio tests passed.\n')
