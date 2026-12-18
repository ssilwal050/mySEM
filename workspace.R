modes <- c('SEM & CFA'='model','Factor analysis'='efa','PLS-SEM'='pls','Groups'='groups','Moderation'='mod','Power'='power')
tool_inputs <- function() tagList(
  conditionalPanel("input.mode=='efa'",
    selectizeInput('items','Continuous items',NULL,multiple=TRUE),
    numericInput('nf','Number of factors',3,1,10,1),
    chooseOne('rotation','Rotation',c('Promax · correlated'='promax','Varimax · orthogonal'='varimax','Unrotated'='none'))),
  conditionalPanel("input.mode=='groups'",chooseOne('groupby','Grouping column',NULL)),
  conditionalPanel("input.mode=='mod'",
    chooseOne('pred','Predictor · X',NULL),chooseOne('out','Outcome · Y',NULL),
    chooseOne('moderator','Moderator · W',NULL),chooseOne('mediator','Mediator · M (optional)',NULL)),
  conditionalPanel("input.mode=='power'",
    div(class='pair',
      numericInput('a','X → M',.3,-.99,.99,.01),numericInput('b','M → Y',.4,-.99,.99,.01),
      numericInput('direct','Direct X → Y',.1,-.99,.99,.01),numericInput('target','Target power',.8,.51,.99,.01),
      numericInput('startN','First N',50,20,10000,1),numericInput('stepN','Increment',50,1,2000,1)),
    chooseOne('draws','Simulations per N',c('2,000'=2000,'500'=500,'5,000'=5000)),numericInput('seed','Seed',21,1,1e7,1)),
  actionButton('analyze','Run analysis',class='primary'))
tool_output <- function() tagList(
  uiOutput('tool_heading'),uiOutput('howtoTool'),uiOutput('study_result'))
# Invalidate results whenever the relevant dataset or settings change.
tool_server <- function(input,output,session,dataset,current,settings,profile) {
  result <- reactiveVal(NULL)
  observe({
    d <- dataset()
    numeric <- names(d)[vapply(d,is.numeric,logical(1))]
    skip<-profile()
    numeric<-setdiff(numeric,skip$Name[skip$Screen %in% c('No variation','Non-finite')])
    every <- names(d)
    upload<-input$kind=='upload'
    pick <- function(name,i) if(upload)'' else if(name %in% numeric) name else numeric[min(i,length(numeric))]
    updateSelectizeInput(session,'items',choices=numeric,selected=if(upload)character() else head(setdiff(numeric,'context'),30))
    g <- if(upload)character() else intersect(c('school','cohort','group'),every)
    if(upload){every<-c('Choose group'='',every); numeric<-c('Choose variable'='',numeric)}
    updateSelectInput(session,'groupby',choices=every,selected=if(length(g))g[1] else if(upload)'' else every[1])
    updateSelectInput(session,'pred',choices=numeric,selected=pick('s1',1))
    updateSelectInput(session,'out',choices=numeric,selected=pick('p1',2))
    updateSelectInput(session,'moderator',choices=numeric,selected=pick('context',3))
    updateSelectInput(session,'mediator',choices=c('No mediator'='',setdiff(numeric,'')),selected='')
  })
  key <- reactive({
    mode <- req(input$mode)
    if(mode=='model')return(NULL)
    args <- switch(mode,
      groups=list(model=input$syntax,group=input$groupby),
      pls=list(model=input$syntax),
      efa=list(items=input$items,k=input$nf,rotation=input$rotation),
      mod=list(x=input$pred,y=input$out,w=input$moderator,m=input$mediator),
      power=list(a=input$a,b=input$b,direct=input$direct,n0=input$startN,step=input$stepN,
                 reps=as.numeric(input$draws),goal=input$target,seed=input$seed))
    list(mode=mode,kind=if(mode!='power') input$kind,
         file=if(mode!='power' && input$kind=='upload') input$file$datapath,settings=if(mode!='power')settings(),args=args)
  })
  observeEvent(input$analyze,{
    k <- req(key())
    result(NULL)
    messages <- character()
    withProgress(message='Running analysis',value=.25,{
      res <- tryCatch(withCallingHandlers({
        if(k$mode!='power'){
          d <- current()
          check(is.data.frame(d),'Choose a dataset or upload a valid file.')
          check(k$kind!='ordinal','These tools assume continuous items. For the ordered example use SEM & CFA with WLSMV.')
          check(k$settings$design=='independent','Choose a method that accounts for dependence or sampling design.')
          if(k$kind=='upload'){
            vars<-switch(k$mode,efa=k$args$items,mod=unlist(k$args),parse_model(k$args$model)$ov)
            messages<-c(messages,review_flags(profile(),vars,k$settings))
          }
          k$args$data <- d
        }
        fun <- switch(k$mode,efa=efa_study,groups=groups_study,pls=pls_study,mod=moderation_study,power=power_study)
        z <- do.call(fun,k$args)
        if(k$mode!='power'){
          title <- if(k$kind=='upload') 'Uploaded data' else names(datasets)[match(k$kind,datasets)]
          z$note <- paste(title,if(k$kind %in% c('study','path','higher')) '(simulated)' else '', '·',z$note)
        }
        z$sections<-c(z$sections,list(section('What these results mean',tool_story(z,k$mode))))
        if(k$mode %in% c('groups','pls')) z$sections <- c(z$sections,list(section('Input syntax',input$syntax)))
        z
      },warning=function(w){messages <<- unique(c(messages,conditionMessage(w)));invokeRestart('muffleWarning')}),
        error=function(e) list(error=conditionMessage(e)))
      res$warnings <- messages
      result(list(key=key(),value=res))
    })
  })
  selected <- reactive({
    r <- result()
    if(!is.null(r) && identical(r$key,key())) r$value else NULL
  })
  output$tool_heading <- renderUI({
    k <- req(key())
    tagList(h1(names(modes)[match(k$mode,modes)]),p(lessons[[if(k$mode=='mod' && isTRUE(nzchar(input$mediator)))'mediated' else k$mode]]$question))
  })
  output$study_result <- renderUI({
    z <- selected()
    if(is.null(z))return(div(class='box start',h3('Ready to explore?'),p('Start with the example settings or choose your own. Changing an input clears the results.'),tags$button('Run analysis',class='btn primary',onclick="document.getElementById('analyze').click()")))
    if(!is.null(z$error)) return(div(class='warn',strong('Review your inputs'),p(z$error)))
    tagList(div(class='box',h3(z$title),p(z$note),if(length(z$warnings))div(class='warn',lapply(z$warnings,p))),
      lapply(z$sections,function(s)div(class='box',h3(s$title),
        if(s$title=='Input syntax')tags$pre(s$text) else p(s$text),
        if(s$title=='Sample size grid') plotOutput('powercurve',height='245px'),
        if(s$title=='Selecting dimensions') plotOutput('scree',height='245px'),
        if(NROW(s$table))show_table(s$table))),
      div(class='box',h3('Sources'),lapply(z$refs,function(i)
        p(paste0('[',i,'] '),tags$a(href=sources[[i]][2],target='_blank',rel='noopener',sources[[i]][1])))))
  })
  output$powercurve <- renderPlot({
    z <- req(selected());d <- z$sections[[1]]$table
    par(mar=c(4,4,1,1));plot(d$N,d$Power,ylim=c(0,1),type='b',lwd=2,pch=16,col='#4845c8',
      xlab='Sample size',ylab='Estimated power',bty='l')
    abline(h=input$target,col='#cf5634',lty=2)
  },alt='Estimated power by sample size. Dashed line marks the target power.')
  output$scree <- renderPlot({
    z <- req(selected());d <- z$sections[[1]]$table
    par(mar=c(4,4,1,1));matplot(d$Rank,d[,2:3],type='b',lwd=2,pch=c(16,1),
      col=c('#4845c8','#cf5634'),xlab='Component',ylab='Eigenvalue',bty='l')
    legend('topright',legend=c('Observed','95% null'),lty=1:2,col=c('#4845c8','#cf5634'),bty='n')
  },alt='Observed eigenvalues and matching 95th percentile simulated eigenvalues.')
  selected
}
