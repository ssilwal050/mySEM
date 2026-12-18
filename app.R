library(shiny)
source("engine.R",local=TRUE)
source("explain.R",local=TRUE)
options(shiny.maxRequestSize=5*1024^2,shiny.sanitize.errors=TRUE)
datasets <- c("Student engagement"="study","Cognitive abilities · CFA"="cfa","Ordinal items · CFA"="ordinal","Observed mediation"="path","Upload my data"="upload")
chooseOne <- function(id,label,choices) selectInput(id,label,choices,selectize=FALSE,width='100%')
ui <- fluidPage(
 tags$head(tags$link(rel="icon",href="data:,"),tags$title('SEM Studio · Structural equation modeling'),tags$link(rel='stylesheet',href='studio.css'),tags$script(src='graph.js')),
 tags$header(div(class='bar',div(class='brand',HTML('<svg width="34" height="34" viewBox="0 0 36 36"><path d="M6 26 18 6 30 26Z" fill="none" stroke="#9cf3da" stroke-width="2.3"/><g fill="#a8ffe1" stroke="#112b32" stroke-width="2"><circle cx="6" cy="26" r="5"/><circle cx="30" cy="26" r="5"/><circle cx="18" cy="6" r="5"/></g></svg>'),'SEM Studio'),
 span(class='subtitle','Structural equation modeling'),div(class='push'),actionButton('help','Quick guide'),downloadButton('report','Report'))),
 div(class='shell',
 tags$aside(id='setup',
  div(class='rowhead',h3('Model setup'),actionLink('reset','Reset')),
  chooseOne('kind','Dataset',datasets),
  conditionalPanel('input.kind == "upload"',p('Upload de-identified data only. Files are processed on the server for this session. Maximum 5 MB.'),fileInput('file',NULL,accept=c('.csv','.xlsx','.sav','.dta'),placeholder='CSV, Excel, SPSS, Stata')),
  uiOutput('meta'),
  textAreaInput('syntax','Model syntax',templates$study,rows=9,width='100%',resize='vertical'),
  tags$details(tags$summary('Build a model term'),textInput('left','Factor or outcome',placeholder='e.g. Engagement'),
    chooseOne('operator','Relationship',c('Measured by'='=~','Regressed on'='~','Covaries with'='~~')),
    selectizeInput('right','Indicators or predictors',choices=NULL,multiple=TRUE),actionButton('append','Add to syntax')),
  hr(),chooseOne('est','Estimator',c('MLR · Robust likelihood'='MLR','ML · Maximum likelihood'='ML','WLSMV · Ordered items'='WLSMV')),
  conditionalPanel('input.est == "WLSMV"',selectizeInput('ordered','Ordered items (numeric codes)',choices=NULL,multiple=TRUE),p('Incomplete rows are excluded. Higher codes must indicate higher categories.')),
  conditionalPanel('input.est != "WLSMV"',chooseOne('miss','Missing data',c('Full information ML'='fiml','Complete cases'='listwise'))),
  conditionalPanel('input.est == "ML"',chooseOne('boot','Case bootstrap',c('Off'='0','500 draws · exploratory'='500','2,000 draws · slower'='2000'))),
  actionButton('run','Run model',class='primary'),uiOutput('status'),tags$a(href='#main',class='jump','Back to results ↑')),
 tags$main(id='main',tags$a(href='#setup',class='jump','Edit model ↓'),uiOutput('heading'),
 tabsetPanel(id='view',tabPanel('Overview',uiOutput('overview')),
    tabPanel('Model fit',div(class='box',uiOutput('fitguide'))),
    tabPanel('Estimates',div(class='box',downloadButton('params','CSV',class='pull-right'),uiOutput('estimates'))),
    tabPanel('Diagnostics',div(class='box',uiOutput('diag'))),
    tabPanel('Data',div(class='box',uiOutput('preview'))),
    tabPanel('References',div(class='box',refs()))),
 div(class='foot','SEM Studio  /  Covariance-based SEM  ·  R + lavaan',if(file.exists('www/sem-studio.zip')) tags$a(href='sem-studio.zip','Download project'),downloadButton('script','Export R code')))))
server <- function(input,output,session) {
  result <- reactiveVal(NULL)
  error <- reactiveVal(NULL)
  current <- reactive({
    if(input$kind!='upload') return(example_data(input$kind))
    if(is.null(input$file)) return(NULL)
    tryCatch(read_study(input$file$datapath,input$file$name),error=function(e) structure(conditionMessage(e),class='read_error'))
  })
  dataset <- reactive({
    x <- current()
    validate(need(!is.null(x),'Choose a file to begin.'))
    if(inherits(x,'read_error')) validate(need(FALSE,as.character(x)))
    x
  })
  reset <- function() {
    k <- input$kind
    result(NULL);error(NULL)
    updateTextAreaInput(session,'syntax',value=templates[[k]])
    updateSelectInput(session,'est',selected=if(k=='ordinal') 'WLSMV' else 'MLR')
    updateSelectInput(session,'miss',selected='fiml')
    updateSelectInput(session,'boot',selected='0')
    updateSelectizeInput(session,'ordered',choices=names(current()),selected=if(k=='ordinal') names(current()) else character())
    updateTabsetPanel(session,'view',selected=if(k=='upload') 'Data' else 'Overview')
  }
  observeEvent(input$kind,reset(),ignoreInit=TRUE)
  observeEvent(input$reset,reset())
  observeEvent(input$file,if(input$kind=='upload') reset())
  observe({
    d <- dataset()
    updateSelectizeInput(session,'ordered',choices=names(d),selected=if(input$kind=='ordinal') names(d) else character())
  })
  observe({
    d <- dataset()
    lv <- sub('\\s*=~.*','',grep('=~',strsplit(input$syntax,'\n')[[1]],value=TRUE))
    updateSelectizeInput(session,'right',choices=unique(c(names(d),trimws(lv))),selected=character())
  })
  observeEvent(input$append,{
    x <- trimws(input$left)
    if(!grepl('^[a-zA-Z][a-zA-Z0-9_.]*$',x)||!length(input$right)) return(showNotification('Enter a name and select at least one variable.'))
    line <- paste(x,input$operator,paste(input$right,collapse=' + '))
    updateTextAreaInput(session,'syntax',value=trimws(paste(input$syntax,line,sep='\n')))
  })
  config <- reactive(list(kind=input$kind,file=if(input$kind=='upload') input$file$datapath,
    model=input$syntax,est=input$est,missing=if(input$est=='WLSMV') 'listwise' else input$miss,
    ordered=if(input$est=='WLSMV') input$ordered else character(),boot=if(input$est=='ML') as.numeric(input$boot) else 0))
  run <- function() {
    error(NULL);result(NULL)
    d <- dataset(); cfg <- config()
    withProgress(message='Fitting model in lavaan',value=.3,{
      tryCatch({
        z <- do.call(fit_model,c(list(data=d),cfg[3:7]))
        z$config <- cfg
        result(z)
        updateTabsetPanel(session,'view',selected='Overview')
      },error=function(e) error(conditionMessage(e)))
    })
  }
  observeEvent(input$run,run())
  observeEvent(input$syntax,{if(input$kind=='study') run()},once=TRUE)
  fitted <- reactive({
    z <- result()
    validate(need(!is.null(z) && identical(config(),z$config),'Run the current model to see estimates.'))
    z
  })
  observe({
    session$sendCustomMessage('ready',identical(config(),result()$config))
  })
  output$status <- renderUI({
    if(!is.null(error())) return(div(class='warn',error()))
    if(!identical(config(),result()$config)) return(p('Run to update the results.'))
    p('Results match the current setup.')
  })
  output$meta <- renderUI({
    d <- dataset()
    p(class='smallnote',sprintf('%d rows  ·  %d variables  ·  %d missing cells',nrow(d),ncol(d),sum(is.na(d))))
  })
  output$heading <- renderUI({
    z <- result()
    ready <- identical(z$config,config())
    tagList(div(class='rowhead',h1(names(datasets)[match(input$kind,datasets)]),
      span(class=if(ready) 'badgegood' else 'badgeidle',if(!ready) 'Awaiting fit' else if(length(z$warnings)) 'Review warnings' else '●  Converged')),
      p(switch(input$kind,study='Simulated survey · Latent mediation',cfa='Holzinger & Swineford (1939) · Three-factor CFA',ordinal='Simulated survey · Five response levels',path='Simulated composite scores · Mediation',upload='Custom data · Session only'),if(ready) paste(' · ',z$est,' · N =',z$n)),
      if(ready && length(z$warnings)) div(class='warn',strong('Review before interpreting'),lapply(z$warnings,p)),
      if(!is.null(error())) div(class='warn',error()))
  })
  output$preview <- renderUI({
    d <- dataset()
    tagList(h3('Data screening'),p('Inspect missingness, coding and variation. Use the names below in model syntax. Nonstandard names have been converted to R names.'),
     show_table(data.frame(Name=names(d),Type=sapply(d,function(x) class(x)[1]),Missing=sapply(d,function(x)sum(is.na(x))),
     Distinct=sapply(d,function(x)length(unique(na.omit(x)))),Mean=sapply(d,function(x)if(is.numeric(x)) mean(x,na.rm=TRUE) else NA_real_),
     SD=sapply(d,function(x)if(is.numeric(x)) sd(x,na.rm=TRUE) else NA_real_))),
     h3('First six rows'),show_table(head(d)))
  })
  output$overview <- renderUI({
    z <- fitted()
    d <- z$pe
    edges <- subset(d,op %in% c('=~','~') | (op=='~~' & lhs!=rhs))
    edges$note <- vapply(seq_len(nrow(edges)),function(i) interpret(edges[i,]),character(1))
    edges$display <- label_path(edges)
    js <- jsonlite::toJSON(list(lv=z$spec$lv,edges=edges),digits=5)
    a <- subset(d,op %in% c('~',':='))
    if(!nrow(a)) a <- subset(d,op=='=~')
    tagList(if(z$df>0) div(class='cards',lapply(1:4,function(i)
     actionButton(paste0('index',i),tagList(span(names(z$values)[i]),strong(fmt(z$values[i])),
      tags$small(c('Comparative fit','Tucker–Lewis','Approx. error','Residual size')[i])),class='tile'))),
     div(class='box plotbox',div(class='rowhead',h3('Path diagram'),div(class='switch',
       tags$button(id='structure','Structure'),tags$button(id='measure','Loadings'))),
       div(id='graph','data-spec'=as.character(js)),
       div(class='key','Standardized estimates  ·  Select a coefficient to interpret it · Ellipses represent factors'),
       div(id='insight',role='status')),
     div(class='box',h3('What the model tells us'),p(global_note(z)),
       lapply(seq_len(min(6,nrow(a))),function(i) p(strong(label_path(a[i,]),' · '),interpret(a[i,]))),
       p('These associations do not establish cause and effect. See Model fit for assumptions and Estimates for all paths.')))
  })
  for(i in 1:4) local({j <- i;observeEvent(input[[paste0('index',j)]],updateTabsetPanel(session,'view',selected='Model fit'),ignoreInit=TRUE)})
  output$fitguide <- renderUI(guide(fitted()))
  output$estimates <- renderUI(estimates(fitted()))
  output$diag <- renderUI(diagnostics(fitted()))
  observeEvent(input$help,showModal(modalDialog(title='From data to a fitted model',easyClose=TRUE,
    p('Choose an example or upload de-identified data. Each row should be an independent case. Review Data before fitting.'),
    p('Use one line per relationship. Build a model term adds a line from the selected variables.'),
    tags$pre('Factor =~ q1 + q2 + q3\nM ~ a*X\nY ~ b*M + c*X\nq1 ~~ q2\nindirect := a*b'),
    p('Use =~ for indicators, ~ for prediction, ~~ for covariance and := for arithmetic on labeled paths. Justify any residual covariance. Names must start with a letter.'),
    p('For continuous measures start with MLR. For ordered items choose WLSMV and select their names. Choose ML for case bootstrap intervals. These options assume independent cases.'),
    p('Run the model. Check warnings, global fit and residuals before interpreting paths. Export an HTML report or the R analysis script.'),
    footer=modalButton('Close'))))
  output$params <- downloadHandler('parameters.csv',function(file) write.csv(fitted()$pe,file,row.names=FALSE))
  output$report <- downloadHandler('SEM-report.html',function(file){
    z <- fitted()
    htmltools::save_html(tags$div(tags$style('body{max-width:950px;margin:auto;padding:25px;font:16px/1.6 system-ui;color:#173644}table{width:100%;border-collapse:collapse}td,th{padding:6px;border-bottom:1px solid #ddd;text-align:left}.scroll{overflow:auto}a{color:#176a63}'),
     h1('SEM Studio · Analysis report'),p(names(datasets)[match(z$config$kind,datasets)],' · ',z$est,if(z$config$kind %in% c('study','ordinal','path')) ' · Simulated data'),
     tags$pre(z$syntax),lapply(z$warnings,function(w) p(strong(w))),guide(z),estimates(z),diagnostics(z),refs()),file=file,lang='en')
  })
  output$script <- downloadHandler('analysis.R',function(file){
    z <- fitted()
    literal <- function(x) paste(capture.output(dput(x)),collapse='\n')
    writeLines(c('# Rosseel (2012), https://doi.org/10.18637/jss.v048.i02','library(lavaan)',
      if(z$config$kind=='upload') c('# Select your original data file',paste('check <-',literal(check)),paste('read_study <-',literal(read_study)),'path <- file.choose()','d <- read_study(path, path)') else
        c(paste('simulate_study <-',literal(simulate_study)),paste('example_data <-',literal(example_data)),paste0('d <- example_data(',literal(z$config$kind),')')),
      paste('model <-',literal(z$spec$text)),'set.seed(147)',
      paste0('fit <- lavaan::sem(model,data=d,meanstructure=TRUE,fixed.x=FALSE,estimator=',literal(z$est),',missing=',literal(z$missing),
      if(length(z$ordered)) paste0(',ordered=',literal(z$ordered)),
      if(z$boot>0) paste0(',se="bootstrap",bootstrap=',z$boot),')'),
      'print(summary(fit,fit.measures=TRUE, standardized=TRUE, rsquare=TRUE))',
      'print(lavaan::parameterEstimates(fit,standardized=TRUE,rsquare=TRUE,boot.ci.type="perc"))',
      'print(lavaan::lavResiduals(fit,type="cor.bentler"))',
      if(!is.null(z$rel)) c('print(semTools::compRelSEM(fit))','print(semTools::AVE(fit))'),
      'sessionInfo()'),file)
  })
}
shinyApp(ui,server)
