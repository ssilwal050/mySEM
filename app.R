library(shiny)
source("engine.R",local=TRUE)
source("explain.R",local=TRUE)
source("methods.R",local=TRUE)
source('reports.R',local=TRUE)
source('guides.R',local=TRUE)
options(shiny.maxRequestSize=5*1024^2,shiny.sanitize.errors=TRUE)
datasets <- c("Student engagement"="study","Cognitive abilities · CFA"="cfa","Ordinal items · CFA"="ordinal","Observed mediation"="path","Higher-order CFA"="higher","Political democracy · SEM"="democracy","Upload my data"="upload")
chooseOne <- function(id,label,choices) selectInput(id,label,choices,selectize=FALSE,width='100%')
source('workspace.R',local=TRUE)
source('screening.R',local=TRUE)
source('insights.R',local=TRUE)
source('review.R',local=TRUE)
ui <- fluidPage(
 tags$head(tags$link(rel="icon",href="data:,"),tags$title('SEM Studio · Structural equation modeling'),tags$link(rel='stylesheet',href='studio.css'),tags$script(src='graph.js'),tags$script(src='editor.js')),
 tags$header(div(class='bar',div(class='brand',HTML('<svg width="36" height="36" viewBox="0 0 36 36" aria-hidden="true"><path d="M6 26 18 6 30 26Z" fill="none" stroke="#d0d5ff" stroke-width="2.6"/><circle cx="6" cy="26" r="5.7" fill="#8ca5ff"/><circle cx="30" cy="26" r="5.7" fill="#f8f8ff"/><circle cx="18" cy="6" r="5.7" fill="#ff9475"/></svg>'),'SEM Studio'),
 span(class='subtitle','Structural equation modeling'),div(class='push'),actionButton('help','Model guides'),div(class='exports',tags$details(tags$summary('Export ↓'),div(class='exportmenu',
    downloadButton('pdf','PDF summary'),downloadButton('word','Word summary'),
    conditionalPanel("input.mode=='model'",downloadButton('report','Full HTML report'),downloadButton('script','R analysis code'))))))),
 div(class='modebar',radioButtons('mode',NULL,modes,selected='model',inline=TRUE)),
 div(class='shell',
 tags$aside(id='setup',
  div(class='rowhead',h3('Analysis setup'),actionLink('reset','Reset')),
  conditionalPanel("input.mode!='power'",chooseOne('kind','Dataset',datasets),
  conditionalPanel('input.kind == "upload"',p('Upload de-identified data only. Files are processed on the server for this session. Maximum 5 MB.'),fileInput('file',NULL,accept=c('.csv','.xlsx','.sav','.dta'),placeholder='CSV, Excel, SPSS, Stata'),upload_controls()),
  uiOutput('meta')),
  conditionalPanel("['model','groups','pls'].includes(input.mode)",
  actionButton('openEditor','Visual builder',class='builderButton'),
  textAreaInput('syntax','Model syntax',templates$study,rows=9,width='100%',resize='vertical'),
  tags$details(tags$summary('Build a model term'),textInput('left','Factor or outcome',placeholder='e.g. Engagement'),
    chooseOne('operator','Relationship',c('Measured by'='=~','Regressed on'='~','Covaries with'='~~')),
    selectizeInput('right','Indicators or predictors',choices=NULL,multiple=TRUE),actionButton('append','Add to syntax'))),
  conditionalPanel("input.mode!='model'",tool_inputs()),
  conditionalPanel("input.mode=='model'",
  hr(),chooseOne('est','Estimator',c('MLR · Robust likelihood'='MLR','ML · Maximum likelihood'='ML','WLSMV · Ordered items'='WLSMV')),
  conditionalPanel('input.est == "WLSMV"',selectizeInput('ordered','Ordered items (numeric codes)',choices=NULL,multiple=TRUE),p('Incomplete rows are excluded. Higher codes must indicate higher categories.')),
  conditionalPanel('input.est != "WLSMV"',chooseOne('miss','Missing data',c('Full information ML'='fiml','Complete cases'='listwise'))),
  conditionalPanel('input.est == "ML"',chooseOne('boot','Case bootstrap',c('Off'='0','500 draws · exploratory'='500','2,000 draws · slower'='2000'))),
  actionButton('run','Run model',class='primary'),uiOutput('status')),tags$a(href='#main',class='jump','Back to results ↑')),
 tags$main(id='main',tags$a(href='#setup',class='jump','Edit model ↓'),conditionalPanel("input.mode!='model'",tool_output()),
 conditionalPanel("input.mode=='model'",uiOutput('heading'),uiOutput('howto'),
 tabsetPanel(id='view',tabPanel('Overview',uiOutput('overview')),
    tabPanel('Model fit',div(class='box',uiOutput('fitguide'))),
    tabPanel('Estimates',div(class='box',downloadButton('params','CSV',class='pull-right'),chooseOne('detail','Explanation level',c('Beginner'='plain','Researcher'='research','Technical'='technical')),uiOutput('estimates'))),
    tabPanel('Diagnostics',div(class='box',uiOutput('diag'))),
    tabPanel('Data',review_ui()),tabPanel('Compare',compare_ui()),
    tabPanel('References',div(class='box',refs())))),
 div(class='foot','SEM Studio  /  R · lavaan · semTools · plspm',if(file.exists('www/sem-studio.zip')) tags$a(href='sem-studio.zip','Download project'),tags$a(href='https://github.com/ssilwal050/mySEM',target='_blank','GitHub ↗')))))
server <- function(input,output,session) {
  output$howto <- renderUI(guide_panel(input))
  output$howtoTool <- renderUI(guide_panel(input))
  result <- reactiveVal(NULL)
  error <- reactiveVal(NULL)
  raw <- reactive({
    if(input$kind!='upload') return(example_data(input$kind))
    if(is.null(input$file)) return(NULL)
    tryCatch(read_study(input$file$datapath,input$file$name),error=function(e) structure(conditionMessage(e),class='read_error'))
  })
  settings <- reactive({
    if(input$kind!='upload')return(list(design='independent'))
    codes <- trimws(unlist(strsplit(input$codes,',',fixed=TRUE)))
    list(codes=unique(codes[nzchar(codes)]),cols=input$codeCols,exclude=input$exclude,
         continuous=input$continuous,design=input$design)
  })
  clean <- reactive({
    d<-raw()
    if(!is.data.frame(d) || input$kind!='upload')return(d)
    cfg<-settings()
    recode_study(d,cfg$codes,cfg$cols)
  })
  profile<-reactive({d<-clean();req(is.data.frame(d));profile_data(d)})
  current<-reactive({
    d<-clean()
    if(!is.data.frame(d) || input$kind!='upload')return(d)
    analysis_data(d,settings()$exclude)
  })
  dataset <- reactive({
    x <- current()
    validate(need(!is.null(x),'Choose a file to begin.'))
    if(inherits(x,'read_error')) validate(need(FALSE,as.character(x)))
    validate(need(ncol(x)>0,"Include at least one column."))
    x
  })
  reset <- function() {
    k <- input$kind
    result(NULL);error(NULL)
    updateTextAreaInput(session,'syntax',value=templates[[k]])
    updateSelectInput(session,'est',selected=if(k=='ordinal') 'WLSMV' else if(k=='democracy') 'ML' else 'MLR')
    updateSelectInput(session,'miss',selected='fiml')
    updateSelectInput(session,'boot',selected='0')
    updateSelectizeInput(session,'ordered',choices=names(current()),selected=if(k=='ordinal') names(current()) else character())
    updateTabsetPanel(session,'view',selected=if(k=='upload') 'Data' else 'Overview')
  }
  observeEvent(input$kind,reset(),ignoreInit=TRUE)
  observeEvent(input$reset,{
    if(input$mode=='power'){
      for(n in c('a','b','direct','target','startN','stepN','seed'))
        updateNumericInput(session,n,value=switch(n,a=.3,b=.4,direct=.1,target=.8,startN=50,stepN=50,seed=21))
      updateSelectInput(session,'draws',selected='2000')
    }else reset()
  })
  observeEvent(input$file,if(input$kind=='upload'){result(NULL);error(NULL);updateTextAreaInput(session,'alternative',value='');updateCheckboxInput(session,'nested',value=FALSE)})
  specialized <- tool_server(input,output,session,dataset,current,settings,profile)
  observeEvent(input$openEditor,{
    session$sendCustomMessage('editor',list(columns=as.list(names(dataset())),syntax=input$syntax))
  })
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
    ordered=if(input$est=='WLSMV') input$ordered else character(),boot=if(input$est=='ML') as.numeric(input$boot) else 0,settings=settings()))
  observeEvent(config(),error(NULL),priority=5)
  run <- function() {
    error(NULL);result(NULL)
    d <- dataset(); cfg <- config()
    withProgress(message='Fitting model in lavaan',value=.3,{
      tryCatch({
        check(cfg$settings$design=='independent','Choose a model accounting for dependence or complex sampling. See the Data tab.')
        z <- do.call(fit_model,c(list(data=d),cfg[3:7]))
        if(input$kind=='upload'){
          messages <- review_flags(profile(),z$spec$ov,cfg$settings,c(z$ordered,z$spec$x))
          z$warnings <- unique(c(messages,z$warnings))
          z$cleaning <- sprintf('Excluded %d columns. Treated %d additional cells as missing across the dataset.',length(cfg$settings$exclude),sum(is.na(clean()))-sum(is.na(raw())))
        }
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
    isReady <- if(identical(input$mode,'model')) identical(config(),result()$config) else
       !is.null(specialized()) && is.null(specialized()$error)
    session$sendCustomMessage('ready',isReady)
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
      span(class=if(ready) 'badgegood' else 'badgeidle',if(!ready) 'Awaiting fit' else if(length(z$warnings)) 'Review warnings' else '✓  Converged')),
      p(if(!identical(input$syntax,templates[[input$kind]]) && input$kind!='upload') 'Custom model on example data' else switch(input$kind,study='Simulated survey · Latent mediation',cfa='Holzinger & Swineford (1939) · Three-factor CFA',ordinal='Simulated survey · Five response levels',path='Simulated composite scores · Mediation',higher='Simulated items · Second-order factor',democracy='Bollen (1989) · 75 countries [32]',upload='Custom data · Session only'),if(ready) paste(' · ',z$est,' · N =',z$n)),
      if(ready && identical(input$syntax,templates$higher)) p('Three first-order factors exactly identify this second-order structure. The fit alone cannot distinguish it from a correlated three-factor CFA.'),
      if(ready && length(z$warnings)) div(class='warn',strong('Review before interpreting'),lapply(z$warnings,p)),
      if(!is.null(error())) div(class='warn',error()))
  })
  review_server(input,output,session,raw,current,dataset,clean,profile,settings,fitted,config,result)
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
     div(class='box plotbox',div(class='rowhead',div(h3('Path diagram'),tags$small('Standardized estimates · Ellipses represent factors')),div(class='switch',
       tags$button(id='structure','Structure'),tags$button(id='measure','Loadings'))),
       div(id='graph','data-spec'=as.character(js)),
       div(class='chartfoot',div(class='key','Select a number to interpret the path.'),div(class='savegraph',tags$button('↓ SVG',id='saveSVG',title='Download vector diagram'),tags$button('↓ PNG',id='savePNG',title='Download high-resolution diagram'))
       ),
       div(id='insight',role='status')),
     div(class='box',h3('What the model tells us'),p(global_note(z)),lapply(fit_story(z),p),
       lapply(seq_len(min(6,nrow(a))),function(i) p(strong(label_path(a[i,]),' · '),interpret(a[i,]))),
       p('These associations do not establish cause and effect. See Model fit for assumptions and Estimates for all paths.')))
  })
  for(i in 1:4) local({j <- i;observeEvent(input[[paste0('index',j)]],updateTabsetPanel(session,'view',selected='Model fit'),ignoreInit=TRUE)})
  output$fitguide <- renderUI(guide(fitted()))
  output$estimates <- renderUI(estimates(fitted(),input$detail))
  output$diag <- renderUI(diagnostics(fitted()))
  observeEvent(input$help,showModal(modalDialog(title='Model guides',easyClose=TRUE,
    guide_library(),size='l',footer=modalButton('Close'))))
  summary_data <- reactive({
    if(input$mode!='model'){
      z <- req(specialized())
      req(is.null(z$error))
      return(z)
    }
    z <- fitted()
    label <- paste(names(datasets)[match(input$kind,datasets)],if(input$kind %in% c('study','ordinal','path','higher')) '(simulated)' else '')
    r <- model_summary(z,label)
    r$warnings <- z$warnings
    r
  })
  output$word <- downloadHandler('SEM-Studio.docx',function(file)word_report(summary_data(),file))
  output$pdf <- downloadHandler('SEM-Studio.pdf',function(file)pdf_report(summary_data(),file))
  output$params <- downloadHandler('parameters.csv',function(file) write.csv(fitted()$pe,file,row.names=FALSE))
  output$report <- downloadHandler('SEM-report.html',function(file){
    z <- fitted()
    htmltools::save_html(tags$div(tags$style('body{max-width:950px;margin:auto;padding:25px;font:16px/1.6 system-ui;color:#171c39}table{width:100%;border-collapse:collapse}td,th{padding:6px;border-bottom:1px solid #ddd;text-align:left}.scroll{overflow:auto}a{color:#4147bd}'),
     h1('SEM Studio · Analysis report'),p(names(datasets)[match(z$config$kind,datasets)],' · ',z$est,if(z$config$kind %in% c('study','ordinal','path','higher')) ' · Simulated data'),
     tags$pre(z$syntax),lapply(fit_story(z),p),lapply(z$warnings,function(w) p(strong(w))),guide(z),estimates(z),diagnostics(z),refs()),file=file,lang='en')
  })
  output$script <- downloadHandler('analysis.R',function(file){
    z <- fitted()
    literal <- function(x) paste(capture.output(dput(x)),collapse='\n')
    writeLines(c('# Rosseel (2012), https://doi.org/10.18637/jss.v048.i02','library(lavaan)',
      if(z$config$kind=='upload') c('# Select your original data file',paste('check <-',literal(check)),paste('read_study <-',literal(read_study)),'path <- file.choose()','d <- read_study(path, path)',paste('recode_study <-',literal(recode_study)),paste0('d <- recode_study(d,',literal(z$config$settings$codes),',',literal(z$config$settings$cols),')'),
        paste0('d <- d[, !names(d) %in% ',literal(z$config$settings$exclude),', drop=FALSE]')) else
        c(paste('simulate_study <-',literal(simulate_study)),paste('example_data <-',literal(example_data)),paste0('d <- example_data(',literal(z$config$kind),')')),
      paste('model <-',literal(z$spec$text)),'set.seed(147)',
      paste0('fit <- lavaan::sem(model,data=d,meanstructure=TRUE,fixed.x=',literal(z$fixed),',estimator=',literal(z$est),',missing=',literal(z$missing),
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
