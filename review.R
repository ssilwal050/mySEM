upload_controls <- function() tagList(
  tags$details(class='reviewControls',tags$summary('Review columns & missing codes'),
    p('Changes apply to this session only. Confirm likely IDs or remove a mistaken exclusion.'),
    selectizeInput('exclude','Exclude from all analyses',NULL,multiple=TRUE),
    textInput('codes','Missing codes, separated by commas',placeholder='e.g. -99, -999'),
    selectizeInput('codeCols','Recode only these columns',NULL,multiple=TRUE),
    p('Select the columns to recode. Empty means no recoding.'),
    selectizeInput('continuous','Treat as continuous despite few levels',NULL,multiple=TRUE),
    chooseOne('design','Sampling design',designs)),
  uiOutput('screenNotice'))
review_ui <- function() tagList(
  div(class='box',h3('Choose your method'),chooseOne('goal','Research question',goals),uiOutput('advice')),
  div(class='box',uiOutput('preview'),
    tags$details(tags$summary('Inspect a variable'),chooseOne('inspectVar','Column',NULL),
      uiOutput('levelsInfo'),plotOutput('shape',height='230px'))),
  div(class='box',h3('Assumption checks'),
    p('Choose numeric variables that belong together. Use Pearson for continuous data, Spearman for ranks or polychoric for ordered items.'),
    selectizeInput('checkVars','Columns to check',NULL,multiple=TRUE),
    chooseOne('corType','Correlations',c('Pearson · full diagnostics'='pearson','Spearman'='spearman','Polychoric'='polychoric')),
    actionButton('screenNow','Run checks',class='builderButton'),uiOutput('joint')))
compare_ui <- function() div(class='box',h3('Compare two explanations'),
  p('Fit Model A with Run model. Enter a competing hypothesis using the same observed variables. The comparison uses the current dataset and estimator.'),
  uiOutput('modelA'),actionButton('copyA','Copy A into B'),
  conditionalPanel("['study','higher'].includes(input.kind)",actionButton('altCFA','Try correlated factors')),
  textAreaInput('alternative','Model B',width='100%',rows=7,placeholder='Enter the alternative model here'),
  checkboxInput('nested','I confirm one model is a restricted version of the other'),
  p('Select only when the models are nested. Different path directions alone do not establish nesting.'),
  actionButton('compare','Compare models',class='primary'),uiOutput('contrast'))
review_server <- function(input,output,session,raw,current,dataset,clean,profile,settings,fitted,config,result){
  observeEvent(input$file,{
    d<-raw()
    if(input$kind!='upload'||!is.data.frame(d))return()
    ids<-id_items(profile_data(d))
    updateSelectizeInput(session,'exclude',choices=names(d),selected=ids)
    for(n in c('codeCols','continuous'))updateSelectizeInput(session,n,choices=names(d),selected=character())
    updateTextInput(session,'codes',value='')
    updateSelectInput(session,'design',selected='independent')
    updateTabsetPanel(session,'view',selected='Data')
  })
  observeEvent(input$kind,{
    updateSelectInput(session,'goal',selected='model')
    updateTextAreaInput(session,'alternative',value='')
    updateCheckboxInput(session,'nested',value=FALSE)
  })
  output$screenNotice<-renderUI({
    req(input$file)
    info<-profile();cfg<-settings()
    flags<-info$Name[nzchar(info$Review) & info$Name %in% names(dataset())]
    div(class='reviewNote',strong(paste(length(cfg$exclude),'excluded ·',sum(is.na(clean()))-sum(is.na(raw())),'recoded')),
      if(length(cfg$codes) && !length(cfg$cols))p('Select columns to apply the missing codes.'),
      if(length(flags))p('Check',paste(head(flags,5),collapse=', '),'in Data.'),
      if(length(setdiff(intersect(flagged_items(info),names(dataset())),cfg$continuous)))p('Possible ordered or binary variables. Confirm their scale.'),
      if(cfg$design!='independent')p('These workspaces require independent, unweighted observations.'),
      actionLink('openReview','Open data review →'))
  })
  observeEvent(input$openReview,{
    updateRadioButtons(session,'mode',selected='model')
    updateTabsetPanel(session,'view',selected='Data')
  })
  advice<-reactive({cfg<-settings();suggest_method(dataset(),profile(),input$syntax,cfg$continuous,cfg$design,req(input$goal))})
  output$advice<-renderUI({
    a<-advice()
    div(class='advice',h3(a$title),p(a$text),lapply(a$notes,p),
      if(isTRUE(a$can))actionButton('useMethod',if(a$est=='WLSMV')'Use WLSMV with suggested items' else 'Use MLR with full information ML',class='builderButton')
      else if(input$goal!='model' && (input$goal=='power'||settings()$design=='independent'))actionButton('goTool',paste('Open',a$title)),
      p('Confirm variable roles, sampling and timing. A distribution cannot establish a causal direction.'))
  })
  observeEvent(input$goTool,updateRadioButtons(session,'mode',selected=input$goal))
  observeEvent(input$useMethod,{
    a<-advice();req(a$can)
    updateSelectInput(session,'est',selected=a$est)
    updateSelectInput(session,'miss',selected='fiml')
    updateSelectizeInput(session,'ordered',choices=names(dataset()),selected=a$ord)
    showNotification('Settings updated. Check the choices and select Run model.')
  })
  observe({
    d<-dataset(); pr<-profile();v<-intersect(names(d)[vapply(d,is.numeric,logical(1))],pr$Name[!pr$Screen %in% c('No variation','Non-finite','Possible ID')])
    updateSelectInput(session,'inspectVar',choices=v)
    updateSelectizeInput(session,'checkVars',choices=v,selected=head(setdiff(v,'context'),12))
    updateSelectInput(session,'corType',selected=if(length(v)&& all(v %in% flagged_items(pr)))'polychoric' else 'pearson')
  })
  output$preview <- renderUI({
    d<-clean(); pr<-profile(); cfg<-settings()
    pr$Use<-ifelse(pr$Name %in% cfg$exclude,'Excluded',ifelse(pr$Name %in% cfg$continuous,'Continuous',ifelse(pr$Name %in% input$ordered & input$est=='WLSMV','Ordered','Included')))
    pr<-pr[c('Name','Screen','Use','Missing','Distinct','Review','Mean','SD','Skew','Excess','Original')]
    tags$div(h3('Data screening'),p(sprintf('%d rows · %d included columns · %d duplicate rows across all columns · %d missing cells after recoding.',nrow(d),ncol(dataset()),sum(duplicated(d)),sum(is.na(d)))),
      p('Screen suggests a type from names and values. Review IDs and confirm whether numbered categories have a natural order. Excess is excess kurtosis. Use Name in the model.'),
      show_table(pr),tags$details(tags$summary('Missing patterns and preview'),
       p('Most frequent combinations of missing columns across the included data.'),
       show_table(pattern_table(dataset())),h4('First six rows'),show_table(head(dataset()))))
  })
  values<-reactive({d<-dataset();req(input$inspectVar %in% names(d)); x<-d[[input$inspectVar]];req(is.numeric(x));x[is.finite(x)]})
  output$levelsInfo<-renderUI({
    x<-values()
    if(length(unique(x))<=12)show_table(data.frame(Level=names(table(x)),Count=as.integer(table(x)))) else
      p(sprintf('Observed range %g to %g. Median %g.',min(x),max(x),median(x)))
  })
  output$shape<-renderPlot({
    x<-values();req(length(unique(x))>1)
    par(mfrow=c(1,2),mar=c(4,4,2,1))
    hist(x,main='Distribution',xlab=input$inspectVar,col='#929cf2',border='white')
    qqnorm(x,main='Normal Q–Q',col='#4147bd',pch=16,cex=.6);qqline(x,col='#d74724',lwd=2)
  },alt='Histogram and normal quantile plot of the chosen column.')
  screenKey<-reactive(list(input$kind,input$file$datapath,settings(),input$checkVars,input$corType))
  checked<-reactiveVal(NULL)
  observeEvent(input$screenNow,{
    k<-screenKey()
    withProgress(message='Checking selected columns',{
      val<-tryCatch(joint_screen(dataset(),input$checkVars,input$corType),error=function(e)list(error=conditionMessage(e)))
      checked(list(k=k,val=val))
    })
  })
  output$joint<-renderUI({
    x<-checked();req(identical(x$k,screenKey()));v<-x$val
    if(!is.null(v$error))return(div(class='warn',v$error))
    tagList(lapply(v$warnings,function(w)div(class='warn',w)),lapply(v$info,p),
      h4('Correlation matrix'),show_table(v$matrix),
      if(NROW(v$vif))tagList(h4('Variance inflation'),show_table(v$vif),
        h4('Largest squared distances'),p('Row numbers refer to the original file, starting at one after the header.'),show_table(v$rows)))
  })
  output$modelA<-renderUI({
    z<-fitted();tags$details(tags$summary(sprintf('Model A · %s · %d cases',z$est,z$n)),tags$pre(z$syntax))
  })
  observeEvent(input$copyA,updateTextAreaInput(session,'alternative',value=input$syntax))
  observeEvent(input$altCFA,updateTextAreaInput(session,'alternative',value=measurement))
  pairKey<-reactive(list(config(),input$alternative,input$nested))
  compared<-reactiveVal(NULL)
  observeEvent(input$run,compared(NULL))
  observeEvent(input$compare,{
    k<-pairKey();msgs<-character()
    withProgress(message='Fitting the alternative model',{
      v<-tryCatch(withCallingHandlers({
        check(!is.null(result()) && identical(result()$config,config()),'Run your current model first.')
        compare_models(fitted(),dataset(),input$alternative,isTRUE(input$nested))
      },warning=function(w){msgs<<-c(msgs,conditionMessage(w));invokeRestart('muffleWarning')}),error=function(e)list(error=conditionMessage(e)))
      v$warnings<-unique(c(msgs,v$warnings));compared(list(k=k,v=v))
    })
  })
  output$contrast<-renderUI({
    x<-compared();req(identical(pairKey(),x$k));v<-x$v
    if(!is.null(v$error))return(div(class='warn',v$error))
    tagList(h3('Model comparison'),lapply(v$warnings,function(w)div(class='warn',w)),show_table(v$table),div(class='advice',lapply(v$notes,p)))
  })
}
pattern_table<-function(d){
  pat<-apply(is.na(d),1,function(r)if(any(r))paste(names(d)[r],collapse=', ') else 'Complete')
  x<-head(sort(table(pat),decreasing=TRUE),10)
  data.frame(Missing=names(x),Rows=as.integer(x))
}
