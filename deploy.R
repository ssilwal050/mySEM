# Run from the project root. Credentials stay outside the app bundle.
options(repos=c(CRAN='https://cloud.r-project.org'))
files <- c('app.R','engine.R','screening.R','insights.R','review.R','explain.R','methods.R','guides.R','reports.R','workspace.R','www/editor.js','www/studio.css','www/graph.js')
stopifnot(all(file.exists(files)))
deploy <- function() {
  account <- Sys.getenv("SHINYAPPS_ACCOUNT")
  token <- Sys.getenv("SHINYAPPS_TOKEN")
  secret <- Sys.getenv("SHINYAPPS_SECRET")
  if(nzchar(token) || nzchar(secret)) {
    if(!all(nzchar(c(account,token,secret)))) stop('Incomplete shinyapps.io credentials.')
    rsconnect::setAccountInfo(name=account,token=token,secret=secret)
  }
  accounts <- rsconnect::accounts(server='shinyapps.io')
  if(!nzchar(account) && nrow(accounts)==1) account <- accounts$name[1]
  if(!nzchar(account) || !account %in% accounts$name)
    stop('Connect your shinyapps.io account in RStudio or configure the three SHINYAPPS secrets.')
  name <- 'sem-studio'
  apps <- rsconnect::applications(account=account,server='shinyapps.io')
  existing <- apps[apps$name==name,,drop=FALSE]
  id <- Sys.getenv('SEM_STUDIO_APP_ID')
  if(nrow(existing) && (!nzchar(id) || !identical(as.character(existing$id),id)))
    stop('This app name already exists. Set SEM_STUDIO_APP_ID to the verified ID for an intentional update.')
  if(!nrow(existing) && nzchar(id)) stop('Account or app ID mismatch.')
  rsconnect::deployApp(appDir='.',appFiles=files,appName=name,
    appId=if(nzchar(id)) id else NULL,account=account,server='shinyapps.io',
    launch.browser=FALSE)
}
if(identical(Sys.getenv('SEM_CHECK_ONLY'),'true')){
 print(rsconnect::appDependencies(appDir='.',appFiles=files))
} else deploy()
