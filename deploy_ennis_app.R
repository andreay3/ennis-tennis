# Make sure wd set to ennis folder
#https://support.posit.co/hc/en-us/articles/229848967-Why-does-my-app-work-locally-but-not-on-shinyapps-io
#rsconnect::showLogs()
Sys.setenv(LANG = "en")
library(rsconnect)
setwd("C:/Users/andreay/OneDrive - PennO365/SPR24/STAT 401/Tennis/ennis-tennis")

rsconnect::setAccountInfo(name='ennis-tennis', token='A3FEF2E62E8973800934BB3ED8DEDD2F', secret='rHOcnDokBcVkEZthGC/2bQDqwC6YCD5XNq4RTEt0')

deployApp(appDir = ".", appName = "ennis", launch.browser = TRUE)
