printDHARMaStartupInfo <- function()
{
  version <- packageVersion('DHARMa')
  hello <- paste("This is DHARMa ",version,". For overview type '?DHARMa'. For recent changes, type news(package = 'DHARMa') \n\nNote: residuals and some test results changed in version 0.6.0." ,sep="")
  packageStartupMessage(hello)
}

.onLoad <- function(...) {
  if(is.null(getOption("DHARMaSignalColor"))) options(DHARMaSignalColor = "red")
}

.onAttach <- function(...) {
  printDHARMaStartupInfo()
}

