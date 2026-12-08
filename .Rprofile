# Opens the app in the web browser when it is started from a terminal (Rscript -e 'shiny::runApp()'). R started that
# way is not interactive, and Shiny then starts the app without opening a browser.
#
# R reads this file in place of ~/.Rprofile when started in this folder, so ~/.Rprofile is read first and its settings
# are kept. Left alone in RStudio, which shows the app in its own viewer or browser as set there.
# docs/01-setup-and-data-sources.md, Section 3.
if (file.exists("~/.Rprofile")) source("~/.Rprofile")
if (!nzchar(Sys.getenv("RSTUDIO")) && is.null(getOption("shiny.launch.browser"))) options(shiny.launch.browser = TRUE)
