# Start one of the apps and open it in your browser.
#
#   Rscript run.R instrument          # http://127.0.0.1:8110
#   Rscript run.R analytics           # http://127.0.0.1:8120
#   Rscript run.R instrument 9000     # another port
#
# Stop it with Ctrl+C in the terminal. Run from the project folder.
# Set KB_NO_BROWSER=1 to start the server without opening a browser.

args <- commandArgs(TRUE)
app <- if (length(args)) args[[1]] else ""
ports <- c(instrument = 8110L, analytics = 8120L)
if (!app %in% names(ports))
  stop("usage: Rscript run.R instrument|analytics [port]", call. = FALSE)
if (!file.exists(file.path(app, "app.R")))
  stop("run this from the project folder (the one containing ", app, "/app.R)", call. = FALSE)

port <- if (length(args) > 1) as.integer(args[[2]]) else ports[[app]]
shiny::runApp(app, port = port, host = "127.0.0.1",
              launch.browser = !nzchar(Sys.getenv("KB_NO_BROWSER")))
