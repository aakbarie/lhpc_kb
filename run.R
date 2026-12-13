# Start the APL search app and open it in your browser.
#
#   Rscript run.R           # http://127.0.0.1:8130
#   Rscript run.R 9000      # another port
#
# Stop it with Ctrl+C in the terminal. Run from the project folder.
# Set KB_NO_BROWSER=1 to start the server without opening a browser.

args <- commandArgs(TRUE)
if (!file.exists(file.path("app", "app.R")))
  stop("run this from the project folder (the one containing app/app.R)", call. = FALSE)

port <- if (length(args)) as.integer(args[[1]]) else 8130L
if (is.na(port)) stop("usage: Rscript run.R [port]", call. = FALSE)
shiny::runApp("app", port = port, host = "127.0.0.1",
              launch.browser = !nzchar(Sys.getenv("KB_NO_BROWSER")))
