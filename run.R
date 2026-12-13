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
# Check the port before loading the app, so a second copy fails at once and
# says why, rather than loading for seconds and then failing.
busy <- tryCatch({ s <- httpuv::startServer("127.0.0.1", port, list()); httpuv::stopServer(s); FALSE },
                 error = function(e) TRUE)
if (busy) stop(sprintf("port %d is already in use: another copy may be running. Stop it, or start on another port: Rscript run.R %d",
                       port, port + 10L), call. = FALSE)
shiny::runApp("app", port = port, host = "127.0.0.1",
              launch.browser = !nzchar(Sys.getenv("KB_NO_BROWSER")))
