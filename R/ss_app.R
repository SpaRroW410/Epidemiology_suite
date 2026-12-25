# The app in the background (CHECKLIST PKG-13, docs/rstudio_addin_plan.md, milestone 1): run_app() blocks the console, so the
# RStudio / Positron addins start the app in a separate R process instead and show it in the Viewer pane. Base R only: the process
# is started with system2(), stopped with tools::pskill(), and is ready when its port accepts a connection. The viewer is
# getOption("viewer"), which RStudio and Positron set.

.ss_app <- new.env(parent = emptyenv())   # url, port, pid, log of the running background app

#' Start the app in the background, or show the one already running
#'
#' Starts the application in a separate R process, so the console stays free, and shows it in the RStudio or Positron Viewer pane
#' (or the web browser). If it is already running, it is shown again and nothing new is started. The *Open Epidemiology Suite*
#' and *Find a sample size calculator* addins call this. [ss_app_stop()] stops it; it also stops when this R session ends.
#'
#' @param calculator Optional: a design key from [ss_find()] (the `key` column) or a few words describing one (the best match is
#'   opened). The running app is pointed at it by a link ending in `?open=<key>`, without a restart.
#' @param where `"viewer"` (the default: the Viewer pane in RStudio or Positron, else the browser), `"browser"`, or `"none"` (only
#'   return the address).
#' @param port The port to use. By default a free one between 3000 and 8000 is found.
#' @param timeout Seconds to wait for the app to start before giving up (the R process's log is shown then).
#' @return The address of the page (with `?open=<key>` when a calculator was given), invisibly.
#' @seealso [run_app()] to run it in this R session instead (blocking).
#' @examples
#' if (interactive()) {
#'   ss_app_start()                    # the Home page, in the Viewer pane
#'   ss_app_start("kappa")             # the same app, on the best match of ss_find("kappa")
#'   ss_app_stop()
#' }
#' @export
ss_app_start <- function(calculator = NULL, where = c("viewer", "browser", "none"), port = NULL, timeout = 120) {
  where <- match.arg(where)
  key <- if (is.null(calculator)) NULL else .resolve_calculator(calculator)
  if (!.ss_app_running()) .ss_app_launch(port = port, timeout = timeout)
  url <- .ss_app$url
  if (!is.null(key)) url <- paste0(url, "?open=", utils::URLencode(key, reserved = TRUE))
  .ss_app_show(url, where)
  invisible(url)
}

#' Stop the app started in the background
#'
#' Stops the R process that [ss_app_start()] started. The *Stop Epidemiology Suite* addin calls this.
#'
#' @return `TRUE` if an app was running and has been stopped, `FALSE` if none was running, invisibly.
#' @examples
#' if (interactive()) ss_app_stop()
#' @export
ss_app_stop <- function() {
  pid <- .ss_app$pid
  if (is.null(pid)) {
    message("No background app is running.")
    return(invisible(FALSE))
  }
  tools::pskill(pid)
  .ss_app_forget()
  message("Stopped the background app.")
  invisible(TRUE)
}

.ss_app_forget <- function() {
  for (k in c("url", "port", "pid", "log")) .ss_app[[k]] <- NULL
}

# TRUE when a port on this computer accepts a connection
.ss_port_answers <- function(port) {
  con <- suppressWarnings(tryCatch(socketConnection("127.0.0.1", port, open = "r+b", blocking = TRUE, timeout = 1),
                                   error = function(e) NULL))
  if (is.null(con)) return(FALSE)
  close(con)
  TRUE
}

# The recorded app is still there (its process was not stopped some other way)
.ss_app_running <- function() {
  if (is.null(.ss_app$pid)) return(FALSE)
  if (.ss_port_answers(.ss_app$port)) return(TRUE)
  .ss_app_forget()
  FALSE
}

# A port nothing listens on, from 3000-8000 without the ones browsers refuse (as shiny does)
.ss_free_port <- function() {
  unsafe <- c(3659, 4045, 5060, 5061, 6000, 6566, 6665:6669, 6697)
  for (p in sample(setdiff(3000:8000, unsafe), 50)) {
    srv <- tryCatch(serverSocket(p), error = function(e) NULL)
    if (!is.null(srv)) {
      close(srv)
      return(p)
    }
  }
  stop("Could not find a free port; give one with port = .")
}

# The R code the background process runs: load this package the way this session has it (installed, or from its source folder
# during development with pkgload::load_all()), write its process id, then run the app on the port.
.ss_app_script <- function(port, pid_file) {
  path <- getNamespaceInfo(asNamespace("epidemiologysuite"), "path")
  from_source <- file.exists(file.path(path, "DESCRIPTION")) && dir.exists(file.path(path, "R")) && !file.exists(file.path(path, "Meta"))
  load <- if (from_source) sprintf("pkgload::load_all(%s, quiet = TRUE, export_all = FALSE)", deparse(path))
          else sprintf("library(epidemiologysuite, lib.loc = %s)", deparse(dirname(path)))
  c(sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
    sprintf("writeLines(as.character(Sys.getpid()), %s)", deparse(pid_file)),
    sprintf("suppressPackageStartupMessages(%s)", load),
    sprintf("epidemiologysuite::run_app(port = %d, host = \"127.0.0.1\", launch.browser = FALSE)", as.integer(port)))
}

.ss_app_launch <- function(port = NULL, timeout = 120) {
  if (is.null(port)) port <- .ss_free_port()
  if (.ss_port_answers(port)) stop("Port ", port, " is already in use; give another with port = .")
  script <- tempfile("epidemiologysuite_app_", fileext = ".R")
  pid_file <- tempfile("epidemiologysuite_pid_")
  log <- tempfile("epidemiologysuite_log_", fileext = ".txt")
  writeLines(.ss_app_script(port, pid_file), script)
  system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)), stdout = log, stderr = log, wait = FALSE)
  message("Starting the app in the background...")
  waited <- 0
  while (!.ss_port_answers(port)) {
    if (waited >= timeout) {
      if (file.exists(pid_file)) tools::pskill(as.integer(readLines(pid_file, warn = FALSE)[1]))
      out <- if (file.exists(log)) utils::tail(readLines(log, warn = FALSE), 20) else character(0)
      stop("The app did not start within ", timeout, " seconds.", if (length(out)) paste0("\nIts log:\n", paste(out, collapse = "\n")))
    }
    Sys.sleep(0.5)
    waited <- waited + 0.5
  }
  .ss_app$pid <- as.integer(readLines(pid_file, warn = FALSE)[1])
  .ss_app$port <- port
  .ss_app$url <- sprintf("http://127.0.0.1:%d/", as.integer(port))
  .ss_app$log <- log
  # stop it when this R session ends, so no app is left running
  if (!isTRUE(.ss_app$finalizer)) {
    reg.finalizer(.ss_app, function(e) if (!is.null(e$pid)) tools::pskill(e$pid), onexit = TRUE)
    .ss_app$finalizer <- TRUE
  }
  invisible(.ss_app$url)
}

.ss_app_show <- function(url, where) {
  if (where == "none") return(invisible(url))
  viewer <- getOption("viewer")
  if (where == "viewer" && is.function(viewer)) viewer(url) else utils::browseURL(url)
  invisible(url)
}

# The design key in a page address's query (?open=<key>), or NULL when there is none or it is not a known key
.url_open_key <- function(search) {
  if (!is.character(search) || length(search) != 1 || is.na(search) || !nzchar(search)) return(NULL)
  key <- shiny::parseQueryString(search)$open
  if (!is.character(key) || length(key) != 1 || !key %in% .home_search_table()$key) return(NULL)
  key
}
