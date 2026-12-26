# Design-to-function map (CHECKLIST PKG-13, docs/rstudio_addin_plan.md, milestone 2).
#
# For every design key of the catalog, the calculator's server is run on its own default inputs, with the design (and any other
# choice the catalog sets for it) selected as the Home page selects it, and the exported calc_*() calls it makes are recorded with
# their evaluated arguments. The call whose value is the page's result is the design's call: running it again gives the same
# numbers as the page, by construction. The table is written to R/design_calls_data.R, which the *Insert sample-size code* addin
# reads (R/ss_insert.R); test-design_calls.R checks that every row still runs and still gives the page's numbers.
#
#   Rscript tools/ui-audit/design_calls.R <package dir>
#
# Needs xml2 (Suggests) and the helpers of tools/ui-audit/percent_parity.R (the default inputs are read from the rendered page).

.dc_here <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f[1])) else file.path("tools", "ui-audit")
}

# Replace every exported calc_*() function in the namespace by a wrapper that records its outermost calls (a call made from inside
# another calc_*() function is not recorded). Returns the recorder; .dc_unwrap() puts the functions back.
.dc_wrap <- function(ns) {
  rec <- new.env()
  rec$depth <- 0L
  rec$calls <- list()
  rec$batch <- 0L
  rec$orig <- list()
  for (f in grep("^calc_", getNamespaceExports(ns), value = TRUE)) {
    orig <- get(f, ns)
    rec$orig[[f]] <- orig
    w <- local({
      orig <- orig
      f <- f
      function(...) {
        rec$depth <- rec$depth + 1L
        on.exit(rec$depth <- rec$depth - 1L)
        args <- list(...)
        mc <- as.list(match.call(orig, as.call(c(list(as.name(f)), args))))[-1]
        val <- orig(...)
        if (rec$depth == 1L) rec$calls[[length(rec$calls) + 1L]] <- list(fun = f, args = mc, value = val, batch = rec$batch)
        val
      }
    })
    utils::assignInNamespace(f, w, ns)
  }
  # the page's text (title, citation, backend), which every page hands to study_capture_server() for the Studies tab
  sc <- get("study_capture_server", ns)
  rec$orig_capture <- sc
  utils::assignInNamespace("study_capture_server", function(result, content_fn, ...) {
    rec$content_fn <- content_fn
    sc(result, content_fn, ...)
  }, ns)
  rec
}

.dc_unwrap <- function(rec, ns) {
  for (f in names(rec$orig)) utils::assignInNamespace(f, rec$orig[[f]], ns)
  utils::assignInNamespace("study_capture_server", rec$orig_capture, ns)
}

# One design key: list(key, module, calls = list(list(fun, args), ...), status). status: "ok" (the call's value is the page's result), "assembled" (the page
# changes the result after the call; the call alone is kept), "no call" (no exported calc_*() call was made), "no result".
design_call_one <- function(key, rec) {
  e <- catalog_entry(key)
  reg <- module_registry()
  m <- Filter(function(x) identical(x$title, e$nav_target), reg)
  if (!length(m)) return(list(key = key, module = NA_character_, calls = list(), status = "no module"))
  m <- m[[1]]
  prefix <- paste0(m$id, "-")
  html <- as.character(htmltools::renderTags(m$ui(m$id))$html)
  defaults <- .pp_inputs(html, prefix)
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  html_outputs <- sub(prefix, "", xml2::xml_attr(xml2::xml_find_all(doc, "//*[contains(@class, 'shiny-html-output')][@id]"), "id"), fixed = TRUE)
  chosen <- list()
  if (!is.na(e$module_input_id)) chosen[[sub(prefix, "", e$module_input_id, fixed = TRUE)]] <- e$design_value
  for (id in names(e$also_set)) chosen[[sub(prefix, "", id, fixed = TRUE)]] <- e$also_set[[id]]
  out <- list(key = key, module = m$id, calls = list(), status = "no result", text = NULL)
  rec$content_fn <- NULL
  shiny::testServer(m$server, args = list(id = m$id), (function() {
    result <- if (exists("result_now") && shiny::is.reactive(get("result_now"))) get("result_now")
      else if (exists("result") && shiny::is.reactive(get("result"))) get("result")
    if (is.null(result)) return()
    # the page computes its result while the inputs are set (and result() then returns the cached value), so every call is kept,
    # tagged with the batch of inputs it followed
    rec$calls <- list()
    set <- function(x) {
      rec$batch <- rec$batch + 1L
      do.call(session$setInputs, x)
    }
    set(defaults)
    if (length(chosen)) set(chosen)
    for (o in html_outputs) {
      h <- tryCatch(output[[o]], error = function(e) NULL)
      if (is.list(h) && is.character(h$html)) {
        extra <- .pp_inputs(h$html, prefix)
        extra <- extra[setdiff(names(extra), c(names(defaults), names(chosen)))]
        if (length(extra)) set(extra)
      }
    }
    rec$batch <- rec$batch + 1L
    r <- tryCatch(result(), error = function(e) list(ok = FALSE))
    if (!isTRUE(r$ok)) return()
    calls <- rec$calls
    if (!length(calls)) {
      out$status <<- "no call"
      return()
    }
    same <- vapply(calls, function(cl) isTRUE(all.equal(unclass(cl$value), unclass(r$value), check.attributes = FALSE)), logical(1))
    # the last call with the page's value; else every call of the latest batch that made any (the last of each function)
    batches <- vapply(calls, `[[`, 0L, "batch")
    picks <- if (any(same)) max(which(same)) else {
      b <- which(batches == max(batches))
      funs <- vapply(calls[b], `[[`, "", "fun")
      b[!duplicated(funs, fromLast = TRUE)]
    }
    out$calls <<- lapply(calls[picks], function(cl) list(fun = cl$fun, args = cl$args))
    out$status <<- if (any(same)) "ok" else "assembled"
    ent <- if (is.function(rec$content_fn)) tryCatch(rec$content_fn(), error = function(e) NULL)
    if (is.list(ent) && is.character(ent$title) && is.character(ent$citation)) {
      out$text <<- list(title = ent$title, citation = ent$citation, backend = if (is.character(ent$backend)) ent$backend)
    }
  })())
  out
}

design_calls_table <- function(keys = .home_search_table()$key) {
  ns <- asNamespace("epidemiologysuite")
  rec <- .dc_wrap(ns)
  on.exit(.dc_unwrap(rec, ns))
  lapply(keys, function(k) tryCatch(design_call_one(k, rec), error = function(e)
    list(key = k, module = NA_character_, calls = list(), status = paste("error:", conditionMessage(e)))))
}

# The arguments as R code: only those that differ from the function's own defaults are kept.
.dc_keep_args <- function(fun, args) {
  f <- formals(get(fun, asNamespace("epidemiologysuite")))
  keep <- vapply(names(args), function(a) {
    if (!a %in% names(f) || identical(f[[a]], quote(expr = ))) return(TRUE)   # through ..., or no default
    if (is.null(f[[a]])) return(!is.null(args[[a]]))                          # NULL, as the function's own default, is left out
    d <- f[[a]]
    if (is.call(d) && !identical(d[[1]], as.name("c"))) return(TRUE)
    dv <- tryCatch(eval(d, baseenv()), error = function(e) NULL)
    if (is.character(dv) && length(dv) > 1) dv <- dv[1]   # match.arg() choices: the first is the default
    !isTRUE(all.equal(dv, args[[a]], check.attributes = FALSE))
  }, logical(1))
  args[keep]
}

# Designs the addin leaves to the app: a page that changes a single call's result (the call alone would give other numbers), and
# a page whose example data are too large to write out as code (the PSA draws of the value-of-information pages).
.dc_classify <- function(tab, max_chars = 20000) {
  lapply(tab, function(x) {
    if (identical(x$status, "assembled") && length(x$calls) == 1) x$status <- "the page changes the function's result"
    size <- sum(vapply(x$calls, function(cl) sum(vapply(cl$args, function(a) nchar(paste(deparse(a), collapse = "")), 0)), 0))
    if (x$status %in% c("ok", "assembled") && size > max_chars) x$status <- "its data are too large to write as code"
    x
  })
}

write_design_calls <- function(tab, file) {
  tab <- .dc_classify(tab)
  ok <- Filter(function(x) x$status %in% c("ok", "assembled"), tab)
  rows <- lapply(ok, function(x) list(module = x$module, status = x$status,
                                      calls = lapply(x$calls, function(cl) list(fun = cl$fun, args = .dc_keep_args(cl$fun, cl$args))),
                                      text = x$text))
  names(rows) <- vapply(ok, `[[`, "", "key")
  other <- Filter(function(x) !x$status %in% c("ok", "assembled"), tab)
  app_only <- stats::setNames(vapply(other, `[[`, "", "status"), vapply(other, `[[`, "", "key"))
  con <- file(file, "w")
  on.exit(close(con))
  writeLines(c("# Generated by tools/ui-audit/design_calls.R from each calculator's default inputs; do not edit by hand.",
               "# For each design key: the exported calc_*() function the page calls and the arguments that differ from that",
               "# function's own defaults, and the page's title, citation and backend (for the methods sentence; CHECKLIST",
               "# PKG-13). app_only: the designs that have no such call, and why.",
               "", ".design_calls <-"), con)
  dput(rows, con, control = c("keepNA", "keepInteger", "niceNames", "showAttributes"))
  writeLines(c("", ".design_calls_app_only <-"), con)
  dput(app_only, con)
  invisible(file)
}

if (sys.nframe() == 0L && length(commandArgs(TRUE)) >= 1) {
  a <- commandArgs(TRUE)
  suppressMessages(pkgload::load_all(a[1], quiet = TRUE, export_all = TRUE))
  suppressMessages(library(shiny))
  sys.source(file.path(.dc_here(), "percent_parity.R"), envir = globalenv())
  # a second argument: a saved table (.rds) to write from, or to save the new one to
  tab <- if (length(a) >= 2 && file.exists(a[2])) readRDS(a[2]) else suppressWarnings(design_calls_table())
  if (length(a) >= 2 && !file.exists(a[2])) saveRDS(tab, a[2])
  st <- vapply(tab, `[[`, "", "status")
  print(table(sub(":.*", "", st)))
  write_design_calls(tab, file.path(a[1], "R", "design_calls_data.R"))
  cat("wrote R/design_calls_data.R\n")
}
