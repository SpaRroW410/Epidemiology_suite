# Percent-input parity (docs/ui_teal_plan.md, phase 6).
#
# Every calculator is run on its own default inputs, design by design, and the numbers of each result are recorded. Run on the code
# before the fields moved to percent, this gives the reference table (tests/testthat/fixtures/percent_parity.csv); run on the
# current code, the same defaults -- now shown as 5 instead of 0.05 -- must give the same numbers (test-percent_parity.R). The
# defaults are read from each calculator's page as it is rendered, so the comparison does not depend on anything typed here.
#
#   Rscript tools/ui-audit/percent_parity.R <package dir> <output csv> [extended [module,module,...]]
#
# "extended" also tries every other choice of every radio group and drop-down, one at a time (slower; a one-off check per batch).
#
# Needs xml2 (Suggests). Inputs built by the server (renderUI) are read from the rendered outputs and set in a second pass.

.pp_inputs <- function(html, prefix) {
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  out <- list()
  strip <- function(id) if (startsWith(id, prefix)) substring(id, nchar(prefix) + 1) else NA_character_
  for (n in xml2::xml_find_all(doc, "//input[@id]")) {
    id <- strip(xml2::xml_attr(n, "id")); if (is.na(id)) next
    type <- xml2::xml_attr(n, "type")
    if (!is.na(xml2::xml_attr(n, "data-from"))) {   # a slider
      from <- as.numeric(xml2::xml_attr(n, "data-from")); to <- xml2::xml_attr(n, "data-to")
      out[[id]] <- if (identical(xml2::xml_attr(n, "data-type"), "double") && !is.na(to)) c(from, as.numeric(to)) else from
    } else if (identical(type, "number")) {
      v <- suppressWarnings(as.numeric(xml2::xml_attr(n, "value"))); out[[id]] <- if (length(v)) v else NA_real_
    } else if (identical(type, "checkbox")) {
      out[[id]] <- !is.na(xml2::xml_attr(n, "checked"))
    } else if (identical(type, "text")) {
      v <- xml2::xml_attr(n, "value"); out[[id]] <- if (is.na(v)) "" else v
    }
  }
  for (n in xml2::xml_find_all(doc, "//input[@type='radio' and @checked]")) {
    id <- strip(xml2::xml_attr(n, "name")); if (!is.na(id)) out[[id]] <- xml2::xml_attr(n, "value")
  }
  for (n in xml2::xml_find_all(doc, "//select[@id]")) {
    id <- strip(xml2::xml_attr(n, "id")); if (is.na(id)) next
    sel <- xml2::xml_attr(xml2::xml_find_all(n, ".//option[@selected]"), "value")
    if (!length(sel)) sel <- head(xml2::xml_attr(xml2::xml_find_all(n, ".//option"), "value"), 1)
    out[[id]] <- if (length(sel)) sel else ""
  }
  for (n in xml2::xml_find_all(doc, "//textarea[@id]")) {
    id <- strip(xml2::xml_attr(n, "id")); if (!is.na(id)) out[[id]] <- xml2::xml_text(n)
  }
  out
}

.pp_designs <- function(html, prefix) {
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  xml2::xml_attr(xml2::xml_find_all(doc, sprintf("//input[@type='radio' and @name='%sdesign']", prefix)), "value")
}

# every finite number of a result, nested lists and data frames included (names joined with ".")
# every choice of every radio group and single select (extended mode)
.pp_choices <- function(html, prefix) {
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  out <- list()
  for (n in xml2::xml_find_all(doc, "//input[@type='radio']")) {
    id <- xml2::xml_attr(n, "name"); if (is.na(id) || !startsWith(id, prefix)) next
    id <- substring(id, nchar(prefix) + 1); out[[id]] <- unique(c(out[[id]], xml2::xml_attr(n, "value")))
  }
  for (n in xml2::xml_find_all(doc, "//select[@id][not(@multiple)]")) {
    id <- xml2::xml_attr(n, "id"); if (!startsWith(id, prefix)) next
    out[[substring(id, nchar(prefix) + 1)]] <- xml2::xml_attr(xml2::xml_find_all(n, ".//option"), "value")
  }
  out
}

.pp_numbers <- function(value) {
  if (!is.list(value)) return(NULL)
  x <- rapply(value, function(v) as.numeric(v), classes = c("numeric", "integer"), how = "unlist")
  if (!length(x)) return(NULL)
  if (is.null(names(x))) names(x) <- seq_along(x)
  names(x) <- make.unique(names(x))
  x <- x[is.finite(x)]
  signif(x, 10)
}

# One calculator: a data frame (module, design, field, value). Modules without a `result` reactive or a design radio are run once.
percent_parity_module <- function(m, extended = FALSE) {
  prefix <- paste0(m$id, "-")
  html <- as.character(htmltools::renderTags(m$ui(m$id))$html)
  defaults <- .pp_inputs(html, prefix)
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  html_outputs <- sub(prefix, "", xml2::xml_attr(xml2::xml_find_all(doc, "//*[contains(@class, 'shiny-html-output')][@id]"), "id"), fixed = TRUE)
  designs <- .pp_designs(html, prefix)
  choices <- if (extended) .pp_choices(html, prefix) else list()
  if (!length(designs)) designs <- NA_character_
  rows <- list()
  shiny::testServer(m$server, args = list(id = m$id), {
    # calculators that compute in the background (background_calc()) keep the reactive itself as result_now; outside a running app
    # their `result` is a plain function around it
    result <- if (exists("result_now") && shiny::is.reactive(get("result_now"))) get("result_now")
      else if (exists("result") && shiny::is.reactive(get("result"))) get("result")
    has_result <- !is.null(result)
    if (has_result) do.call(session$setInputs, defaults)
    for (d in if (has_result) designs else character()) {
      if (!is.na(d)) session$setInputs(design = d)
      # inputs built by the server for this design (category proportions, contrasts, ...)
      for (o in html_outputs) {
        h <- tryCatch(output[[o]], error = function(e) NULL)
        if (is.list(h) && is.character(h$html)) {
          extra <- .pp_inputs(h$html, prefix)
          extra <- extra[setdiff(names(extra), names(defaults))]
          if (length(extra)) do.call(session$setInputs, extra)
        }
      }
      record <- function(label) {
        r <- tryCatch(result(), error = function(e) list(ok = FALSE, message = conditionMessage(e)))
        nums <- if (isTRUE(r$ok)) .pp_numbers(r$value) else NULL
        rows[[length(rows) + 1]] <<- if (length(nums)) data.frame(module = m$id, design = label, field = names(nums), value = unname(nums))
          else data.frame(module = m$id, design = label, field = "(no result)", value = NA_real_)
      }
      record(d)
      if (extended) {
        for (id in setdiff(names(choices), "design")) for (v in setdiff(choices[[id]], defaults[[id]])) {
          do.call(session$setInputs, stats::setNames(list(v), id))
          record(paste0(d, " | ", id, " = ", v))
          do.call(session$setInputs, stats::setNames(list(defaults[[id]]), id))
        }
      }
    }
  })
  if (!length(rows)) return(data.frame(module = m$id, design = NA_character_, field = "(no result reactive)", value = NA_real_))
  do.call(rbind, rows)
}

percent_parity_table <- function(modules = module_registry(), extended = FALSE) {
  out <- lapply(modules, function(m) tryCatch(percent_parity_module(m, extended), error = function(e)
    data.frame(module = m$id, design = NA_character_, field = "(module error)", value = NA_real_)))
  do.call(rbind, out)
}

if (sys.nframe() == 0L && length(commandArgs(TRUE)) >= 2) {
  a <- commandArgs(TRUE)
  suppressMessages(pkgload::load_all(a[1], quiet = TRUE, export_all = TRUE))
  suppressMessages(library(shiny))
  ids <- if (length(a) >= 4) strsplit(a[4], ",")[[1]] else NULL
  mods <- if (is.null(ids)) module_registry() else Filter(function(m) m$id %in% ids, module_registry())
  # one calculator at a time, appended as it is done (a long extended run that is stopped keeps what it has)
  if (file.exists(a[2])) file.remove(a[2])
  n <- 0
  for (m in mods) {
    tab <- percent_parity_table(list(m), extended = identical(a[3], "extended"))
    utils::write.table(tab, a[2], sep = ",", row.names = FALSE, col.names = n == 0, append = n > 0, qmethod = "double")
    n <- n + nrow(tab)
  }
  cat(n, "rows,", length(mods), "modules\n")
}
