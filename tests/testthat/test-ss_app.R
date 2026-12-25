# The app in the background (R/ss_app.R, CHECKLIST PKG-13 milestone 1).

test_that("?open=<key> in the page address names a calculator only when the key is known", {
  key <- .home_search_table()$key[1]
  expect_identical(.url_open_key(paste0("?open=", key)), key)
  expect_identical(.url_open_key(paste0("?x=1&open=", key)), key)
  expect_null(.url_open_key("?open=not_a_design"))
  expect_null(.url_open_key("?other=1"))
  expect_null(.url_open_key(""))
  expect_null(.url_open_key(NULL))
  expect_null(.url_open_key(NA_character_))
})

test_that("a free port is found and answers only while something listens on it", {
  p <- .ss_free_port()
  expect_true(p >= 3000 && p <= 8000)
  expect_false(.ss_port_answers(p))
  srv <- serverSocket(p)
  on.exit(close(srv))
  expect_true(.ss_port_answers(p))
})

test_that("the background script loads this package, records its process id and runs the app on the port", {
  s <- .ss_app_script(4321, "/tmp/pid file")
  expect_true(any(grepl('writeLines(as.character(Sys.getpid()), "/tmp/pid file")', s, fixed = TRUE)))
  expect_true(any(grepl('run_app(port = 4321, host = "127.0.0.1", launch.browser = FALSE)', s, fixed = TRUE)))
  expect_true(any(grepl("load_all|library\\(epidemiologysuite", s)))
  expect_true(all(vapply(s, function(l) is.expression(parse(text = l)), logical(1))))
})

test_that("stopping when nothing runs says so", {
  old <- .ss_app$pid
  .ss_app$pid <- NULL
  on.exit(.ss_app$pid <- old)
  expect_message(expect_false(ss_app_stop()), "No background app")
})

test_that("ss_app_start() starts the app in another R process, reuses it, links to a calculator, and ss_app_stop() ends it", {
  skip_on_cran()
  skip_if_not_installed("pkgload")
  on.exit(if (!is.null(.ss_app$pid)) suppressMessages(ss_app_stop()), add = TRUE)
  url <- suppressMessages(ss_app_start(where = "none", timeout = 180))
  expect_match(url, "^http://127\\.0\\.0\\.1:[0-9]+/$")
  page <- paste(readLines(url, warn = FALSE), collapse = "\n")
  expect_match(page, "<html", ignore.case = TRUE)
  pid <- .ss_app$pid
  key <- .home_search_table()$key[1]
  again <- suppressMessages(ss_app_start(calculator = key, where = "none"))
  expect_identical(.ss_app$pid, pid)   # the same process: nothing new started
  expect_identical(again, paste0(url, "?open=", key))
  port <- .ss_app$port
  expect_message(expect_true(ss_app_stop()), "Stopped")
  gone <- FALSE
  for (i in 1:20) if (!.ss_port_answers(port)) { gone <- TRUE; break } else Sys.sleep(0.5)
  expect_true(gone)
  expect_null(.ss_app$pid)
})
