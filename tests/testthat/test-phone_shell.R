# The phone layout (narrow screens): bottom tab bar and a calculator drop-down instead of the long list; wider screens unchanged.

test_that("on a phone the navbar is a bottom tab bar and the calculators are one drop-down that opens the chosen calculator (browser test)", {
  skip_if_no_ui()
  app <- ui_fresh_driver(background_load = FALSE, name = "phone_shell", width = 390, height = 700)
  withr::defer(app$stop())
  bar <- "document.querySelector('nav.navbar .navbar-collapse')"
  expect_equal(app$get_js(sprintf("getComputedStyle(%s).position", bar)), "fixed")
  expect_equal(app$get_js(sprintf("Math.round(%s.getBoundingClientRect().bottom) === window.innerHeight", bar)), TRUE)
  tabs <- unlist(app$get_js("Array.from(document.querySelectorAll('nav.navbar .navbar-nav > li.nav-item > a')).filter(function(a){return a.offsetParent !== null}).map(function(a){return a.textContent.trim()})"))
  expect_equal(tabs, c("Home", "Plan", "Analyze", "Studies", "Cite", "Help"))   # Help: the Help menu, since 1 Dec 2026
  # the Help menu opens upwards, above the bar
  app$run_js("document.querySelector('nav.navbar a[data-value=\"help_menu\"]').click()")
  app$wait_for_js("!!document.querySelector('.dropdown-menu.show')", timeout = 10000)
  expect_true(app$get_js("document.querySelector('.dropdown-menu.show').getBoundingClientRect().bottom <= document.querySelector('nav.navbar .navbar-collapse').getBoundingClientRect().top + 1"))
  app$run_js("document.querySelector('nav.navbar a[data-value=\"help_menu\"]').click()")
  # the dark-mode switch is in the bar too, inside the window (it is outside the tab list: R/accessibility.R)
  expect_true(app$get_js("(function () { var e = document.querySelector('.navbar-extras bslib-input-dark-mode'); if (!e) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.left >= 0 && r.right <= window.innerWidth + 1; })()"))
  # six tabs still fit: the bar does not scroll sideways and every tab is inside the window
  expect_true(app$get_js(sprintf("(function (b) { var u = b.querySelector('.navbar-nav'); return u.scrollWidth <= u.clientWidth + 1 && Array.from(u.querySelectorAll('li.nav-item > a')).every(function (a) { var r = a.getBoundingClientRect(); return r.left >= 0 && r.right <= window.innerWidth + 1; }); })(%s)", bar)))
  ui_select_tab(app, "main_nav", "Plan: Sample Size")
  expect_equal(app$get_js("getComputedStyle(document.querySelector('ul.nav-stacked')).display"), "none")
  expect_equal(app$get_js("document.querySelectorAll('.phone-picker').length >= 2"), TRUE)
  app$run_js("var s = document.querySelector('.phone-picker'); s.value = 'Means'; s.dispatchEvent(new Event('change'));")
  app$wait_for_js("(document.querySelector('#plan_nav a.active') || {}).textContent === 'Means'", timeout = 30000)
  expect_equal(app$get_js("document.querySelector('.phone-picker').value"), "Means")
  expect_equal(unlist(app$get_js("Array.from(document.querySelectorAll('nav.navbar .navbar-nav > li.nav-item > a[aria-label]')).map(function(a){return a.getAttribute('aria-label')})")), "Plan: Sample Size")
})

test_that("on a wide screen the navbar stays at the top and the calculator list is shown (browser test)", {
  skip_if_no_ui()
  app <- ui_fresh_driver(background_load = FALSE, name = "wide_shell", width = 1280, height = 800)
  withr::defer(app$stop())
  expect_false(app$get_js("getComputedStyle(document.querySelector('nav.navbar .navbar-collapse')).position") == "fixed")
  ui_select_tab(app, "main_nav", "Plan: Sample Size")
  expect_equal(app$get_js("getComputedStyle(document.querySelector('ul.nav-stacked')).display"), "flex")
  expect_equal(app$get_js("getComputedStyle(document.querySelector('.phone-picker')).display"), "none")
  expect_equal(app$get_js("document.querySelector('nav.navbar .navbar-nav > li.nav-item:nth-child(2) > a').textContent.trim()"), "Plan: Sample Size")
  expect_equal(app$get_js("document.querySelector('nav.navbar .navbar-nav > li.nav-item:nth-child(3) > a').textContent.trim()"), "Analyze")
})
