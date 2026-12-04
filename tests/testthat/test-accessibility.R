# The browser-level check is tools/ui-audit/a11y.R (axe-core over every calculator, light and dark); these tests keep the
# pieces it depends on from being removed by accident, without needing a browser.

page_text <- function() as.character(htmltools::as.tags(attr(epidemiologysuite_app(lazy = FALSE), "ui_tags")))

test_that("the page declares its language, has a dark-mode switch and carries the accessibility repair script", {
  skip_on_cran() # over 1 s; see helper-slow.R
  page <- page_text()
  expect_identical(attr(attr(epidemiologysuite_app(lazy = FALSE), "ui_tags"), "lang"), "en")   # becomes <html lang="en">
  expect_match(page, "bslib-input-dark-mode", fixed = TRUE)
  expect_match(page, "combobox", fixed = TRUE)      # selectize search boxes get a name from their label
  expect_match(page, "tabindex", fixed = TRUE)      # scrollable result areas get keyboard access
})

test_that("the dark-mode switch is a list item, not a stray element inside the navbar list", {
  skip_on_cran() # over 1 s; see helper-slow.R
  expect_false(grepl("bslib-nav-spacer", page_text(), fixed = TRUE))
})

test_that("the loading-progress live region is inside its list item (a <ul> may only contain <li>)", {
  js <- as.character(lazy_sidebar_assets("Means"))
  expect_false(grepl("li.setAttribute('role'", js, fixed = TRUE))
  expect_match(js, 'role="status"', fixed = TRUE)
})

test_that("the theme colours used for text and buttons reach WCAG AA contrast (4.5:1) against white", {
  lum <- function(hex) {
    c <- grDevices::col2rgb(hex)[, 1] / 255
    c <- ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)
    sum(c * c(0.2126, 0.7152, 0.0722))
  }
  ratio <- function(a, b) { l <- sort(c(lum(a), lum(b)), decreasing = TRUE); (l[1] + 0.05) / (l[2] + 0.05) }
  for (nm in names(.theme_colours)) expect_gte(ratio(.theme_colours[[nm]], "#FFFFFF"), 4.5, label = nm)
  # the pale page background of the navbar and tabs (#f9f9f9) must also work for the primary colour used for links
  expect_gte(ratio(.theme_colours[["primary"]], "#F9F9F9"), 4.5)
})

test_that("every colour pair of the teal scheme reaches WCAG AA (4.5:1 for text) in light and dark mode", {
  lum <- function(hex) {
    c <- grDevices::col2rgb(hex)[, 1] / 255
    c <- ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)
    sum(c * c(0.2126, 0.7152, 0.0722))
  }
  ratio <- function(a, b) { l <- sort(c(lum(a), lum(b)), decreasing = TRUE); (l[1] + 0.05) / (l[2] + 0.05) }
  # white at 88% opacity over a background, as the navbar's inactive tabs are drawn
  over <- function(bg, alpha = 0.88) {
    m <- alpha * 255 + (1 - alpha) * grDevices::col2rgb(bg)[, 1]
    grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
  }
  tk <- .theme_tokens; pr <- .theme_colours[["primary"]]
  body_light <- "#212529"; body_dark <- "#dee2e6"; bg_dark <- "#212529"; bg_dark_2 <- "#2b3035"
  pairs <- list(
    "primary on tint" = c(pr, tk[["tint"]]),
    "body text on tint" = c(body_light, tk[["tint"]]),
    "white on navbar" = c("#FFFFFF", tk[["navbar"]]),
    "inactive tab on navbar" = c(over(tk[["navbar"]]), tk[["navbar"]]),
    "white on dark navbar" = c("#FFFFFF", tk[["navbar_dark"]]),
    "inactive tab on dark navbar" = c(over(tk[["navbar_dark"]]), tk[["navbar_dark"]]),
    "white on primary button" = c("#FFFFFF", pr),
    "dark-mode teal on page" = c(tk[["dark_primary"]], bg_dark),
    "dark-mode teal on raised surface" = c(tk[["dark_primary"]], bg_dark_2),
    "dark-mode teal on dark tint" = c(tk[["dark_primary"]], tk[["dark_tint"]]),
    "text on dark-mode teal button" = c(tk[["dark_on_primary"]], tk[["dark_primary"]]),
    "dark body text on dark tint" = c(body_dark, tk[["dark_tint"]])
  )
  for (nm in names(pairs)) expect_gte(ratio(pairs[[nm]][1], pairs[[nm]][2]), 4.5, label = nm)
  # the info colour is no longer a teal: an information box must not look like a primary button
  hue <- function(hex) grDevices::rgb2hsv(grDevices::col2rgb(hex))[1, 1] * 360
  expect_gt(abs(hue(.theme_colours[["info"]]) - hue(pr)), 30)
  # the CSS carries no unfilled colour placeholder
  expect_false(grepl("@[A-Z]+@", .workbench_css))
  expect_match(.workbench_css, tk[["navbar"]], fixed = TRUE)
})
