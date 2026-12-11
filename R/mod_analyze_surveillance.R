# Analyze: Aberration Detection module (ROADMAP Track B4, item 20): Calculate / Formula-Help / Reference sub-tabs,
# design-radio contract as in mod_rate.R (docs/SDD.md #8). "ears": EARS C1, C2, C3; "cusum": normal or Poisson CUSUM.
# The input is a pasted series of counts in time order; the plot is base R graphics.

analyze_surveillance_meta <- list(
  id = "analyze_surveillance",
  nav_title = "Aberration Detection"
)

# 290 weekly counts (5 past years and 30 weeks), seasonal, with an outbreak in the last weeks (simulated, seed 11)
.surv_farrington_counts <- "1 0 2 0 0 6 1 2 6 2 3 5 9 9 8 8 8 7 6 9 7 11 9 9 5 9 8 3 5 7 7 5 5 3 6 5 2 1 2 0 1 1 2 2 1 3 2 0 2 3 2 2 1 1 1 2 2 4 1 4 2 5 3 5 7 4 3 7 5 9 10 9 9 7 15 10 8 8 8 6 4 7 7 4 8 4 3 5 5 2 2 4 0 2 3 1 3 1 2 1 3 2 1 1 1 1 3 3 3 1 4 1 3 6 5 4 9 6 7 5 6 7 17 6 9 6 4 13 11 10 14 10 6 7 4 6 4 6 6 10 4 3 3 3 1 2 2 1 3 1 2 2 1 2 2 2 0 1 2 2 2 2 3 2 2 6 3 2 12 4 5 10 4 11 10 10 7 13 5 9 14 6 6 8 11 6 5 5 7 8 4 2 6 9 1 4 5 2 1 3 1 1 2 1 2 4 1 1 0 2 3 5 3 3 1 8 6 4 7 7 8 10 11 9 9 11 3 9 9 8 8 7 8 10 10 9 8 10 7 4 12 5 3 8 6 4 4 4 2 0 4 1 4 1 2 2 3 0 1 3 1 2 0 0 3 1 1 2 3 3 4 5 5 8 2 12 7 8 10 10 5 13 12 14 12 22 24 21 13 11"
.surv_default_counts <- "4 0 5 1 2 9 2 4 8 2 3 5 8 7 6 5 5 4 3 5 3 6 4 4 2 5 4 1 3 4 12 11 15 9 21 4 12 11"

mod_analyze_surveillance_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted", "Detect an unusual rise in a series of counts you paste in (daily or weekly cases, in time order). A signal is a prompt to investigate, not a finding."),
      radioButtons(
        ns("design"), "Method",
        choices = c("EARS C1, C2, C3 (compare with the last few days)" = "ears",
                    "CUSUM (accumulates small excesses; normal or Poisson form)" = "cusum",
                    "CUSUM run lengths: false-alarm rate and detection delay (choose h)" = "cusum_arl",
                    "Seasonal baseline: Farrington (same weeks of past years; weekly or monthly counts)" = "farrington"),
        selected = "ears"
      ),
      conditionalPanel(
        condition = paste0("!(", design_is("cusum_arl"), " || ", design_is("farrington"), ")"),
        textAreaInput(ns("counts"), "Counts in time order (spaces, commas or new lines)", value = .surv_default_counts, rows = 4, width = "100%")),
      conditionalPanel(
        condition = design_is("farrington"),
        textAreaInput(ns("farr_counts"), "Counts in time order, several years of them (spaces, commas or new lines)", value = .surv_farrington_counts,
                      rows = 5, width = "100%"),
        radioButtons(ns("farr_method"), "Version", choices = c("Original (Farrington et al. 1996)" = "original",
                                                              "Improved (Noufaily et al. 2013: whole past years, negative-binomial limit)" = "improved"),
                     selected = "original"),
        fluidRow(
          column(4, selectInput(ns("farr_freq"), "Counts per year", choices = c("Weekly (52)" = "52", "Monthly (12)" = "12", "Daily (365)" = "365"))),
          column(4, numericInput(ns("farr_b"), "Past years in the baseline (b)", value = 5, min = 1, max = 20, step = 1)),
          column(4, numericInput(ns("farr_w"), "Window: weeks either side of the same week (w)", value = 3, min = 0, step = 1))
        ),
        fluidRow(
          column(4, numericInput(ns("farr_alpha"), "alpha (upper limit at 1 - alpha/2)", value = 0.05, min = 0.001, max = 0.4, step = 0.01)),
          column(4, numericInput(ns("farr_n_check"), "Check the last ... observations (empty = all with a full baseline)", value = NA, min = 1, step = 1)),
          column(4, checkboxInput(ns("farr_trend"), "Allow a time trend", value = TRUE), checkboxInput(ns("farr_reweight"), "Down-weight past outbreaks", value = TRUE))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'improved' && input['%s'] == '365'", ns("farr_method"), ns("farr_freq")),
          checkboxInput(ns("farr_dow"), "Day-of-week effect: compare each day with the usual level for its weekday", value = TRUE)
        )
      ),
      conditionalPanel(
        condition = design_is("ears"),
        selectInput(ns("ears_method"), "Method", choices = c("C1" = "C1", "C2 (2-day gap)" = "C2", "C3 (sum of recent excesses)" = "C3"), selected = "C2"),
        numericInput(ns("ears_baseline"), "Baseline length (observations before each day)", value = 7, min = 3, step = 1),
        numericInput(ns("ears_threshold"), "Signal threshold (empty = 3, or 2 for C3)", value = NA, min = 0.1, step = 0.1),
        numericInput(ns("ears_min_sd"), "Smallest baseline SD allowed (0 = none)", value = 0, min = 0, step = 0.1)
      ),
      conditionalPanel(
        condition = design_is("cusum"),
        selectInput(ns("cusum_type"), "Form", choices = c("Normal (standardized counts)" = "normal", "Poisson (small counts)" = "poisson"), selected = "normal"),
        numericInput(ns("cusum_baseline"), "Baseline period (first observations, not monitored)", value = 14, min = 3, step = 1),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'normal'", ns("cusum_type")),
          numericInput(ns("cusum_k"), "Reference value k (in SD units)", value = 0.5, min = 0, step = 0.1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'poisson'", ns("cusum_type")),
          numericInput(ns("cusum_ratio"), "Rise to detect (out-of-control mean as a multiple of the usual mean)", value = 2, min = 1.01, step = 0.1)
        ),
        numericInput(ns("cusum_h"), "Decision threshold h (SD units for normal, cases for Poisson)", value = 4, min = 0.1, step = 0.5),
        checkboxInput(ns("cusum_reset"), "Restart at 0 after a signal", value = TRUE),
        checkboxInput(ns("cusum_two"), "Also watch for falls (two-sided CUSUM)", value = FALSE)
      ),
      conditionalPanel(
        condition = design_is("cusum_arl"),
        selectInput(ns("arl_type"), "Form", choices = c("Normal (standardized counts)" = "normal", "Poisson (small counts)" = "poisson"), selected = "normal"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'normal'", ns("arl_type")),
          numericInput(ns("arl_k"), "Reference value k (in SD units)", value = 0.5, min = 0, step = 0.1),
          numericInput(ns("arl_shift"), "Rise to detect (in SD units)", value = 1, step = 0.25)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'poisson'", ns("arl_type")),
          numericInput(ns("arl_lambda0"), "Usual mean count per observation", value = 4, min = 0.01, step = 0.5),
          numericInput(ns("arl_ratio"), "Rise to detect (as a multiple of the usual mean)", value = 2, min = 1.01, step = 0.1)
        ),
        radioButtons(ns("arl_sided"), "Watch for", choices = c("Rises only (one-sided)" = "one", "Rises and falls (two-sided)" = "two"),
                     selected = "one", inline = TRUE),
        radioButtons(ns("arl_mode"), "Threshold", choices = c("Give h" = "h", "Find h for a target in-control run length" = "target"),
                     selected = "h", inline = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'h'", ns("arl_mode")),
          numericInput(ns("arl_h"), "Decision threshold h (SD units for normal, cases for Poisson)", value = 4, min = 0.01, step = 0.5)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'target'", ns("arl_mode")),
          numericInput(ns("arl_target"), "Target in-control run length (e.g. 365 = one false signal a year of daily data)", value = 365, min = 2, step = 10)
        )
      ),
      hr(),
      h5("Result"),
      uiOutput(ns("result")),
      plotOutput(ns("plot"), height = "380px"),
      export_controls_ui(ns)
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(c("ears", "cusum", "cusum_arl", "farrington"), function(d) {
        x <- analyze_surveillance_content[[d]]
        tagList(h4(x$title), render_formula_block(x$formula_latex), shiny::markdown(x$explanation),
                h5("Worked example"), shiny::markdown(x$worked_example), hr())
      })
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(analyze_surveillance_content$ears$citation),
      hr(),
      p(strong("Implemented via: "), code(analyze_surveillance_content$ears$backend)),
      p(strong("Run lengths: "), analyze_surveillance_content$cusum_arl$citation),
      p(strong("Run lengths, implemented via: "), code(analyze_surveillance_content$cusum_arl$backend)),
      p(strong("Seasonal baseline (Farrington): "), analyze_surveillance_content$farrington$citation),
      p(strong("Seasonal baseline, implemented via: "), code(analyze_surveillance_content$farrington$backend)),
      verification_ui("analyze_surveillance")
    )
  )
}

mod_analyze_surveillance_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)
      if (input$design == "cusum_arl") {
        return(tryCatch({
          req(input$arl_type, input$arl_sided, input$arl_mode)
          tgt <- if (input$arl_mode == "target") { req(input$arl_target); input$arl_target } else NULL
          if (is.null(tgt)) req(input$arl_h)
          value <- if (input$arl_type == "normal") {
            req(!is.null(input$arl_k), !is.na(input$arl_k), !is.null(input$arl_shift), !is.na(input$arl_shift))
            calc_cusum_arl("normal", k = input$arl_k, h = if (is.null(tgt)) input$arl_h else 4, shift = input$arl_shift,
                           sided = input$arl_sided, target_arl0 = tgt)
          } else {
            req(input$arl_lambda0, input$arl_ratio)
            calc_cusum_arl("poisson", h = if (is.null(tgt)) input$arl_h else 4, lambda0 = input$arl_lambda0,
                           shift_ratio = input$arl_ratio, sided = input$arl_sided, target_arl0 = tgt)
          }
          list(ok = TRUE, design = "cusum_arl", value = value)
        }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }
      if (input$design == "farrington") {
        return(tryCatch({
          req(input$farr_freq, input$farr_b, !is.null(input$farr_w), input$farr_alpha)
          x <- suppressWarnings(as.numeric(strsplit(trimws(input$farr_counts), "[,;[:space:]]+")[[1]]))
          if (length(x) == 0 || anyNA(x)) stop("Enter counts as numbers separated by spaces, commas or new lines.")
          nc <- if (is.null(input$farr_n_check) || is.na(input$farr_n_check)) NULL else input$farr_n_check
          value <- calc_surveillance_farrington(x, freq = as.numeric(input$farr_freq), b = input$farr_b, w = input$farr_w,
                                                alpha = input$farr_alpha, n_check = nc, trend = isTRUE(input$farr_trend),
                                                reweight = isTRUE(input$farr_reweight),
                                                method = if (is.null(input$farr_method)) "original" else input$farr_method,
                                                n_periods = if (as.numeric(input$farr_freq) == 12) 4 else 10,
                                                past_excluded = if (as.numeric(input$farr_freq) == 12) 6 else if (as.numeric(input$farr_freq) == 365) 182 else 26,
                                                day_of_week = identical(input$farr_method, "improved") && input$farr_freq == "365" && isTRUE(input$farr_dow))
          list(ok = TRUE, design = "farrington", value = value)
        }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e)))))
      }
      tryCatch({
        x <- suppressWarnings(as.numeric(strsplit(trimws(input$counts), "[,;[:space:]]+")[[1]]))
        if (length(x) == 0 || anyNA(x)) stop("Enter counts as numbers separated by spaces, commas or new lines.")
        value <- if (input$design == "ears") {
          req(input$ears_method, input$ears_baseline, !is.null(input$ears_min_sd))
          thr <- if (is.null(input$ears_threshold) || is.na(input$ears_threshold)) NULL else input$ears_threshold
          calc_surveillance_ears(x, input$ears_method, input$ears_baseline, thr, if (is.na(input$ears_min_sd)) 0 else input$ears_min_sd)
        } else {
          req(input$cusum_type, input$cusum_baseline, input$cusum_h)
          calc_surveillance_cusum(x, input$cusum_type, input$cusum_baseline,
                                  k = if (is.null(input$cusum_k) || is.na(input$cusum_k)) 0.5 else input$cusum_k, h = input$cusum_h,
                                  shift_ratio = if (is.null(input$cusum_ratio) || is.na(input$cusum_ratio)) 2 else input$cusum_ratio,
                                  reset = isTRUE(input$cusum_reset), sided = if (isTRUE(input$cusum_two)) "two" else "upper")
        }
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      g <- function(x, d = 4) formatC(x, digits = d, format = "fg", flag = "#")
      if (res$design == "cusum_arl") {
        normal <- v$inputs$type == "normal"
        unit <- if (normal) "SD" else "cases"
        change <- if (normal) sprintf("a rise of %s SD", g(v$inputs$shift, 3)) else
          sprintf("a rise of the mean from %s to %s", g(v$inputs$lambda0, 3), g(v$inputs$lambda0 * v$inputs$shift_ratio, 3))
        return(tagList(
          h5(sprintf("Threshold h = %s %s; reference value k = %s%s", g(v$h), unit, g(v$reference_value),
                     if (v$inputs$sided == "two") " (two-sided)" else "")),
          p(strong("In control: "), sprintf("a false signal every %s observations on average (ARL0); %s false signals per 365 observations.",
                                            format(round(v$arl0, 1), big.mark = ","), g(v$false_alarms_per_365, 3))),
          p(strong("After the change: "), sprintf("%s is signalled after %s observations on average (ARL1).", change, g(v$arl1))),
          if (!is.null(v$inputs$target_arl0) && !normal)
            div(class = "text-muted", "The Poisson threshold moves in steps of 0.01, and the run length jumps between steps, so ARL0 can exceed the target."),
          div(class = "text-muted", "Run lengths assume independent observations and a correctly known usual level.")
        ))
      }
      if (res$design == "farrington") {
        s <- attr(v, "series"); sig <- s[s$signal, ]
        gu <- function(x) if (identical(v$method, "improved")) format(x) else g(x)    # the improved limit is a whole-number quantile
        return(tagList(
          h5(sprintf("Farrington%s: %d signal%s in %d checked observations (%d to %d)", if (v$method == "improved") " (improved)" else "", v$n_signals, if (v$n_signals == 1) "" else "s",
                     v$n_checked, v$first_checked, v$n_observations)),
          p(sprintf("Latest observation (%d): count %s, expected %s, upper limit %s -- %s.", v$n_observations, v$last_count, g(v$last_expected),
                    gu(v$last_upper), if (v$last_signal == 1) "a signal" else "no signal")),
          if (nrow(sig) > 0) tags$table(class = "table table-sm",
            tags$thead(tags$tr(lapply(c("Observation", "Count", "Expected", "Upper limit", "Trend used"), tags$th))),
            tags$tbody(lapply(seq_len(min(nrow(sig), 30)), function(i) tags$tr(tags$td(sig$time[i]), tags$td(sig$count[i]), tags$td(g(sig$expected[i])),
                                                                         tags$td(gu(sig$upper[i])), tags$td(if (sig$trend_used[i]) "yes" else "no"))))),
          p(if (v$method == "improved")
              sprintf("Baseline: the whole of the %d previous years, in %d seasonal periods%s, leaving out the last %d observations; upper limit = the %s%% quantile of a negative binomial; a trend was used for %d of the %d checks.",
                      v$b, v$inputs$n_periods, if (isTRUE(v$inputs$day_of_week)) " with a day-of-week effect (each day is compared with its own weekday)" else "",
                      v$inputs$past_excluded, format(100 * (1 - v$alpha)), sum(s$trend_used, na.rm = TRUE), nrow(s))
            else sprintf("Baseline: the %d observations around the same time of year in each of the %d previous years; a trend was used for %d of the %d checks.",
                         2 * v$w + 1, v$b, sum(s$trend_used), nrow(s))),
          div(class = "text-muted", "A signal also needs at least 5 cases in the last 4 observations. It is a prompt to look at the data, not a finding.")
        ))
      }
      s <- attr(v, "series")
      tagList(
        h5(sprintf("%s: %d signal%s in %d monitored observations", v$method, v$n_alarms, if (v$n_alarms == 1) "" else "s", v$n_monitored)),
        if (v$n_alarms > 0) p(sprintf("Signal on observation%s %s (the first is observation %d).", if (v$n_alarms == 1) "" else "s",
                                      paste(utils::head(which(s$alarm), 40), collapse = ", "), v$first_alarm))
        else p("No signal."),
        if (res$design == "cusum") p(sprintf("Usual level (baseline mean) %s%s; reference value %s; threshold %s.%s", g(v$baseline_mean),
                                             if (is.na(v$baseline_sd)) "" else sprintf(", SD %s", g(v$baseline_sd)), g(v$reference_value), g(v$threshold),
                                             if (is.na(v$reference_value_lower)) "" else sprintf(" Lower CUSUM (falls): reference value %s, %d signal%s.",
                                                                                                 g(v$reference_value_lower), v$n_alarms_lower,
                                                                                                 if (v$n_alarms_lower == 1) "" else "s")))
        else p(sprintf("Baseline %d observations; threshold %s.", v$baseline, g(v$threshold))),
        if (!is.null(v$n_undefined) && v$n_undefined > 0) div(class = "text-warning", sprintf("%d observation%s could not be assessed because the baseline had no variation (set a smallest SD).", v$n_undefined, if (v$n_undefined == 1) "" else "s")),
        div(class = "text-muted", "A signal is a prompt to look at the data and the cause, not a finding. Seasonal or day-of-week patterns are not modelled (for seasonal weekly or monthly counts use the Farrington method); the usual false-signal rate depends on the threshold.")
      )
    })

    output$plot <- renderPlot({
      res <- result()
      req(res$ok, res$design != "cusum_arl")
      s <- attr(res$value, "series")
      if (res$design == "farrington") {
        st <- .plot_start(mar = c(3.4, 4.2, 2, 1), mgp = c(2.2, 0.7, 0)); pal <- st$pal
        on.exit(graphics::par(st$op))
        x <- suppressWarnings(as.numeric(strsplit(trimws(input$farr_counts), "[,;[:space:]]+")[[1]]))
        from <- max(1, min(s$time) - 2 * res$value$freq)
        tt <- from:length(x)
        graphics::plot(tt, x[tt], type = "h", lwd = 2, col = pal$grey, xlab = "Observation", ylab = "Count",
                       main = "Counts, expected and upper limit (signals in red)", ylim = range(c(0, x[tt], s$upper), na.rm = TRUE))
        graphics::lines(s$time, s$expected, col = pal$line, lwd = 2)
        graphics::lines(s$time, s$upper, col = pal$accent, lty = 2, lwd = 1.5)
        graphics::points(s$time[s$signal], s$count[s$signal], pch = 19, col = pal$accent)
        graphics::legend("topleft", legend = c("expected", "upper limit"), lty = c(1, 2), col = c(pal$line, pal$accent), bty = "n", cex = 0.8)
        return(invisible())
      }
      st <- .plot_start(mfrow = c(2, 1), mar = c(3.2, 4.2, 2, 1), mgp = c(2.2, 0.7, 0)); pal <- st$pal
      on.exit(graphics::par(st$op))
      al <- s$alarm
      graphics::plot(s$t, s$count, type = "h", lwd = 3, col = ifelse(al, pal$accent, pal$grey), xlab = "", ylab = "Count", main = "Counts (signals in red)")
      graphics::points(s$t[al], s$count[al], pch = 19, col = pal$accent)
      graphics::plot(s$t, s$statistic, type = "b", pch = 16, cex = 0.6, col = pal$line, xlab = "Observation", ylab = "Statistic", main = "Detection statistic and threshold",
                     ylim = range(c(0, s$statistic, s$statistic_lower, s$threshold), na.rm = TRUE))
      graphics::abline(h = s$threshold[1], lty = 2, col = pal$accent)
      graphics::points(s$t[al], s$statistic[al], pch = 19, col = pal$accent)
      if (!is.null(s$statistic_lower) && any(!is.na(s$statistic_lower))) {
        graphics::lines(s$t, s$statistic_lower, type = "b", pch = 1, cex = 0.6, lty = 3, col = pal$grey)
        graphics::legend("topleft", legend = c("rises", "falls"), lty = c(1, 3), pch = c(16, 1), col = c(pal$line, pal$grey), bty = "n", cex = 0.8)
      }
    }, res = 96, alt = function() {
      res <- result()
      req(res$ok, res$design != "cusum_arl")
      v <- res$value; s <- attr(v, "series")
      if (res$design == "farrington") {
        return(sprintf("A chart of the counts with, over the %d checked observations, the expected count (solid line) and the upper limit (dashed); %s.",
                       v$n_checked, if (v$n_signals == 0) "no count is above the limit" else sprintf("%d count%s above the limit, in red", v$n_signals, if (v$n_signals == 1) " is" else "s are")))
      }
      sprintf(paste0("Two charts over %d observations. Top: the count at each observation, with signals in red; %s. ",
                     "Bottom: the detection statistic at each observation against a dashed threshold of %s; a signal is a point above the threshold."),
              nrow(s), if (v$n_alarms == 0) "there are no signals" else sprintf("there %s %d signal%s, the first at observation %d",
                                                                            if (v$n_alarms == 1) "is" else "are", v$n_alarms, if (v$n_alarms == 1) "" else "s", v$first_alarm),
              format(signif(v$threshold, 3)))
    })

    render_export_handlers(output, result, function() analyze_surveillance_content[[input$design]])
  })
}
