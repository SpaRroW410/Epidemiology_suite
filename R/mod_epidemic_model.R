# Epidemic Models and Herd Immunity module (ROADMAP Track B5, item 20): Calculate / Formula-Help / Reference sub-tabs,
# design-radio contract as in mod_rate.R (docs/SDD.md #8). "herd": herd-immunity threshold and coverage needed;
# "sim": SIR / SEIR epidemic with vaccination (base R Runge-Kutta, plotted); "r0": R0 from a growth rate or final size.

epidemic_model_meta <- list(
  id = "epidemic_model",
  nav_title = "Epidemic Models and Herd Immunity"
)

mod_epidemic_model_ui <- function(id) {
  ns <- NS(id)
  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)
  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      p(class = "text-muted", "Textbook models for teaching and rough planning (random mixing, closed population, constant rates). They show how the quantities relate; they do not forecast a real epidemic."),
      radioButtons(
        ns("design"), "What do you want to do?",
        choices = c("Herd-immunity threshold and vaccination coverage needed" = "herd",
                    "Simulate an SIR / SEIR epidemic with vaccination" = "sim",
                    "Estimate R0 from a growth rate or a final attack fraction" = "r0",
                    "Endemic infection: births, deaths, waning immunity, vaccination at birth" = "endemic",
                    "A vaccination campaign during an epidemic (doses a day, start day or case trigger)" = "campaign",
                    "Age groups with a contact matrix (who meets whom; vaccination by group)" = "age"),
        selected = "herd"
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] != 'r0' && input['%s'] != 'campaign' && input['%s'] != 'age'", ns("design"), ns("design"), ns("design")),
        numericInput(ns("r0"), "R0 (basic reproduction number)", value = 12, min = 0.1, max = 50, step = 0.1),
        pct_input(ns("efficacy"), "Vaccine efficacy against infection", 0.95, min = 0.01, max = 1, step = 0.01),
        pct_input(ns("coverage"), "Vaccination coverage", 0.9, min = 0, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("sim"),
        numericInput(ns("infectious"), "Mean infectious period (days)", value = 7, min = 0.5, step = 0.5),
        numericInput(ns("latent"), "Mean latent period (days; 0 = SIR model)", value = 0, min = 0, step = 0.5),
        numericInput(ns("population"), "Population size", value = 100000, min = 10, step = 1000),
        numericInput(ns("seed_cases"), "Infectious people at the start", value = 10, min = 1, step = 1),
        numericInput(ns("days"), "Days to simulate (up to 1825)", value = 365, min = 10, max = 1825, step = 5)
      ),
      conditionalPanel(
        condition = design_is("campaign"),
        fluidRow(
          column(4, numericInput(ns("camp_r0"), "R0 (basic reproduction number)", value = 2.5, min = 0.1, max = 50, step = 0.1)),
          column(4, numericInput(ns("camp_infectious"), "Mean infectious period (days)", value = 7, min = 0.5, step = 0.5)),
          column(4, numericInput(ns("camp_latent"), "Mean latent period (days; 0 = SIR)", value = 3, min = 0, step = 0.5))
        ),
        fluidRow(
          column(4, numericInput(ns("camp_population"), "Population size", value = 100000, min = 10, step = 1000)),
          column(4, numericInput(ns("camp_seed"), "Infectious people at the start", value = 10, min = 1, step = 1)),
          column(4, numericInput(ns("camp_days"), "Days to simulate (up to 1825)", value = 300, min = 10, max = 1825, step = 5))
        ),
        fluidRow(
          column(4, numericInput(ns("camp_doses"), "Doses a day", value = 1500, min = 0, step = 100)),
          column(4, pct_input(ns("camp_cap"), "Stop when the doses reach this share of the population", 0.7, min = 0.01, max = 1, step = 0.05)),
          column(4, pct_input(ns("camp_efficacy"), "Vaccine efficacy against infection", 0.9, min = 0, max = 1, step = 0.01))
        ),
        fluidRow(
          column(6, numericInput(ns("camp_protection_delay"), "Mean days from a dose to protection (0 = at once)", value = 0, min = 0, max = 365, step = 1)),
          column(6, selectInput(ns("camp_delay_stages"), "How much that delay varies",
                                choices = c("A lot (exponential)" = "1", "Moderately (3 stages)" = "3", "Little: close to fixed (10 stages)" = "10"), selected = "10"))
        ),
        radioButtons(ns("camp_when"), "The campaign starts", choices = c("On a given day" = "day", "After a number of infections, with a delay (reactive)" = "cases"),
                     selected = "day", inline = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'day'", ns("camp_when")),
          numericInput(ns("camp_start"), "Start day", value = 20, min = 0, step = 1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'cases'", ns("camp_when")),
          fluidRow(
            column(6, numericInput(ns("camp_trigger"), "Cumulative infections that set off the response", value = 200, min = 1, step = 50)),
            column(6, numericInput(ns("camp_delay"), "Days from then to the first doses", value = 10, min = 0, step = 1))
          )
        )
      ),
      conditionalPanel(
        condition = design_is("age"),
        fluidRow(
          column(4, numericInput(ns("age_r0"), "R0 (basic reproduction number)", value = 2, min = 0.1, max = 50, step = 0.1)),
          column(4, numericInput(ns("age_infectious"), "Mean infectious period (days)", value = 7, min = 0.5, step = 0.5)),
          column(4, numericInput(ns("age_latent"), "Mean latent period (days; 0 = SIR)", value = 0, min = 0, step = 0.5))
        ),
        textInput(ns("age_groups"), "Group names (separated by commas)", value = "0-19, 20-59, 60+"),
        textInput(ns("age_sizes"), "People in each group", value = "25000, 55000, 20000"),
        textAreaInput(ns("age_contacts"), "Contacts a day: one row per group (row i: how many people of each group one person of group i meets)",
                      value = "7, 5, 1\n2.3, 8, 1.5\n1.2, 4, 3", rows = 4),
        fluidRow(
          column(6, textInput(ns("age_coverage"), "Vaccination coverage in each group, 0 to 1 (before the start)", value = "0, 0, 0")),
          column(6, textInput(ns("age_susceptibility"), "Relative susceptibility of each group (blank = all 1)", value = ""))
        ),
        fluidRow(
          column(4, pct_input(ns("age_efficacy"), "Vaccine efficacy against infection", 0.9, min = 0.01, max = 1, step = 0.01)),
          column(4, numericInput(ns("age_seed"), "Infectious people at the start (spread over the groups)", value = 10, min = 1, step = 1)),
          column(4, numericInput(ns("age_days"), "Days to simulate (up to 1825)", value = 365, min = 10, max = 1825, step = 5))
        ),
        checkboxInput(ns("age_reciprocal"), "Make the contacts reciprocal (average the two directions)", value = TRUE)
      ),
      conditionalPanel(
        condition = design_is("endemic"),
        p(class = "text-muted", "Coverage above is the share of newborns vaccinated each year."),
        numericInput(ns("end_infectious"), "Mean infectious period (days)", value = 8, min = 0.5, step = 0.5),
        numericInput(ns("end_life"), "Life expectancy (years)", value = 70, min = 1, max = 150, step = 1),
        checkboxInput(ns("end_wane"), "Immunity wanes (SIRS)", value = FALSE),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("end_wane")),
          numericInput(ns("end_immunity"), "Mean duration of immunity (years)", value = 10, min = 0.1, step = 1)
        ),
        numericInput(ns("end_population"), "Population size", value = 1e6, min = 100, step = 100000),
        numericInput(ns("end_years"), "Years to simulate (up to 200)", value = 60, min = 1, max = 200, step = 5)
      ),
      conditionalPanel(
        condition = design_is("r0"),
        radioButtons(ns("r0_method"), "Estimate from", choices = c("Growth rate or doubling time (early phase)" = "growth", "Final attack fraction (completed epidemic)" = "final_size"), selected = "growth"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'growth'", ns("r0_method")),
          numericInput(ns("doubling"), "Doubling time (days)", value = 3, min = 0.1, step = 0.1),
          numericInput(ns("r0_infectious"), "Mean infectious period (days)", value = 5, min = 0.5, step = 0.5),
          numericInput(ns("r0_latent"), "Mean latent period (days; 0 = SIR form)", value = 0, min = 0, step = 0.5)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'final_size'", ns("r0_method")),
          pct_input(ns("final_attack"), "Share of the whole population infected over the whole epidemic", 0.8, min = 0.001, max = 0.999, step = 0.01),
          pct_input(ns("immune_share"), "Share immune before the epidemic", 0, min = 0, max = 0.99, step = 0.01)
        )
      ),
      hr(),
      h5("Result"),
      uiOutput(ns("result")),
      conditionalPanel(condition = paste0(design_is("sim"), " || ", design_is("endemic"), " || ", design_is("campaign")), plotOutput(ns("plot"), height = "380px")),
      conditionalPanel(condition = design_is("age"), plotOutput(ns("age_plot"), height = "380px")),
      export_controls_ui(ns)
    ),
    tabPanel(
      "Formula / Help",
      br(),
      lapply(c("herd", "sim", "r0", "endemic", "campaign", "age"), function(d) {
        x <- epidemic_model_content[[d]]
        tagList(h4(x$title), render_formula_block(x$formula_latex), shiny::markdown(x$explanation),
                h5("Worked example"), shiny::markdown(x$worked_example), hr())
      })
    ),
    tabPanel(
      "Reference",
      br(),
      h4("Citations"),
      p(epidemic_model_content$herd$citation),
      hr(),
      p(strong("Implemented via: "), code(epidemic_model_content$sim$backend)),
      p(strong("Vaccination campaign: "), epidemic_model_content$campaign$citation),
      p(strong("Age groups: "), epidemic_model_content$age$citation),
      verification_ui("epidemic_model")
    )
  )
}

mod_epidemic_model_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    result <- reactive({
      req(input$design)
      tryCatch({
        value <- switch(input$design,
          herd = { req(input$r0, pct_value(input, "efficacy")); calc_herd_immunity(input$r0, pct_value(input, "efficacy"), pct_value(input, "coverage")) },
          sim = {
            req(input$r0, input$infectious, input$population, input$seed_cases, input$days, pct_value(input, "efficacy"), !is.null(input$latent))
            calc_epidemic_sim(input$r0, input$infectious, input$latent, if (is.null(pct_value(input, "coverage"))) 0 else pct_value(input, "coverage"), pct_value(input, "efficacy"),
                              input$population, input$seed_cases, input$days)
          },
          endemic = {
            req(input$r0, input$end_infectious, input$end_life, input$end_population, input$end_years, pct_value(input, "efficacy"))
            dur <- if (isTRUE(input$end_wane)) { req(input$end_immunity); input$end_immunity } else Inf
            calc_endemic_model(input$r0, input$end_infectious, input$end_life, dur,
                               if (is.null(pct_value(input, "coverage"))) 0 else pct_value(input, "coverage"), pct_value(input, "efficacy"),
                               population = input$end_population, years = input$end_years)
          },
          campaign = {
            req(input$camp_r0, input$camp_infectious, !is.null(input$camp_latent), input$camp_population, input$camp_seed, input$camp_days,
                !is.null(input$camp_doses), !is.na(input$camp_doses), pct_value(input, "camp_cap"), !is.null(pct_value(input, "camp_efficacy")), input$camp_when)
            pd <- if (is.null(input$camp_protection_delay) || is.na(input$camp_protection_delay)) 0 else input$camp_protection_delay
            ds <- if (is.null(input$camp_delay_stages)) 10 else as.numeric(input$camp_delay_stages)
            if (pd >= 0.5) ds <- max(1, min(ds, floor(pd / 0.5)))     # a short delay has room for fewer stages (half a day each)
            if (input$camp_when == "day") {
              req(!is.null(input$camp_start), !is.na(input$camp_start))
              calc_epidemic_campaign(input$camp_r0, input$camp_infectious, input$camp_latent, input$camp_population, input$camp_seed,
                                     doses_per_day = input$camp_doses, start_day = input$camp_start, max_coverage = pct_value(input, "camp_cap"),
                                     vaccine_efficacy = pct_value(input, "camp_efficacy"), days = input$camp_days,
                                     protection_delay = pd, delay_stages = ds)
            } else {
              req(input$camp_trigger, !is.null(input$camp_delay), !is.na(input$camp_delay))
              calc_epidemic_campaign(input$camp_r0, input$camp_infectious, input$camp_latent, input$camp_population, input$camp_seed,
                                     doses_per_day = input$camp_doses, trigger_cases = input$camp_trigger, delay = input$camp_delay,
                                     max_coverage = pct_value(input, "camp_cap"), vaccine_efficacy = pct_value(input, "camp_efficacy"), days = input$camp_days,
                                     protection_delay = pd, delay_stages = ds)
            }
          },
          age = {
            req(input$age_r0, input$age_infectious, !is.null(input$age_latent), input$age_seed, input$age_days, pct_value(input, "age_efficacy"))
            num <- function(x, what) {
              v <- suppressWarnings(as.numeric(strsplit(trimws(x), "[,;[:space:]]+")[[1]]))
              if (length(v) == 0 || anyNA(v)) stop(sprintf("Enter the %s as numbers separated by commas.", what))
              v
            }
            grp <- trimws(strsplit(input$age_groups, ",")[[1]]); grp <- grp[nzchar(grp)]
            rows <- trimws(strsplit(input$age_contacts, "\n")[[1]]); rows <- rows[nzchar(rows)]
            cm <- lapply(rows, num, what = "contacts")
            if (length(unique(lengths(cm))) != 1 || length(cm) != length(cm[[1]])) stop("The contact matrix needs as many rows as columns, one row per group.")
            if (length(cm) != length(grp)) stop(sprintf("Give %d group names, one for each row of the contact matrix.", length(cm)))
            susc <- if (nzchar(trimws(input$age_susceptibility))) num(input$age_susceptibility, "susceptibilities") else NULL
            calc_epidemic_age(input$age_r0, do.call(rbind, cm), num(input$age_sizes, "group sizes"), grp, susceptibility = susc,
                              coverage = num(input$age_coverage, "coverages"), vaccine_efficacy = pct_value(input, "age_efficacy"),
                              infectious_period = input$age_infectious, latent_period = input$age_latent, initial_infected = input$age_seed,
                              reciprocal = isTRUE(input$age_reciprocal), days = input$age_days)
          },
          r0 = {
            req(input$r0_method)
            if (input$r0_method == "growth") {
              req(input$doubling, input$r0_infectious, !is.null(input$r0_latent))
              calc_r0_estimate("growth", doubling_time = input$doubling, infectious_period = input$r0_infectious, latent_period = input$r0_latent)
            } else {
              req(pct_value(input, "final_attack"))
              immune <- pct_value(input, "immune_share")
              calc_r0_estimate("final_size", final_attack = pct_value(input, "final_attack"), immune_share = if (is.null(immune)) 0 else immune)
            }
          })
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) return(div(class = "text-danger", res$message))
      v <- res$value
      pct <- function(x) sprintf("%.1f%%", 100 * x)
      g <- function(x, d = 4) formatC(x, digits = d, format = "fg", flag = "#")
      switch(res$design,
        herd = tagList(
          h5(sprintf("Herd-immunity threshold %s", pct(v$herd_immunity_threshold))),
          p(if (v$attainable == 1) sprintf("Coverage needed with this vaccine: %s.", pct(v$coverage_needed))
            else sprintf("Coverage needed would be %s: vaccination alone cannot reach the threshold with this efficacy.", pct(v$coverage_needed))),
          if (!is.null(v$coverage)) tagList(
            p(sprintf("At %s coverage %s are immune; effective reproduction number Re = %s (%s).", pct(v$coverage), pct(v$immune_share), g(v$effective_r0),
                      if (v$above_threshold == 1) "below 1: an introduced case does not start an epidemic" else "1 or more: outbreaks are still possible")),
            p(sprintf("Share of the whole population eventually infected after one introduction: %s with this coverage, %s with none.", pct(v$final_attack_rate), pct(v$final_attack_rate_no_vaccination)))
          ),
          div(class = "text-muted", "Assumes random mixing and evenly spread immunity; clusters of unvaccinated people raise the real threshold.")
        ),
        sim = tagList(
          h5(sprintf("%s epidemic: %s of the population infected (%s people)", v$model, pct(v$final_size_fraction), format(round(v$final_size_cases), big.mark = ","))),
          tags$table(class = "table table-sm", tags$tbody(
            tags$tr(tags$td("Effective reproduction number at the start"), tags$td(g(v$effective_r0))),
            tags$tr(tags$td("Peak number infectious"), tags$td(sprintf("%s on day %d", format(round(v$peak_infectious), big.mark = ","), v$peak_day))),
            tags$tr(tags$td("Early growth rate per day; doubling time"), tags$td(sprintf("%s; %s", g(v$growth_rate, 3), if (is.na(v$doubling_time)) "none (not growing)" else sprintf("%s days", g(v$doubling_time, 3))))),
            tags$tr(tags$td("Infections averted by the vaccination"), tags$td(format(round(v$infections_averted), big.mark = ","))),
            tags$tr(tags$td("Final size without vaccination (closed form)"), tags$td(pct(v$final_size_fraction_no_vaccination)))
          )),
          if (v$model == "SIR") p(sprintf("Peak by the closed formula: %s infectious (the simulation agrees to %.2f%%).", format(round(v$peak_infectious_analytic), big.mark = ","),
                                          100 * abs(v$peak_infectious - v$peak_infectious_analytic) / max(v$peak_infectious_analytic, 1))),
          if (v$epidemic_over == 0) div(class = "text-warning", "The epidemic is still running at the end of the simulated period; lengthen it to see the final size reached."),
          div(class = "text-muted", "A teaching model: random mixing, closed population, constant rates, vaccination before the start only.")
        ),
        endemic = {
          per <- function(x) format(round(x), big.mark = ",")
          tagList(
            h5(if (v$endemic == 1) sprintf("Endemic: %s of the population infectious at any time (%s people), %s infections a year",
                                           sprintf("%.4f%%", 100 * v$infectious_share), per(v$infectious_people), per(v$infections_per_year))
               else "The infection cannot persist: it is eliminated at this coverage"),
            tags$table(class = "table table-sm", tags$tbody(
              tags$tr(tags$td("Effective reproduction number in the infection-free state"), tags$td(g(v$effective_r0))),
              tags$tr(tags$td("Share of newborns that must be made immune to eliminate"),
                      tags$td(if (v$critical_immune_share > 1) sprintf("%s: not reachable by vaccinating newborns", pct(v$critical_immune_share))
                              else sprintf("%s (coverage %s with this efficacy%s)", pct(v$critical_immune_share), pct(v$critical_coverage),
                                           if (v$critical_coverage > 1) ": not reachable" else ""))),
              if (v$endemic == 1) tagList(
                tags$tr(tags$td("Equilibrium shares susceptible / infectious / immune"),
                        tags$td(sprintf("%s / %s / %s", pct(v$susceptible_share), sprintf("%.4f%%", 100 * v$infectious_share), pct(v$immune_share)))),
                tags$tr(tags$td("Mean age at first infection (unvaccinated)"), tags$td(sprintf("%s years", g(v$mean_age_at_infection, 3)))),
                tags$tr(tags$td("Period of the epidemic cycles close to equilibrium (large early swings last longer)"),
                        tags$td(if (is.na(v$cycle_period_years)) "no cycles" else
                          sprintf("%s years (Anderson-May approximation %s); damping time %s years", g(v$cycle_period_years, 3),
                                  g(v$cycle_period_years_approx, 3), g(v$damping_time_years, 3))))
              )
            )),
            if (v$fade_out == 1) div(class = "text-warning", "After vaccination starts, the simulated number infectious falls below one person (the 'honeymoon'): a real population of this size would probably lose the infection then, until it is reintroduced."),
            div(class = "text-muted", "A teaching model: random mixing, no age structure, constant coverage; vaccine-derived and natural immunity wane alike.")
          )
        },
        campaign = {
          per <- function(x) format(round(x), big.mark = ",")
          tagList(
            h5(sprintf("The campaign averts %s infections (%s of %s)", per(v$infections_averted), pct(v$share_averted), per(v$final_size_cases_no_campaign))),
            tags$table(class = "table table-sm", tags$tbody(
              tags$tr(tags$td("Infections by the end, with / without the campaign"), tags$td(sprintf("%s / %s", per(v$final_size_cases), per(v$final_size_cases_no_campaign)))),
              tags$tr(tags$td("Campaign"), tags$td(if (is.na(v$campaign_start_day)) "did not start within the simulated period" else
                sprintf("day %s to %s", g(v$campaign_start_day, 3), if (is.na(v$campaign_end_day)) "the end (cap not reached)" else g(v$campaign_end_day, 3)))),
              tags$tr(tags$td("Reproduction number when it started"), tags$td(if (is.na(v$effective_r_at_start)) "-" else g(v$effective_r_at_start, 3))),
              tags$tr(tags$td("Doses given; people protected"), tags$td(sprintf("%s (%s of the population); %s", per(v$doses_given), pct(v$coverage_reached), per(v$protected)))),
              tags$tr(tags$td("Doses that reached people already infected or recovered"), tags$td(sprintf("%s (%s of the doses)", per(v$doses_wasted),
                                                                                                         if (v$doses_given > 0) pct(v$doses_wasted / v$doses_given) else "-"))),
              if (v$inputs$protection_delay > 0) tags$tr(tags$td(sprintf("People infected after their dose but before protection (mean delay %s days)", g(v$inputs$protection_delay, 3))),
                                                         tags$td(per(v$infected_before_protection))),
              tags$tr(tags$td("Doses per infection averted"), tags$td(if (is.na(v$doses_per_infection_averted)) "-" else g(v$doses_per_infection_averted, 3))),
              tags$tr(tags$td("Peak infectious, with / without"), tags$td(sprintf("%s on day %d / %s on day %d", per(v$peak_infectious), v$peak_day,
                                                                                  per(v$peak_infectious_no_campaign), v$peak_day_no_campaign)))
            )),
            div(class = "text-muted", if (v$inputs$protection_delay > 0) "A teaching model: random mixing, doses at random among people who are not ill." else
              "A teaching model: random mixing, doses at random among people who are not ill, protection from the day of the dose.")
          )
        },
        age = {
          per <- function(x) format(round(x), big.mark = ",")
          gt <- attr(v, "groups")
          tagList(
            h5(sprintf("%s epidemic in %d groups: %s of the population infected (%s people)", v$model, v$n_groups, pct(v$final_size_fraction), per(v$final_size_cases))),
            tags$table(class = "table table-sm", tags$tbody(
              tags$tr(tags$td("R0 (largest eigenvalue of the next-generation matrix); effective R with the vaccination"), tags$td(sprintf("%s; %s", g(v$r0, 3), g(v$effective_r, 3)))),
              tags$tr(tags$td("Peak number infectious"), tags$td(sprintf("%s on day %d", per(v$peak_infectious), v$peak_day))),
              tags$tr(tags$td("Infections averted by the vaccination"), tags$td(per(v$infections_averted))),
              tags$tr(tags$td("Uniform coverage that would stop spread"), tags$td(if (v$coverage_needed_uniform > 1) sprintf("%s: not reachable with this efficacy", pct(v$coverage_needed_uniform)) else pct(v$coverage_needed_uniform)))
            )),
            h6("By group"),
            tags$table(class = "table table-sm",
              tags$thead(tags$tr(lapply(c("Group", "People", "Contacts a day", "Coverage", "Infected (final size)", "Simulated", "Share of all infections", "Without vaccination"), tags$th))),
              tags$tbody(lapply(seq_len(nrow(gt)), function(i) tags$tr(tags$td(gt$group[i]), tags$td(per(gt$size[i])), tags$td(g(gt$contacts_per_day[i], 3)),
                                                                      tags$td(pct(gt$coverage[i])), tags$td(pct(gt$infected_share[i])), tags$td(pct(gt$infected_share_simulated[i])),
                                                                      tags$td(pct(gt$share_of_all_infections[i])), tags$td(pct(gt$infected_share_no_vaccination[i])))))),
            if (v$inputs$reciprocal && v$contact_asymmetry > 0.01)
              p(class = "text-muted", sprintf("The contacts you gave were up to %s apart from reciprocal (total contacts from one group to another should equal those back); the two directions were averaged.", pct(v$contact_asymmetry))),
            if (v$epidemic_over == 0) div(class = "text-warning", "The epidemic is still running at the end of the simulated period; the final size column is where it ends."),
            div(class = "text-muted", "A teaching model: mixing at random within the pattern of the contact matrix, closed population, constant rates, vaccination before the start.")
          )
        },
        r0 = if (v$method == "growth") tagList(
          h5(sprintf("R0 = %s (%s form)", g(v$r0, 3), v$model)),
          p(sprintf("Growth rate %s per day; doubling time %s days.", g(v$growth_rate, 3), if (is.na(v$doubling_time)) "none" else g(v$doubling_time, 3))),
          div(class = "text-muted", "Assumes exponentially distributed infectious and latent periods; a more peaked generation interval gives a lower R0 for the same growth rate.")
        ) else tagList(
          h5(sprintf("R0 = %s", g(v$r0, 3))),
          p(sprintf("Herd-immunity threshold %s.", pct(v$herd_immunity_threshold))),
          div(class = "text-muted", "Use the infected share of the whole population over a completed epidemic, counting all infections and not only detected cases.")
        )
      )
    })

    output$plot <- renderPlot({
      res <- result()
      req(res$ok, res$design %in% c("sim", "endemic", "campaign"))
      s <- attr(res$value, "series")
      if (res$design == "campaign") {
        st <- .plot_start(); pal <- st$pal
        on.exit(graphics::par(st$op))
        v <- res$value
        graphics::matplot(s$day, cbind(s$infectious, s$infectious_no_campaign), type = "l", lty = c(1, 2), lwd = 2,
                          col = c(pal$line, pal$grey), xlab = "Day", ylab = "People infectious", main = "Epidemic with and without the campaign")
        if (!is.na(v$campaign_start_day)) {
          graphics::rect(v$campaign_start_day, graphics::par("usr")[3], if (is.na(v$campaign_end_day)) max(s$day) else v$campaign_end_day,
                         graphics::par("usr")[4], col = grDevices::adjustcolor(pal$accent, 0.12), border = NA)
        }
        graphics::legend("topright", legend = c("with the campaign", "without", "campaign running"), lty = c(1, 2, NA), lwd = c(2, 2, NA),
                         pch = c(NA, NA, 15), col = c(pal$line, pal$grey, grDevices::adjustcolor(pal$accent, 0.3)), bty = "n")
        return(invisible())
      }
      if (res$design == "endemic") {
        st <- .plot_start(); pal <- st$pal
        on.exit(graphics::par(st$op))
        v <- res$value
        y <- pmax(s$infectious, 1e-4)
        graphics::plot(s$year, y, type = "l", lwd = 2, col = pal$line, log = "y", xlab = "Years since newborn vaccination began",
                       ylab = "People infectious (log scale)", main = "Endemic model: people infectious")
        if (v$endemic == 1) graphics::abline(h = v$infectious_people, lty = 2, col = pal$accent)
        graphics::abline(h = 1, lty = 3, col = pal$grey)
        return(invisible())
      }
      st <- .plot_start(); cols <- st$pal$series
      on.exit(graphics::par(st$op))
      keep <- names(cols)[c(TRUE, res$value$model == "SEIR", TRUE, TRUE)]
      graphics::matplot(s$day, s[, keep, drop = FALSE], type = "l", lty = 1, lwd = 2, col = cols[keep], xlab = "Day", ylab = "People",
                        main = sprintf("%s epidemic", res$value$model))
      graphics::legend("right", legend = keep, col = cols[keep], lwd = 2, bty = "n")
    }, res = 96, alt = function() {
      res <- result()
      req(res$ok, res$design %in% c("sim", "endemic", "campaign"))
      v <- res$value
      if (res$design == "campaign") {
        return(sprintf(paste0("Line chart of the number of people infectious over %d days, with the campaign (solid) and without it (dashed); ",
                              "the peak is %s people on day %d with it and %s on day %d without%s."), max(attr(v, "series")$day),
                       format(round(v$peak_infectious), big.mark = ","), v$peak_day, format(round(v$peak_infectious_no_campaign), big.mark = ","),
                       v$peak_day_no_campaign, if (is.na(v$campaign_start_day)) "; the campaign did not start" else
                         sprintf("; a shaded band marks the campaign from day %s", format(round(v$campaign_start_day, 1)))))
      }
      if (res$design == "endemic") {
        return(sprintf(paste0("Line chart, log scale, of the number of people infectious over %s years after vaccination of newborns ",
                              "begins, starting from the endemic level without vaccination; %s"), format(v$inputs$years),
                       if (v$endemic == 1) sprintf("the dashed line is the equilibrium of %s people and the dotted line one person.", format(round(v$infectious_people)))
                       else "the infection dies out."))
      }
      sprintf(paste0("Line chart of a %s epidemic over %d days: the number of people who are %s over time. ",
                     "The number infectious peaks at %s people (%.1f%% of the population) on day %s; in the end about %.1f%% of the population has been infected."),
              v$model, max(attr(v, "series")$day), if (v$model == "SEIR") "susceptible, exposed, infectious and removed" else "susceptible, infectious and removed",
              format(round(v$peak_infectious), big.mark = ","), 100 * v$peak_infectious_fraction, format(round(v$peak_day, 1)),
              100 * v$simulated_attack_fraction)
    })

    output$age_plot <- renderPlot({
      res <- result()
      req(res$ok, res$design == "age")
      s <- attr(res$value, "series"); gt <- attr(res$value, "groups")
      st <- .plot_start(); pal <- st$pal
      on.exit(graphics::par(st$op))
      cols <- grDevices::hcl.colors(nrow(gt), "Dark 3")
      graphics::matplot(s$day, as.matrix(s[, 1 + seq_len(nrow(gt)), drop = FALSE]), type = "l", lty = 1, lwd = 2, col = cols,
                        xlab = "Day", ylab = "People infectious", main = "People infectious in each group")
      graphics::legend("topright", legend = gt$group, col = cols, lwd = 2, bty = "n")
    }, res = 96, alt = function() {
      res <- result()
      req(res$ok, res$design == "age")
      v <- res$value; gt <- attr(v, "groups")
      sprintf("Line chart of the number of people infectious in each of %d groups (%s) over %d days; in total the number infectious peaks at %s on day %d, and %s of the population is infected in the end.",
              v$n_groups, paste(gt$group, collapse = ", "), max(attr(v, "series")$day), format(round(v$peak_infectious), big.mark = ","), v$peak_day,
              sprintf("%.1f%%", 100 * v$final_size_fraction))
    })

    render_export_handlers(output, result, function() epidemic_model_content[[input$design]])
  })
}
