# Nonparametric Tests module: Calculate / Formula-Help / Reference
# sub-tabs. Follows the same design-radio pattern as mod_logistic.R
# (docs/SDD.md #8) -- three distinct designs, each with its own
# calc_*() engine wrapping TrialSize:: (Chow, Shao & Wang 2003).

nonparametric_meta <- list(
  id = "nonparametric",
  nav_title = "Nonparametric Tests"
)

mod_nonparametric_ui <- function(id) {
  ns <- NS(id)

  design_is <- function(value) sprintf("input['%s'] == '%s'", ns("design"), value)

  tabsetPanel(
    tabPanel(
      "Calculate",
      br(),
      calculator_layout_ui(ns, curves = TRUE,
      radioButtons(
        ns("design"), "Design",
        choices = c(
          "Wilcoxon rank-sum (Mann-Whitney U, two independent groups)" = "rank_sum",
          "Wilcoxon signed-rank (one sample / paired differences)" = "signed_rank",
          "Kendall's tau (nonparametric association)" = "kendall",
          "Kruskal-Wallis (k independent groups)" = "kruskal_wallis",
          "Jonckheere-Terpstra (ordered alternatives)" = "jonckheere",
          "Friedman (k related/repeated measurements)" = "friedman",
          "Kolmogorov-Smirnov (two independent samples, Monte Carlo)" = "ks",
          "Wald-Wolfowitz runs test (two independent samples, Monte Carlo)" = "runs",
          "Animal/preclinical K-sample rank test (Lehmann alternative, Monte Carlo)" = "animal_rank"
        ),
        selected = "rank_sum"
      ),
      conditionalPanel(
        condition = design_is("rank_sum"),
        numericInput(ns("k_rs"), with_tip("Allocation ratio (k = n1/n2)", "allocation_ratio"), value = 1, min = 0.1, step = 0.1),
        numericInput(ns("p1_rs"), "p1 = P(Y >= X), one from each group", value = 0.7, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p2_rs"), "p2 = P(one Y >= two different X)", value = 0.56, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p3_rs"), "p3 = P(two different Y >= one X)", value = 0.56, min = 0.001, max = 0.999, step = 0.01),
        p(class = "text-muted small", "p2 and p3 lie between p1 squared and p1. For two normal distributions: p1 0.6 gives 0.44, 0.7 gives 0.56, 0.8 gives 0.69.")
      ),
      conditionalPanel(
        condition = design_is("signed_rank"),
        numericInput(ns("p2_sr"), "p2 = P(|Zi| >= |Zj|, Zi > 0); 0.25 under no effect", value = 0.33, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p3_sr"), "p3 = P(|Zi| >= both |Zj| and |Zk|, Zi > 0)", value = 0.23, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p4_sr"), "p4 = P(|Zj| >= |Zi| >= |Zk|, Zj > 0, Zi > 0)", value = 0.07, min = 0.001, max = 0.999, step = 0.01),
        p(class = "text-muted small", "For normal differences whose mean is 0.2, 0.3 or 0.5 SD: p2 0.31, 0.33, 0.38; p3 0.21, 0.23, 0.27; p4 0.06, 0.07, 0.09.")
      ),
      conditionalPanel(
        condition = design_is("kendall"),
        numericInput(ns("p1_k"), "p1 = concordance probability (tau = 2*p1 - 1)",
                     value = 0.6, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p2_k"), label_hint("p2 = P((X1 - X2)(Y1 - Y2)(X1 - X3)(Y1 - Y3) > 0)", "0.56 under no association; for two normal variables with p1 0.6 it is 0.57"), value = 0.7, min = 0.001, max = 0.999, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("kruskal_wallis"),
        selectInput(ns("k_kw"), "Number of groups (k)", choices = 3:8, selected = 3),
        effect_f_ui(ns, "f_kw", 0.25)
      ),
      conditionalPanel(
        condition = design_is("jonckheere"),
        selectInput(ns("k_jt"), "Number of ordered groups (k), equal in size", choices = 2:8, selected = 4),
        radioButtons(ns("as_jt"), "State the trend as", choices = c("A difference in means between neighbouring groups" = "d",
                                                                      "A probability (p1)" = "p1")),
        conditionalPanel(sprintf("input['%s'] == 'd'", ns("as_jt")),
          numericInput(ns("d_jt"), "Difference between neighbouring groups, in SDs", value = 0.25, step = 0.05)),
        conditionalPanel(sprintf("input['%s'] == 'p1'", ns("as_jt")),
          numericInput(ns("p1_jt"), label_hint("p1", "of two subjects from different groups, the probability that the one from the later group has the larger value; 0.5 under no trend"),
                       value = 0.6, min = 0.001, max = 0.999, step = 0.01)),
        test_side_ui(ns, "alternative_jt")
      ),
      conditionalPanel(
        condition = design_is("friedman"),
        selectInput(ns("k_fr"), "Number of repeated measurements (k)", choices = 3:8, selected = 4),
        effect_f_ui(ns, "f_fr", 0.25),
        rm_rho_ui(ns, "rho_fr"),
        numericInput(ns("nscor_fr"), "Nonsphericity correction (1 = sphericity assumed)",
                     value = 1, min = 0.01, max = 1, step = 0.01)
      ),
      conditionalPanel(
        condition = design_is("ks"),
        numericInput(ns("effect_size_ks"), "Standardized mean shift (comparable to Cohen's d)",
                     value = 0.5, min = 0.01, step = 0.05),
        es_link_ui(ns, "effect_size_ks"),
        advanced_options_ui(ns, id = "adv_ks", title = "Simulation settings",
          numericInput(ns("nsim_ks"), "Monte Carlo replicates per candidate n (nsim)",
                       value = 500, min = 100, max = 5000, step = 100)),
        p(class = "text-muted",
          "This design searches by simulation and may take several seconds.")
      ),
      conditionalPanel(
        condition = design_is("runs"),
        numericInput(ns("effect_size_runs"), "Standardized mean shift (comparable to Cohen's d)",
                     value = 0.8, min = 0.01, step = 0.05),
        es_link_ui(ns, "effect_size_runs"),
        advanced_options_ui(ns, id = "adv_runs", title = "Simulation settings",
          numericInput(ns("nsim_runs"), "Monte Carlo replicates per candidate n (nsim)",
                       value = 500, min = 100, max = 5000, step = 100)),
        p(class = "text-muted",
          "This design searches by simulation and may take several seconds.")
      ),
      conditionalPanel(
        condition = design_is("animal_rank"),
        selectInput(ns("k_animal"), "Number of groups (k, including control)", choices = 2:6, selected = 2),
        textInput(ns("odds_ratio_animal"), "Odds ratio(s) vs. control (comma-separated; one value applies to all)",
                  value = "4"),
        radioButtons(ns("statistic_animal"), "Test statistic",
                     choices = c("Kruskal-Wallis (omnibus)" = "Kruskal-Wallis",
                                 "Jonckheere-Terpstra (ordered trend)" = "Jonckheere-Terpstra"),
                     selected = "Kruskal-Wallis"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Jonckheere-Terpstra'", ns("statistic_animal")),
          advanced_options_ui(ns, id = "adv_animal_alt",
            radioButtons(ns("alternative_animal"), "Alternative",
                         choices = c("Two-sided" = "two.sided", "One-sided" = "one.sided"),
                         selected = "two.sided"))
        ),
        advanced_options_ui(ns, id = "adv_animal_sim", title = "Simulation settings",
          numericInput(ns("nrep_animal"), "Monte Carlo replicates per candidate n (nrep)",
                       value = 100000, min = 1000, max = 1000000, step = 1000)),
        p(class = "text-muted",
          "This design searches by simulation and may take several seconds. Kruskal-Wallis allows only a two-sided alternative.")
      ),
      conditionalPanel(
        condition = paste(design_is("ks"), design_is("runs"), design_is("animal_rank"), sep = " || "),
        monte_carlo_calculate_ui(ns)
      ),
      pct_input(ns("alpha"), "Significance level (alpha)", 0.05, min = 0.001, max = 0.5, step = 0.01),
      pct_input(ns("power"), "Desired power", 0.8, min = 0.5, max = 0.999, step = 0.01),
      after_result = NULL
      )
    ),
    tabPanel(
      "Formula / Help",
      br(),
      h4(nonparametric_content$wilcoxon_rank_sum$title),
      render_formula_block(nonparametric_content$wilcoxon_rank_sum$formula_latex),
      shiny::markdown(nonparametric_content$wilcoxon_rank_sum$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$wilcoxon_rank_sum$worked_example),
      hr(),
      h4(nonparametric_content$wilcoxon_signed_rank$title),
      render_formula_block(nonparametric_content$wilcoxon_signed_rank$formula_latex),
      shiny::markdown(nonparametric_content$wilcoxon_signed_rank$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$wilcoxon_signed_rank$worked_example),
      hr(),
      h4(nonparametric_content$kendall_tau$title),
      render_formula_block(nonparametric_content$kendall_tau$formula_latex),
      shiny::markdown(nonparametric_content$kendall_tau$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$kendall_tau$worked_example),
      hr(),
      h4(nonparametric_content$kruskal_wallis$title),
      render_formula_block(nonparametric_content$kruskal_wallis$formula_latex),
      shiny::markdown(nonparametric_content$kruskal_wallis$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$kruskal_wallis$worked_example),
      hr(),
      h4(nonparametric_content$jonckheere_terpstra$title),
      render_formula_block(nonparametric_content$jonckheere_terpstra$formula_latex),
      shiny::markdown(nonparametric_content$jonckheere_terpstra$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$jonckheere_terpstra$worked_example),
      hr(),
      h4(nonparametric_content$friedman$title),
      render_formula_block(nonparametric_content$friedman$formula_latex),
      shiny::markdown(nonparametric_content$friedman$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$friedman$worked_example),
      hr(),
      h4(nonparametric_content$ks_two_sample$title),
      render_formula_block(nonparametric_content$ks_two_sample$formula_latex),
      shiny::markdown(nonparametric_content$ks_two_sample$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$ks_two_sample$worked_example),
      hr(),
      h4(nonparametric_content$wald_wolfowitz$title),
      render_formula_block(nonparametric_content$wald_wolfowitz$formula_latex),
      shiny::markdown(nonparametric_content$wald_wolfowitz$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$wald_wolfowitz$worked_example),
      hr(),
      h4(nonparametric_content$animal_rank_test$title),
      render_formula_block(nonparametric_content$animal_rank_test$formula_latex),
      shiny::markdown(nonparametric_content$animal_rank_test$explanation),
      h5("Worked example"),
      shiny::markdown(nonparametric_content$animal_rank_test$worked_example)
    ),
    tabPanel(
      "Reference",
      br(),
      h4(nonparametric_content$wilcoxon_rank_sum$title),
      p(strong("Citation: "), nonparametric_content$wilcoxon_rank_sum$citation),
      p(strong("Implemented via: "), code(nonparametric_content$wilcoxon_rank_sum$backend)),
      hr(),
      h4(nonparametric_content$wilcoxon_signed_rank$title),
      p(strong("Citation: "), nonparametric_content$wilcoxon_signed_rank$citation),
      p(strong("Implemented via: "), code(nonparametric_content$wilcoxon_signed_rank$backend)),
      hr(),
      h4(nonparametric_content$kendall_tau$title),
      p(strong("Citation: "), nonparametric_content$kendall_tau$citation),
      p(strong("Implemented via: "), code(nonparametric_content$kendall_tau$backend)),
      hr(),
      h4(nonparametric_content$kruskal_wallis$title),
      p(strong("Citation: "), nonparametric_content$kruskal_wallis$citation),
      p(strong("Implemented via: "), code(nonparametric_content$kruskal_wallis$backend)),
      hr(),
      h4(nonparametric_content$jonckheere_terpstra$title),
      p(strong("Citation: "), nonparametric_content$jonckheere_terpstra$citation),
      p(strong("Implemented via: "), code(nonparametric_content$jonckheere_terpstra$backend)),
      hr(),
      h4(nonparametric_content$friedman$title),
      p(strong("Citation: "), nonparametric_content$friedman$citation),
      p(strong("Implemented via: "), code(nonparametric_content$friedman$backend)),
      hr(),
      h4(nonparametric_content$ks_two_sample$title),
      p(strong("Citation: "), nonparametric_content$ks_two_sample$citation),
      p(strong("Implemented via: "), code(nonparametric_content$ks_two_sample$backend)),
      hr(),
      h4(nonparametric_content$wald_wolfowitz$title),
      p(strong("Citation: "), nonparametric_content$wald_wolfowitz$citation),
      p(strong("Implemented via: "), code(nonparametric_content$wald_wolfowitz$backend)),
      hr(),
      h4(nonparametric_content$animal_rank_test$title),
      p(strong("Citation: "), nonparametric_content$animal_rank_test$citation),
      p(strong("Implemented via: "), code(nonparametric_content$animal_rank_test$backend)),
      verification_ui("nonparametric")
    )
  )
}

mod_nonparametric_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    es_links_server(input, session)
    effect_f_server(input, output, "f_kw")
    effect_f_server(input, output, "f_fr")
    # the simulations run in a background R process on a server (background.R); `result` is the finished calculation
    bg <- background_calc()
    result <- bg$result(function() result_now())

    # ks/runs/animal_rank are Monte Carlo (ROADMAP F9/P1#7): once one of
    # them is selected, recompute only on Calculate, not on every keystroke
    # -- see monte_carlo_calculate_ui()'s comment in mod_shared_ui.R.
    SLOW_DESIGNS <- c("ks", "runs", "animal_rank")

    jt_args <- function() {
      by_p1 <- identical(input$as_jt, "p1")
      effect <- if (by_p1) input$p1_jt else input$d_jt
      req(effect, input$k_jt, pct_value(input, "alpha"), pct_value(input, "power"))
      c(if (by_p1) list(p1 = effect) else list(d = effect),
        list(k = as.integer(input$k_jt), alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
             alternative = test_side_value(input, "alternative_jt")))
    }

    result_now <- reactive({
      req(input$design)
      is_slow <- input$design %in% SLOW_DESIGNS
      if (is_slow) input$calculate

      compute <- function() {
      req(pct_value(input, "alpha"), pct_value(input, "power"))

      tryCatch({
        value <- if (input$design == "rank_sum") {
          req(input$k_rs, input$p1_rs, input$p2_rs, input$p3_rs)
          calc_wilcoxon_rank_sum(
            k = input$k_rs, p1 = input$p1_rs, p2 = input$p2_rs, p3 = input$p3_rs,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          )
        } else if (input$design == "signed_rank") {
          req(input$p2_sr, input$p3_sr, input$p4_sr)
          calc_wilcoxon_signed_rank(
            p2 = input$p2_sr, p3 = input$p3_sr, p4 = input$p4_sr,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          )
        } else if (input$design == "kendall") {
          req(input$p1_k, input$p2_k)
          calc_kendall_tau(
            p1 = input$p1_k, p2 = input$p2_k, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          )
        } else if (input$design == "kruskal_wallis") {
          req(input$k_kw)
          calc_kruskal_wallis(
            k = as.integer(input$k_kw), f = effect_f_value(input, "f_kw"),
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power")
          )
        } else if (input$design == "jonckheere") {
          req(input$k_jt)
          do.call(calc_jonckheere_terpstra, jt_args())
        } else if (input$design == "friedman") {
          req(input$k_fr, input$nscor_fr)
          calc_friedman(
            k = as.integer(input$k_fr), f = effect_f_value(input, "f_fr"), nscor = input$nscor_fr,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), rho = rm_rho_value(input, "rho_fr")
          )
        } else if (input$design == "ks") {
          req(input$effect_size_ks, input$nsim_ks)
          bg$calc("calc_ks_two_sample",
            effect_size = input$effect_size_ks, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            nsim = input$nsim_ks
          )
        } else if (input$design == "runs") {
          req(input$effect_size_runs, input$nsim_runs)
          bg$calc("calc_wald_wolfowitz_runs",
            effect_size = input$effect_size_runs, alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            nsim = input$nsim_runs
          )
        } else {
          req(input$k_animal, input$odds_ratio_animal, input$statistic_animal,
              input$alternative_animal, input$nrep_animal)
          odds_ratio <- suppressWarnings(as.numeric(trimws(strsplit(input$odds_ratio_animal, ",")[[1]])))
          if (anyNA(odds_ratio) || length(odds_ratio) == 0) {
            stop("Odds ratio(s) must be one or more comma-separated numbers.")
          }
          bg$calc("calc_animal_rank_test",
            k = as.integer(input$k_animal), odds_ratio = odds_ratio,
            alpha = pct_value(input, "alpha"), power = pct_value(input, "power"),
            statistic = input$statistic_animal, alternative = input$alternative_animal,
            nrep = input$nrep_animal
          )
        }
        list(ok = TRUE, design = input$design, value = value)
      }, error = function(e) list(ok = FALSE, message = .ui_message(conditionMessage(e))))
      }

      if (is_slow) isolate(compute()) else compute()
    })

    output$result <- renderUI({
      res <- result()
      if (!res$ok) {
        return(div(class = "text-danger", res$message))
      }

      v <- res$value
      if (res$design == "jonckheere") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Probability that the subject from the later group has the larger value (p1): %.3f", v$p1))
        )
      } else if (res$design == "kendall") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("Implied Kendall's tau: %.3f", v$tau))
        )
      } else if (res$design == "kruskal_wallis") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("(Equivalent one-way ANOVA would need n = %d per group)", v$n_anova_per_group))
        )
      } else if (res$design == "friedman") {
        tagList(
          p(strong("Required sample size: "), v$n),
          p(sprintf("(Equivalent RM-ANOVA would need n = %d; ARE = %.4f)", v$n_rm_anova, v$are))
        )
      } else if (res$design == "ks" || res$design == "runs") {
        tagList(
          p(strong("Required sample size per group: "), v$n1),
          p(strong("Total sample size: "), v$n_total),
          p(sprintf("Simulated achieved power at this n: %.3f (Monte Carlo estimate)", v$achieved_power))
        )
      } else if (res$design == "animal_rank") {
        tagList(
          p(strong("Required sample size per group: "), v$n_per_group),
          p(strong("Total sample size: "), v$n_total, sprintf(" (%d groups)", v$k)),
          p(sprintf("Simulated achieved power at this n: %.3f (Monte Carlo estimate)", v$achieved_power))
        )
      } else if (res$design == "rank_sum") {
        tagList(
          p(strong("Group 1 (X): "), v$n_group1),
          p(strong("Group 2 (Y): "), v$n_group2),
          p(strong("Total sample size: "), v$n_total),
          if (!is.null(v$notes)) p(class = "text-warning", v$notes)
        )
      } else {
        tagList(p(strong("Required sample size: "), v$n), if (!is.null(v$notes)) p(class = "text-warning", v$notes))
      }
    })

    render_export_handlers(output, result, function() {
      key <- input$design
      remap <- c("rank_sum" = "wilcoxon_rank_sum", "signed_rank" = "wilcoxon_signed_rank", "kendall" = "kendall_tau", "jonckheere" = "jonckheere_terpstra", "ks" = "ks_two_sample", "runs" = "wald_wolfowitz", "animal_rank" = "animal_rank_test")
      nonparametric_content[[if (key %in% names(remap)) remap[[key]] else key]]
    }, card = TRUE, eager = FALSE)

    # Power curves (ROADMAP P1 item 10): wired for kruskal_wallis and
    # friedman, whose effect is one scalar (Cohen's f). Not wired:
    # rank_sum / signed_rank / kendall (jointly-constrained
    # probability tuples -- varying one alone gives an inconsistent set) and
    # the Monte Carlo designs (ks, runs, animal_rank).
    render_power_curves(output, function() {
      if (input$design == "kruskal_wallis") {
        fv <- effect_f_value(input, "f_kw")
        req(input$k_kw, fv, pct_value(input, "alpha"), pct_value(input, "power"))
        list(
          calc_fn = calc_kruskal_wallis,
          args = list(k = as.integer(input$k_kw), f = fv, alpha = pct_value(input, "alpha"), power = pct_value(input, "power")),
          effect = list(param = "f", values = curve_range_multiplicative(fv), label = "Cohen's f"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "jonckheere") {
        args <- jt_args()
        by_p1 <- !is.null(args$p1)
        list(
          calc_fn = calc_jonckheere_terpstra,
          args = args,
          effect = if (by_p1) list(param = "p1", values = curve_range_around(0.5, 0.45), label = "p1")
                   else list(param = "d", values = curve_range_multiplicative(args$d), label = "Difference between neighbouring groups (SDs)"),
          power = list(param = "power", values = curve_range_power())
        )
      } else if (input$design == "friedman") {
        fv <- effect_f_value(input, "f_fr")
        req(input$k_fr, fv, input$nscor_fr, pct_value(input, "alpha"), pct_value(input, "power"))
        list(
          calc_fn = calc_friedman,
          args = list(k = as.integer(input$k_fr), f = fv, nscor = input$nscor_fr,
                       alpha = pct_value(input, "alpha"), power = pct_value(input, "power"), rho = rm_rho_value(input, "rho_fr")),
          effect = list(param = "f", values = curve_range_multiplicative(fv), label = "Cohen's f"),
          power = list(param = "power", values = curve_range_power())
        )
      } else {
        NULL
      }
    })
  })
}
