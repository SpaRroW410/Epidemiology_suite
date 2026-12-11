# Metadata for the Value of Information (EVPI/EVSI) module: formula text,
# plain-language explanation, worked example, and citation. Content is
# data, rendered generically by mod_evpi.R (SDD 4.2: "content is data, not
# hardcoded UI").

evpi_content <- list(
  evpi = list(
    title = "Expected Value of Perfect Information (EVPI)",
    formula_latex = paste0(
      "$$EVPI = \\sigma \\, \\phi\\!\\left(\\frac{\\mu}{\\sigma}\\right) - ",
      "\\mu \\, \\Phi\\!\\left(-\\frac{\\mu}{\\sigma}\\right)$$",
      "$$\\mu = \\text{prior mean incremental net benefit}, \\ ",
      "\\sigma = \\text{prior SD of incremental net benefit}$$"
    ),
    backend = "closed-form reimplementation (unit normal loss integral)"
  ),
  evsi = list(
    title = "Expected Value of Sample Information (EVSI) and Optimal Sample Size (ENBS)",
    formula_latex = paste0(
      "$$\\text{Var}_{\\text{pre-posterior}}(n) = \\sigma^2 - ",
      "\\left(\\frac{1}{\\sigma^2} + \\frac{n}{\\sigma_e^2}\\right)^{-1}$$",
      "$$EVSI(n) = \\sqrt{\\text{Var}_{\\text{pre-posterior}}(n)} \\, \\phi\\!\\left(\\frac{\\mu}{\\sqrt{\\text{Var}_{\\text{pre-posterior}}(n)}}\\right) - ",
      "\\mu \\, \\Phi\\!\\left(-\\frac{\\mu}{\\sqrt{\\text{Var}_{\\text{pre-posterior}}(n)}}\\right)$$",
      "$$ENBS(n) = N_{pop} \\times EVSI(n) - c_{fixed} - n \\times c_{patient}$$"
    ),
    backend = "closed-form reimplementation (normal-normal pre-posterior variance)"
  ),
  evppi = list(
    title = "Partial Perfect Information (EVPPI): the Effect or the Cost",
    formula_latex = paste0(
      "$$\\text{INB} = \\lambda\\,\\Delta E - \\Delta C, \\quad (\\Delta E, \\Delta C) \\sim N\\big((\\mu_E, \\mu_C), \\Sigma\\big)$$",
      "$$\\sigma_{E}^{*2} = \\text{Var}\\big(E[\\text{INB} \\mid \\Delta E]\\big) = \\frac{(\\lambda \\sigma_E^2 - \\rho \\sigma_E \\sigma_C)^2}{\\sigma_E^2}, \\quad ",
      "EVPPI_E = \\sigma^*_E\\, \\phi(\\mu/\\sigma^*_E) - \\mu\\, \\Phi(-\\mu/\\sigma^*_E)$$"
    ),
    explanation = paste(
      "Use this when the cost-effectiveness analysis gives the **incremental effect** (e.g. QALYs gained) and the",
      "**incremental cost** separately, each uncertain, and you want to know which of the two is worth researching: the",
      "**expected value of partial perfect information (EVPPI)** is what learning one of them exactly would be worth.",
      "",
      "- **Incremental effect and cost** - their means and SDs (from the PSA or the trial), and the **correlation** between",
      "  them (often positive: a more effective treatment costs more to deliver).",
      "- **Willingness to pay** - per unit of effect (e.g. per QALY); INB = willingness to pay x effect - cost.",
      "- **Population** - as for EVPI.",
      "",
      "When the net benefit is linear in normally distributed parameters, the expected net benefit given the parameter",
      "learnt is itself normal, with the part of the INB's variance that parameter explains; EVPPI is then the same unit",
      "normal loss as EVPI, at that smaller SD. It is exact here (no simulation), for correlated parameters too. EVPPI of",
      "both together is EVPI; EVPPI of either is at most EVPI, and with correlated parameters the two need not add up to it.",
      sep = "\n"
    ),
    worked_example = paste(
      "Incremental QALYs 0.05 (SD 0.04), incremental cost 1,500 (SD 800), correlation 0.3, willingness to pay 30,000 per QALY:",
      "the mean INB is 0 and its SD 1,226, so EVPI = 489 per patient. Learning the effect exactly is worth **383** (78% of",
      "EVPI), the cost **176** (36%): research on the effect is the priority. `voi::evppi()` (1.0.3; 200,000 draws, GAM",
      "regression) gives 382.8 and 173.2, and EVPI 489.0; a one-dimensional numerical integration gives the same values to",
      "seven digits.",
      sep = "\n"
    ),
    backend = "closed form (linear-normal EVPPI, conditional variance of the net benefit); checked against voi::evppi() and numerical integration"
  ),
  psa = list(
    title = "EVPI and EVPPI from Your PSA Draws (Any Decision Model)",
    formula_latex = paste0(
      "$$EVPI = \\frac{1}{S}\\sum_{s=1}^{S} \\max_d NB_d^{(s)} - \\max_d \\frac{1}{S}\\sum_{s=1}^{S} NB_d^{(s)}$$",
      "$$EVPPI(\\phi) = \\frac{1}{S}\\sum_{s=1}^{S} \\max_d \\hat g_d(\\phi^{(s)}) - \\max_d \\frac{1}{S}\\sum_{s=1}^{S} \\hat g_d(\\phi^{(s)}), ",
      "\\quad \\hat g_d(\\phi) \\approx E[NB_d - NB_1 \\mid \\phi], \\ \\hat g_1 = 0$$"
    ),
    explanation = paste(
      "Use this for **any decision model** - a decision tree, a Markov model, a microsimulation - once you have run its",
      "**probabilistic sensitivity analysis (PSA)**: draw the uncertain parameters many times, and for each draw record the",
      "**net benefit** of each option (willingness to pay x effect - cost). Paste the draws: one column per parameter and one",
      "per option, one line per draw, in the same order.",
      "",
      "- **EVPI** is the average, over the draws, of the best option's net benefit, minus the net benefit of the option that is",
      "  best on average: what resolving all the uncertainty would be worth.",
      "- **EVPPI** of a parameter (or a group of parameters learnt together) is the same with the net benefit replaced by its",
      "  **expected value given that parameter**. That expectation is estimated by **non-parametric regression** of each",
      "  option's net benefit, relative to the first option, on the parameter (Strong, Oakley & Brennan 2014): a smoothing",
      "  spline for one parameter, natural-spline main effects plus their pairwise products for a group. No second (nested)",
      "  simulation is needed, and the parameters may be correlated.",
      "- **Sorting into blocks** (Strong & Oakley 2013) is the older one-parameter method: sort the draws by the parameter,",
      "  cut them into blocks and average within each. It runs higher than regression with few draws per block.",
      "- **Population** - as for EVPI.",
      "",
      "A parameter with a large EVPPI is worth researching; one near zero is not, however uncertain it is. Use a few thousand",
      "draws or more: the estimates carry Monte Carlo error, so a group can come out slightly above EVPI.",
      sep = "\n"
    ),
    worked_example = paste(
      "The built-in example draws the response to usual care p0 ~ Beta(30, 70), the log odds ratio of response on the new drug",
      "~ N(log 1.8, 0.25^2), the QALYs gained per response ~ Gamma (mean 0.6) and the drug's extra cost ~ Gamma (mean 4,000),",
      "with net benefit at 50,000 per QALY; 5,000 draws. EVPI = **764.73** per patient (`voi::evpi()` the same). EVPPI by",
      "regression: odds ratio **675.0**, QALYs 261.8, cost 114.0, p0 43.1; odds ratio and QALYs together 743.2; all four",
      "765.1. `voi::evppi()` (1.0.3, GAM regression) on the same draws gives 674.7, 262.0, 114.0, 43.7, 742.1 and 765.0.",
      "Sorting into 50 blocks gives 677.1, 275.9, 129.2 and 74.8, identical to `voi::evppi(method = \"so\")`. The research",
      "priority is the drug's effect.",
      sep = "\n"
    ),
    citation = paste(
      "Strong M, Oakley JE, Brennan A. Estimating multiparameter partial expected value of perfect information from a",
      "probabilistic sensitivity analysis sample: a nonparametric regression approach. Med Decis Making 2014;34(3):311-326.",
      "doi:10.1177/0272989X13505910. Strong M, Oakley JE. An efficient method for computing single-parameter partial",
      "expected value of perfect information. Med Decis Making 2013;33(6):755-766. doi:10.1177/0272989X12465123."
    ),
    backend = "reimplementation (smoothing-spline / natural-spline regression; sorting into blocks); checked against voi::evpi() and voi::evppi()"
  ),
  evsi_psa = list(
    title = "EVSI and the Best Study Size from Your PSA Draws (Any Decision Model)",
    formula_latex = paste0(
      "$$T^{(s)} \\sim \\text{study data given } \\theta^{(s)}, \\quad \\hat g_d(T) \\approx E[NB_d - NB_1 \\mid T], \\ \\hat g_1 = 0$$",
      "$$EVSI(n) = \\frac{1}{S}\\sum_{s=1}^{S} \\max_d \\hat g_d(T^{(s)}) - \\max_d \\frac{1}{S}\\sum_{s=1}^{S} \\hat g_d(T^{(s)})$$",
      "$$ENBS(n) = N_{pop} \\times EVSI(n) - c_{fixed} - c_{patient} \\times \\text{patients}(n)$$"
    ),
    explanation = paste(
      "Use this to decide **whether a proposed study is worth doing, and how large**, from the PSA of **any decision model**.",
      "Paste the draws as for EVPPI, choose the study and which parameter columns it would measure, and the sizes to try.",
      "",
      "- **Study** - a two-arm trial of a binary outcome (given the control probability and the log odds ratio, or the",
      "  probability in each arm), one group with a binary outcome (a probability), one group or a two-arm trial with a",
      "  continuous outcome of known SD (the means), one group with a continuous outcome whose SD is also uncertain (its mean",
      "  and SD), time to an event with exponential survival and a fixed follow-up (one group's event rate, or a two-arm trial's",
      "  control rate and log hazard ratio), or costs with a gamma distribution (the mean cost and its SD).",
      "- For each size, **one study is simulated for each draw** from that draw's parameter values, and summarized (the",
      "  responders in each arm; the sample mean, and the sample SD when the SD is uncertain; the events and the time at risk;",
      "  the log event rate of each arm). The net benefit of each option, relative to the first, is regressed on",
      "  the summaries (Strong, Oakley, Brennan & Breeze 2015): what the decision would be after seeing such results. EVSI",
      "  is then computed as EVPPI is, with the summaries in place of the parameters. No posterior sampling and no rerun of",
      "  the model are needed.",
      "- **EVPPI of the study's parameters** is the most any study of them can be worth: EVSI rises towards it as n grows.",
      "- **Population, fixed cost and cost per patient** give the expected net benefit of sampling, ENBS = population x EVSI -",
      "  cost of the study; the best size is the one with the largest ENBS among those tried. A negative ENBS at every size",
      "  means no such study is worth its cost.",
      "",
      "The estimates carry Monte Carlo error (a few percent with a few thousand draws), so treat close ENBS values as a tie.",
      sep = "\n"
    ),
    worked_example = paste(
      "The built-in example (5,000 draws; see EVPPI from PSA draws) with a two-arm trial informing the control response and",
      "the odds ratio: EVSI per patient is 335.0 at 25 per arm, 482.8 at 100, 602.2 at 400 and 632.4 at 800, rising towards",
      "the EVPPI of the two parameters, **681.5** (EVPI 764.7). For 10,000 patients, a fixed cost of 200,000 and 1,500 per",
      "patient, the ENBS is 3.07 million at 25 per arm, 4.62 million at 200 and at **400 per arm (best)**, and 3.72 million at",
      "800. On the same simulated trials `voi::evsi()` (1.0.3, GAM) gives 331.4, 490.0 and 600.1 at 25, 100 and 400 per arm",
      "(ours 335.0, 489.7, 601.0). For a probability with a Beta(12, 28) prior the exact beta-binomial EVSI is 176.2 at n = 20",
      "and 317.6 at n = 100; from 20,000 draws this method gives 174.9 and 315.9, and voi 172.7 and 316.2.",
      sep = "\n"
    ),
    citation = paste(
      "Strong M, Oakley JE, Brennan A, Breeze P. Estimating the expected value of sample information using the probabilistic",
      "sensitivity analysis sample: a fast, nonparametric regression-based method. Med Decis Making 2015;35(5):570-583.",
      "doi:10.1177/0272989X15575286."
    ),
    backend = "reimplementation (simulated study summaries, smoothing-spline / natural-spline regression); checked against exact beta-binomial and normal EVSI and voi::evsi()"
  ),
  shared = list(
    explanation = paste(
      "**Value of Information (VOI)** answers a different question from",
      "every other calculator in this app: not \"how big does my planned",
      "study need to be to detect an assumed effect,\" but \"is it even",
      "worth running more research at all, and if so, how much?\" -- the",
      "standard framework in health-economic (cost-effectiveness) decision",
      "analysis for deciding whether, and how large, a further study",
      "should be.",
      "",
      "**This needs a different kind of input.** Instead of an assumed",
      "effect size and variance, VOI needs the DECISION UNCERTAINTY",
      "itself, summarized as the **incremental net benefit (INB)** --",
      "willingness-to-pay per unit of effect, times the incremental",
      "effect, minus the incremental cost, of one treatment vs. another --",
      "expressed as a mean and SD. This mean/SD would normally come from",
      "an existing **probabilistic sensitivity analysis (PSA)** of a",
      "decision-analytic (e.g. Markov cohort) model: thousands of Monte",
      "Carlo draws of costs and effects under parameter uncertainty,",
      "summarized down to the INB's own mean and SD. This calculator",
      "does not build that decision model for you -- it takes the",
      "already-summarized INB mean/SD as given.",
      "",
      "- **mean_inb** - the expected incremental net benefit (positive",
      "  favors adopting the new treatment/technology).",
      "- **sd_inb** - the SD of the incremental net benefit across the",
      "  PSA, capturing how uncertain the decision currently is.",
      "- **Population** - the number of current and future patients, over",
      "  the technology's relevant decision horizon, who would benefit",
      "  from resolving this uncertainty; leave at 1 for a per-patient",
      "  value. This matters a great deal: a small per-patient EVPI can",
      "  still justify a large trial once multiplied across a large",
      "  future patient population.",
      "",
      "**EVPI** (Expected Value of PERFECT Information) is the maximum",
      "possible value of ANY further research -- an upper bound, useful",
      "on its own as an \"is it even worth looking\" screening step, since",
      "no real (finite) study can be worth more than this.",
      "",
      "**EVSI** (Expected Value of SAMPLE Information) is the value of a",
      "SPECIFIC proposed study of size n, always less than or equal to",
      "EVPI, and increasing toward it as n grows. This calculator's EVSI",
      "covers the case where the decision uncertainty is driven by a",
      "single normally-distributed, known-SD outcome measured on n",
      "patients (`sampling_sd` is that per-patient outcome SD) --",
      "`voi`'s own `study = \"normal_known\"` built-in case, the simplest",
      "and most tractable of its supported study designs.",
      "",
      "**ENBS** (Expected Net Benefit of Sampling) subtracts the cost of",
      "actually running the study (a fixed setup cost plus a per-patient",
      "cost) from the population-scaled EVSI, and this calculator finds",
      "the sample size that MAXIMIZES it -- the closest VOI analogue to",
      "the \"required sample size\" every other calculator in this app",
      "reports, but here it's an economically OPTIMAL size (a tradeoff),",
      "not a size guaranteeing a target power.",
      sep = "\n"
    ),
    worked_example = paste(
      "**EVPI**: mean INB = 100 (monetary units), SD = 200 -> EVPI = 39.56",
      "per patient -- exactly matching real `voi::evpi()`'s own",
      "Monte-Carlo estimate once it's run with enough replicates to",
      "converge, and an independent numerical integration of the same",
      "formula, bit-for-bit.",
      "",
      "**EVSI**: the same decision, plus a proposed study measuring an",
      "outcome with per-patient SD = 300, sample size n = 200 -> EVSI =",
      "39.17 per patient -- exactly matching an independent numerical",
      "integration (bypassing the `voi` package entirely), and closely",
      "matching `voi::evsi(study = \"normal_known\")`'s own",
      "regression-based estimate once its own internal simulation size is",
      "large enough to converge.",
      "",
      "**ENBS-optimal sample size**: mean INB = 1,000, SD = 3,000,",
      "per-patient outcome SD = 8,000, population = 50,000 patients, cost",
      "= 500 per patient sampled -> this calculator recommends n = 629,",
      "achieving an expected net benefit of sampling of about 37.5",
      "million (monetary units) -- compare to the maximum-possible value",
      "of perfect information, population EVPI = 38.1 million, showing",
      "this modestly-sized study already captures the great majority of",
      "the total value any research could ever provide.",
      sep = "\n"
    ),
    citation = paste(
      "Ades AE, Lu G, Claxton K. Expected value of sample information",
      "calculations in medical decision modelling. Med Decis Making.",
      "2004;24(2):207-227.",
      "",
      "Willan AR, Pinto EM. The value of information and optimal clinical",
      "trial design. Stat Med. 2005;24(12):1791-1806.",
      "",
      "Formula independently derived from the standard Normal-Normal",
      "conjugate value-of-information result and verified against real",
      "`voi::evpi()`/`voi::evsi(study = \"normal_known\")` calls (Jackson C,",
      "Baio G, Heath A, et al. voi: Expected Value of Information. R",
      "package, https://github.com/cran/voi) -- installed in this sandbox",
      "via the github.com/cran mirror (`cran.r-project.org` itself is",
      "network-blocked here), used only as a verification oracle. Per",
      "this project's vendoring policy, the shipped calculator has no new",
      "runtime dependency: `voi` itself needs a full simulated PSA sample",
      "(thousands of Monte Carlo draws) as input, not a simple mean/SD",
      "pair, so it would not have fit this app's UI even if adopted",
      "directly."
    )
  )
)
