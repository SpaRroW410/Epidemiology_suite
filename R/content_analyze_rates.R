# Metadata for the Analyze: Rates module (ROADMAP Track B1): formula text,
# plain-language explanation, worked example and citation per design. Content is
# data, rendered generically by mod_analyze_rates.R.

analyze_rates_content <- list(
  single = list(
    title = "Confidence interval for an incidence rate (events per person-time)",
    formula_latex = paste0(
      "$$\\hat\\lambda=\\frac{d}{T}$$",
      "$$\\text{Exact (Garwood): }\\ \\left[\\frac{\\chi^2_{\\alpha/2,\\,2d}}{2T},\\ \\frac{\\chi^2_{1-\\alpha/2,\\,2(d+1)}}{2T}\\right]$$",
      "$$\\text{Byar (}a'=d+\\tfrac12\\text{): }\\ \\frac{a'}{T}\\left(1-\\frac1{9a'}\\mp\\frac{z}{3\\sqrt{a'}}\\right)^3,\\qquad ",
      "\\text{Wald: }\\ \\frac{d\\pm z\\sqrt d}{T}$$",
      "The mid-P exact limits solve $P(X>d)+\\tfrac12P(X=d)=\\alpha/2$ (lower) and $P(X<d)+\\tfrac12P(X=d)=\\alpha/2$ (upper) ",
      "for the Poisson mean, then divide by $T$."
    ),
    explanation = paste(
      "Enter the **number of events** $d$ and the **person-time** $T$ (for example person-years) and choose",
      "the unit the rate is reported in (events per 1000 person-years, per 100,000, ...). The rate is",
      "$d/T$. Four confidence intervals for it are shown side by side:",
      "",
      "- **Exact (Garwood)** is based on the Poisson distribution and is never anti-conservative; it is the",
      "  usual default, but slightly wide.",
      "- **Mid-P exact** is the less conservative exact interval.",
      "- **Byar** is a cube-root approximation (here in the form $a'=d+\\tfrac12$ used by Rothman and by `epiR`).",
      "- **Wald** is $d\\pm z\\sqrt d$ over $T$; it is shown for comparison only and is unreliable for small $d$",
      "  (zero width at $d=0$).",
      "",
      "The intervals assume events follow a Poisson process with a constant rate and are independent.",
      sep = "\n"
    ),
    worked_example = paste(
      "7 events in 1000 person-years (rate 7 per 1000 person-years), 95% confidence: exact 2.81 to 14.42,",
      "mid-P 3.06 to 13.85, Byar 3.12 to 13.75, Wald 1.81 to 12.19 per 1000 person-years. The exact and Byar",
      "limits equal `epiR::epi.conf(ctype = \"inc.rate\")`; the exact limits also equal `poisson.test()`.",
      sep = "\n"
    ),
    citation = paste(
      "Garwood F. Fiducial limits for the Poisson distribution. Biometrika 1936;28:437-442; Ulm K. A simple",
      "method to calculate the confidence interval of a standardized mortality ratio (SMR). Am J Epidemiol",
      "1990;131:373-375; Rothman KJ. Epidemiology: An Introduction. 2nd ed. Oxford University Press; 2012",
      "(Byar's approximation, as implemented in epiR::epi.conf()); Lancaster HO. J Am Stat Assoc 1961;56:223-234",
      "and Berry G, Armitage P. The Statistician 1995;44:417-423 (mid-P)."
    ),
    backend = "closed forms (chi-square / Poisson quantiles); exact and Byar verified against epiR::epi.conf(), exact also against poisson.test()"
  ),
  ratio = list(
    title = "Comparing two incidence rates: rate ratio, rate difference, attributable fractions",
    formula_latex = paste0(
      "$$\\widehat{IRR}=\\frac{d_1/T_1}{d_0/T_0},\\qquad \\widehat{RD}=\\frac{d_1}{T_1}-\\frac{d_0}{T_0},\\quad ",
      "\\operatorname{SE}(\\widehat{RD})=\\sqrt{\\frac{d_1}{T_1^2}+\\frac{d_0}{T_0^2}}$$",
      "$$\\text{Exact: }\\ \\widehat{IRR}\\in\\left[\\frac{p_L}{1-p_L}\\frac{T_0}{T_1},\\ \\frac{p_U}{1-p_U}\\frac{T_0}{T_1}\\right],\\quad ",
      "[p_L,p_U]=\\text{Clopper-Pearson interval for }d_1/(d_1+d_0)$$",
      "$$\\text{Wald (log): }\\ \\exp\\{\\ln\\widehat{IRR}\\pm z\\sqrt{1/d_1+1/d_0}\\}$$",
      "$$AF_e=\\frac{IRR-1}{IRR},\\qquad PAF=\\frac{I_{pop}-I_0}{I_{pop}},\\ I_{pop}=\\frac{d_1+d_0}{T_1+T_0},\\quad ",
      "\\operatorname{Var}\\{\\ln(I_{pop}/I_0)\\}=\\frac1{d_0}-\\frac1{d_1+d_0}$$"
    ),
    explanation = paste(
      "Enter events and person-time for the **exposed** and the **unexposed** group. The app reports each",
      "group's rate (with an exact interval), the **incidence rate ratio** with three intervals (exact,",
      "mid-P exact and Wald on the log scale), the **rate difference**, the **attributable fraction among the",
      "exposed** and the **population attributable fraction**, and three tests of 'no difference in rates':",
      "the exact conditional test, its mid-P version and the score ($\\chi^2$, 1 df) test.",
      "",
      "The exact methods condition on the total number of events: given $d_1+d_0$ events, the exposed",
      "group's share is binomial with a probability that depends only on the rate ratio and the person-time",
      "split, which turns a Poisson problem into the binomial one.",
      "",
      "The **population attributable fraction** uses the study's own exposed share of person-time, so it",
      "applies to a population only when the study is representative of its exposure distribution. Its interval",
      "uses the covariance of the overall and unexposed rates (both contain the unexposed events), which is why it",
      "can differ from simpler intervals that combine separate limits. A negative fraction means the exposure",
      "is protective. With zero events in a group the rate ratio is undefined (it is reported as n/a); the exact",
      "interval still gives a one-sided limit.",
      sep = "\n"
    ),
    worked_example = paste(
      "Feychting et al. (1998), as in the `epiR::epi.2by2()` help page: cancer occurred at 136 per 22,050",
      "person-years among the blind and 1709 per 127,650 person-years among those who were visually impaired",
      "but not blind. Rate per 1000 person-years: 6.17 vs 13.39; **rate ratio 0.46 (95% CI 0.38 to 0.55)**, rate",
      "difference -7.22 per 1000 person-years (95% CI -8.44 to -6.00) -- the published figures, reproduced here.",
      sep = "\n"
    ),
    citation = paste(
      "Kirkwood BR, Sterne JAC. Essential Medical Statistics. 2nd ed. Blackwell; 2003 (exact conditional",
      "interval for the rate ratio, as used by epiR); Feychting M, Osterlund B, Ahlbom A. Reduced cancer",
      "incidence among the blind. Epidemiology 1998;9:490-494 (worked example, as cited in the epiR help page);",
      "Lancaster HO. J Am Stat Assoc 1961;56:223-234 and Berry G, Armitage P. The Statistician 1995;44:417-423",
      "(mid-P); the population-attributable-fraction interval is derived by the delta method (checked by",
      "simulation in the unit tests). Cross-checked against epiR::epi.2by2(method = 'cohort.time') and",
      "stats::poisson.test()."
    ),
    backend = "closed forms (conditional binomial, Wald, delta method); verified against epiR::epi.2by2(), poisson.test() and prop.test()"
  ),
  stratified = list(
    title = "Stratified rates: Mantel-Haenszel rate ratio and rate difference",
    formula_latex = paste0(
      "$$\\widehat{IRR}_{MH}=\\frac{\\sum_i d_{1i}T_{0i}/T_i}{\\sum_i d_{0i}T_{1i}/T_i},\\qquad ",
      "\\operatorname{Var}\\{\\ln\\widehat{IRR}_{MH}\\}=\\frac{\\sum_i D_iT_{1i}T_{0i}/T_i^2}",
      "{\\left(\\sum_i d_{1i}T_{0i}/T_i\\right)\\left(\\sum_i d_{0i}T_{1i}/T_i\\right)}$$",
      "$$\\widehat{RD}_{MH}=\\frac{\\sum_i (d_{1i}T_{0i}-d_{0i}T_{1i})/T_i}{\\sum_i T_{1i}T_{0i}/T_i},\\qquad ",
      "\\chi^2_{MH}=\\frac{\\{\\sum_i (d_{1i}-D_iT_{1i}/T_i)\\}^2}{\\sum_i D_iT_{1i}T_{0i}/T_i^2}\\ \\ (1\\text{ df})$$",
      "$$d_{1i}\\mid D_i \\sim \\text{Bin}\\Big(D_i,\\ \\frac{\\theta T_{1i}}{\\theta T_{1i}+T_{0i}}\\Big),\\quad S=\\sum_i d_{1i}:\\ ",
      "P(S\\ge s;\\theta_L)=\\tfrac{\\alpha}{2},\\ \\ P(S\\le s;\\theta_U)=\\tfrac{\\alpha}{2}$$"
    ),
    explanation = paste(
      "Enter events and person-time for the **exposed** and the **unexposed** group in each **stratum** (2-8 levels of a",
      "confounder such as age band or sex). The app combines the strata into one **Mantel-Haenszel rate ratio** and one",
      "Mantel-Haenszel **rate difference**, each with a Wald confidence interval, and shows them next to the **crude**",
      "(collapsed) rate ratio so you can see how much the stratifying variable changes the answer.",
      "",
      "- The **Cochran-Mantel-Haenszel-type score test** tests that the common rate ratio is 1.",
      "- Two tests check whether the stratum rate ratios agree (**effect modification**). The **Woolf-type** test compares",
      "  the stratum log rate ratios by inverse variance (strata with a zero count cannot enter it). The **Breslow-Day-type**",
      "  test is **derived here** by analogy with the odds-ratio test and is *not* taken from a published source: it compares",
      "  each stratum's exposed events with the number expected under the Mantel-Haenszel rate ratio. Both are checked by",
      "  simulation in the unit tests (about 5% rejections when the rate ratio really is common).",
      "- If a homogeneity test is significant, report the stratum-specific rate ratios instead of (or beside) the pooled one.",
      "- The crude interval is the exact conditional one; the Mantel-Haenszel interval is a Wald interval on the log scale, so",
      "  the two differ in method as well as in adjustment. A stratum with no events at all contributes nothing.",
      "- The **exact conditional** rate ratio (Martin & Austin 1996) suits small counts: given each stratum's total events,",
      "  the exposed events are binomial, so their sum has a known distribution for any common rate ratio. Its estimate is the",
      "  conditional maximum-likelihood one (the same as stratified Poisson regression), its limits are the exact (and mid-P)",
      "  ones from that distribution, and the exact test of a rate ratio of 1 comes with them. With one stratum they are the",
      "  two-group tool's exact limits.",
      sep = "\n"
    ),
    worked_example = paste(
      "Three strata of exposed vs unexposed (events / person-time): 20/3000 vs 10/4000, 12/2000 vs 8/2500 and 5/1000 vs",
      "9/3000. Crude rate ratio 2.17 (exact 95% CI 1.29 to 3.71); **Mantel-Haenszel rate ratio 2.16 (1.30 to 3.60)**; the",
      "rate difference is 3.29 per 1000 person-years (1.03 to 5.55). These equal `epiR::epi.2by2(method = \"cohort.time\")`.",
      "The exact conditional rate ratio is 2.15 (exact 95% CI 1.26 to 3.70; mid-P 1.30 to 3.59), exact p = 0.003; the",
      "estimate equals stratified Poisson regression.",
      "The data are illustrative (they are the example used to check the code), not from a published study.",
      sep = "\n"
    ),
    citation = paste(
      "Rothman KJ, Boice JD. Epidemiologic Analysis with a Programmable Calculator. NIH Publication 79-1649; 1979",
      "(Mantel-Haenszel estimator for rates); Greenland S, Robins JM. Estimation of a common",
      "effect parameter from sparse follow-up data. Biometrics 1985;41:55-68 (variance of the log rate ratio);",
      "Rothman KJ, Greenland S, Lash TL. Modern Epidemiology. 3rd ed. Lippincott Williams & Wilkins; 2008 (stratified analysis of rates; the book could not be consulted, so no chapter is cited);",
      "Woolf B. Ann Hum Genet 1955;19:251-253",
      "(inverse-variance homogeneity test); Martin DO, Austin H. Exact estimates for a rate ratio. Epidemiology",
      "1996;7(1):29-33, doi:10.1097/00001648-199601000-00006 (exact conditional limits by convolution; the abstract was read,",
      "the method follows from the conditional binomial model and is checked against binom.test() and brute-force enumeration).",
      "The variance and test forms were verified numerically against",
      "epiR::epi.2by2(method = 'cohort.time') and by simulation; the originals could not be read, and the",
      "Breslow-Day-type rate test is derived, not cited."
    ),
    backend = "closed forms; Mantel-Haenszel rate ratio / rate difference and limits verified against epiR::epi.2by2(method = 'cohort.time'); homogeneity tests by simulation; exact conditional limits by convolution of the stratum binomials"
  )
)
