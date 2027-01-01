# Metadata for the Phase I Dose-Finding module (TRIAL-25): formula text, explanation, worked example and citation (rendered by
# mod_dose_finding.R). The calculations are in R/calc_dose_finding.R.

dose_finding_content <- list(
  n = list(
    title = "Continual Reassessment Method (CRM): How Many Patients",
    formula_latex = paste0(
      "$$n=\\left\\{\\frac{\\Phi^{-1}\\!\\left(1-\\frac{K(1-b^*)}{2(K-1)}\\right)}{\\bar\\Delta}\\right\\}^2,\\qquad ",
      "\\operatorname{logit}(b^*)=\\frac{\\operatorname{logit}(a^*)-2.26+0.00235K^2+0.7R+1.903/R}{0.854}$$",
      "$$\\bar\\Delta=\\tfrac12\\left(\\frac{\\theta-p_{-}+\\frac{1}{2n}}{\\sigma_{-}}+\\frac{p_{+}-\\theta-\\frac{1}{2n}}{\\sigma_{+}}\\right),\\qquad ",
      "p_{-}=\\frac{\\theta}{\\theta+R(1-\\theta)},\\quad p_{+}=\\frac{R\\theta}{1-\\theta+R\\theta}$$"
    ),
    explanation = paste(
      "A phase I trial looks for the **maximum tolerated dose (MTD)**: the dose at which the chance of a dose-limiting toxicity (DLT)",
      "is nearest a target $\\theta$, often 20% to 33%. There is no hypothesis test and no power. What can be asked for is the",
      "**accuracy** $a^*$: the chance that the trial picks the right dose.",
      "",
      "- $K$ is the number of doses and $R$ the ratio of the odds of toxicity from one dose to the next: how far apart the doses are. The",
      "  result shows what your odds ratio means for the doses just below and above the MTD.",
      "- The accuracy is an average over $K$ scenarios, in which each dose in turn is the MTD.",
      "- The formula starts from an ideal trial in which every patient's outcome would be known at every dose ($\\sigma_{-}$ and $\\sigma_{+}$ are",
      "  the standard deviations there), then corrects it by a regression on simulated CRM trials.",
      "",
      "An accuracy of 50% to 60% is usual. 80%, the usual power of later trials, is out of reach for most phase I trials. The formula was",
      "fitted for targets of 10% to 30%, 4 to 8 doses, odds ratios of 1.25 to 2.5 and up to 40 patients; outside that range the page",
      "says so. Its author advises to take the result as a **starting point and to simulate the design**: use the next choice on this page.",
      sep = "\n"
    ),
    worked_example = paste(
      "Cheung's example, a trial in pancreatic cancer: target 25%, five doses, odds ratio 1.8 (so 16% and 38% toxicity at the doses next",
      "to the MTD) and an accuracy of 60%. The ideal trial would need 24 patients, the CRM needs **32**. Simulated trials of 32 patients",
      "picked the right dose in 60% on average over the five scenarios.",
      sep = "\n"
    ),
    citation = "Cheung YK. Sample size formulae for the Bayesian continual reassessment method. Clin Trials. 2013;10(6):852-861. doi:10.1177/1740774513497294 (PMC3843987).",
    backend = "calc_dose_finding_n(): the published formulae (checked against dfcrm::getn())"
  ),
  crm = list(
    title = "Continual Reassessment Method (CRM): How a Design Performs",
    formula_latex = paste0(
      "$$p_k(\\beta)=d_k^{\\,\\exp(\\beta)},\\quad \\beta\\sim N(0,\\,1.34),\\qquad ",
      "\\text{next dose}=\\arg\\min_k\\left|d_k^{\\,\\exp(\\hat\\beta)}-\\theta\\right|$$",
      "$$d_{\\nu}=\\theta,\\qquad \\frac{\\log d_{k-1}}{\\log(\\theta-\\delta)}=\\frac{\\log d_k}{\\log(\\theta+\\delta)},\\qquad \\delta=\\theta/4$$"
    ),
    explanation = paste(
      "Simulates trials run with the **continual reassessment method** when the true chance of a dose-limiting toxicity (DLT) at each dose",
      "is as you enter it. Before a trial nobody knows these chances, so try several sets: one in which the lowest dose is the MTD,",
      "one in which it is a middle dose, one in which it is the highest.",
      "",
      "After each cohort the model is fitted to all outcomes so far ($\\hat\\beta$ is the posterior mean) and the next cohort gets the dose",
      "whose estimated toxicity is nearest the target $\\theta$. The model's starting guesses $d_k$ follow from the dose $\\nu$ you believe is",
      "the MTD and a half-width $\\delta$ of a quarter of the target (Cheung's recommendation). With the safety rule on, no untried dose is skipped and the",
      "dose is not raised straight after a cohort whose share of DLTs reached the target.",
      "",
      "Read in the result: how often the **right dose** is chosen, how often one that is **too high** is, how many patients are treated",
      "above the MTD, and the average number of DLTs. For comparison the page gives the same figures for the 3+3 design.",
      "",
      "**Not included:** a rule that stops the trial when even the lowest dose is too toxic. This simulation always treats all patients; a protocol should have",
      "such a rule. Late toxicities (the time-to-event CRM) are not covered either.",
      sep = "\n"
    ),
    worked_example = paste(
      "Five doses with true toxicities of 5%, 12%, 25%, 40% and 55%, target 25%, 30 patients in cohorts of 3, starting at the lowest dose.",
      "The third dose is the MTD. The CRM picks it in about 62% of trials, a higher dose in about 20%. The 3+3 design picks it in 34%,",
      "with 16 patients on average.",
      sep = "\n"
    ),
    citation = paste(
      "O'Quigley J, Pepe M, Fisher L. Continual reassessment method: a practical design for phase 1 clinical trials in cancer.",
      "Biometrics. 1990;46(1):33-48; Cheung YK. Sample size formulae for the Bayesian continual reassessment method. Clin Trials.",
      "2013;10(6):852-861. doi:10.1177/1740774513497294 (PMC3843987, the model and its starting guesses); Wheeler GM, Mander AP, Bedding A,",
      "et al. How to design a dose-finding study using the continual reassessment method. BMC Med Res Methodol. 2019;19:18.",
      "doi:10.1186/s12874-018-0638-z (PMC6339349, practical guide)."
    ),
    backend = "calc_dose_finding_crm(): simulation (dose decisions checked against dfcrm::crm(), results against dfcrm::crmsim())"
  ),
  three = list(
    title = "3+3 Design: How It Performs",
    formula_latex = paste0(
      "$$P(\\text{go up from dose }k)=(1-p_k)^3+3p_k(1-p_k)^2\\,(1-p_k)^3$$",
      "$$P(\\text{at most 1 of 6}\\mid\\text{none of the first 3})=(1-p_k)^3+3p_k(1-p_k)^2$$"
    ),
    explanation = paste(
      "The **3+3 design** treats three patients at the lowest dose. If none has a dose-limiting toxicity (DLT), the dose goes up. If one has, three more are treated at the",
      "same dose, and the dose goes up if none of these has a DLT. Otherwise the dose is too toxic and the maximum tolerated dose (MTD)",
      "is a lower one.",
      "",
      "Usually the MTD must have been given to **six patients with at most one DLT**: where only three were treated, three more are added, and the",
      "dose goes down again if two or more of the six have a DLT. Without that requirement the dose below the one that was too toxic is",
      "taken as it stands.",
      "",
      "The number of patients is not chosen in advance: it follows from the toxicity. The page gives the average, the number not exceeded in 90% of",
      "trials and the most possible (six per dose), and how often each dose is chosen. All are exact probabilities, not simulations.",
      "",
      "The design has no target toxicity; the one you enter is used only to say which dose is the right answer. Compared with model-based designs it often",
      "stops below the right dose and treats many patients at low doses.",
      sep = "\n"
    ),
    worked_example = paste(
      "Five doses with true toxicities of 5%, 12%, 25%, 40% and 55% and a target of 25%: the third dose is the MTD. The 3+3 design with six",
      "patients at the MTD picks it in 34.5% of trials and the dose below it in 37.0%. It treats 16.0 patients on average, at most 21 in 90% of",
      "trials and never more than 30.",
      sep = "\n"
    ),
    citation = paste(
      "Lin Y, Shih WJ. Statistical properties of the traditional algorithm-based designs for phase I cancer clinical trials.",
      "Biostatistics. 2001;2(2):203-215. doi:10.1093/biostatistics/2.2.203 (abstract read); Chiuzan C, Garrett-Mayer E, Yeatts SD. A",
      "likelihood-based approach for computing the operating characteristics of the 3+3 phase I clinical trial design with extensions to",
      "other A+B designs. Clin Trials. 2015;12(1):24-33. doi:10.1177/1740774514555585 (PMC4344878, the rules and the chance of going up)."
    ),
    backend = "calc_dose_finding_3plus3(): exact probabilities of every course of the trial (checked by simulation)"
  )
)
