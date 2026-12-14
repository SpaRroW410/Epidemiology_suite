# Metadata for the Analyze: Aberration Detection module (ROADMAP Track B4, item 20): formula text, plain-language
# explanation, worked example and citation per design. Content is data, rendered generically by
# mod_analyze_surveillance.R.

.surv_citation <- paste(
  "Hutwagner L, Thompson W, Seeman GM, Treadwell T. The bioterrorism preparedness and response Early Aberration Reporting System",
  "(EARS). J Urban Health 2003;80(Suppl 1):i89-i96 (EARS C1, C2, C3; existence, journal, volume and pages confirmed by web search);",
  "Fricker RD Jr, Hegler BL, Dunfee DA. Comparing syndromic surveillance detection methods: EARS' versus a CUSUM-based methodology.",
  "Stat Med 2008;27:3407-3429 (the formulas as written out, and the finding that a properly set CUSUM outperformed C1-C3; confirmed);",
  "Page ES. Continuous inspection schemes. Biometrika 1954;41:100-115 (CUSUM; confirmed); Lucas JM. Counted data CUSUMs.",
  "Technometrics 1985;27:129-144 (Poisson CUSUM; confirmed); Hawkins DM, Olwell DH. Cumulative Sum Charts and Charting for Quality",
  "Improvement. Springer; 1998 (run lengths; the book exists, its pages were not read here). The EARS statistics equal",
  "surveillance::earsC() for C1 and C2 (its C3 alarm rule differs from the definition above and is not copied), and CUSUM run lengths",
  "agree with spc::xcusum.arl() by simulation; both packages are oracles in the tests only. None of the original papers could be read here."
)

analyze_surveillance_content <- list(
  ears = list(
    title = "EARS aberration detection (C1, C2, C3)",
    formula_latex = paste0(
      "$$C1_t=\\frac{x_t-\\bar x_{t-7..t-1}}{s_{t-7..t-1}},\\qquad C2_t=\\frac{x_t-\\bar x_{t-9..t-3}}{s_{t-9..t-3}},\\qquad ",
      "C3_t=\\sum_{j=0}^{2}\\max\\big(0,\\ C2_{t-j}-1\\big)$$",
      "$$\\text{signal if } C1_t>3,\\ C2_t>3,\\ \\text{or } C3_t>2$$"
    ),
    explanation = paste(
      "Paste a series of **counts in time order** (daily or weekly cases). For each day the method compares the count with the mean and standard",
      "deviation of a short **baseline** just before it (7 days by default). **C1** uses the 7 days before; **C2** leaves a **2-day gap** so an",
      "outbreak that has already begun does not raise its own baseline; **C3** adds up the recent C2 excesses over 1 SD, so it catches a",
      "slower rise that no single day makes obvious.",
      "",
      "A day **signals** when its statistic exceeds the threshold (3 for C1 and C2, 2 for C3, which you can change). The baseline",
      "standard deviation is the sample SD; if the baseline counts do not vary at all the statistic is undefined and shown as missing",
      "(set a minimum SD to avoid this). The first 7 days (9 for C2, 11 for C3) are the baseline and cannot be assessed.",
      "",
      "**Caution:** EARS has no memory of a seasonal pattern or day-of-week effect, and a threshold of 3 on a 7-day baseline gives about 1.5 false signals per hundred days for roughly normal counts (a t distribution with 6 degrees of freedom); the",
      "tool shows a signal to be looked at, not a finding. For small counts the CUSUM (Poisson) is the better choice.",
      sep = "\n"
    ),
    worked_example = "The default series is 30 days of about 5 cases a day followed by 8 days of about 12 (simulated). C1 signals on day 31, the first day of the rise, and then its own baseline absorbs the rise; C2 signals on days 31, 32, 33 and 35 because of its 2-day gap; C3 on days 31 to 37. A constant series signals nowhere.",
    citation = .surv_citation,
    backend = "closed form (EARS definitions); C1 and C2 equal surveillance::earsC(), tested; C3 checked by direct recomputation"
  ),
  cusum = list(
    title = "CUSUM for a rise in counts (normal and Poisson forms)",
    formula_latex = paste0(
      "$$\\text{normal: } C_t=\\max\\Big(0,\\ C_{t-1}+\\frac{x_t-\\mu_0}{\\sigma_0}-k\\Big),\\qquad ",
      "\\text{Poisson: } C_t=\\max\\big(0,\\ C_{t-1}+x_t-k_p\\big),\\quad k_p=\\frac{\\lambda_1-\\lambda_0}{\\ln(\\lambda_1/\\lambda_0)}$$",
      "$$\\text{signal if } C_t>h$$"
    ),
    explanation = paste(
      "Paste a series of counts. The first observations (the **baseline period**, 14 by default) set the usual level $\\mu_0$ (and, for the normal form, the standard",
      "deviation $\\sigma_0$); they are not monitored. After that the CUSUM **accumulates** how far each count is above the usual level, less an allowance:",
      "a single high day does little, a run of mildly high days builds up and crosses the threshold $h$. The statistic never goes below 0.",
      "",
      "- **Normal form**: counts are standardized; the allowance $k$ = 0.5 targets a rise of about one SD; $h$ = 4 is a common threshold. With these values,",
      "  the average number of days to a false signal is about **336** when nothing changes (one-sided), and about 8.4 days to detect a rise of one SD.",
      "- **Poisson form** (better for small counts): the allowance is $k_p$ for a rise of the mean by the factor you give (default 2); the threshold $h$ is in cases.",
      "",
      "After a signal the statistic is restarted at 0 (you can turn that off). A higher $h$ gives fewer false signals but slower detection.",
      "The baseline period must be a stretch with no outbreak in it: an outbreak in the baseline hides itself.",
      sep = "\n"
    ),
    worked_example = "The same series with a baseline of the first 14 days: the normal CUSUM signals first on day 32 (and again on 34, 35, 38 after restarts); the Poisson form with k_p = 6.18 (a doubling of the baseline mean 4.4) signals first on day 31.",
    citation = .surv_citation,
    backend = "closed form recursion; run lengths agree with spc::xcusum.arl() by simulation (tests), no runtime dependency"
  ),
  cusum_arl = list(
    title = "CUSUM run lengths: false-alarm rate and detection delay",
    formula_latex = paste0(
      "$$L(u)=1+L(0)\\,\\Phi(k-u-\\delta)+\\int_0^h L(y)\\,\\phi(y-u+k-\\delta)\\,dy,\\qquad \\text{ARL}=L(0)$$",
      "$$\\text{two-sided: } \\frac{1}{\\text{ARL}}=\\frac{1}{\\text{ARL}_{\\uparrow}}+\\frac{1}{\\text{ARL}_{\\downarrow}},\\qquad ",
      "\\text{false-alarm rate}=\\frac{1}{\\text{ARL}_0}$$"
    ),
    explanation = paste(
      "Use this **before** monitoring, to choose the CUSUM's threshold $h$: it gives the **average run length** (ARL) -- the mean",
      "number of observations until the CUSUM signals.",
      "",
      "- **In control (ARL0)**: the mean time to a *false* signal when nothing changes. Its inverse is the false-alarm rate per",
      "  observation; with daily data, 365 / ARL0 is the expected number of false signals a year.",
      "- **After a change (ARL1)**: the mean delay before the CUSUM signals a rise of the size you give (in SD units for the",
      "  normal form; as a multiple of the usual mean count for the Poisson form).",
      "- **Find h for a target ARL0**: give the in-control run length you can accept (e.g. 365: one false signal a year of daily",
      "  data) and the calculator finds the threshold, then shows the detection delay that buys.",
      "- **Two-sided** schemes watch for falls too, with a lower CUSUM of the same $h$ (for the Poisson form, a fall to the usual",
      "  mean divided by the same ratio); false signals then come from either side, so ARL0 is about half.",
      "",
      "The normal ARL solves Page's integral equation numerically (Gauss-Legendre, 60 nodes); the Poisson ARL is an exact Markov",
      "chain with the reference value rounded to 2 decimals and $h$ on a 0.01 grid (so a target ARL0 is met or exceeded, not hit",
      "exactly). The values assume independent observations and a correctly estimated usual level; day-of-week or seasonal",
      "patterns, or a baseline estimated from few observations, change them.",
      sep = "\n"
    ),
    worked_example = paste(
      "Normal form, k = 0.5, h = 4: ARL0 = **335.4** observations (one-sided; 167.7 two-sided) and a rise of 1 SD is detected",
      "after **8.38** observations on average. For ARL0 = 365, h = 4.08 (detection 8.55). Poisson form, usual mean 4 cases a",
      "day, rise to 8: k = 5.77, and h = 6.23 gives ARL0 = 411 (at least 365), detecting the doubling in 3.6 days. These equal",
      "spc::xcusum.arl() / xcusum.crit() and surveillance::arlCusum(); the two-sided values agree with simulation.",
      sep = "\n"
    ),
    citation = paste(
      .surv_citation,
      "Brook D, Evans DA. An approach to the probability distribution of CUSUM run length. Biometrika 1972;59:539-549 (Markov",
      "chain); Lucas JM, Crosier RB. Fast initial response for CUSUM quality-control schemes. Technometrics 1982;24:199-205",
      "(two-sided combination); Vance LC. Average run lengths of cumulative sum control charts for controlling normal means.",
      "J Qual Technol 1986;18:189-193 (the integral equation numerically). Not read here; the values are checked against the packages."
    ),
    backend = "integral equation (Gauss-Legendre) and exact Markov chain; equal to spc::xcusum.arl() / xcusum.crit() and surveillance::arlCusum(); two-sided checked by simulation"
  ),
  farrington = list(
    title = "Seasonal baseline: the Farrington algorithm",
    formula_latex = paste0(
      "$$\\log \\mu_t=\\alpha+\\beta t\\ \\text{(quasi-Poisson, fitted to } y_{t_0-i f+j},\\ i=1..b,\\ j=-w..w),\\quad ",
      "\\phi=\\max\\!\\left(1,\\tfrac{X^2}{n-p}\\right)$$",
      "$$U=\\left(\\hat\\mu_0^{2/3}+z_{1-\\alpha/2}\\sqrt{\\tfrac49\\hat\\mu_0^{1/3}\\left(\\phi+\\tfrac{\\operatorname{se}(\\hat\\mu_0)^2}{\\hat\\mu_0}\\right)}\\right)^{3/2},",
      "\\qquad \\text{signal if } y_{t_0}>U \\text{ and } \\textstyle\\sum_{\\text{last }4} y\\ge 5$$"
    ),
    explanation = paste(
      "Use this for **seasonal** counts with several years of history (weekly or monthly notifications). EARS and CUSUM compare",
      "with the last few observations, so a seasonal rise looks like an outbreak; Farrington compares each week with **the same",
      "time of year in past years**.",
      "",
      "For each week $t_0$ to check, the reference values are the $2w+1$ weeks centred on the same week in each of the $b$",
      "previous years (default 5 years, 7 weeks each). On them:",
      "",
      "1. a **quasi-Poisson** regression with a **linear trend** gives the expected count and the overdispersion $\\phi$;",
      "2. **past outbreaks are down-weighted**: reference weeks with large Anscombe residuals ($s_i>1$) get weight",
      "   proportional to $s_i^{-2}$, and the model is refitted;",
      "3. the **trend is kept** only if it is significant ($p<0.05$, with at least 3 years) and the prediction does not exceed",
      "   the largest reference count; otherwise it is dropped;",
      "4. the **upper limit** $U$ is a prediction limit computed on the 2/3-power scale, which makes skewed counts nearly",
      "   normal; it includes both the overdispersion and the uncertainty of the prediction;",
      "5. a **signal** needs the count above $U$ **and** at least 5 cases in the last 4 weeks (so isolated single cases of a",
      "   rare disease do not signal).",
      "",
      "The default $\\alpha=0.05$ is the 97.5% upper limit. Give at least $b$ years plus $w+1$ weeks of counts; only the",
      "observations with a full baseline are checked. Signals in past years remain in the baseline (down-weighted), so a large",
      "earlier outbreak can still raise later limits. This is the original algorithm used by the UK Health Protection Agency.",
      "",
      "**Improved version** (Noufaily et al. 2013, used in England since): the **whole** of the past years enters the baseline,",
      "with a seasonal factor of 10 periods (the same-time-of-year windows form one, the rest of each year is cut into 9); the",
      "**last 26 weeks** are left out (a current outbreak cannot inflate its own baseline); only weeks with Anscombe residuals",
      "above 2.58 are down-weighted; the trend is kept unless the prediction extrapolates; and the limit is the $(1-\\alpha)$",
      "quantile of a **negative binomial** with the predicted mean and variance $\\phi\\mu_0$ (a one-sided limit, so",
      "$\\alpha = 0.05$ gives the 95% quantile). It signals less often at random and handles long baselines better. For monthly",
      "counts the page uses 4 periods and leaves out the last 6 months.",
      "",
      "**Daily counts and the day of the week.** Many daily series (emergency visits, laboratory reports, calls) are much",
      "lower at weekends. A baseline that ignores this sets one limit for every day, too high for a Saturday and too low for a",
      "Monday: a weekend outbreak is missed and busy weekdays signal at random. With daily counts (365 a year) and the improved",
      "version, tick **Day-of-week effect** to add a 7-level weekday factor to the regression, $\\log\\mu_t = \\alpha + \\beta t +",
      "\\text{season}_t + \\text{weekday}_t$, so each day is compared with the usual level for its own weekday. The weekday is",
      "taken from the position in the series (every 7th count is the same weekday), so the series must have no missing days.",
      "For daily counts the page leaves out the last 182 days.",
      sep = "\n"
    ),
    worked_example = paste(
      "The default series (5 years and 30 weeks of simulated seasonal weekly counts, with an outbreak at the end): 27 weeks",
      "checked, signals in weeks 286 to 289 (22, 24, 21 and 13 cases against upper limits of 14.1, 17.0, 16.5 and 12.7). The",
      "upper limits, the trend decisions and the signals equal surveillance::algo.farrington() on this and other series. The",
      "improved version signals in weeks 286 to 288 (limits 16, 16 and 15), as surveillance::farringtonFlexible() does.",
      "",
      "Day of week: two years and six weeks of simulated daily counts with weekends at about 40% of the weekday level, and 15",
      "extra cases on each of the last four weekend days (b = 2, w = 3, alpha = 0.01, last 14 days checked). Without the",
      "day-of-week effect nothing signals (a Saturday limit of 56 for an expected 25); with it, 3 of the 4 weekend days signal",
      "(28 cases against a limit of 21). On 60 simulated series with no outbreak, 1.4% of days signalled at alpha = 0.01; with",
      "the outbreak added on 4 weekend days, 76% of them signalled with the effect and none without it.",
      sep = "\n"
    ),
    citation = paste(
      "Farrington CP, Andrews NJ, Beale AD, Catchpole MA. A statistical algorithm for the early detection of outbreaks of",
      "infectious disease. J R Stat Soc A 1996;159:547-563 (doi:10.2307/2983331; not indexed in PubMed and not read here);",
      "Noufaily A, Enki DG, Farrington P, Garthwaite P, Andrews N, Charlett A. An improved algorithm for outbreak detection in",
      "multiple surveillance systems. Stat Med 2013;32:1206-1222 (doi:10.1002/sim.5595; PMID 22941770); Enki DG et al.",
      "Comparison of statistical algorithms for the detection of infectious disease outbreaks in large multiple surveillance",
      "systems. PLoS One 2016;11:e0160759 (doi:10.1371/journal.pone.0160759); Noufaily A, Morbey RA, Colon-Gonzalez FJ, et al.",
      "Comparison of statistical algorithms for daily syndromic surveillance aberration detection. Bioinformatics",
      "2019;35:3110-3118 (doi:10.1093/bioinformatics/bty997; PMID 30689731). The steps follow surveillance::algo.farrington()",
      "(Hoehle M. surveillance: an R package for the monitoring of infectious diseases. Comput Stat 2007;22:571-582), its source",
      "read for this implementation."
    ),
    backend = "quasi-Poisson glm.fit() in base R, reweighting and 2/3-power or negative-binomial limits; equal to surveillance::algo.farrington() and farringtonFlexible() (1.27.0)"
  )
)
