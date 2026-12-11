# Metadata for the Epidemic Models and Herd Immunity module (ROADMAP Track B5, item 20): formula text,
# plain-language explanation, worked example and citation per design. Content is data, rendered generically by
# mod_epidemic_model.R.

.epi_model_citation <- paste(
  "Kermack WO, McKendrick AG. A contribution to the mathematical theory of epidemics. Proc R Soc Lond A 1927;115:700-721 (the SIR",
  "model and the final-size relation; not web-confirmed in this session); Hethcote HW. The mathematics of infectious diseases.",
  "SIAM Rev 2000;42(4):599-653 (SIR and SEIR models, thresholds, final size; existence, journal, volume and pages confirmed by web search);",
  "Fine P, Eames K, Heymann DL. \"Herd immunity\": a rough guide. Clin Infect Dis 2011;52(7):911-916 (threshold 1 - 1/R0 and its",
  "assumptions; confirmed); Wallinga J, Lipsitch M. How generation intervals shape the relationship between growth rates and",
  "reproductive numbers. Proc R Soc B 2007;274:599-604 (R from the growth rate through the generation-interval distribution, which for",
  "exponential stage durations gives the formulas used here; confirmed); Anderson RM, May RM. Infectious Diseases of Humans:",
  "Dynamics and Control. Oxford University Press; 1991 (the book exists; its pages were not read here). The numerical solution equals",
  "deSolve::ode() at tight tolerance and the closed forms equal the stepped solution (tests; deSolve is an oracle only). None of the",
  "originals could be read here. The model is a teaching tool, not a forecast."
)

epidemic_model_content <- list(
  herd = list(
    title = "Herd-immunity threshold and vaccination coverage needed",
    formula_latex = paste0(
      "$$HIT=1-\\frac1{R_0},\\qquad c_{needed}=\\frac{HIT}{E},\\qquad R_e=R_0\\,(1-cE)$$"
    ),
    explanation = paste(
      "Enter the basic reproduction number **R0** (how many people one case infects in a fully susceptible population) and the **vaccine efficacy** $E$",
      "against infection (the share of vaccinated people who are protected). The **herd-immunity threshold** is the share of the population that must be",
      "immune for each case to infect less than one other person on average: $1-1/R_0$. With an imperfect vaccine the **coverage** needed is that",
      "threshold divided by $E$; if it exceeds 100%, vaccination alone cannot reach the threshold.",
      "",
      "Enter a **coverage** to see the **effective reproduction number** $R_e=R_0(1-cE)$ and the share of the population that would eventually be infected after a",
      "single introduction, with and without that coverage. Below $R_e=1$ an introduced case does not start an epidemic.",
      "",
      "**Assumptions:** everyone mixes at random, immunity is spread evenly and not clustered in some groups, the vaccine protects a fixed share of those vaccinated (",
      "it does not wane), and R0 is one number for the whole population. Clusters of unvaccinated people, and uneven mixing, mean the real threshold is higher.",
      sep = "\n"
    ),
    worked_example = "R0 = 12 (measles-like) and a vaccine of 95% efficacy: threshold 91.7%, coverage needed 96.5%. At 90% coverage the immune share is 85.5% and Re = 1.74, still above 1, so outbreaks are still possible.",
    citation = .epi_model_citation,
    backend = "closed forms; final size by root finding of the final-size equation (stats::uniroot)"
  ),
  sim = list(
    title = "SIR / SEIR epidemic with vaccination (deterministic)",
    formula_latex = paste0(
      "$$S'=-\\beta SI,\\quad E'=\\beta SI-\\sigma E,\\quad I'=\\sigma E-\\gamma I,\\quad R'=\\gamma I,\\qquad \\beta=R_0\\gamma,\\ \\gamma=\\tfrac1{D_{inf}},\\ \\sigma=\\tfrac1{D_{lat}}$$",
      "$$s_\\infty=s_0\\,e^{-R_0(1-s_\\infty-v)},\\qquad I_{max}=i_0+s_0-\\frac{1+\\ln(R_0 s_0)}{R_0}\\ \\ (\\text{SIR})$$"
    ),
    explanation = paste(
      "The population is split into **S**usceptible, (**E**xposed, if you give a latent period), **I**nfectious and **R**emoved (recovered or immune) people. Enter R0, the",
      "mean **infectious period** and, for an SEIR model, the mean **latent period** in days (0 gives an SIR model). Enter the **vaccination coverage** and **vaccine",
      "efficacy**: the vaccinated and protected share $v=cE$ starts in the removed group, before the epidemic starts. The epidemic is seeded with the given number of infectious people.",
      "",
      "The table gives the **final size** (share of the population ever infected), the **peak** (number infectious and the day), the **early growth rate** and doubling",
      "time, and the **infections averted** by the vaccination compared with none. The final size and the SIR peak are also computed from their closed formulas as a",
      "check. The latent period delays and lowers the peak but does not change the final size. The plot shows the compartments over time; the equations are solved in the app by",
      "fixed-step Runge-Kutta stepping.",
      "",
      "**Assumptions:** closed population (no births, deaths or movement), random mixing, constant rates (exponential stage durations; real durations are less spread out,",
      "which changes the speed of the early growth), immunity after infection, vaccination before the start only. It shows how quantities relate, it does not predict a real epidemic.",
      sep = "\n"
    ),
    worked_example = "R0 = 2.5, infectious period 7 days, 100,000 people, 10 seeded: 89.3% infected in the end, peak 23,351 infectious on day 45 (closed form 23,352), doubling time 3.2 days. With 50% coverage of a vaccine of 90% efficacy (45% immune at the start) only 27.0% are infected (27,005 people, peak 2,269 on day 130), 62,261 fewer infections than without vaccination: the epidemic is far smaller because the susceptible share falls from 100% to 55%.",
    citation = .epi_model_citation,
    backend = "base R fixed-step Runge-Kutta (order 4); verified against deSolve::ode() and the closed forms (tests)"
  ),
  r0 = list(
    title = "R0 from a growth rate or from a final attack fraction",
    formula_latex = paste0(
      "$$\\text{SIR: } R_0=1+\\frac{r}{\\gamma},\\qquad \\text{SEIR: } R_0=\\Big(1+\\frac r\\sigma\\Big)\\Big(1+\\frac r\\gamma\\Big),\\qquad r=\\frac{\\ln 2}{T_d}$$",
      "$$\\text{final size: } R_0=\\frac{\\ln\\big(s_0/s_\\infty\\big)}{s_0-s_\\infty},\\quad s_0=1-v,\\ s_\\infty=1-v-z$$"
    ),
    explanation = paste(
      "**From the growth rate.** In the early phase cases grow exponentially at rate $r$ per day (or double every $T_d$ days). Together with the mean **infectious period**",
      "(and **latent period**, if any) this gives R0. The formula assumes exponentially distributed stages, as in the models here; a",
      "generation interval that is more peaked gives a lower R0 for the same growth rate, so the value is approximate.",
      "",
      "**From the final size.** If $z$ is the share of the whole population infected over a **completed** epidemic in a population that was otherwise fully susceptible",
      "(or had an immune share $v$ before), the final-size relation gives R0, and the herd-immunity threshold follows.",
      "",
      "Both rely on the same model assumptions as the simulation: random mixing, a closed population and no intervention changing the rates over the period used. Use data from the early",
      "exponential phase for the growth rate, and a count of all infections (not just detected cases) for the final size.",
      sep = "\n"
    ),
    worked_example = "Cases doubling every 3 days with a 5-day infectious period (SIR): r = 0.231 per day, R0 = 2.16. If 80% of a susceptible population is infected over the whole epidemic, R0 = 2.01.",
    citation = .epi_model_citation,
    backend = "closed forms (generation-interval relation for exponential stages; final-size relation); recovered from the stepped simulation in tests"
  ),
  endemic = list(
    title = "Endemic infection: births, deaths, waning immunity and vaccination at birth (SIR / SIRS)",
    formula_latex = paste0(
      "$$S'=\\mu(1-pE)-\\beta SI-\\mu S+\\omega R,\\quad I'=\\beta SI-(\\gamma+\\mu)I,\\quad R'=\\gamma I+\\mu pE-(\\mu+\\omega)R,",
      "\\quad R_0=\\frac{\\beta}{\\gamma+\\mu}$$",
      "$$S^*=\\frac{1}{R_0},\\quad I^*=\\frac{(\\mu+\\omega)\\left(1-\\frac{1}{R_0}\\right)-\\mu pE}{\\gamma+\\mu+\\omega},\\quad ",
      "pE_{crit}=\\left(1-\\frac{1}{R_0}\\right)\\frac{\\mu+\\omega}{\\mu}$$"
    ),
    explanation = paste(
      "Use this for an infection that stays in a population year after year (measles before vaccination, pertussis, RSV): new",
      "susceptible people are **born**, people **die** (life expectancy), immunity may **wane** (SIRS), and a share of",
      "**newborns is vaccinated** each year (coverage times efficacy).",
      "",
      "- **Equilibrium**: the long-run shares susceptible, infectious and immune, the infections per year, and the **mean age at",
      "  infection** of the unvaccinated (1 / (force of infection + death rate)). The susceptible share settles at 1 / R0 whatever",
      "  the coverage: vaccination lowers the number infected and raises the age at infection.",
      "- **Elimination**: the infection dies out when the share of newborns made immune exceeds (1 - 1/R0) x (mu + omega) / mu.",
      "  With lifelong immunity that is the familiar herd-immunity threshold; when immunity wanes (vaccine-derived immunity",
      "  wanes at the same rate here) it can exceed 100%, so vaccinating newborns alone cannot eliminate the infection.",
      "- **Cycles**: the model swings through damped epidemics towards the equilibrium; the period of small swings near it",
      "  comes from the model's Jacobian at equilibrium (Anderson and May's 2 pi sqrt(A D) is shown beside it); large early swings last longer.",
      "",
      "The chart starts at the endemic level **without** vaccination and starts vaccinating newborns at year 0: infections fall",
      "for years (the post-vaccination 'honeymoon', while the susceptible newborns build up) and then return in damped",
      "epidemics to the new equilibrium. The deterministic model can fall to a tiny fraction of one infectious person and still",
      "recover; a real population would lose the infection then (the page says when). A teaching model: random mixing,",
      "exponential stage durations and lifetimes, no age structure, constant coverage.",
      sep = "\n"
    ),
    worked_example = paste(
      "R0 15, infectious period 8 days, life expectancy 70 years, lifelong immunity, 70% of newborns vaccinated (efficacy 100%):",
      "endemic; 6.7% susceptible, 73 infectious per million and 3,333 infections a year per million; mean age at infection 15.6",
      "years; elimination needs 93.3% of newborns immune. Epidemic cycles of 4.2 years (Anderson and May's approximation 3.7).",
      "These equal the classic closed forms; the simulation equals deSolve::ode() and settles at the equilibrium.",
      sep = "\n"
    ),
    citation = .epi_model_citation,
    backend = "closed-form equilibrium and threshold, Jacobian eigenvalues for the cycle period, base R Runge-Kutta (quarter-day step); equal to deSolve::ode() in tests"
  ),
  campaign = list(
    title = "A vaccination campaign during an epidemic (reactive vaccination)",
    formula_latex = paste0(
      "$$\\nu(t)=\\frac{D}{S+E+R}\\ \\text{while the campaign runs},\\quad \\dot S=-\\beta S\\frac{I+I_v}{N}-\\nu S,\\quad ",
      "\\dot V=\\varepsilon\\,\\nu S,\\quad \\dot S_v=(1-\\varepsilon)\\nu S-\\beta S_v\\frac{I+I_v}{N}$$",
      "$$\\text{doses to } E \\text{ and } R \\text{ are wasted};\\quad \\text{campaign: from day } t_0 \\text{ (or } d \\text{ days after } X \\text{ infections) until } D\\,t=c_{\\max} N$$"
    ),
    explanation = paste(
      "Use this to see **how much a campaign started during an epidemic can still do**, and how the answer depends on how",
      "fast it starts and how many doses a day can be given. The epidemic is the SIR / SEIR model of the simulation above",
      "(random mixing, closed population); the difference is that vaccination happens **while it spreads**:",
      "",
      "- From the **start day** -- or, for a **reactive** campaign, a set number of days after the cumulative infections reach a",
      "  trigger -- $D$ doses a day are given at random to people who are not ill (susceptible, latent or recovered), until",
      "  the doses reach the **maximum coverage**.",
      "- A dose protects a susceptible person with probability equal to the **efficacy** (all-or-nothing protection). By",
      "  default protection starts on the day of the dose; real vaccines take one to two weeks. Give a **delay from dose to",
      "  protection**: dosed people then wait, still fully susceptible, for a time with that mean -- exponentially distributed",
      "  (it varies a lot) or with several stages (Erlang; 10 stages is close to a fixed delay) -- and some are infected while",
      "  they wait.",
      "- Doses that reach people already infected or recovered are **wasted**; the later the campaign, the more of them.",
      "",
      "The page runs the same epidemic with and without the campaign and reports the infections averted, the doses per",
      "infection averted, the wasted doses and the shift of the peak. Comparing start days (or delays) shows the main lesson",
      "of outbreak-response vaccination: speed matters more than anything else.",
      sep = "\n"
    ),
    worked_example = paste(
      "R0 2.5, infectious 7 days, latent 3 days, 100,000 people, 10 infectious at the start; 1,500 doses a day up to 70%,",
      "efficacy 90%. Starting on day 20: 11,170 infections instead of 89,266 (78,096 averted, 0.90 doses each), 1,972 doses",
      "wasted, peak on day 63 instead of 79. Starting on day 40 averts 53,408 (1.31 doses each); on day 60, 22,023 (3.18 each).",
      "With a 14-day delay from dose to protection, starting on day 20 averts 63,432 infections if the delay varies",
      "exponentially and 62,058 if it is nearly fixed (10 stages; 6,212 people infected after their dose but before",
      "protection) -- about what an immediately protective vaccine started 14 days later averts (62,598).",
      "The integration equals an independent deSolve::ode() solution to 1e-9, with and without the delay.",
      sep = "\n"
    ),
    citation = paste(
      .epi_model_citation,
      "On the time available for outbreak-response campaigns: Grais RF, de Radigues X, Dubray C, Fermon F, Guerin PJ. Exploring",
      "the time to intervene with a reactive mass vaccination campaign in measles epidemics. Epidemiol Infect 2006;134:845-849",
      "(doi:10.1017/S0950268805005716; PMID 16438743; abstract read, not the full paper)."
    ),
    backend = "base R Runge-Kutta (1/20 day), the dose cap met exactly within a step; equal to deSolve::ode() (lsoda) in tests"
  ),
  age = list(
    title = "Age groups and a contact matrix",
    formula_latex = paste0(
      "$$\\lambda_i=\\beta\\,a_i\\sum_j C_{ij}\\,\\frac{I_j}{N_j},\\qquad K_{ij}=\\beta\\,D\\,a_i\\,C_{ij}\\,\\frac{N_i}{N_j},",
      "\\qquad R_0=\\rho(K),\\quad R_e=\\rho\\big(\\mathrm{diag}(1-c_i e)\\,K\\big)$$",
      "$$s_i(\\infty)=s_i(0)\\exp\\Big(-\\beta D a_i\\sum_j C_{ij}\\big(i_j(0)+s_j(0)-s_j(\\infty)\\big)\\Big)$$"
    ),
    explanation = paste(
      "Use this when **who meets whom** matters: children meet mostly children, older people fewer people, and vaccinating one",
      "group protects others through the contacts between them. The population is split into groups (for example age groups),",
      "each with its own size $N_i$, relative susceptibility $a_i$ and vaccination coverage $c_i$.",
      "",
      "The **contact matrix** $C$ gives, in row $i$, the mean number of people of each group that one person of group $i$",
      "meets a day (survey-based matrices such as POLYMOD, Mossong et al. 2008, are of this form). Total contacts must match in",
      "both directions ($C_{ij}N_i=C_{ji}N_j$); measured matrices rarely do exactly, so by default the two directions are averaged",
      "(the page reports how far apart they were).",
      "",
      "**R0** is the largest eigenvalue (spectral radius) of the **next-generation matrix** $K$, whose entry $K_{ij}$ is the",
      "expected number of people of group $i$ infected by one infectious person of group $j$ in a fully susceptible population",
      "(Diekmann, Heesterbeek & Metz 1990); the R0 you give fixes the transmission rate $\\beta$. With vaccination before the",
      "epidemic (efficacy $e$), the effective reproduction number is the largest eigenvalue of $K$ with each row scaled by the",
      "share left susceptible. The **final size** in each group solves the multi-group final-size equations above (the same for",
      "SIR and SEIR), and the epidemic over time is simulated; the two agree.",
      "",
      "The same number of doses can have very different effects depending on which group gets them: compare coverage patterns",
      "with the same total. Vaccinating the group that transmits most (often children) lowers $R_e$ for everyone; vaccinating",
      "the group most at risk of severe disease protects it directly. Uniform coverage needs $(1-1/R_0)/e$, as in one group.",
      "",
      "Enter the contact matrix one row per line, in the order of the group names.",
      sep = "\n"
    ),
    worked_example = paste(
      "Three groups, 0-19, 20-59 and 60+ years (25,000, 55,000 and 20,000 people), contacts a day 7 / 5 / 1, 2.3 / 8 / 1.5 and",
      "1.2 / 4 / 3 (4% apart from reciprocal before averaging), R0 = 2, infectious period 7 days, SIR: 77.5% of the population",
      "infected (83.3%, 79.3% and 65.4% of the three groups), the peak 14,732 infectious on day 64. With 18,000 doses of a 90%",
      "vaccine: given to 90% of the 60+ group, Re = 1.89 and 14,760 infections averted (the 60+ group falls to 9.9% infected);",
      "given to 72% of the 0-19 group instead, Re = 1.64 and 23,220 averted. The final sizes from the equations equal the",
      "simulation and an independent deSolve::ode() solution by group; with proportionate mixing (every group meets others in",
      "proportion to their size) the model equals the one-group SIR / SEIR.",
      sep = "\n"
    ),
    citation = paste(
      "Diekmann O, Heesterbeek JA, Metz JA. On the definition and the computation of the basic reproduction ratio R0 in models",
      "for infectious diseases in heterogeneous populations. J Math Biol 1990;28:365-382 (doi:10.1007/BF00178324; PMID 2117040);",
      "Mossong J, Hens N, Jit M, et al. Social contacts and mixing patterns relevant to the spread of infectious diseases. PLoS",
      "Med 2008;5:e74 (doi:10.1371/journal.pmed.0050074; PMID 18366252); Anderson RM, May RM. Infectious Diseases of Humans:",
      "Dynamics and Control. Oxford University Press, 1991 (chapter 9)."
    ),
    backend = "base R eigen() for R0 and Re, fixed-point iteration for the final size, Runge-Kutta 4 (1/20 day); equal to deSolve::ode() and the one-group model in tests"
  )
)
