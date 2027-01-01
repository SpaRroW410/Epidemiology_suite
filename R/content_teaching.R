# Metadata for the Teaching Demos module (WB-02): formula, plain-language explanation, worked example and citation of each demo.
# Content is data, rendered by mod_teaching.R (SDD 4.2).

teaching_content <- list(
  sampling = list(
    title = "The Sampling Distribution of the Mean (Central Limit Theorem)",
    formula_latex = "$$\\bar X=\\frac{1}{n}\\sum_{i=1}^n X_i,\\qquad E(\\bar X)=\\mu,\\qquad SE(\\bar X)=\\frac{\\sigma}{\\sqrt n},\\qquad \\text{skewness}(\\bar X)=\\frac{\\gamma}{\\sqrt n}$$",
    explanation = paste(
      "Take many samples of the same size $n$ from one population and work out each sample's mean. The means vary from sample to",
      "sample: their distribution is the **sampling distribution of the mean**. Its centre is the population mean $\\mu$ and its SD",
      "is the **standard error** $\\sigma / \\sqrt{n}$: four times the sample size halves it. Whatever the shape of the population",
      "(skewed, uniform, or 0/1 answers), the means look more and more normal as $n$ grows -- the **central limit theorem** -- and",
      "their skewness shrinks as $1/\\sqrt{n}$. This is why the confidence intervals and tests of the other pages can use the",
      "normal (or t) distribution for a mean or a proportion once the sample is not too small.",
      "",
      "- **Population** - normal, skewed (log-normal with the mean and SD given), uniform, or binary (a proportion $p$).",
      "- **n** and **number of samples** - try n = 2, 10 and 50 with the skewed population, and compare the SD of the means with",
      "  $\\sigma/\\sqrt{n}$. About 95% of the means fall within 1.96 standard errors of $\\mu$ once they look normal.",
      sep = "\n"),
    worked_example = paste(
      "A skewed population with mean 10 and SD 8 (skewness 2.9), samples of 30, 5,000 samples: the standard error is",
      "8 / sqrt(30) = 1.461 and the SD of the 5,000 means 1.461; their mean is 10.01, their skewness 0.50 (theory 2.9 / sqrt(30) =",
      "0.53), and 95.3% of them lie within 1.96 standard errors of 10.",
      sep = "\n"),
    citation = paste(
      "Altman DG, Bland JM. Standard deviations and standard errors. BMJ 2005;331:903. doi:10.1136/bmj.331.7521.903.",
      "Kirkwood BR, Sterne JAC. Essential Medical Statistics, 2nd ed. Blackwell 2003, chapters 4-6."),
    backend = "simulation (rowMeans of simulated samples; reproducible from the seed); exact standard error and skewness for comparison"
  ),
  coverage = list(
    title = "What 95% Confidence Means: Coverage of Confidence Intervals",
    formula_latex = paste0(
      "$$\\text{coverage}=P(L\\le\\theta\\le U),\\qquad \\text{proportion: }\\ \\text{coverage}(p)=\\sum_{x=0}^{n}\\binom{n}{x}p^x(1-p)^{n-x}\\,",
      "\\mathbf 1\\{L(x)\\le p\\le U(x)\\}$$",
      "$$\\text{mean, }\\bar x\\pm z\\,s/\\sqrt n:\\ \\text{coverage}=2F_{t,n-1}(z)-1$$"),
    explanation = paste(
      "A 95% confidence interval comes from a **method** that, used on sample after sample, contains the true value 95% of the time.",
      "Here many samples are drawn from a population whose true value you set, one interval is computed from each, and the",
      "intervals that miss the true value are marked. The share that contain it is the method's **coverage**.",
      "",
      "- **Mean** - the t interval covers exactly the nominal level; using 1.96 with the sample SD (the z interval) covers less in",
      "  small samples (88% at n = 5).",
      "- **Proportion** - the coverage of each method is computed exactly by adding up the binomial probabilities of the outcomes",
      "  whose interval contains $p$ (Newcombe 1998). The simple **Wald** interval ($\\hat p \\pm 1.96\\sqrt{\\hat p(1-\\hat p)/n}$)",
      "  covers far less than 95% when $n$ is small or $p$ near 0 or 1; **Wilson** and **Agresti-Coull** stay close to 95%, and",
      "  **Clopper-Pearson** (exact) is at least 95%, often more. This is why the Proportions and Confidence Interval pages",
      "  recommend Wilson.",
      sep = "\n"),
    worked_example = paste(
      "True proportion 10%, n = 30, 95% intervals: the exact coverage is 80.9% for Wald, 97.4% for Wilson and Agresti-Coull and",
      "99.2% for Clopper-Pearson; 20,000 simulated samples give 80.8%, 97.4%, 97.4% and 99.3%. For a mean with n = 8, the t",
      "interval covers 95% (simulated 94.8%) and the z interval 90.9% (simulated 90.5%).",
      sep = "\n"),
    citation = paste(
      "Newcombe RG. Two-sided confidence intervals for the single proportion: comparison of seven methods. Stat Med",
      "1998;17(8):857-872. doi:10.1002/(SICI)1097-0258(19980430)17:8<857::AID-SIM777>3.0.CO;2-E."),
    backend = "simulation (reproducible from the seed) beside the exact coverage (binomial sum; t distribution); limits as on the Confidence Interval page"
  ),
  power = list(
    title = "Power by Simulation: Running the Trial Many Times",
    formula_latex = paste0(
      "$$\\widehat{\\text{power}}=\\frac{\\#\\{|t_s|>t_{1-\\alpha/2,\\,2n-2}\\}}{S},\\qquad SE=\\sqrt{\\frac{\\widehat{\\text{power}}(1-\\widehat{\\text{power}})}{S}},\\qquad ",
      "\\text{power}=P\\big(|T_{2n-2}(\\delta)|>t_{1-\\alpha/2,\\,2n-2}\\big),\\ \\delta=\\frac{d}{\\sqrt{2/n}}$$"),
    explanation = paste(
      "**Power** is the chance that a trial of the planned size gives a significant result when the effect is real. A simulation",
      "shows it directly: generate the trial's data many times with the assumed effect, analyse each data set as planned, and count",
      "the significant results (Arnold et al. 2011). Here each simulated trial has two groups of $n$ with normal outcomes, a true",
      "difference of $d$ SDs, and the two-sample t test; the share of significant trials is set beside the exact power of the",
      "formula (`stats::power.t.test()`), the same calculation as the Means page.",
      "",
      "- **d = 0** shows the **type I error**: about $\\alpha$ of the trials are significant although there is no effect.",
      "- The Monte Carlo SE says how close the simulated power should be: about 0.9 percentage points with 2,000 trials.",
      "- The plot shows the t statistics of the trials, with the critical values: the share beyond them is the power.",
      "",
      "Simulation is how the Monte Carlo pages of this app (mixed models, Bayesian designs, rank tests) find power when no formula",
      "exists.",
      sep = "\n"),
    worked_example = paste(
      "d = 0.5 SD, 64 per group, two-sided 5%: the formula gives power 80.1%; 20,000 simulated trials give 79.8% (Monte Carlo SE",
      "0.3 points). With d = 0 and 20 per group, 5.0% of 20,000 trials are significant.",
      sep = "\n"),
    citation = paste(
      "Arnold BF, Hogan DR, Colford JM, Hubbard AE. Simulation methods to estimate design power: an overview for applied research.",
      "BMC Med Res Methodol 2011;11:94. doi:10.1186/1471-2288-11-94."),
    backend = "simulation of the pooled two-sample t test (reproducible from the seed) beside stats::power.t.test()"
  )
)
