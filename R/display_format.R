# Display rounding shared by the Analyze tools (docs/ui_teal_plan.md, phases 9 and 11). Only what is shown on the page is rounded;
# the result, the Studies entry, the CSV and the JSON keep full precision.

# Owner, 2 Dec 2026: "2 to 3 figures".
# Ratios: 3 significant figures below 10, 2 from 10 up (4.00, 1.43, 0.532, 11, 150); risks and risk differences per 1,000 and
# percentages: 3 significant figures; p: 3 decimals, "< 0.001" below that. No trailing decimal point. The result, the CSV and the
# JSON keep full precision.
.sig_fmt <- function(x, digits = 3) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !is.finite(x)) return(NA_character_)
  s <- formatC(signif(x, digits), digits = digits, format = "fg", flag = "#", big.mark = ",")
  sub("\\.$", "", trimws(s))
}
.ratio_fmt <- function(x) if (is.null(x) || is.na(x) || !is.finite(x)) NA_character_ else .sig_fmt(x, if (abs(x) < 10) 3 else 2)
.per1000_fmt <- function(x) .sig_fmt(1000 * x, 3)
.pct3_fmt <- function(x) { s <- .sig_fmt(100 * x, 3); if (is.na(s)) s else paste0(s, "%") }
.p_fmt <- function(p) if (is.null(p) || is.na(p)) "p not available" else if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
.ci_fmt <- function(lo, hi, fmt = .ratio_fmt) {
  if (is.na(lo) || is.na(hi)) return(NA_character_)
  paste(fmt(lo), "to", fmt(hi))
}

# "estimate (lower to upper)", or the estimate alone when the interval is not available; "n/a" when the estimate is not
.est_ci_fmt <- function(est, lo, hi, fmt = .ratio_fmt) {
  if (is.null(est) || is.na(est)) return("n/a")
  if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi)) return(fmt(est))
  sprintf("%s (%s to %s)", fmt(est), fmt(lo), fmt(hi))
}
# A test statistic with its degrees of freedom and p: "3.84 (1 df), p = 0.050"
.stat_fmt <- function(x, df, p, missing = "n/a") {
  if (is.null(x) || is.na(x)) return(missing)
  paste0(.sig_fmt(x, 3), if (!is.null(df) && !is.na(df)) sprintf(" (%d df)", as.integer(df)) else "", ", ", .p_fmt(p))
}
# A p-value alone, for a table cell: "0.056" or "< 0.001"
.p_val <- function(p) if (is.null(p) || is.na(p)) "n/a" else if (p < 0.001) "< 0.001" else sprintf("%.3f", p)
