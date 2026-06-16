#' Summarize a server shift
#'
#' Calculates and summarizes earnings, sales, and performance metrics for a
#' single server shift.
#'
#' @param hours Numeric. Total hours worked.
#' @param hourly_wage Numeric. Hourly wage rate.
#' @param total_tips Numeric. Total tips collected before tipout. Default 0.
#' @param bar_tipout Numeric. Amount tipped out to bar. Default 0.
#' @param bp_tipout Numeric. Amount tipped out to restaurant Default 0.
#' @param cash Numeric. Cash tips received. Default 0.
#' @param total_sales Numeric. Total sales from cash out report. Default NULL.
#' @param bar_sales Numeric. Bar sales from cash out report. Default NULL.
#' @param bp_sales Numeric. Restaurant section sales from cash out report. Default NULL.
#'
#' @return An object of class \code{sum_shift} containing four lists:
#' \describe{
#'   \item{inputs}{Raw inputs passed to the function: hours, hourly_wage, total_tips, bar_tipout, bp_tipout, cash}
#'   \item{earnings}{\describe{
#'     \item{takehome_tips}{Total tips after tipout, plus cash. What you actually walk away with, in tips.}
#'     \item{tipout}{Sum of bar and restaurant tipout. Total amount that gets tipped out.}
#'     \item{total_earnings}{Take-home tips plus base pay. Full take-home for the shift before tax deductions.}
#'     \item{hourly_earnings}{Gross hourly rate including all tips collected before tipout, plus wage.}
#'     \item{takehome_hourly_earnings}{Total earnings divided by hours. What you made per hour, before tax deductions.}
#'   }}
#'   \item{sales}{\describe{
#'     \item{total_sales}{Total sales from cash out report.}
#'     \item{bar_sales}{Bar sales from cash out report.}
#'     \item{bp_sales}{Restaurant sales from cash out report.}
#'     \item{total_sales_not_subject_to_tipout}{The gap between reported sales and the amount of sales that was tipped out on.}
#'   }}
#'   \item{performance}{\describe{
#'     \item{tip_percentage}{Total tips as a percentage of total sales. Average customer tip percentage is a standard measure of server performance.}
#'     \item{tip_burden}{Tipout as a fraction of total tips. Of every dollar earned in tips, how much went to tipping out others.}
#'     \item{earnings_efficiency}{Total earnings divided by total sales. For every dollar your tables spent, how much ended up in your pocket.}
#'     \item{tips_retention_rate}{Take-home tips as a fraction of total tips. What proportion of tips you kept after tipout.}
#'   }}
#' }
#'
#' @export
#'
#' @examples
#' sum_shift(hours=6, hourly_wage=12, total_tips=200, bar_tipout=20,
#'           bp_tipout=14.18, cash=10, total_sales=1200,
#'           bar_sales=400, bp_sales=513.23)
sum_shift <- function(hours,
                      hourly_wage,
                      total_tips= 0,
                      bar_tipout= 0,
                      bp_tipout= 0,
                      cash= 0,
                      total_sales= NULL,
                      bar_sales= NULL,
                      bp_sales= NULL) {

  if (hours <= 0) stop("Hours must be greater than zero.")

  # Calculations
  tipout <- bar_tipout + bp_tipout
  takehome_tips <- total_tips - tipout + cash
  total_earnings <- takehome_tips + hourly_wage * hours
  hourly_earnings <- (hourly_wage * hours + total_tips) / hours
  takehome_hourly_earnings <- total_earnings / hours
  tip_percentage <- if (!is.null(total_sales) && total_sales > 0) (total_tips / total_sales)*100 else NA
  tip_burden <- if (total_tips > 0) tipout / total_tips else NA
  earnings_efficiency <- if (!is.null(total_sales) && total_sales > 0) total_earnings / total_sales else NA
  tips_retention_rate <- if (total_tips > 0) takehome_tips / total_tips else NA
  total_sales_not_subject_to_tipout <- if (!is.null(bp_sales)) bp_sales - (bp_tipout / 0.035) else NA

  result <- list(
    inputs= list(
      hours= hours,
      hourly_wage= hourly_wage,
      total_tips= total_tips,
      bar_tipout= bar_tipout,
      bp_tipout= bp_tipout,
      cash= cash),
    earnings= list(
      takehome_tips= takehome_tips,
      tipout= tipout,
      total_earnings= total_earnings,
      hourly_earnings= hourly_earnings,
      takehome_hourly_earnings= takehome_hourly_earnings),
    performance= list(
      tip_percentage= tip_percentage,
      tip_burden= tip_burden,
      earnings_efficiency= earnings_efficiency,
      tips_retention_rate= tips_retention_rate),
    sales = list(
      total_sales = total_sales,
      bar_sales = bar_sales,
      bp_sales = bp_sales,
      total_sales_not_subject_to_tipout = total_sales_not_subject_to_tipout)
  )

  class(result) <- "sum_shift"
  return(result)
}

#' @exportS3Method print sum_shift
print.sum_shift <- function(x, ...) {
  cat("Shift Summary\n\n")

  cat("INPUTS\n")
  cat("Hours:               ", round(x$inputs$hours, 2), "\n", sep = "")
  cat("Bar Tipout:          $", round(x$inputs$bar_tipout, 2), "\n", sep = "")
  cat("BP Tipout:           $", round(x$inputs$bp_tipout, 2), "\n", sep = "")
  cat("\n")

  cat("SALES\n")
  cat("Total Sales:         $", round(x$sales$total_sales, 2), "\n", sep = "")
  cat("Bar Sales:           $", round(x$sales$bar_sales, 2), "\n", sep = "")
  cat("BP Sales:            $", round(x$sales$bp_sales, 2), "\n", sep = "")
  cat("Sales (ex tipout):   $", round(x$sales$total_sales_not_subject_to_tipout, 2), "\n", sep = "")
  cat("\n")

  cat("EARNINGS\n")
  cat("Total Tips:          $", round(x$inputs$total_tips, 2), "\n", sep = "")
  cat("Cash:                $", round(x$inputs$cash, 2), "\n", sep = "")
  cat("Tipout:              $", round(x$earnings$tipout, 2), "\n", sep = "")
  cat("Take-home Tips:      $", round(x$earnings$takehome_tips, 2), "\n", sep = "")
  cat("Total Earnings:      $", round(x$earnings$total_earnings, 2), "\n", sep = "")
  cat("Hourly Earnings:     $", round(x$earnings$hourly_earnings, 2), "/hr\n", sep = "")
  cat("Take-home Hourly:    $", round(x$earnings$takehome_hourly_earnings, 2), "/hr\n", sep = "")
  cat("\n")

  cat("PERFORMANCE\n")
  cat("Tip %:               ",
      ifelse(is.na(x$performance$tip_percentage), "NA",
             paste0(round(x$performance$tip_percentage, 2), "%")), "\n", sep = "")
  cat("Tip Burden:          ",
      ifelse(is.na(x$performance$tip_burden), "NA",
             paste0(round(x$performance$tip_burden * 100, 2), "%")), "\n", sep = "")
  cat("Retention Rate:      ",
      ifelse(is.na(x$performance$tips_retention_rate), "NA",
             paste0(round(x$performance$tips_retention_rate * 100, 2), "%")), "\n", sep = "")
  cat("Efficiency:          ",
      ifelse(is.na(x$performance$earnings_efficiency), "NA",
             round(x$performance$earnings_efficiency, 3)), "\n", sep= "")
}
