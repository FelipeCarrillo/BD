#' @title Compute single or multiple salmon runs of summed bootstrapped confidence intervals.
#'
#' @param dat Dataset of juvenile or adult salmon.
#' @param by Break dat by week, month or year. These columns must exist in dataset.
#' @param var Numeric variable (catch) to compute to estimate sum and confidence intervals.
#' @param conf.int Confidence intervals such as 68, 80, 90, 95, 99.
#' @return Summed fish passage and confidence intervals on the sum.
#' @seealso \code{\link{ci_boot}} to compute mean fish passage and confidence intervals by week, month, and year.
#' @seealso \code{\link{ci_sum}} to compute sum of fish by week, month, and year and traditional confidence intervals.
#'
#' @name ci_boot_sum
#' @import tidyverse dplyr
#'
#' @examples
#' library(BD)
#' library(tidyverse)
#' library(readxl)
#'
#' my_wd <- system.file("examples", package = "BD")
#' setwd(my_wd)
#'
#' # The salmonRuns excel file contains all the salmon runs used to calculate bootstrapped confidence intervals.
#' #Will extract 2 runs for this example.
#' winter <- read_excel('SalmonRuns.xlsx', "winter")
#' fall <- read_excel('SalmonRuns.xlsx', "fall")
#' both <-rbind(winter,fall)
#'
#'
#' #Estimate daily mean passage for weeks that contain NA
#'
#' salmon <- both %>% group_by(run, year, month, wk) %>%
#' reframe(pd = round(if_else(is.na(pd),mean(pd, na.rm=TRUE),pd))) %>%
#' arrange(wk) %>% data.frame()
#'  salmon
#'
#' ci_boot_sum(dat = salmon, by = wk, var = pd, conf.int = 0.99)
#' ci_boot_sum(salmon, month, pd)
#'
#' @export
#THIS FUCTION IS TO BE USED WITH ANY SPECIES OR ANY DATASET THAT CONTAINS A CATCH COLUMN
#BE SURE TO SUPPLY YOUR CATCH COLUMN AS var = yourcatchcolumnname inside the ci_boot_sum function

library(tidyverse)
my_boot = function(x, times = 1000, conf.int = 0.95) {
  cis = quantile(replicate(times, sum(sample(x, replace = TRUE))), probs = c((1 - conf.int)/2, (1 + conf.int)/2))
  data.frame(sum = sum(x), lower.ci = cis[1], upper.ci = cis[2])
}

#THEN APPLY THE DEVELOPED FUNCTION ABOVE INSIDE MY FUNCTION BELOW INSIDE summarise:
ci_boot_sum <- function(dat, by, var, conf.int = 0.95,...) {
  #if(!is.numeric(var)) {stop("'var' must be numeric")}  #CAUSES ERRORS SO USE 'pull' INSTEAD TO AVOID ERRORS
  dat <- na.omit(dat)
  v <- pull(dat, {{var}})
  if (missing(v)) stop("Error: 'var' is missing.")
  if(!is.numeric(v)) {stop("'var' must be numeric")}
  dat %>%
    group_by(year, run, {{by}}) %>%
    dplyr::summarise(sum = list(my_boot({{var}}, conf.int = conf.int))) %>%
    unnest_wider(sum)
}

