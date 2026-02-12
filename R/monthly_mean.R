#' @title Compute monthly mean for entire weeks where samples were not taken.
#'
#' @param dat Dataset of juvenile or adult salmon
#' @param month Apply monthly mean for non-sampled weeks
#' @param pd Numbers of juvenile salmon caught daily using screw-traps
#' @return Monthly mean fish passage
#' @import dplyr tidyverse
#' @name monthly_mean
#'
#' @examples
#' library(BD)
#' library(dplyr)
#' library(tidyverse)
#'
#' data(fish)
#' #Getting the monthly mean of 'xd', 'td', and 'pd' and copying the results to the 'RB_Data' sheet
#' #will successfully run the Red Bluff intervals function and the bootstrapped confidence intervals
#'
#' mean_by_month <- fish |>  group_by(month) |>
#' summarize(across(xd:pd, ~mean(.x, na.rm = TRUE)))
#' mean_by_month
#' month5 <- filter(mean_by_month, month == 5) ;month5
#'  write.csv(mean_by_month, file = 'MonthlyMean_xd_td_pd.csv', row.names = FALSE) #Copy to the appropriate non-sampled week.
#' #####################################################################################
#'
#' ###OPTIONAL#######OPTIONAL FOR BOOTSTRAPPING ONLY##############OPTIONAL
#'
#' #Month 5 (May) week 21 was not sampled at all so we will apply monthly mean to it.
#' a <- monthly_mean(fish, 5, pd)
#' a #This is the monthly mean to be applied to week 21
#' options(max.print = 5000)
#'
#' fish <- fish |> group_by(year, month, wk) %>%
#' reframe(pd = round(if_else(is.na(pd),mean(pd, na.rm=TRUE),pd)),
#' mean_pd = coalesce(mean(pd, na.rm=T), a),  # 'a' here attaches the monthly mean to week 21 of month 5 (May)
#' final_pd = round(if_else(is.na(pd), mean_pd, pd))) %>%
#' arrange(wk) %>% data.frame()
#'
#' # Estimated mean for the month of May (5) is zero (0)
#' filter(fish, month == 5)
#'
#' #See pd = NaN and final_pd = 0 because there was not fish caught in May
#' filter(fish, wk == 21)
#'
#' final_fish <- fish[,c(1:3, 6)]
#' final <- ci_boot_sum(final_fish, wk, final_pd, conf.int = 0.90) #conf.int defaults to 0.95%
#' final <- data.frame(final)
#'
#' final <- final |> mutate(lower.ci = round(lower.ci), upper.ci = round(upper.ci)) |> data.frame()
#' final
#'
#' #Save the bootstrapped results as its own file or copy and paste to 'RB_Data' 'U1' cell
#' write.csv(final, file = 'bootstrapped_CI.csv', row.names = FALSE)
#'
#' @export
library(tidyverse)
library(dplyr)
monthly_mean <- function(dat,tframe,column) {
  dat %>% dplyr::filter(month %in% tframe) %>%
    summarise(val = mean({{column}}, na.rm = TRUE)) %>%
    pull(val)
}



