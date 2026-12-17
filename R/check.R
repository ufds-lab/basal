#' Posterior Predictive and Regression checks from fit \code{basal} model.
#'
#' @param fit Object of class \code{fit} from \code{fit()}.
#'
#' @param stat Extra functions to plot for posterior checks. Multiple can be
#' specified if included in a list (i.e.,
#' \code{stat = c(mean = mean, ecdf = ecdf)}) functions should be named.
#'
#' @param draws Number of draws for posterior prediction.
#'
#' @param trace_plots Logical flag to include trace plots of parameter
#' estimates. Defaults to \code{FALSE} so that large number of plots
#' (if including many random effects) are not included in the object.
#'
#' @param two_stage_stat Like \code{stat}, but used for the second stage of
#' a second-stage model.
#'
#' @param join_two_stage_stat Like \code{stat} but used for the
#' response aggregated from the multi-stage model.
#'
#' @param ... Unused currently.
#'
#' @return An object of class \code{basal_check} including
#' \itemize{
#'   \item \code{pp_checks}: A list with posterior predictive plots for the 
#'   \code{response} model, and optionally \code{second_stage} and \code{joined}
#'   models (for Zero-Inflated models).
#'   \item \code{convergence}: A list with markov chain convergence metrics (
#'   \code{neff_ratio} and \code{rhat}) for the \code{response} model, and
#'   optionally \code{second_stage} and \code{joined} models (for Zero-Inflated
#'   models).
#' }
#'
#' @examples
#' \donttest{
#' transform <- transform(
#'   function(y) {y^(1/3)},
#'   function(y) {y^3}
#' )
#'
#' bhf <- specify(
#'   biomass ~ evc + ppt + (1 | evt),
#'   level = "unit",
#'   transform = transform
#' )
#'
#' # fit with fewer iterations for speed
#' fit <- fit(bhf, oregon_sample, iter = 100, burn_in = 50)
#' check(fit)
#'}
#' @export
check <- function(
  fit,
  stat = c(ecdf = ecdf),
  draws = 50,
  trace_plots = FALSE,
  two_stage_stat = c(proportion_positive = prop_positive),
  join_two_stage_stat = c(joined_ecdf = ecdf),
  ...
) {

  # was an argument, removed for now because it seems unnecessary
  include_base_pp_check <- TRUE

  validate_check_inputs(
    fit = fit,
    draws = draws,
    include_base_pp_check = include_base_pp_check,
    trace_plots = trace_plots
  )

  stat <- prepare_check_stats(stat = stat, argument = "stat")
  two_stage_stat <- prepare_check_stats(
    stat = two_stage_stat, argument = "two_stage_stat"
  )

  join_two_stage_stat <- prepare_check_stats(
    stat = join_two_stage_stat,
    argument = "join_two_stage_stat"
  )

  has_second_stage <- !is.null(fit$second_stage_fit)

  ret <- list(
    pp_checks = list(response = list(), second_stage = NULL, joined = NULL),
    convergence = list(response = list(), second_stage = NULL)#,
#    params = list(
#      draws = draws,
#      include_base_pp_check = include_base_pp_check,
#      trace_plots = trace_plots
#    )
  )

  ret$pp_checks$response <- build_pp_checks(
    fit = fit,
    draws = draws,
    stat = stat,
    include_base_pp_check = include_base_pp_check
  )

  ret$convergence$response <- build_convergence_checks(
    fit = fit,
    trace_plots = trace_plots
  )

  if (has_second_stage) {
    ret$pp_checks$second_stage <- build_pp_checks(
      fit = fit$second_stage_fit,
      draws = draws,
      stat = two_stage_stat,
      include_base_pp_check = FALSE
    )

    if (!is.null(join_two_stage_stat)) {
      ret$pp_checks$joined <- build_pp_checks(
        fit = fit,
        draws = draws,
        stat = join_two_stage_stat,
        include_base_pp_check = FALSE
      )
    }

    ret$convergence$second_stage <- build_convergence_checks(
      fit = fit$second_stage_fit,
      trace_plots = trace_plots
    )
  }

  return(
    structure(ret, class = "basal_check")
  )
}
