#' @title The \code{rstanarm} engine
#' @description
#' The \code{rstanarm} engine allows for fitting standard unit-level models.
#' It allows linear, mixed-effects and BHF models.
#'
#' @return Object of class \code{basal_engine}.
#' @export
engine_rstanarm <- function() {
  engine <- list()
  engine$priority <- 2
  engine$name <- "rstanarm"

  engine$formula_types <- c("formula")
  engine$level <- c("unit")
  engine$model <- c("mixed", "BHF")
  engine$model_stage <- c("single", "zi")

  engine$glm_families <- c(
    "gaussian", "binomial", "exponential", "poisson", "neg_binomial_2"
  )
  engine$logistic_family <- stats::binomial()

  class(engine) <- "basal_engine"
  return(engine)
}

#' Fit a BASAL model Using `rstanarm`
#' @exportS3Method basal::fit_basal_model
#' @noRd
fit_basal_model.rstanarm_spec <- function(
  spec,
  formula,
  data,
  priors,
  family,
  chains,
  iter,
  burn_in,
  seed,
  thin,
  ncores,
  nthreads,
  verbose,
  ...
) {
  model_args <- list(
    formula = formula,
    data = data,
    chains = chains,
    iter = iter,
    thin = thin,
    family = family,
    warmup = burn_in,
    cores = ncores
  )

  names <- names(model_args)
  if (!is.null(priors) && !identical(priors, list())) {
    model_args <- union(model_args, priors)
    names <- c(names, "priors")
    names(model_args) <- names
  }

  if (!is.null(seed)) {
    model_args$seed <- seed
  }

  if (!verbose) {
    model_args$refresh <- 0
  }

  extra_args <- list(...)
  intersect_args <- intersect(names(extra_args), names(model_args))
  if (length(intersect_args) > 0) {
    stop(
      "Overspecified arguments in fit(); extra arguments: ",
      paste(intersect_args, collapse = ", "),
      ". These should be supplied through ?fit()."
    )
  }

  full_model_args <- c(model_args, extra_args)
  if (spec$model_type == "linear") {
    fit_fun = rstanarm::stan_lm
  } else {
    fit_fun = rstanarm::stan_glmer
  }
  raw_model <- suppressMessages(
    do.call(fit_fun, full_model_args)
  )
  return(raw_model)
}
