#' @title Calculate Stochastic Threshold
#'
#' @description
#' Calculates point estimates for the stochastic threshold.
#'
#' @details
#' Given a data.frame with observed values for the dependent variable
#' (column 'Dep') and explanatory values (column 'Exp') point estimates
#' corresponding to a risk level of \code{p_dropout} are calculated
#' using logistic regression: \code{glm(Dep~Exp, family=binomial("logit")}.
#' A conservative estimate is calculated from \code{pred_int} and is
#' \code{NA} if the upper risk bound does not stay below the specified risk
#' through the upper end of the observed range. Both thresholds are
#' \code{NA} when the data do not support a decreasing dropout curve.
#' In addition the model parameters B0 (intercept) and B1 (slope),
#' Hosmer-Lemeshow test statistic (p-value), and the number of observed
#' and dropped out alleles is returned.
#'
#' @param data data.frame with dependent and explanatory values in columns named 'Dep' and 'Exp'.
#' @param log_model logical indicating if data should be log transformed. Default=FALSE.
#' @param p_dropout accepted dropout risk, a number in [0, 1]. Default=0.01.
#' @param pred_int prediction interval, a number in [0, 1]. Default=0.95.
#' @param debug logical indicating printing debug information.
#'
#' @return vector with named parameters
#'
#' @export
#'
#' @importFrom utils str
#' @importFrom stats glm binomial fitted predict plogis qnorm
#'
#' @seealso \code{\link{calculateDropout}}, \code{\link{calculateAllT}},
#'  \code{\link{modelDropout_gui}}, \code{\link{plotDropout_gui}}


calculate_t <- function(data, log_model = FALSE, p_dropout = 0.01, pred_int = 0.95, debug = FALSE) {
  fit_dropout_threshold(data, log_model, p_dropout, pred_int, debug)$estimates
}

fit_dropout_threshold <- function(data, log_model, p_dropout, pred_int, debug = FALSE,
                                  include_predictions = FALSE) {
  message("Calculate point estimate for stochastic threshold.")

  # CHECK DATA ----------------------------------------------------------------

  # Check dataset columns.
  if (!"Dep" %in% names(data)) {
    stop("'data' must contain a column 'Dep'.",
      call. = TRUE
    )
  }

  if (!"Exp" %in% names(data)) {
    stop("'data' must contain a column 'Exp'.",
      call. = TRUE
    )
  }

  # Check logical arguments.
  if (!is.logical(log_model) || length(log_model) != 1L || is.na(log_model)) {
    stop("'log_model' must be TRUE or FALSE.")
  }

  # Check numeric arguments.
  if (length(p_dropout) != 1) {
    stop("'p_dropout' must be of length 1.", call. = TRUE)
  }
  if (length(pred_int) != 1) {
    stop("'pred_int' must be of length 1.", call. = TRUE)
  }

  # Check numeric arguments.
  if (!is.numeric(p_dropout)) {
    stop("'p_dropout' must be numeric.", call. = TRUE)
  }
  if (!is.numeric(pred_int)) {
    stop("'pred_int' must be numeric.", call. = TRUE)
  }

  # Check numeric arguments.
  if (!is.finite(p_dropout) || p_dropout < 0 || p_dropout > 1) {
    stop("'p_dropout' must be numeric [0,1].", call. = TRUE)
  }
  if (!is.finite(pred_int) || pred_int < 0 || pred_int > 1) {
    stop("'pred_int' must be numeric [0,1].", call. = TRUE)
  }

  pred_int_alpha <- 1 - pred_int
  if (debug) {
    print("data")
    print(str(data))
    print("log_model")
    print(log_model)
    print("p_dropout")
    print(p_dropout)
    print("pred_int")
    print(pred_int)
    print("pred_int_alpha")
    print(pred_int_alpha)
  }

  # PREPARE -------------------------------------------------------------------

  # Check if numeric data.
  if (!is.numeric(data$Dep)) {
    message("Dependent variable converted to numeric.")
    data$Dep <- if (is.logical(data$Dep)) as.numeric(data$Dep) else as.numeric(as.character(data$Dep))
  }

  # Check if numeric data.
  if (!is.numeric(data$Exp)) {
    message("Exploratory variable converted to numeric.")
    data$Exp <- as.numeric(as.character(data$Exp))
  }

  if (any(!is.na(data$Dep) & !data$Dep %in% c(0, 1))) {
    stop("'Dep' must contain binary dropout observations (0 or 1).", call. = FALSE)
  }
  usable <- !is.na(data$Dep) & is.finite(data$Exp) & (if (log_model) data$Exp > 0 else TRUE)
  data <- data[usable, , drop = FALSE]
  n_drop <- sum(data$Dep == 1)
  n_obs <- sum(data$Dep == 0)
  res <- c(T = NA_real_, Tc = NA_real_, p = NA_real_, B0 = NA_real_, B1 = NA_real_,
           obs = n_obs, drop = n_drop)
  result <- list(estimates = res, observations = data, predictions = NULL, model = NULL)
  if (n_drop == 0L || n_obs == 0L || length(unique(data$Exp)) < 2L) {
    message("Threshold unavailable. The fit needs both outcomes and variable peak heights.")
    return(result)
  }

  observed_range <- range(data$Exp)
  message("Observations (explanatory variable) n=", nrow(data))
  message("Observed values min=", observed_range[1L], " and max=", observed_range[2L])
  message("Observations with dropout n=", n_drop)
  message("Observations without dropout n=", n_obs)

  # Convert to log values.
  if (log_model) {
    data$Exp <- log(data$Exp)
  }

  # Perform logistic regression on the selected column.
  dropoutModel <- glm(Dep ~ Exp, family = binomial("logit"), data = data)
  coefficients <- stats::coef(dropoutModel)
  b0 <- coefficients[[1L]]
  b1 <- coefficients[[2L]]
  res[c("B0", "B1")] <- c(b0, b1)
  result$estimates <- res
  if (!dropoutModel$converged || any(!is.finite(coefficients))) {
    message("Threshold unavailable. The logistic fit did not yield finite, converged coefficients.")
    return(result)
  }
  decreasing <- b1 * diff(range(data$Exp)) < -sqrt(.Machine$double.eps)
  if (!decreasing) {
    message("Threshold unavailable. The fitted dropout risk must decrease with peak height.")
    if (!include_predictions) return(result)
  }

  hos <- tryCatch(
    ResourceSelection::hoslem.test(dropoutModel$y, fitted(dropoutModel))$p.value,
    error = function(e) NA_real_
  )
  res["p"] <- hos

  # Use the existing 1 RFU grid and include the actual upper bound.
  xplot <- unique(c(seq(observed_range[1L], observed_range[2L]), observed_range[2L]))
  prediction <- predict(dropoutModel,
    data.frame(Exp = if (log_model) log(xplot) else xplot), type = "link", se.fit = TRUE
  )
  if (decreasing) {
    point <- (stats::qlogis(p_dropout) - b0) / b1
    if (log_model) point <- exp(point)
    if (p_dropout > 0 && p_dropout < 1 && is.finite(point) && point >= 0) res["T"] <- point
    upper_risk <- plogis(prediction$fit + qnorm(1 - pred_int_alpha) * prediction$se.fit)
    unsafe <- which(is.na(upper_risk) | upper_risk >= p_dropout)
    res["Tc"] <- xplot[max(c(0L, unsafe)) + 1L]
  }
  if (include_predictions) {
    interval <- qnorm(1 - pred_int_alpha / 2) * prediction$se.fit
    result$model <- dropoutModel
    result$predictions <- data.frame(
      Exp = xplot, Prob = plogis(prediction$fit),
      ylower = plogis(prediction$fit - interval), yupper = plogis(prediction$fit + interval)
    )
  }
  result$estimates <- res
  result
}
