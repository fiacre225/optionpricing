#' Black-Scholes (no dividends)
#'
#' @details
#' - `T`: time to maturity in **years** (e.g. 6 months -> 0.5).
#' - `r`: annual continuously compounded risk-free rate.
#' - `sigma`: annual implied volatility as a decimal (e.g. 0.2 for 20 percent).
#' - **Vega**: derivative w.r.t. `sigma`; `vega_1pct` is the price change for +1 vol point (+0.01).
#' - **Theta**: `theta` is w.r.t. calendar time (per year); `theta_per_day` = `theta / 365`.
#' - **Rho**: derivative w.r.t. `r`; `rho_1pct` for +1 rate point (+0.01).
#'
#' @name black_scholes
NULL

#' @rdname black_scholes
#' @param S,K,r,sigma,T Model parameters (see Details).
#' @return Numeric scalars `d1` and `d2`.
#' @export
bs_d1 <- function(S, K, r, sigma, T) {
  .bs_check_inputs(S, K, r, sigma, T, allow_t0 = TRUE)
  if (T <= 0 || sigma <= 0) {
    return(NA_real_)
  }
  (log(S / K) + (r + sigma^2 / 2) * T) / (sigma * sqrt(T))
}

#' @rdname black_scholes
#' @export
bs_d2 <- function(S, K, r, sigma, T) {
  d1 <- bs_d1(S, K, r, sigma, T)
  if (is.na(d1)) {
    return(NA_real_)
  }
  d1 - sigma * sqrt(T)
}

#' @rdname black_scholes
#' @export
bs_call_price <- function(S, K, r, sigma, T) {
  .bs_price(S, K, r, sigma, T, call = TRUE)
}

#' @rdname black_scholes
#' @export
bs_put_price <- function(S, K, r, sigma, T) {
  .bs_price(S, K, r, sigma, T, call = FALSE)
}

#' @rdname black_scholes
#' @param type `"call"` or `"put"`.
#' @return List with `delta`, `gamma`, `vega`, `vega_1pct`, `theta`, `theta_per_day`,
#'   `rho`, `rho_1pct`.
#' @export
bs_greeks <- function(S, K, r, sigma, T, type = c("call", "put")) {
  type <- match.arg(type)
  .bs_check_inputs(S, K, r, sigma, T, allow_t0 = TRUE)
  if (T <= 0) {
    return(.bs_greeks_intrinsic(S, K, type))
  }
  if (sigma <= 0) {
    return(.bs_greeks_deterministic(S, K, r, T, type))
  }

  d1 <- bs_d1(S, K, r, sigma, T)
  d2 <- bs_d2(S, K, r, sigma, T)
  sqrtT <- sqrt(T)
  disc <- exp(-r * T)
  phi_d1 <- stats::dnorm(d1)

  gamma <- phi_d1 / (S * sigma * sqrtT)
  vega <- S * phi_d1 * sqrtT

  if (type == "call") {
    delta <- stats::pnorm(d1)
    theta <- -(S * phi_d1 * sigma) / (2 * sqrtT) - r * K * disc * stats::pnorm(d2)
    rho <- K * T * disc * stats::pnorm(d2)
  } else {
    delta <- stats::pnorm(d1) - 1
    theta <- -(S * phi_d1 * sigma) / (2 * sqrtT) + r * K * disc * stats::pnorm(-d2)
    rho <- -K * T * disc * stats::pnorm(-d2)
  }

  list(
    delta = delta,
    gamma = gamma,
    vega = vega,
    vega_1pct = vega * 0.01,
    theta = theta,
    theta_per_day = theta / 365,
    rho = rho,
    rho_1pct = rho * 0.01
  )
}

#' @rdname black_scholes
#' @return List with `price`, `greeks`, and `type`.
#' @export
bs_price_and_greeks <- function(S, K, r, sigma, T, type = c("call", "put")) {
  type <- match.arg(type)
  price <- if (type == "call") {
    bs_call_price(S, K, r, sigma, T)
  } else {
    bs_put_price(S, K, r, sigma, T)
  }
  g <- bs_greeks(S, K, r, sigma, T, type = type)
  list(price = price, greeks = g, type = type)
}

.bs_check_inputs <- function(S, K, r, sigma, T, allow_t0 = FALSE) {
  if (length(S) != 1L || length(K) != 1L || length(r) != 1L ||
    length(sigma) != 1L || length(T) != 1L) {
    stop("S, K, r, sigma, and T must be scalars.", call. = FALSE)
  }
  if (!is.numeric(S) || !is.numeric(K) || !is.numeric(r) ||
    !is.numeric(sigma) || !is.numeric(T)) {
    stop("All parameters must be numeric.", call. = FALSE)
  }
  if (is.na(S) || is.na(K) || is.na(r) || is.na(sigma) || is.na(T)) {
    stop("NA values are not allowed in parameters.", call. = FALSE)
  }
  if (S <= 0 || K <= 0) {
    stop("S and K must be strictly positive.", call. = FALSE)
  }
  if (T < 0 || (!allow_t0 && T == 0)) {
    stop("T must be non-negative.", call. = FALSE)
  }
  if (sigma < 0) {
    stop("sigma cannot be negative.", call. = FALSE)
  }
  invisible(TRUE)
}

.bs_price <- function(S, K, r, sigma, T, call) {
  .bs_check_inputs(S, K, r, sigma, T, allow_t0 = TRUE)
  if (T <= 0) {
    return(.bs_intrinsic(S, K, r, T, call))
  }
  if (sigma <= 0) {
    fwd <- S - K * exp(-r * T)
    if (call) {
      return(max(fwd, 0))
    } else {
      return(max(-fwd, 0))
    }
  }

  d1 <- bs_d1(S, K, r, sigma, T)
  d2 <- bs_d2(S, K, r, sigma, T)
  disc <- exp(-r * T)
  if (call) {
    S * stats::pnorm(d1) - K * disc * stats::pnorm(d2)
  } else {
    K * disc * stats::pnorm(-d2) - S * stats::pnorm(-d1)
  }
}

.bs_intrinsic <- function(S, K, r, T, call) {
  if (T > 0) {
    stop("internal: T must be 0", call. = FALSE)
  }
  if (call) {
    return(max(S - K, 0))
  }
  max(K - S, 0)
}

.bs_greeks_intrinsic <- function(S, K, type) {
  if (type == "call") {
    delta <- if (S > K) 1 else if (S < K) 0 else NA_real_
  } else {
    delta <- if (S > K) 0 else if (S < K) -1 else NA_real_
  }
  list(
    delta = delta,
    gamma = 0,
    vega = 0,
    vega_1pct = 0,
    theta = 0,
    theta_per_day = 0,
    rho = 0,
    rho_1pct = 0
  )
}

.bs_greeks_deterministic <- function(S, K, r, T, type) {
  fwd <- S - K * exp(-r * T)
  if (type == "call") {
    itm <- fwd > 0
    delta <- if (itm) 1 else if (fwd < 0) 0 else NA_real_
  } else {
    fwd_p <- K * exp(-r * T) - S
    itm <- fwd_p > 0
    delta <- if (itm) -1 else if (fwd_p < 0) 0 else NA_real_
  }
  list(
    delta = delta,
    gamma = 0,
    vega = 0,
    vega_1pct = 0,
    theta = 0,
    theta_per_day = 0,
    rho = 0,
    rho_1pct = 0
  )
}
