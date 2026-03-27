test_that("put-call parity", {
  S <- 100
  K <- 105
  r <- 0.04
  sigma <- 0.25
  T <- 1.2
  lhs <- bs_call_price(S, K, r, sigma, T) - bs_put_price(S, K, r, sigma, T)
  rhs <- S - K * exp(-r * T)
  expect_equal(lhs, rhs, tolerance = 1e-10)
})

test_that("prix call / put ATM alignés avec référence numérique", {
  S <- 100
  K <- 100
  r <- 0.05
  sigma <- 0.2
  T <- 1
  # Référence : calcul direct équivalent
  d1 <- (log(S / K) + (r + sigma^2 / 2) * T) / (sigma * sqrt(T))
  d2 <- d1 - sigma * sqrt(T)
  c_ref <- S * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
  p_ref <- K * exp(-r * T) * pnorm(-d2) - S * pnorm(-d1)
  expect_equal(bs_call_price(S, K, r, sigma, T), c_ref, tolerance = 1e-12)
  expect_equal(bs_put_price(S, K, r, sigma, T), p_ref, tolerance = 1e-12)
})

test_that("Greeks call : delta = N(d1), gamma et vega > 0", {
  S <- 100
  K <- 100
  r <- 0.05
  sigma <- 0.2
  T <- 1
  g <- bs_greeks(S, K, r, sigma, T, "call")
  d1 <- bs_d1(S, K, r, sigma, T)
  expect_equal(g$delta, stats::pnorm(d1), tolerance = 1e-12)
  expect_true(g$gamma > 0)
  expect_true(g$vega > 0)
})

test_that("sigma = 0 : call ITM vaut forward positif", {
  S <- 110
  K <- 100
  r <- 0.05
  T <- 1
  fwd <- S - K * exp(-r * T)
  expect_equal(bs_call_price(S, K, r, 0, T), fwd, tolerance = 1e-12)
  expect_equal(bs_put_price(S, K, r, 0, T), 0, tolerance = 1e-12)
})

test_that("T = 0 : intrinsèque", {
  expect_equal(bs_call_price(102, 100, 0.05, 0.2, 0), 2)
  expect_equal(bs_put_price(98, 100, 0.05, 0.2, 0), 2)
})

test_that("erreurs sur entrées invalides", {
  expect_error(bs_call_price(-1, 100, 0.05, 0.2, 1))
  expect_error(bs_call_price(100, 100, 0.05, -0.1, 1))
  expect_error(bs_call_price(100, 100, 0.05, 0.2, -0.1))
})

test_that("bs_price_and_greeks retourne cohérent", {
  z <- bs_price_and_greeks(100, 100, 0.05, 0.2, 1, "put")
  expect_equal(z$price, bs_put_price(100, 100, 0.05, 0.2, 1))
  expect_equal(z$greeks$delta, bs_greeks(100, 100, 0.05, 0.2, 1, "put")$delta)
})

test_that("vega_1pct = vega * 0.01", {
  g <- bs_greeks(100, 100, 0.05, 0.2, 1, "call")
  expect_equal(g$vega_1pct, g$vega * 0.01)
})

test_that("bs_d1 / bs_d2 retournent NA si T<=0 ou sigma<=0", {
  expect_true(is.na(bs_d1(100, 100, 0.05, 0.2, 0)))
  expect_true(is.na(bs_d1(100, 100, 0.05, 0, 1)))
  expect_true(is.na(bs_d2(100, 100, 0.05, 0.2, 0)))
})

test_that("Greeks put : delta, rho, theta cohérents avec formules", {
  S <- 100
  K <- 100
  r <- 0.05
  sigma <- 0.2
  T <- 1
  g <- bs_greeks(S, K, r, sigma, T, "put")
  d1 <- bs_d1(S, K, r, sigma, T)
  d2 <- bs_d2(S, K, r, sigma, T)
  disc <- exp(-r * T)
  expect_equal(g$delta, stats::pnorm(d1) - 1, tolerance = 1e-12)
  expect_equal(g$rho, -K * T * disc * stats::pnorm(-d2), tolerance = 1e-10)
  phi_d1 <- stats::dnorm(d1)
  theta_ref <- -(S * phi_d1 * sigma) / (2 * sqrt(T)) + r * K * disc * stats::pnorm(-d2)
  expect_equal(g$theta, theta_ref, tolerance = 1e-10)
  expect_equal(g$rho_1pct, g$rho * 0.01)
})

test_that("T = 0 : greeks intrinsèques call ITM / OTM / ATM", {
  g_itm <- bs_greeks(110, 100, 0.05, 0.2, 0, "call")
  expect_equal(g_itm$delta, 1)
  expect_equal(g_itm$gamma, 0)
  g_otm <- bs_greeks(90, 100, 0.05, 0.2, 0, "call")
  expect_equal(g_otm$delta, 0)
  g_atm <- bs_greeks(100, 100, 0.05, 0.2, 0, "call")
  expect_true(is.na(g_atm$delta))
})

test_that("T = 0 : greeks intrinsèques put", {
  g_itm <- bs_greeks(90, 100, 0.05, 0.2, 0, "put")
  expect_equal(g_itm$delta, -1)
  g_otm <- bs_greeks(110, 100, 0.05, 0.2, 0, "put")
  expect_equal(g_otm$delta, 0)
})

test_that("sigma = 0 : greeks déterministes call", {
  g <- bs_greeks(110, 100, 0.05, 0, 1, "call")
  expect_equal(g$delta, 1)
  expect_equal(g$gamma, 0)
  g_otm <- bs_greeks(90, 100, 0.05, 0, 1, "call")
  expect_equal(g_otm$delta, 0)
})

test_that("sigma = 0 : greeks déterministes put", {
  g <- bs_greeks(90, 100, 0.05, 0, 1, "put")
  expect_equal(g$delta, -1)
  g_otm <- bs_greeks(110, 100, 0.05, 0, 1, "put")
  expect_equal(g_otm$delta, 0)
})

test_that("erreurs scalaires et NA", {
  expect_error(bs_call_price(c(100, 101), 100, 0.05, 0.2, 1))
  expect_error(bs_call_price(100, 100, 0.05, 0.2, NA))
})
