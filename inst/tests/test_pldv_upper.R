# test file for fix #83 of bug https://github.com/ycroissant/plm/issues/60
# bug was introduced 05 August 2021/plm 2-4-3 by a simply typo in commit c82581e

library(plm)

if (requireNamespace("statmod", quietly = TRUE)) {
  set.seed(3)
  id <- rep(1:20, each = 5)
  time <- rep(1:5, 20)
  x <- 0.4 * time + rnorm(length(time))
  y <- 2 + 0.6 * x + rnorm(20, sd = 1.5)[id] + rnorm(length(time))
  panel <- data.frame(id, time, x, y)
  X <- model.matrix(~ x, data = panel)
  nodes <- statmod::gauss.quad(32, kind = "hermite")
  start <- c(1.5, 0.5, 1, 1.4)

  for (lower in c(-Inf, 0)) {
    panel$y <- pmax(lower, pmin(4, y))
    objective <- function(par) {
      plm:::lnl.tobit(par, panel$y, X, id, lower = lower, upper = 4,
                      model = "random", rn = nodes)
    }
    gradient <- colSums(attr(objective(start), "gradient"))
    numerical <- maxLik::numericGradient(objective, start)
    stopifnot(isTRUE(all.equal(gradient, as.numeric(numerical),
                               tolerance = 1e-6)))

    fit <- pldv(y ~ x, data = panel, index = c("id", "time"),
                model = "random", lower = lower, upper = 4,
                method = "bfgs", R = 32)
    stopifnot(all(is.finite(coef(fit))), is.finite(logLik(fit)))
  }
}
