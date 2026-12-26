# Regression tests for one-step pgmm non-robust vcov, summary, pwaldtest, mtest,
# and one-step Sargan test (issue #84)

library(plm)
data("EmplUK", package = "plm")

# 1) Difference GMM (Arellano/Bond 1991, Table 4 col. a1) vs. Stata [XT] xtabond ex. 1
m_d <- pgmm(log(emp) ~ lag(log(emp), 1:2) + lag(log(wage), 0:1) +
              lag(log(capital), 0:2) + lag(log(output), 0:2) | lag(log(emp), 2:99),
            data = EmplUK, effect = "twoways", model = "onestep")

stopifnot(
  isTRUE(all.equal(unname(sqrt(diag(vcov(m_d)))[1:4]),
                   c(0.1486162, 0.0444365, 0.0657694, 0.1092374),
                   tolerance = 1e-6)),
  isTRUE(all.equal(unname(pwaldtest(m_d, param = "all")$statistic),
                   1757.07345,
                   tolerance = 1e-4)),
  isTRUE(all.equal(unname(sargan(m_d, weights = "onestep")$statistic),
                   65.81805,
                   tolerance = 1e-4)),
  isTRUE(all.equal(unname(summary(m_d, robust = FALSE)$coefficients[1:4, "Std. Error"]),
                   unname(sqrt(diag(vcov(m_d)))[1:4]),
                   tolerance = 1e-12)),
  # Robust mtest and two-steps vcov must remain unchanged
  isTRUE(all.equal(unname(mtest(m_d, 1L, vcov = vcovHC)$statistic),
                   -3.599593,
                   tolerance = 1e-5))
)

# 2) Unit-scale invariance for both difference ("d") and system ("ld") GMM
set.seed(1)
N2 <- 100
T2 <- 7
d <- data.frame(id = rep(1:N2, each = T2), t = rep(1:T2, N2), y = NA_real_)
for (i in seq_len(N2)) {
  mu <- rnorm(1)
  y <- mu
  for (tt in seq_len(T2)) {
    y <- 0.5 * y + mu + rnorm(1)
    d$y[(i - 1L) * T2 + tt] <- y
  }
}
d$y10 <- 10 * d$y
d <- pdata.frame(d, index = c("id", "t"))

for (transf in c("d", "ld")) {
  for (eff in c("individual", "twoways")) {
    for (col in c(FALSE, TRUE)) {
      f1 <- pgmm(y ~ lag(y, 1) | lag(y, 2:99), data = d,
                 effect = eff, model = "onestep",
                 transformation = transf, collapse = col)
      f2 <- pgmm(y10 ~ lag(y10, 1) | lag(y10, 2:99), data = d,
                 effect = eff, model = "onestep",
                 transformation = transf, collapse = col)
      stopifnot(
        isTRUE(all.equal(coef(f1)[1L], coef(f2)[1L], check.attributes = FALSE)),
        isTRUE(all.equal(vcov(f1)[1L, 1L], vcov(f2)[1L, 1L], check.attributes = FALSE)),
        isTRUE(all.equal(pwaldtest(f1, param = "all")$statistic,
                         pwaldtest(f2, param = "all")$statistic)),
        isTRUE(all.equal(mtest(f1, order = 1L)$statistic,
                         mtest(f2, order = 1L)$statistic)),
        isTRUE(all.equal(sargan(f1, weights = "onestep")$statistic,
                         sargan(f2, weights = "onestep")$statistic))
      )
      if (eff == "twoways") {
        stopifnot(
          isTRUE(all.equal(10 * coef(f1)[-1L], coef(f2)[-1L], check.attributes = FALSE)),
          isTRUE(all.equal(100 * vcov(f1)[-1L, -1L], vcov(f2)[-1L, -1L], check.attributes = FALSE))
        )
      }
    }
  }
}

# 3) Two-step models remain unaffected
m_2s <- pgmm(log(emp) ~ lag(log(emp), 1:2) + lag(log(wage), 0:1) +
               lag(log(capital), 0:2) + lag(log(output), 0:2) | lag(log(emp), 2:99),
             data = EmplUK, effect = "twoways", model = "twosteps")
WX <- Reduce("+", mapply(function(w, y) crossprod(w, y[, -1L, drop = FALSE]),
                         m_2s$W, m_2s$model, SIMPLIFY = FALSE))
B2 <- solve(crossprod(WX, t(crossprod(WX, m_2s$A2))))
stopifnot(isTRUE(all.equal(vcov(m_2s), B2, check.attributes = FALSE)))
