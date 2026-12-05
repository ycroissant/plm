## Weighted fixed effects (within) models must match lm() with dummies and the
## same weights: the within transformation takes deviations from weighted
## means (GH issue #5). Weights vary within individuals here; with weights
## constant within individuals, weighted and unweighted means coincide.
library(plm)
data("Grunfeld", package = "plm")
set.seed(1)
Grunfeld$w <- runif(nrow(Grunfeld), 0.5, 2)
set.seed(42)
Grunfeld_unbal <- Grunfeld[-sample(nrow(Grunfeld), 23), ]

for(d in list(Grunfeld, Grunfeld_unbal)) {
  pdf <- pdata.frame(d, index = c("firm", "year"))
  ## one-way individual
  plm_id <- plm(inv ~ value + capital, data = d, model = "within", weights = w)
  lm_id  <- lm(inv ~ value + capital + factor(firm), data = d, weights = w)
  stopifnot(isTRUE(all.equal(coef(plm_id), coef(lm_id)[2:3])))
  stopifnot(isTRUE(all.equal(vcov(plm_id), vcov(lm_id)[2:3, 2:3])))
  cf <- coef(lm_id)
  stopifnot(isTRUE(all.equal(as.numeric(fixef(plm_id)), as.numeric(cf[1] + c(0, cf[-(1:3)])))))
  stopifnot(isTRUE(all.equal(as.numeric(attr(fixef(plm_id, type = "dfirst"), "se")),
                             as.numeric(coef(summary(lm_id))[-(1:3), 2]))))
  stopifnot(isTRUE(all.equal(as.numeric(predict(plm_id, newdata = pdf)), as.numeric(fitted(lm_id)))))
  ## one-way time
  plm_ti <- plm(inv ~ value + capital, data = d, model = "within", effect = "time", weights = w)
  lm_ti  <- lm(inv ~ value + capital + factor(year), data = d, weights = w)
  stopifnot(isTRUE(all.equal(coef(plm_ti), coef(lm_ti)[2:3])))
  cf <- coef(lm_ti)
  stopifnot(isTRUE(all.equal(as.numeric(fixef(plm_ti)), as.numeric(cf[1] + c(0, cf[-(1:3)])))))
  ## two-ways
  plm_tw <- plm(inv ~ value + capital, data = d, model = "within", effect = "twoways", weights = w)
  lm_tw  <- lm(inv ~ value + capital + factor(firm) + factor(year), data = d, weights = w)
  stopifnot(isTRUE(all.equal(coef(plm_tw), coef(lm_tw)[2:3])))
  stopifnot(isTRUE(all.equal(vcov(plm_tw), vcov(lm_tw)[2:3, 2:3])))
  Xb <- as.vector(as.matrix(d[ , c("value", "capital")]) %*% coef(lm_tw)[2:3])
  stopifnot(isTRUE(all.equal(as.numeric(fixef(plm_tw, effect = "twoways")), as.numeric(fitted(lm_tw)) - Xb)))
  stopifnot(isTRUE(all.equal(as.numeric(predict(plm_tw, newdata = pdf)), as.numeric(fitted(lm_tw)))))
}

## unit weights and rescaled weights do not change the estimates
fe    <- plm(inv ~ value + capital, data = Grunfeld, model = "within")
fe_w1 <- plm(inv ~ value + capital, data = Grunfeld, model = "within", weights = rep(1, 200))
stopifnot(isTRUE(all.equal(coef(fe), coef(fe_w1))))
fe_w  <- plm(inv ~ value + capital, data = Grunfeld, model = "within", weights = w)
fe_w3 <- plm(inv ~ value + capital, data = Grunfeld, model = "within", weights = 3 * w)
stopifnot(isTRUE(all.equal(coef(fe_w), coef(fe_w3))))

## zero weights: same coefficients and effects as dropping the rows
Grunfeld0 <- Grunfeld
Grunfeld0$w[c(3, 77)] <- 0
fe_0 <- plm(inv ~ value + capital, data = Grunfeld0, model = "within", weights = w)
fe_d <- plm(inv ~ value + capital, data = Grunfeld[-c(3, 77), ], model = "within", weights = w)
stopifnot(isTRUE(all.equal(coef(fe_0), coef(fe_d))))
stopifnot(isTRUE(all.equal(fixef(fe_0), fixef(fe_d), check.attributes = FALSE)))

## Zero-weight rows contribute neither observations nor fixed-effect rank.
for (effect in c("individual", "time", "twoways")) {
  d <- head(Grunfeld, 80)
  d$w <- rep(c(0, 0, 1, 2, 3), length.out = nrow(d))
  fit <- plm(inv ~ value + capital, d, weights = w, effect = effect)
  indicators <- switch(effect, individual = "factor(firm)", time = "factor(year)",
                       twoways = c("factor(firm)", "factor(year)"))
  ref <- lm(reformulate(c("value", "capital", indicators), "inv"), d, weights = w)
  keep <- d$w > 0
  stopifnot(df.residual(fit) == df.residual(ref),
            isTRUE(all.equal(vcov(fit), vcov(ref)[2:3, 2:3])),
            isTRUE(all.equal(as.numeric(predict(fit))[keep], as.numeric(fitted(ref))[keep])))
}
stopifnot(isTRUE(all.equal(as.numeric(predict(fe_w)), as.numeric(predict(fe_w, newdata = pdata.frame(Grunfeld))))))

## The positive-weight observations form two disconnected panels. Cross-panel
## fixed effects cannot be estimated from either block.
d <- expand.grid(year = 1:6, firm = 1:6)
set.seed(11)
d$x <- rnorm(nrow(d))
d$y <- rnorm(nrow(d))
d$w <- as.numeric((d$firm <= 3) == (d$year <= 3))
fit <- plm(y ~ x, d, index = c("firm", "year"), weights = w, effect = "twoways")
ref <- lm(y ~ x + factor(firm) + factor(year), d, weights = w)
positive <- d$w > 0
stopifnot(df.residual(fit) == df.residual(ref),
          isTRUE(all.equal(unname(vcov(fit)[1,1]), unname(vcov(ref)["x","x"]))),
          isTRUE(all.equal(as.numeric(predict(fit))[positive], fitted(ref)[positive], check.attributes = FALSE)),
          all(is.na(predict(fit)[!positive])),
          all(is.na(predict(fit, newdata = pdata.frame(d, index = c("firm", "year")))[!positive])))
