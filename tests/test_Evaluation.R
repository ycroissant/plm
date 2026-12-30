library(plm)
## testing whether parameters in variables work (bug by Ulrich Morawtz)
data("Produc", package="plm")
estimation_method <- "within"
estimation_effect <- "individual"
zz <- plm(log(gsp)~log(pcap)+log(pc)+log(emp)+unemp,
          data=Produc, 
          index=c("state","year"),
          model=estimation_method, 
          effect=estimation_effect
          )
print(summary(zz))

## formula methods of phtest and pFtest, called from inside a function: both
## models must use the caller's formula and data
data("Grunfeld", package = "plm")
decoy <- Grunfeld[Grunfeld$firm <= 5, ] # same name as the local data below
f <- function(decoy) {
  fm <- inv ~ value + capital
  list(phtest(fm, data = decoy)$statistic, pFtest(fm, data = decoy)$statistic)
}
res <- f(Grunfeld)
stopifnot(all.equal(res[[1L]], phtest(inv ~ value + capital, data = Grunfeld)$statistic),
          all.equal(res[[2L]], pFtest(inv ~ value + capital, data = Grunfeld)$statistic))
