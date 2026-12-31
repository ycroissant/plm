library(plm)
data("Grunfeld", package = "plm")

## rows keep their order (and match the index), dummies are numeric
d <- Grunfeld[c(1:3, 21:23), ]
res <- make.dummies(d, col = "year")
stopifnot(identical(res$inv, d$inv),
          identical(res$firm, d$firm),
          identical(res$year1936, c(0, 1, 0, 0, 1, 0)))

pd <- pdata.frame(d)
pres <- make.dummies(pd, col = "year")
stopifnot(identical(as.numeric(pres$inv), d$inv),
          identical(index(pres), index(pd)),
          identical(as.character(pres$year), as.character(index(pres)$year)),
          identical(as.numeric(pres$year1936), c(0, 1, 0, 0, 1, 0)))
