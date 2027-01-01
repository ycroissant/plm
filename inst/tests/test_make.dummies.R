library(plm)

## the column of the reference level marks the rows of that level
x <- factor(c("a", "b", "c"))
for (b in 1:3) {
  dum <- make.dummies(x, base = b)
  stopifnot(all(dum == diag(3)[ , c(b, (1:3)[-b])]),
            identical(colnames(dum), levels(x)[c(b, (1:3)[-b])]))
}
