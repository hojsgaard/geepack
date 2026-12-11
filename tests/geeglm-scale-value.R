library(geepack)

d <- data.frame(
  id = rep(1:4, each = 3),
  x = rep(1:3, 4),
  y = c(1, 2.1, 3.2, 2, 2.5, 4.1, 2.2, 3.3, 4.4, 1, 3.2, 3.7)
)
fit <- geeglm(y ~ x, data = d, id = id, scale.fix = FALSE)
fit_explicit <- update(fit, scale.value = 1.5)
stopifnot(identical(coef(fit_explicit), coef(fit)))
stopifnot(identical(fit_explicit$geese$gamma, fit$geese$gamma))
stopifnot(identical(getCall(fit_explicit)$scale.value, 1.5))
