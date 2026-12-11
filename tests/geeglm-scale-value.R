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

fit_fixed <- update(fit, corstr = "exchangeable",
                    scale.fix = TRUE, scale.value = 1.5)
fit_fixed_default <- update(fit, scale.fix = TRUE)
stopifnot(identical(summary(fit_fixed)$dispersion$Estimate, 1.5))
stopifnot(identical(summary(fit_fixed_default)$dispersion$Estimate, 1))

reference <- geese.fit(model.matrix(y ~ x, d), d$y, d$id, gm = 1.5,
                       corstr = "exchangeable", scale.fix = TRUE)
stopifnot(isTRUE(all.equal(fit_fixed$geese$beta, reference$beta)))
stopifnot(isTRUE(all.equal(fit_fixed$geese$alpha, reference$alpha)))
stopifnot(isTRUE(all.equal(fit_fixed$geese$vbeta.naiv, reference$vbeta.naiv)))

invalid_scale <- tryCatch(
  update(fit, scale.fix = TRUE, scale.value = 0),
  error = conditionMessage
)
stopifnot(identical(
  invalid_scale,
  "scale.value must be a positive finite number when scale.fix is TRUE"
))
