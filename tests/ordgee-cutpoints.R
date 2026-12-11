library(geepack)

# For independent responses, the ordinal estimating equation gives the same
# coefficients as the proportional odds likelihood.
counts <- c(40, 20, 15, 10, 25, 40)
independent <- data.frame(
  y = ordered(rep(rep(1:3, 2), counts)),
  x = rep(rep(0:1, each = 3), counts),
  id = seq_len(sum(counts))
)
reference <- MASS::polr(y ~ x, data = independent,
                        control = list(reltol = 1e-12))
coefficients <- c(-reference$zeta, coef(reference))

# Cross every pair of ordinal responses with frequencies that give exactly
# independent observations within each two-observation cluster.
responses <- rep(1:3, c(4, 2, 1))
pairs <- expand.grid(first = responses, second = responses)
paired <- data.frame(
  y = ordered(as.vector(t(pairs))),
  id = rep(seq_len(nrow(pairs)), each = 2)
)
frequency <- as.numeric(prop.table(table(responses)))

for (rev in c(FALSE, TRUE)) {
  fit <- ordgee(y ~ x, id = id, data = independent, rev = rev)
  expected <- if (rev) -coefficients else coefficients
  stopifnot(
    fit$error == 0,
    isTRUE(all.equal(unname(fit$beta), unname(expected), tolerance = 1e-5))
  )

  # With independence, the covariance of the paired residual products is
  # the Kronecker product of the two indicator covariance matrices.
  indicators <- outer(1:3, 1:2, if (rev) `<=` else `>`)
  means <- drop(crossprod(frequency, indicators))
  centered <- sweep(indicators, 2, means)
  covariance <- crossprod(centered, centered * frequency)
  derivative <- as.vector(outer(means * (1 - means), means * (1 - means)))
  product.covariance <- kronecker(covariance, covariance)
  information <- crossprod(derivative, solve(product.covariance, derivative))
  variance <- 1 / (nrow(pairs) * information)

  fit <- ordgee(y ~ 1, id = id, data = paired,
                corstr = "exchangeable", rev = rev)
  stopifnot(
    fit$error == 0,
    abs(fit$alpha) < 1e-8,
    isTRUE(all.equal(fit$valpha.naiv, variance, tolerance = 1e-8))
  )
}
