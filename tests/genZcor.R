library(geepack)

set.seed(88)
dat <- data.frame(id = rep(seq_len(30), each = 2), wave = rep(1:2, 30))
dat$y <- 2 * dat$wave + rep(rnorm(30), each = 2) + rnorm(nrow(dat))
dat <- dat[-c(2, 7), ]

clusz <- table(dat$id)
zcor <- genZcor(clusz, dat$wave, 4)
stopifnot(identical(dim(zcor), c(sum(clusz == 2), 1L)),
          identical(colnames(zcor), "alpha.1:2"), all(zcor == 1))

# Two observations per cluster admit only one correlation parameter.
fit <- geeglm(y ~ wave, id = id, waves = wave, data = dat,
              corstr = "unstructured")
reference <- geeglm(y ~ wave, id = id, waves = wave, data = dat,
                    corstr = "exchangeable")
stopifnot(isTRUE(all.equal(coef(fit), coef(reference))),
          isTRUE(all.equal(vcov(fit), vcov(reference))),
          isTRUE(all.equal(unname(fit$geese$alpha),
                           unname(reference$geese$alpha))))
