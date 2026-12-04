library(data.table)
library(ggplot2)

# Logistic model of probability of tree fall:
# logit(p) = alpha + beta*species + delta*DBH + theta*BA + iota*harvest + lambda*(DBH*harvest) + error
# Fixed conditions: conifer (beta = 1.151), with harvesting (iota, lambda active), BA = 25 m2/ha

beta   <- 1.151    # conifer
delta  <- -0.016   # DBH
theta  <- -0.026   # BA
iota   <- 3.389    # harvesting
lambda <- -0.084   # DBH x harvesting
err    <- 0.465    # plot-level error term
BA     <- 25
harvest <- 1

alphas <- c(-100, -10, -0.805, 10, 100)
dbh <- seq(0, 60, length.out = 200)

fall_dt <- rbindlist(lapply(alphas, function(a) {
  logit_p <- a + beta + delta * dbh + theta * BA + iota * harvest +
    lambda * (dbh * harvest) + err
  data.table(DBH = dbh, alpha = a, prob = plogis(logit_p))
}))

fall_dt[, alpha := factor(alpha, levels = alphas)]

ggplot(fall_dt, aes(x = DBH, y = prob, colour = alpha)) +
  geom_line(linewidth = 1) +
  labs(
    x = "DBH (cm)",
    y = "Probability of tree fall",
    colour = expression(alpha)
  ) +
  theme_minimal(base_size = 14)
