# Six interior first-order conditions with one constant physical cost per plant.
# The second product has log-linear demand with the same local derivative
# as the corresponding linear market.
cournot_benchmark <- function(mixed = FALSE) {
  p <- c(6, 7)
  cost <- c(1.23456789012, 2.123456789, 3.234567891)
  r <- matrix(c(1, .9, .8, .85, .95, 1), 3, 2)
  slope <- c(-1, -1.5)
  q <- sweep(sweep(cost / r, 2, p, "-"), 2, slope, "/")
  margin <- 1 - cost / sweep(r, 2, p, "*")
  args <- list(prices = p, quantities = q, margins = margin,
               owner = c("A", "B", "C"), cost = rep("constant", 3),
               tariffPre = 1 - r, demand = c("linear", if (mixed) "log" else "linear"))
  if (mixed) slope[2] <- slope[2] * sum(q[, 2]) / p[2]
  list(args = args, cost = cost, slope = slope)
}
