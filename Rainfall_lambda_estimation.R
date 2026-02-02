#	Rainfall example (estimation of lambda)

x <- c(0.77, 1.74, 0.81, 1.20, 1.95, 1.20, 0.47, 1.43, 3.37, 2.20, 3.00, 3.09, 1.51, 2.10, 0.52, 1.62, 1.31, 0.32, 0.59, 0.81, 2.81, 1.87, 1.18, 1.35, 4.75, 2.48, 0.96, 1.89, 0.90, 2.05)

n <- length(x)

x_sorted <- sort(x)

#	Build a list of all quantiles and respective depth 

q <- 1/2 
d <- (n + 1) / 2   # depth for quantile q=1/2

q_list <- c()
d_list <- c()

repeat {
  q_list <- c(q_list, q)
  d_list <- c(d_list, d)

  if (q <= 1/64) break

  d <- (1 + floor(d)) / 2
  q <- q / 2
}

#	Create e vector for y_q and compute y_q for each q

y_q <- numeric(length(d_list))

for (i in seq_along(d_list)) {
  di <- d_list[i]
  fi <- floor(di)

  if (abs(di - fi) < 1e-12) {
    y_q[i] <- x_sorted[fi]
  } else {
    y_q[i] <- (x_sorted[fi] + x_sorted[fi + 1]) / 2
  }
}

#   Same for y_q-1

y_1_minus_q <- numeric(length(d_list))

for (i in seq_along(d_list)) {
  di <- d_list[i]
  dj <- (n + 1) - di
  fj <- floor(dj)

  if (abs(dj - fj) < 1e-12) {
    y_1_minus_q[i] <- x_sorted[fj]
  } else {
    y_1_minus_q[i] <- (x_sorted[fj] + x_sorted[fj + 1]) / 2
  }
}

#   Next we compute the midsummary

midsummary <- (y_q + y_1_minus_q) / 2

#   Next we compute (2.3) and (2.4) from Emerson&Stoto

M <- (x_sorted[n/2] + x_sorted[n/2 + 1]) / 2   #median

MidSum_M <- midsummary - M
SquaredSum <- ((y_1_minus_q - M)^2 + (M - y_q)^2) / (4 * M)

#   Finally we compute the estimate of lambda

lambda <- numeric(length(y_q))

for (i in seq_along(MidSum_M)) {
  if (SquaredSum[i] != 0) {
    lambda[i] <- 1 - MidSum_M[i] / SquaredSum[i]
  } else {
    lambda[i] <- NA
  }
}

#	Median / estimate lambda

lambda_m <- median(lambda[q_list < 0.5], na.rm = TRUE)

#	generalized mean

if (abs(lambda_m) < 1e-12) {
  gen_mean <- exp(mean(log(x)))
} else {
  gen_mean <- (mean(x^lambda_m))^(1 / lambda_m)
}

# relative dispersion psi(X, lambda_m)

if (abs(lambda_m) < 1e-12) {
  rel_disp <- 0.5 * mean((log(x) - log(gen_mean))^2)
} else {
  r <- x / gen_mean
  rel_disp <- (1 / (lambda_m * n)) * sum((r^lambda_m) * log(r))
}

cv <- sd(x) / mean(x)

#	output results

cat("lambda =", lambda_m, "\n")
cat("gen_mean   =", gen_mean, "\n")
cat("psi        =", rel_disp, "\n")
cat("CV         =", cv, "\n")

