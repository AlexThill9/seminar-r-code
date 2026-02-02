# 	Simulation study (lambda, mean, psi, cv)

set.seed(1)

n <- 10000
mu <- 500	     # Change values accordingly
sigma <- sqrt(50)    # for each model


# 	This part simulates models 1 & 2:
##############################################

x <- rnorm(n, mean = mu, sd = sigma)

while (any(x <= 0)) {
  k <- sum(x <= 0)
  x[x <= 0] <- rnorm(k, mean = mu, sd = sigma)
}

##############################################


#	This part simulates models 3-5:
#	(replace the part that simulates models 1 & 2)
#######################################################

# x <- numeric(n)

# idx <- runif(n) < 0.05

# x[!idx] <- rnorm(sum(!idx), mean = mu, sd = sigma)
# while (any(x[!idx] <= 0)) {
  # k <- sum(x[!idx] <= 0)
  # x[!idx & x <= 0] <- rnorm(k, mean = mu, sd = sigma)
# }

# x[idx] <- runif(sum(idx), min = mu, max = 700)   

#######################################################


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

