#	Simulation study (Plot of the 5 pdfs of the distributions)

eps <- 0.05

mu1 <- 500; sd1 <- sqrt(50)

mu2 <- 500; sd2 <- sqrt(5000)

mu3 <- 400; sd3 <- sqrt(500); a3 <- 400; b3 <- 700

mu4 <- 200; sd4 <- sqrt(500); a4 <- 200; b4 <- 700

mu5 <- 100; sd5 <- sqrt(500); a5 <- 100; b5 <- 700

#	Models 3-5
d_norm_unif <- function(x, mu, sd, a, b, eps) {
  (1 - eps) * dnorm(x, mean = mu, sd = sd) + eps * dunif(x, min = a, max = b)
}

x <- seq(0, 800, length.out = 4000)

d1 <- dnorm(x, mean = mu1, sd = sd1)
d2 <- dnorm(x, mean = mu2, sd = sd2)
d3 <- d_norm_unif(x, mu3, sd3, a3, b3, eps)
d4 <- d_norm_unif(x, mu4, sd4, a4, b4, eps)
d5 <- d_norm_unif(x, mu5, sd5, a5, b5, eps)

ymax <- max(d1, d2, d3, d4, d5)

plot(x, d1, type="l", col="orange",
     ylim=c(0,ymax), xlim=c(0,800),
     xlab="X", ylab="density")

lines(x, d2, col = "red")
lines(x, d3, col = "purple")
lines(x, d4, col = "blue")
lines(x, d5, col = "green")
