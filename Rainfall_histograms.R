#	Rainfall example (Histograms)

rainfall <- c(0.77, 1.74, 0.81, 1.20, 1.95, 1.20, 0.47, 1.43, 3.37, 2.20, 3.00, 3.09, 1.51, 2.10, 0.52,1.62, 1.31, 0.32, 0.59, 0.81, 2.81, 1.87, 1.18, 1.35, 4.75, 2.48, 0.96, 1.89, 0.90, 2.05)

h <- hist(rainfall, breaks = seq(0, 5, by = 1), plot = FALSE)
relfreq <- h$counts / length(rainfall)

plot(h$mids, relfreq, type = "n",
     xlab = "Rainfall (inches)", ylab = "Relative frequency",
     main = "Original data",
     xlim = range(h$breaks), ylim = c(0, max(relfreq)))

rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], relfreq,
     border = "black", col = "blue")

#Histogram Rainfall data tranformed

rainfall_tr <- c(0.88, 1.32, 0.90, 1.10, 1.40, 1.10, 0.69, 1.20, 1.84, 1.48, 1.73, 1.76, 1.23, 1.45, 0.72, 1.27, 1.14, 0.57, 0.77, 0.90, 1.68, 1.37, 1.09, 1.16, 2.18, 1.57, 0.98, 1.37, 0.95, 1.43)

# histogram with relative frequency
h2 <- hist(rainfall_tr, breaks = seq(0.4, 2.4, by = 0.2), plot = FALSE)
relfreq2 <- h2$counts / length(rainfall_tr)

plot(h2$mids, relfreq2, type = "n",
     xlab = "Rainfall (inches)", ylab = "Relative frequency",
     main = "Transformed data",
     xlim = range(h2$breaks), ylim = c(0, max(relfreq2)))

rect(h2$breaks[-length(h2$breaks)], 0, h2$breaks[-1], relfreq2,
     border = "black", col = "blue")