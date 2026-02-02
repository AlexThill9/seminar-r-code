#	Simulation study (Plot CV vs. Psi)

library(ggplot2)

df <- data.frame(
  distribution = rep(c("Model 5","Model 4","Model 3","Model 2","Model 1"), each = 2),
  measure      = rep(c("CV","psi"), times = 5),
  value        = c(0.70, 0.099, 0.32, 0.023, 0.11, 0.0036, 0.14, 0.01, 0.014, 0.0001))

df$distribution <- factor(df$distribution, levels = c("Model 5","Model 4","Model 3","Model 2","Model 1"))

ggplot(df, aes(x = distribution, y = value, color = distribution)) + geom_point(size = 10) + geom_text(aes(label = measure), color = "black", size = 4) + labs(x = "distribution", y = "measure of dispersion") + theme_minimal(base_size = 12) + theme(legend.position = "none") + scale_color_manual(values = c("Model 5" = "green", "Model 4" = "blue", "Model 3" = "purple", "Model 2" = "red", "Model 1" = "orange"))