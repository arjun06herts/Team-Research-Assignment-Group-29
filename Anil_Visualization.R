#VISUALISATIONS

#Scatterplot(Main RQ Plot)
draw_scatter <- function() {
  plot(
    data_clean$Social_Media_Hours,
    data_clean$Mental_Health,
    main = "Daily Social Media Hours vs Student Mental Health Score",
    xlab = "Daily Social Media Usage (hours/day)",
    ylab = "Mental Health Score (points, 0-100 scale)",
    xlim = c(-1, 15),
    ylim = c(25, 100),
    xaxt = "n",
    yaxt = "n",
    pch = 16,
    cex = 0.45,
    col = rgb(0.04, 0.22, 0.58, 0.85)
  )
  axis(1, at = seq(0, 14, by = 2))
  axis(2, at = seq(30, 100, by = 10), las = 1)
  b <- coef(trend_model)
  segments(0, b[1], 14, b[1] + 14 * b[2], col = "red", lwd = 2.5)
  eq_label <- sprintf("Linear trendline (y = %.1f %s %.2fx)",
                      b[1], ifelse(b[2] < 0, "-", "+"), abs(b[2]))
  legend(
    "topright",
    legend = c("Student observations (n = 16,000 students)", eq_label),
    col = c(rgb(0.04, 0.22, 0.58, 0.95), "red"),
    pch = c(16, NA),
    lty = c(NA, 1),
    lwd = c(NA, 2.5),
    bty = "n"
  )
}

# Show in RStudio and save directly to PNG
draw_scatter()
png("scatterplot.png", width = 2400, height = 1650, res = 300)
draw_scatter()
dev.off()

# Histogram of Mental Health with Normal Bell Curve
draw_mh_hist <- function() {
  mh_mean <- mean(data_clean$Mental_Health)
  mh_sd   <- sd(data_clean$Mental_Health)
  mh_bins <- seq(25, 100, by = 2.5)
  
  hist(
    data_clean$Mental_Health,
    breaks = mh_bins,
    main = "Distribution of Mental Health Score (n = 16,000)",
    xlab = "Mental Health Score (points, 0-100 scale)",
    ylab = "Frequency (number of students)",
    xlim = c(25, 100),
    ylim = c(0, 2000),
    xaxt = "n",
    las = 1,
    col = "lightblue",
    border = "grey40"
  )
  axis(1, at = seq(30, 100, by = 10))
  curve(
    dnorm(x, mean = mh_mean, sd = mh_sd) * nrow(data_clean) * 2.5,
    add = TRUE,
    col = "blue",
    lwd = 2.5
  )
  legend(
    "topleft",
    legend = c("Observed frequency", "Normal bell curve"),
    fill = c("lightblue", NA),
    border = c("grey40", NA),
    col = c(NA, "blue"),
    lty = c(NA, 1),
    lwd = c(NA, 2.5),
    bty = "n"
  )
}

# Show in RStudio and save directly to PNG
draw_mh_hist()
png("histogram.png", width = 2400, height = 1650, res = 300)
draw_mh_hist()
dev.off()