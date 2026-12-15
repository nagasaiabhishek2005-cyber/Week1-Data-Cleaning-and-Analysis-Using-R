
# Week 1: Data Cleaning and Preliminary Analysis with R
data("airquality")
aq <- airquality

# Inspect
print(dim(aq))
print(names(aq))
str(aq)
summary(aq)
print(colSums(is.na(aq)))
print(sum(!complete.cases(aq)))
print(sum(duplicated(aq)))

# Convert Month into a factor
aq$Month <- factor(aq$Month, levels = 5:9,
                   labels = c("May", "June", "July", "August", "September"))

# Median imputation
aq_clean <- aq
aq_clean$Ozone[is.na(aq_clean$Ozone)] <-
  median(aq_clean$Ozone, na.rm = TRUE)
aq_clean$Solar.R[is.na(aq_clean$Solar.R)] <-
  median(aq_clean$Solar.R, na.rm = TRUE)
print(colSums(is.na(aq_clean)))

# IQR outlier detection
numeric_cols <- c("Ozone", "Solar.R", "Wind", "Temp")
iqr_outlier_count <- sapply(aq_clean[numeric_cols], function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr_value <- IQR(x, na.rm = TRUE)
  sum(x < (q1 - 1.5 * iqr_value) |
      x > (q3 + 1.5 * iqr_value), na.rm = TRUE)
})
print(iqr_outlier_count)

# Min-max normalization
minmax <- function(x) {
  (x - min(x, na.rm = TRUE)) /
    (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}
aq_scaled <- aq_clean
aq_scaled[numeric_cols] <- lapply(aq_clean[numeric_cols], minmax)

# Categorical encoding
month_dummies <- model.matrix(~ Month - 1, data = aq_clean)

# Descriptive statistics and correlation
print(summary(aq_clean))
print(round(cor(aq_clean[numeric_cols]), 2))

# Visualizations
png("ozone_histogram.png", 900, 600)
hist(aq_clean$Ozone, main = "Distribution of Ozone",
     xlab = "Ozone (ppb)", col = "skyblue", border = "white")
dev.off()

png("measurement_boxplots.png", 1000, 650)
par(mfrow = c(2, 2))
for (v in numeric_cols) boxplot(aq_clean[[v]], main = v)
dev.off()
par(mfrow = c(1, 1))

png("temperature_ozone_scatter.png", 900, 600)
plot(aq_clean$Temp, aq_clean$Ozone,
     xlab = "Temperature (F)", ylab = "Ozone (ppb)",
     main = "Temperature vs Ozone", pch = 19)
dev.off()

png("correlation_matrix.png", 800, 700)
heatmap(cor(aq_clean[numeric_cols]), symm = TRUE,
        main = "Correlation Matrix")
dev.off()

# Export outputs
write.csv(aq_clean, "airquality_cleaned.csv", row.names = FALSE)
write.csv(aq_scaled, "airquality_scaled.csv", row.names = FALSE)
write.csv(month_dummies, "month_dummy_variables.csv", row.names = FALSE)
