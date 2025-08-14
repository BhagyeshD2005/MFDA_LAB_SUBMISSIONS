croissants <- c(0, 1, 2, 3)
croissant_probs <- c(0.1, 0.3, 0.4, 0.2)

muffins <- c(0, 1, 2, 3)
muffin_probs <- c(0.2, 0.4, 0.3, 0.1)

donuts <- c(0, 1, 2, 3)
donut_probs <- c(0.3, 0.4, 0.2, 0.1)

exp_value <- function(values, probs) {
  sum(values * probs)
}

variance_sd <- function(values, probs, expected_val) {
  var <- sum(probs * (values - expected_val)^2)
  sd <- sqrt(var)
  return(c(variance = var, sd = sd))
}

exp_value_croissants <- exp_value(croissants, croissant_probs)
exp_value_muffins <- exp_value(muffins, muffin_probs)
exp_value_donuts <- exp_value(donuts, donut_probs)

variance_sd_croissants <- variance_sd(croissants, croissant_probs, exp_value_croissants)
variance_sd_muffins <- variance_sd(muffins, muffin_probs, exp_value_muffins)
variance_sd_donuts <- variance_sd(donuts, donut_probs, exp_value_donuts)

cat("Expected value for Croissants: ", exp_value_croissants, "\n")
cat("Variance and Standard Deviation for Croissants: ", variance_sd_croissants, "\n\n")

cat("Expected value for Muffins: ", exp_value_muffins, "\n")
cat("Variance and Standard Deviation for Muffins: ", variance_sd_muffins, "\n\n")

cat("Expected value for Donuts: ", exp_value_donuts, "\n")
cat("Variance and Standard Deviation for Donuts: ", variance_sd_donuts, "\n")

par(mfrow = c(1, 3))
barplot(croissant_probs, names.arg = croissants, col = "skyblue",
        main = "Croissants Probability Distribution",
        xlab = "Number of Croissants Sold", ylab = "Probability")

barplot(muffin_probs, names.arg = muffins, col = "orange",
        main = "Muffins Probability Distribution",
        xlab = "Number of Muffins Sold", ylab = "Probability")

barplot(donut_probs, names.arg = donuts, col = "lightgreen",
        main = "Donuts Probability Distribution",
        xlab = "Number of Donuts Sold", ylab = "Probability")
