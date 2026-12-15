# Experiment 17: Scatter Plot

# Load dataset
cars <- mtcars

# Image file name
image_file <- "exp17_weight_mileage.png"

# Function to draw scatter plot
draw_scatter <- function() {
  old_par <- par(mar = c(4.5, 4.6, 2.8, 1), las = 1)
  on.exit(par(old_par))
  
  plot(cars$wt, cars$mpg,
       main = "Car Weight and Fuel Mileage",
       xlab = "Weight (1,000 lb)",
       ylab = "Mileage (miles per gallon)",
       pch = 19,
       col = "#1F607A",
       cex = 1.15)
}

# Show plot in RStudio's Plots pane when running interactively
if (interactive()) draw_scatter()

# Save plot as PNG image
png(image_file, width = 7, height = 4,
    units = "in", res = 300)

draw_scatter()

invisible(dev.off())

# Display results
cat("Cars plotted:", nrow(cars), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")