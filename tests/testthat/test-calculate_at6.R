at6_example <- function() {
  # The same dilution series used in the package tutorial.
  amount <- data.frame(
    Sample.Name = sprintf("control_%02d", 1:8),
    Amount = rep(c(25, 50, 75, 100), each = 2)
  )
  ref <- data.frame(Sample.Name = "control", Marker = "TH01", Allele = c("8", "9"))
  peaks <- data.frame(
    Sample.Name = rep(amount$Sample.Name, each = 2),
    Marker = "TH01", Allele = rep(c("8", "9"), 8),
    Height = rep(c(37, 43, 75, 83, 117, 127, 148, 160), each = 2) * c(0.9, 1.1)
  )
  list(data = peaks, ref = ref, amount = amount)
}

test_that("unweighted AT6 reproduces the tutorial dilution series", {
  example <- at6_example()
  amount <- example$amount[8:1, ]
  result <- calculate_at6(example$data, example$ref, amount, weighted = FALSE)

  expect_equal(result$Amount, c(25, 50, 75, 100))
  expect_equal(result$Height, c(40, 79, 122, 154))
  expect_equal(result$Sd, sqrt(c(18, 32, 50, 72)))
  expect_equal(result$Intercept, rep(2.5, 4))
  expect_equal(result$Slope, rep(1.54, 4))
  expect_equal(round(result$AT6, 2), rep(10.57, 4))
})

test_that("weighted AT6 uses inverse within-amount variances", {
  example <- at6_example()
  example$data$Amount <- rep(example$amount$Amount, each = 2)
  result <- calculate_at6(example$data, example$ref)

  # Solve the weighted normal equations on the four known means.
  amount <- c(25, 50, 75, 100)
  height <- c(40, 79, 122, 154)
  weight <- 1 / c(18, 32, 50, 72)
  design <- cbind(1, amount)
  fit <- solve(crossprod(design, weight * design), crossprod(design, weight * height))
  residual_error <- sqrt(sum(weight * (height - design %*% fit)^2) / 2)
  cutoff <- fit[1] + stats::qt(0.95, 3) * residual_error

  expect_equal(result$Weight, weight)
  expect_equal(result$Slope, rep(fit[2], 4))
  expect_equal(result$Intercept, rep(fit[1], 4))
  expect_equal(result$AT6, rep(cutoff, 4))
})

test_that("AT6 handles missing, conflicting and insufficient amount data", {
  example <- at6_example()
  amount <- example$amount[1:6, ]
  result <- calculate_at6(example$data, example$ref, amount, weighted = FALSE)
  expect_equal(result$Amount, c(25, 50, 75))

  conflicting <- rbind(amount, transform(amount[1, ], Amount = 90))
  expect_error(calculate_at6(example$data, example$ref, conflicting), "Ambiguous data.*control_01")
  expect_error(calculate_at6(example$data, example$ref, amount[1:4, ]), "three distinct")
  expect_error(calculate_at6(example$data, example$ref, amount[-1, ]), "positive, finite height variance")
})
