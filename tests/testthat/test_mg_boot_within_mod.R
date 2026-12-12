skip_on_cran()

library(testthat)
library(manymome)
suppressMessages(library(lavaan))

dat <- modmed_x1m3w4y1
n <- nrow(dat)
set.seed(860314)
dat$gp <- sample(c("gp1", "gp2", "gp3"), n, replace = TRUE)
dat$city <- sample(c("alpha", "beta", "gamma", "sigma"), n, replace = TRUE)

dat <- cbind(dat, factor2var(dat$gp, prefix = "gp", add_rownames = FALSE))
dat <- cbind(dat, factor2var(dat$city, prefix = "city", add_rownames = FALSE))

mod <-
"
m3 ~ m1 + x
y ~ m2 + m3 + x + w4 + x:w4
"

dat$xw4 <- dat$x * dat$w4
dat$m3w4 <- dat$m3 * dat$w4
mod2 <-
"
m3 ~ m1 + x
y ~ m2 + m3 + x + w4 + xw4 + w3 + m3:w3 + m3w4
"

# This model is not exactly identical to the previous one
# due the labelled variances
mod2_chk <-
"
m3 ~ m1 + c(a1, a2, a3)*x
y ~ m2 + c(b1, b2, b3)*m3 + x + w4 + xw4 + w3 + c(d31, d32, d33)*m3:w3 + c(d41, d42, d43)*m3w4
ab1 := a1*b1
ab2 := a2*b2
ab3 := a3*b3
ab2_d := a2*(b2 + 1*d32 + 2*d42)
ab1_d := a1*(b1 + 3*d31 + (-2)*d41)
x ~~ c(v_x1, v_x2, v_x3) * x
ab1_stdx := a1*b1*sqrt(v_x1)
ab2_stdx := a2*b2*sqrt(v_x2)
ab3_stdx := a3*b3*sqrt(v_x3)
"

# Check against lavaan

fit <- sem(mod, dat, meanstructure = TRUE, fixed.x = FALSE, se = "none", baseline = FALSE,
           group = "gp",
           group.label = c("gp3", "gp1", "gp2"))
fit_boot <- sem(mod, dat, meanstructure = TRUE, fixed.x = FALSE,
                se = "boot", bootstrap = 5,
                warn = FALSE,
                group = "gp",
                group.label = c("gp3", "gp1", "gp2"),
                iseed = 2345)
fit2 <- sem(mod2, dat, meanstructure = TRUE, fixed.x = FALSE, se = "none", baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))

# mod_levels
# mod_levels_list

test_that("mod_levels: multigroup", {
  out1 <- mod_levels(fit2, w = "w3", w_method = "percentile")
  chk1 <- structure(list(w3 = c(1.20336053921355, 0.183245019674578, -0.673911088493983
)), row.names = c("84%", "50%", "16%"), class = c("wlevels",
"data.frame"), wname = "w3", wlevels = structure(list(w3 = c("84%",
"50%", "16%")), class = "data.frame", row.names = c(NA, -3L)), w_type = "numeric")
  # Use weighted average for now
  expect_equal(
    unlist(out1),
    unlist(chk1),
    tolerance = 1e-4
  )
  out2 <- mod_levels_list("w3", "w4", fit = fit2)
  chk2 <- c(w31 = 1.24790149260514, w32 = -0.723458427921599)
  expect_equal(
    length(out2),
    2
  )
  expect_equal(
    unlist(out2[[1]]),
    chk2,
    tolerance = 1e-4
  )
})

# Test functions that use mod_levels().