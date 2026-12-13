skip_on_cran()

library(testthat)
library(manymome)
suppressMessages(library(lavaan))

dat <- modmed_x1m3w4y1
n <- nrow(dat)
set.seed(860314)
dat$gp <- sample(c("gp1", "gp2", "gp3"), n, replace = TRUE)
dat$city <- sample(c("alpha", "beta", "gamma", "sigma"), n, replace = TRUE)
n_min <- min(table(dat$gp))
tmp <- split(dat, dat$gp)
dat <- rbind(
  tmp[[1]][1:n_min, ],
  tmp[[2]][1:n_min, ],
  tmp[[3]][1:n_min, ]
)
table(dat$gp)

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

fit2_se <- sem(mod2, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))
fit2_se_ng <- sem(mod2, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE)

# mod_levels
# mod_levels_list

test_that("mod_levels: multigroup", {
  out1 <- mod_levels(fit2, w = "w3", w_method = "percentile")
  chk1 <- structure(list(w3 = c(1.22562553870138, 0.177840758809079, -0.685730209185837
)), row.names = c("84%", "50%", "16%"), class = c("wlevels",
"data.frame"), wname = "w3", group_method = "weighted_average", wlevels = structure(list(
    w3 = c("84%", "50%", "16%")), class = "data.frame", row.names = c(NA,
-3L)), w_type = "numeric")
  # Use weighted average for now
  expect_equal(
    unlist(out1),
    unlist(chk1),
    tolerance = 1e-4
  )
  out2 <- mod_levels_list("w3", "w4", fit = fit2)
  chk2 <- c(w31 = 1.26504814384003, w32 = -0.73136626588114)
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

out_mm_1 <- mod_levels_list(
  "w3", "w4",
  fit = fit2,
  merge = TRUE
)

out_mm_1_gp1 <- mod_levels_list(
  "w3", "w4",
  fit = fit2,
  merge = TRUE,
  group = 1
)
out_mm_1_gp2 <- mod_levels_list(
  "w3", "w4",
  fit = fit2,
  merge = TRUE,
  group = 2
)
out_mm_1_gp3 <- mod_levels_list(
  "w3", "w4",
  fit = fit2,
  merge = TRUE,
  group = 3
)
ns <- as.vector(table(dat$gp)[lavTech(fit2, "group.label")])

tmp <- cbind(
  out_mm_1_gp1$w3,
  out_mm_1_gp2$w3,
  out_mm_1_gp3$w3
)
tmp_w3 <- apply(
  tmp,
  MARGIN = 1,
  weighted.mean,
  w = ns
)
expect_equal(
  tmp_w3,
  out_mm_1$w3,
  tolerance = 1e-5
)

out_mm_1_gpX <- mod_levels_list(
  "w3", "w4",
  fit = fit2,
  merge = TRUE,
  group = c(1, 2, 3)
)

expect_equal(
  out_mm_1_gp1$w4,
  out_mm_1_gpX[1:4, "w4", drop = TRUE],
  tolerance = 1e-4,
  ignore_attr = TRUE
)

# ---- cond_indirect_effects ----

out_1 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2
)
expect_output(
  print(out_1),
  "separately"
)

expect_equal(
  nrow(out_1),
  12
)

out_1_weighted <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  group_method = "weighted_average"
)
expect_output(
  print(out_1_weighted),
  "weighted"
)

expect_equal(
  nrow(out_1),
  12
)


out_2 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = c(3, 1)
)

out_3 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = c(2, 3)
)

expect_equal(
  out_2[1:4, "ind"],
  out_3[5:8, "ind"],
  tolerance = 1e-4
)

# Moderation only

out_ng_1 <- cond_effects(
  wlevels = c("w3", "w4"),
  x = "m3",
  y = "y",
  fit = fit2_se_ng
)
out_1 <- cond_effects(
  wlevels = c("w3", "w4"),
  x = "m3",
  y = "y",
  fit = fit2_se
)

expect_output(
  print(out_1),
  "[SE]"
)

out_2 <- cond_effects(
  wlevels = c("w3", "w4"),
  x = "m3",
  y = "y",
  fit = fit2_se,
  groups = c(3, 1)
)

expect_output(
  print(out_2),
  "[SE]"
)

out_2_all <- attr(out_2, "full_output")
expect_output(
  print(out_2_all[[1]]),
  "Standard Error:"
)

out_ng_1_all <- attr(out_ng_1, "full_output")
expect_output(
  print(out_ng_1_all[[1]]),
  "Standard Error:"
)

expect_equal(
  unname(unlist(confint(out_2)[3, ])),
  unname(confint(out_2_all[[3]])[1, ])
)

expect_equal(
  unname(coef(out_2)),
  unname(sapply(out_2_all, coef))
)

# ---- [.cond_indirect_effects` ----

out_1 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2
)

out_2 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = c(3, 1)
)

out_3 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = c(2, 3)
)

tmp1 <- out_1[c(9:12, 1:4), ]
tmp2 <- out_2

attr(tmp1, "call") <- NULL
attr(tmp2, "call") <- NULL

expect_equal(
  tmp1,
  tmp2
)

# ---- cond_indirect_diff() ----

out_1 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2
)
out_1_6 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = 2
)
out_1_1 <- cond_indirect_effects(
  wlevels = c("w3", "w4"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2,
  groups = 1
)
tmp1_diff <- cond_indirect_diff(out_1,
                                from = 5,
                                to = 1)

chk_from <- coef(out_1_6)[1]
chk_to <- coef(out_1_1)[1]

expect_equal(
  coef(tmp1_diff),
  chk_to - chk_from,
  ignore_attr = TRUE
)

# ---- plot_effect_vs_w() ----

# Only support one moderator

mod2_one_w <-
"
m3 ~ m1 + x + w3 + x:w3
y ~ m2 + m3 + x + w4 + w3 + m3:w3
"
mod2_gp_only <-
"
m3 ~ m1 + x
y ~ m2 + m3 + x + w4
"

fit2_one_w <- sem(mod2_one_w, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))
fit2_one_w_ng <- sem(mod2_one_w, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE)
fit2_gp_only <- sem(mod2_gp_only, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))

out_one_w <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w,
  sd_from_mean = seq(-3, 3, length.out = 5)
)
out_one_w_ng <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w_ng,
  sd_from_mean = seq(-3, 3, length.out = 5)
)
out_gp_only <- cond_indirect_effects(
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_gp_only,
  sd_from_mean = seq(-3, 3, length.out = 5)
)

out_one_w_direct <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w,
  sd_from_mean = seq(-3, 3, length.out = 5)
)
out_one_w_ng_direct <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w_ng,
  sd_from_mean = seq(-3, 3, length.out = 5)
)
out_gp_only_direct <- cond_indirect_effects(
  x = "m3",
  y = "y",
  fit = fit2_gp_only,
  sd_from_mean = seq(-3, 3, length.out = 5)
)

if (is_testing()) {
  expect_no_error(plot_effect_vs_w(out_one_w))
  expect_no_error(plot_effect_vs_w(out_one_w_ng))
  expect_error(plot_effect_vs_w(out_gp_only))

  expect_no_error(plot_effect_vs_w(out_one_w_direct))
  expect_no_error(plot_effect_vs_w(out_one_w_ng_direct))
  expect_error(plot_effect_vs_w(out_gp_only))
} else {
  plot_effect_vs_w(out_one_w)
  plot_effect_vs_w(out_one_w_ng)
  plot_effect_vs_w(out_one_w_direct)
  plot_effect_vs_w(out_one_w_ng_direct)
}

# Weighted Averages

out_one_w <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)
out_one_w_ng <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w_ng,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)
out_gp_only <- cond_indirect_effects(
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_gp_only,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)

out_one_w_direct <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)
out_one_w_ng_direct <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w_ng,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)
out_gp_only_direct <- cond_indirect_effects(
  x = "m3",
  y = "y",
  fit = fit2_gp_only,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)

if (is_testing()) {
  expect_no_error(plot_effect_vs_w(out_one_w))
  expect_no_error(plot_effect_vs_w(out_one_w_ng))
  expect_error(plot_effect_vs_w(out_gp_only))

  expect_no_error(plot_effect_vs_w(out_one_w_direct))
  expect_no_error(plot_effect_vs_w(out_one_w_ng_direct))
  expect_error(plot_effect_vs_w(out_gp_only))
} else {
  plot_effect_vs_w(out_one_w)
  plot_effect_vs_w(out_one_w_ng)
  plot_effect_vs_w(out_one_w_direct)
  plot_effect_vs_w(out_one_w_ng_direct)
}

# Same moderation effect across groups


# Only support one moderator

mod2_one_w_same_moderation <-
"
m3 ~ m1 + x + w3 + c(a, a, a)*x:w3
y ~ m2 + m3 + x + w4 + w3 + c(b, b, b)*m3:w3
"

fit2_one_w_same_moderation <- sem(mod2_one_w_same_moderation, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))

out_one_w_same_moderation <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w_same_moderation,
  sd_from_mean = seq(-3, 3, length.out = 5)
)

out_one_w_direct_same_moderation <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w_same_moderation,
  sd_from_mean = seq(-3, 3, length.out = 5)
)

if (is_testing()) {
  expect_no_error(plot_effect_vs_w(out_one_w_same_moderation))
  expect_no_error(plot_effect_vs_w(out_one_w_direct_same_moderation))
} else {
  plot_effect_vs_w(out_one_w_same_moderation)
  plot_effect_vs_w(out_one_w_direct_same_moderation)
}

# Weighted Averages

out_one_w_same_moderation <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "x",
  y = "y",
  m = "m3",
  fit = fit2_one_w_same_moderation,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)

out_one_w_direct_same_moderation <- cond_indirect_effects(
  wlevels = c("w3"),
  x = "m3",
  y = "y",
  fit = fit2_one_w_same_moderation,
  sd_from_mean = seq(-3, 3, length.out = 5),
  group_method = "weighted_average"
)

if (is_testing()) {
  expect_no_error(plot_effect_vs_w(out_one_w_same_moderation))
  expect_no_error(plot_effect_vs_w(out_one_w_direct_same_moderation))
} else {
  plot_effect_vs_w(out_one_w_same_moderation)
  plot_effect_vs_w(out_one_w_direct_same_moderation)
}


# ---- plot.cond_indirect_effects() ----

mod2_gp_only <-
"
m3 ~ m1 + x
y ~ m2 + m3 + x + w4
"

fit2_ng <- sem(mod2, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE)
fit2_gp_only <- sem(mod2_gp_only, dat, meanstructure = TRUE, fixed.x = FALSE, baseline = FALSE,
            group = "gp",
            group.label = c("gp3", "gp1", "gp2"))

out_1 <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit
)
out_1_gp1 <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit,
  groups = "gp1"
)
out_1_gp31 <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit,
  groups = c(3, 1)
)
out_1_gp1_weighted <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit,
  groups = "gp1",
  group_method = "weighted_average"
)
out_1_gp31_weighted <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit,
  groups = c(3, 1),
  group_method = "weighted_average"
)
out_1_weighted <- cond_effects(
  wlevels = c("w4"),
  x = "x",
  y = "y",
  fit = fit,
  group_method = "weighted_average"
)
out_1_ng <- cond_effects(
  wlevels = c("w3", "w4"),
  x = "m3",
  y = "y",
  fit = fit2_ng
)
out_1_gp_only <- cond_effects(
  x = "m3",
  y = "y",
  fit = fit2_gp_only
)

if (is_testing()) {
  expect_no_error(plot(out_1_ng))
  expect_no_error(plot(out_1_ng, graph_type = "tumble"))
  expect_no_error(plot(out_1_gp_only))
  expect_no_error(plot(out_1))
  expect_no_error(plot(out_1_ng, facet_grid_rows = "w3"))
  expect_no_error(plot(out_1_ng, facet_grid_rows = "w3", graph_type = "tumble"))
  expect_error(plot(out_1, facet_grid_cols = "w3"))
  expect_no_error(plot(out_1, facet_grid_cols = "gp"))
  expect_no_error(plot(out_1, facet_grid_cols = "gp", graph_type = "tumble"))
  expect_no_error(plot(out_1, facet_grid_cols = "gp", legend_value = "label"))
  expect_no_error(plot(out_1_weighted, facet_grid_cols = "gp"))
  expect_no_error(plot(out_1_weighted, facet_grid_rows = "gp"))
  expect_no_error(plot(out_1_weighted, facet_grid_cols = "gp", graph_type = "tumble"))
  expect_no_error(plot(out_1_weighted, facet_grid_rows = "gp", graph_type = "tumble"))
  expect_no_error(plot(out_1_weighted, facet_grid_cols = "gp", legend_value = "label"))
  expect_no_error(plot(out_1_weighted, facet_grid_rows = "gp", legend_value = "label"))
  expect_no_error(plot(out_1_gp1))
  expect_no_error(plot(out_1_gp31))
  expect_no_error(plot(out_1_gp31_weighted))
  expect_no_error(plot(out_1_gp31, facet_grid_rows = "gp"))
  expect_no_error(plot(out_1_gp31, facet_grid_cols = "gp", legend_value = "label"))
  expect_no_error(plot(out_1_gp31_weighted, facet_grid_rows = "gp"))
  expect_no_error(plot(out_1_gp31_weighted, facet_grid_cols = "gp", legend_value = "label"))
} else {
  plot(out_1_ng)
  plot(out_1_ng, graph_type = "tumble")
  plot(out_1_gp_only)
  plot(out_1)
  plot(out_1_ng, facet_grid_rows = "w3")
  plot(out_1_ng, facet_grid_rows = "w3", graph_type = "tumble")
  expect_error(plot(out_1, facet_grid_cols = "w3"))
  plot(out_1, facet_grid_cols = "gp")
  plot(out_1, facet_grid_cols = "gp", graph_type = "tumble")
  plot(out_1, facet_grid_cols = "gp", legend_value = "label")
  plot(out_1_weighted, facet_grid_cols = "gp")
  plot(out_1_weighted, facet_grid_rows = "gp")
  plot(out_1_weighted, facet_grid_cols = "gp", graph_type = "tumble")
  plot(out_1_weighted, facet_grid_rows = "gp", graph_type = "tumble")
  plot(out_1_weighted, facet_grid_cols = "gp", legend_value = "label")
  plot(out_1_weighted, facet_grid_rows = "gp", legend_value = "label")
  plot(out_1_gp1)
  plot(out_1_gp31)
  plot(out_1_gp31_weighted)
  plot(out_1_gp31, facet_grid_rows = "gp")
  plot(out_1_gp31, facet_grid_cols = "gp", legend_value = "label")
  plot(out_1_gp31_weighted, facet_grid_rows = "gp")
  plot(out_1_gp31_weighted, facet_grid_cols = "gp", legend_value = "label")
}

# ---- group_method ----

out2 <- mod_levels_list("w3", "w4", fit = fit2, merge = TRUE)
out2_1 <- mod_levels_list("w3", "w4", fit = fit2, group = 1, merge = TRUE)
out2_2 <- mod_levels_list("w3", "w4", fit = fit2, group = 2, merge = TRUE)
out2_3 <- mod_levels_list("w3", "w4", fit = fit2, group = 3, merge = TRUE)
ns <- as.vector(table(dat$gp)[lavTech(fit2, "group.label")])
tmp <- cbind(out2_1$w4, out2_2$w4, out2_3$w4)
tmp1 <- apply(
  tmp,
  MARGIN = 1,
  weighted.mean,
  w = ns
)
expect_equal(
  tmp1,
  out2$w4,
  ignore_attr = TRUE,
  tolerance = 1e-4
)

out2 <- mod_levels_list("w3", "w4", fit = fit2, merge = TRUE, w_method = "percentile")
out2_1 <- mod_levels_list("w3", "w4", fit = fit2, group = 1, merge = TRUE, w_method = "percentile")
out2_2 <- mod_levels_list("w3", "w4", fit = fit2, group = 2, merge = TRUE, w_method = "percentile")
out2_3 <- mod_levels_list("w3", "w4", fit = fit2, group = 3, merge = TRUE, w_method = "percentile")
out2_123 <- mod_levels_list("w3", "w4", fit = fit2, group = c(3, 2, 1), merge = TRUE, w_method = "percentile")
expect_equal(
  attr(out2_123, "group_method"),
  "separate"
)
expect_equal(
  sort(c(out2_1$w3, out2_2$w3, out2_3$w3)),
  sort(out2_123$w3),
  tolerance = 1e-4
)
ns <- as.vector(table(dat$gp)[lavTech(fit2, "group.label")])
tmp <- cbind(out2_1$w4, out2_2$w4, out2_3$w4)
tmp1 <- apply(
  tmp,
  MARGIN = 1,
  weighted.mean,
  w = ns
)
expect_equal(
  tmp1,
  out2$w4,
  ignore_attr = TRUE,
  tolerance = 1e-4
)

out2 <- mod_levels_list("w3", "w4", fit = fit2, merge = TRUE)
out2_1 <- mod_levels_list("w3", "w4", fit = fit2, group = 1, merge = TRUE, group_method = "weighted_average")
out2_2 <- mod_levels_list("w3", "w4", fit = fit2, group = 2, merge = TRUE, group_method = "weighted_average")
out2_3 <- mod_levels_list("w3", "w4", fit = fit2, group = 3, merge = TRUE, group_method = "weighted_average")
expect_equal(
  out2_1$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)
expect_equal(
  out2_2$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)
expect_equal(
  out2_3$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)

out2 <- mod_levels_list("w3", "w4", fit = fit2, merge = TRUE, w_method = "percentile")
out2_1 <- mod_levels_list("w3", "w4", fit = fit2, group = 1, merge = TRUE, group_method = "weighted_average", w_method = "percentile")
out2_2 <- mod_levels_list("w3", "w4", fit = fit2, group = 2, merge = TRUE, group_method = "weighted_average", w_method = "percentile")
out2_3 <- mod_levels_list("w3", "w4", fit = fit2, group = 3, merge = TRUE, group_method = "weighted_average", w_method = "percentile")
out2_123 <- mod_levels_list("w3", "w4", fit = fit2, group = c(3, 2, 1), merge = TRUE, group_method = "weighted_average", w_method = "percentile")
expect_equal(
  out2_1$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)
expect_equal(
  out2_2$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)
expect_equal(
  out2_3$w3,
  out2$w3,
  ignore_attr = TRUE,
  tolerance = 1e-4
)

