library(testthat)
source("../R/functions.R"); source("make_fake.R")
dir <- tempfile(); make_fake(dir, 300, 200, 30000)
d <- load_ml10m(dir)
test_that("files load with the right shape", {
  expect_equal(nrow(d$ratings), 30000); expect_equal(nrow(d$movies), 200)
  expect_true(all(d$ratings$rating %in% seq(0.5, 5, 0.5)))
})
test_that("genre matrix matches the text", {
  X <- genre_matrix(d$movies)
  expect_equal(unname(rowSums(X)), lengths(strsplit(d$movies$genres, "|", fixed = TRUE)))
})
s <- course_split(d$ratings); edx <- add_age(s$edx, d$movies); val <- add_age(s$validation, d$movies)
test_that("hold-out only has known users and movies, and nothing is lost", {
  expect_true(all(val$userId %in% edx$userId)); expect_true(all(val$movieId %in% edx$movieId))
  expect_equal(nrow(edx) + nrow(val), 30000)
})
test_that("hold-out ratings do not change predictions, and genre taste helps when it exists", {
  fit <- fit_base(edx, 2, 4)
  g <- fit_genre(genre_stats(edx, fit, d$movies), 10)
  p <- predict_base(fit, val) + predict_genre(g, val)
  v2 <- copy(val)[, rating := 0.5]
  expect_equal(predict_base(fit, v2) + predict_genre(g, v2), p)
  expect_lt(RMSE(val$rating, p), RMSE(val$rating, predict_base(fit, val)))
})
test_that("movie and user effects are actually used", {
  fit <- fit_base(edx, 2, 4)
  expect_gt(sd(fit$M$b_i), 0.05); expect_gt(sd(fit$U$b_u), 0.05)
  expect_lt(RMSE(val$rating, predict_base(fit, val)), 0.97 * RMSE(val$rating, mean(edx$rating)))
})
source("../R/patterns.R")
test_that("rating habits come from training rows only", {
  fit <- fit_base(edx, 2, 4)
  pat <- user_patterns(edx, fit)
  v2 <- copy(val)[, rating := 0.5]
  s1 <- predict_base(fit, val)
  expect_equal(pattern_features(v2, fit, pat, s1), pattern_features(val, fit, pat, s1))
  expect_true(all(pat$U$half_share >= 0 & pat$U$half_share <= 1))
})
