# The 2022 linear model, computed two ways.
#  leak = TRUE : as originally written (features of the hold-out built from its own ratings)
#  leak = FALSE: every feature built from the training data only
mode_of <- function(v) { u <- unique(v); u[which.max(tabulate(match(v, u)))] }

original_model <- function(edx, validation, movies, seed_split = TRUE) {
  e <- copy(edx); v <- copy(validation)
  code <- function(d) match(movies$genres[match(d$movieId, movies$movieId)], sort(unique(movies$genres)))
  by_movie <- function(d) d[, .(mode_movie = mode_of(rating), avg_movie = mean(rating)), by = movieId]
  by_user  <- function(d) d[, .(mode_user = mode_of(rating), avg_user = mean(rating), n_user = .N), by = userId]
  bm <- by_movie(e); bu <- by_user(e)
  add <- function(d, m, u) {
    d[, `:=`(genre_code = code(d))]
    d[m, on = "movieId", `:=`(mode_movie = i.mode_movie, avg_movie = i.avg_movie)]
    d[u, on = "userId", `:=`(mode_user = i.mode_user, avg_user = i.avg_user, n_user = i.n_user)]
  }
  add(e, bm, bu)
  suppressWarnings(set.seed(1, sample.kind = "Rounding"))
  i <- createDataPartition(y = e$rating, times = 1, p = 0.2, list = FALSE)[, 1]
  fit <- lm(rating ~ userId + movieId + genre_code + mode_user + mode_movie + n_user + avg_user + avg_movie,
            data = e[-i])
  clean <- copy(v); add(clean, bm, bu)
  leaky <- copy(v)
  bu_leak <- by_user(v)[, n_user := NULL]; bu_leak[bu, on = "userId", n_user := i.n_user]
  add(leaky, by_movie(v), bu_leak)
  list(leaky = predict(fit, leaky), clean = predict(fit, clean))
}
