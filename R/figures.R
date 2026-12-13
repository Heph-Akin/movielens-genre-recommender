suppressPackageStartupMessages({library(ggplot2); library(data.table)})

make_figures <- function(edx, val, movies, preds, gg, res, genre, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  save <- function(name, p, h = 4.5) ggsave(file.path(dir, name), p + theme_minimal(base_size = 12), width = 7.5, height = h, dpi = 130, bg = "white")
  col <- "#2563a6"
  d <- edx[, .N, by = rating]
  save("eda_ratings.png", ggplot(d, aes(factor(rating), N)) + geom_col(fill = col) +
         scale_y_continuous(labels = scales::comma) + labs(x = "Rating", y = "Count", title = "Half-star ratings are less common"))
  pm <- edx[, .(n = .N, s = sum(rating)), by = movieId]
  X <- genre_matrix(movies)[as.character(pm$movieId), ]
  g <- data.table(genre = colnames(X), n = colSums(X * pm$n), mean = colSums(X * pm$s) / colSums(X * pm$n))
  save("eda_genre_volume.png", ggplot(g, aes(n, reorder(genre, n))) + geom_col(fill = col) +
         scale_x_continuous(labels = scales::comma) + labs(x = "Ratings", y = NULL, title = "Ratings per genre"), 5)
  save("eda_genre_mean.png", ggplot(g, aes(mean, reorder(genre, mean))) + geom_point(colour = col, size = 3) +
         labs(x = "Mean rating", y = NULL, title = "Average rating by genre"), 5)
  save("eda_ratings_per_movie.png", ggplot(pm, aes(n)) + geom_histogram(bins = 40, fill = col) + scale_x_log10() +
         labs(x = "Ratings per movie (log scale)", y = "Movies", title = "Most movies have few ratings"))
  r <- res[!grepl("not valid|Mean rating", model)]
  save("eval_models.png", ggplot(r, aes(rmse, reorder(model, -rmse))) + geom_point(colour = col, size = 3) +
         geom_text(aes(label = sprintf("%.4f", rmse)), vjust = -1, size = 3.5) +
         labs(x = "Hold-out RMSE (lower is better)", y = NULL, title = "What each step adds"), 3.5)
  save("eval_genre_tuning.png", ggplot(gg, aes(l_genre, rmse)) + geom_line(colour = col) + geom_point(colour = col) +
         scale_x_log10(breaks = gg$l_genre) + labs(x = "Genre shrinkage strength", y = "Inner test RMSE", title = "Choosing the genre shrinkage"))
  nm <- edx[, .N, by = movieId]; nu <- edx[, .N, by = userId]
  by_band <- function(count, breaks, labels) {
    band <- cut(count, breaks, labels = labels)
    rbindlist(lapply(c("+ movie age at rating", "+ each user's genre taste"), function(m)
      data.table(band, se = (val$rating - preds[[m]])^2)[, .(rmse = sqrt(mean(se))), by = band][, model := m]))
  }
  b <- by_band(nm$N[match(val$movieId, nm$movieId)], c(0, 10, 50, 200, 1000, Inf), c("1-10", "11-50", "51-200", "201-1000", "1000+"))
  save("eval_by_movie_popularity.png", ggplot(b, aes(band, rmse, fill = model)) + geom_col(position = "dodge") +
         labs(x = "Ratings the movie had in training", y = "RMSE", fill = NULL, title = "Error by movie popularity") )
  u <- by_band(nu$N[match(val$userId, nu$userId)], c(0, 50, 200, 1000, Inf), c("10-50", "51-200", "201-1000", "1000+"))
  save("eval_by_user_activity.png", ggplot(u, aes(band, rmse, fill = model)) + geom_col(position = "dodge") +
         labs(x = "Ratings the user had in training", y = "RMSE", fill = NULL, title = "Error by user activity"))
  p <- data.table(actual = factor(val$rating), pred = preds[["+ each user's rating habits"]])
  save("eval_predicted_vs_actual.png", ggplot(p, aes(actual, pred)) + geom_boxplot(fill = col, alpha = 0.4, outlier.shape = NA) +
         labs(x = "Actual rating", y = "Predicted rating", title = "Predictions lean towards the middle"))
}

habit_figures <- function(edx, pat, genre, dir) {
  save <- function(name, p, h = 4.5) ggsave(file.path(dir, name), p + theme_minimal(base_size = 12), width = 7.5, height = h, dpi = 130, bg = "white")
  col <- "#2563a6"
  z <- data.table(month = as.Date(format(as.POSIXct(edx$timestamp, origin = "1970-01-01", tz = "UTC"), "%Y-%m-01")),
                  half = edx$rating %% 1 != 0)[, .(share = mean(half)), by = month]
  save("eda_half_stars_over_time.png", ggplot(z, aes(month, share)) + geom_line(colour = col) +
         scale_y_continuous(labels = scales::percent) + labs(x = NULL, y = "Share of ratings that are half stars", title = "Half stars only exist from February 2003"))
  save("eda_user_half_habit.png", ggplot(pat$U[n_era >= 20], aes(n_half / n_era)) + geom_histogram(bins = 40, fill = col) +
         scale_x_continuous(labels = scales::percent) + labs(x = "Share of a user's ratings that are half stars", y = "Users", title = "Users differ in how they use half stars"))
  save("eda_user_spread.png", ggplot(pat$U[n >= 20], aes(spread)) + geom_histogram(bins = 40, fill = col) +
         labs(x = "Standard deviation of a user's ratings", y = "Users", title = "Some users use the whole scale, others do not"))
  fav <- data.table(genre = colnames(genre$B)[max.col(genre$B, ties.method = "first")])[, .N, by = genre]
  save("eda_favourite_genre.png", ggplot(fav, aes(N, reorder(genre, N))) + geom_col(fill = col) +
         labs(x = "Users", y = NULL, title = "Genre each user rates highest, relative to expectation"), 5)
}
