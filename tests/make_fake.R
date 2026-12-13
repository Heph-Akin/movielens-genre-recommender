# Synthetic data in the MovieLens file format, with a planted per-user genre taste.
make_fake <- function(dir, n_users, n_movies, n_ratings, seed = 1) {
  set.seed(seed); dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  g <- c("Action","Adventure","Animation","Children","Comedy","Crime","Documentary","Drama","Fantasy",
         "Film-Noir","Horror","IMAX","Musical","Mystery","Romance","Sci-Fi","Thriller","War","Western")
  genres <- vapply(seq_len(n_movies), function(i) paste(sort(sample(g, sample(1:3, 1))), collapse = "|"), "")
  writeLines(sprintf("%d::Film %d (%d)::%s", seq_len(n_movies), seq_len(n_movies), sample(1950:2005, n_movies, TRUE), genres),
             file.path(dir, "movies.dat"))
  X <- t(vapply(strsplit(genres, "|", fixed = TRUE), function(x) as.numeric(g %in% x), numeric(length(g))))
  u <- sample.int(n_users, n_ratings, TRUE); m <- sample.int(n_movies, n_ratings, TRUE, prob = 1 / seq_len(n_movies)^0.8)
  taste <- matrix(rnorm(n_users * length(g), 0, 0.35), n_users)
  r <- 3.5 + rnorm(n_movies, 0, 0.4)[m] + rnorm(n_users, 0, 0.4)[u] + rowSums(taste[u, ] * X[m, ]) + rnorm(n_ratings, 0, 0.8)
  r <- pmin(pmax(round(r * 2) / 2, 0.5), 5)
  ts <- sample(820000000:1230000000, n_ratings, TRUE)
  data.table::fwrite(data.table::data.table(u, m = paste0(":", m), r = paste0(":", r), ts = paste0(":", ts)),
                     file.path(dir, "ratings.dat"), sep = ":", col.names = FALSE, quote = FALSE)
}
