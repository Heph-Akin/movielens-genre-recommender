# Functions for the MovieLens 10M genre-aware recommender.
suppressPackageStartupMessages({library(data.table); library(caret)})

RMSE <- function(y, yhat) sqrt(mean((y - yhat)^2))

# ratings.dat and movies.dat use "::" as separator
load_ml10m <- function(dir) {
  r <- fread(file.path(dir, "ratings.dat"), sep = ":", header = FALSE, select = c(1, 3, 5, 7),
             col.names = c("userId", "movieId", "rating", "timestamp"))
  m <- tstrsplit(readLines(file.path(dir, "movies.dat"), encoding = "UTF-8"), "::", fixed = TRUE)
  movies <- data.table(movieId = as.integer(m[[1]]), title = m[[2]], genres = m[[3]])
  list(ratings = r, movies = movies)
}

# The genre text is parsed once per MOVIE (about 10,700 rows), never once per rating
genre_matrix <- function(movies) {
  s <- strsplit(movies$genres, "|", fixed = TRUE)
  g <- sort(setdiff(unique(unlist(s)), "(no genres listed)"))
  X <- t(vapply(s, function(x) as.numeric(g %in% x), numeric(length(g))))
  dimnames(X) <- list(movies$movieId, g)
  X
}

# Same hold-out split as the HarvardX course code
course_split <- function(ratings) {
  suppressWarnings(set.seed(1, sample.kind = "Rounding"))
  i <- createDataPartition(y = ratings$rating, times = 1, p = 0.1, list = FALSE)[, 1]
  edx <- ratings[-i]; temp <- ratings[i]
  keep <- temp$movieId %in% edx$movieId & temp$userId %in% edx$userId
  list(edx = rbind(edx, temp[!keep]), validation = temp[keep])
}

# Years between a movie's release (from its title) and the rating
add_age <- function(d, movies) {
  yr <- suppressWarnings(as.integer(sub(".*\\((\\d{4})\\)\\s*$", "\\1", movies$title)))
  rated <- as.POSIXlt(d$timestamp, origin = "1970-01-01", tz = "UTC")$year + 1900L
  age <- rated - yr[match(d$movieId, movies$movieId)]
  age[is.na(age)] <- 0L
  d[, age := pmin(pmax(age, 0L), 40L)]
}

# Movie and user effects, shrunk towards zero (fitted in turns)
fit_base <- function(train, l_movie, l_user, l_age = 50, use_age = TRUE, sweeps = 3) {
  mu <- mean(train$rating)
  M <- data.table(movieId = unique(train$movieId), b_i = 0)
  U <- data.table(userId = unique(train$userId), b_u = 0)
  A <- data.table(age = 0:40, b_a = 0)
  mi <- match(train$movieId, M$movieId); ui <- match(train$userId, U$userId)
  ai <- train$age + 1L
  b_i <- M$b_i; b_u <- U$b_u; b_a <- A$b_a
  shrunk <- function(x, idx, n, l) {
    s <- numeric(n); k <- integer(n)
    z <- data.table(idx = idx, x = x)[, .(s = sum(x), k = .N), by = idx]
    s[z$idx] <- z$s; k[z$idx] <- z$k
    s / (k + l)
  }
  for (it in seq_len(sweeps)) {
    b_i <- shrunk(train$rating - mu - b_u[ui] - b_a[ai], mi, nrow(M), l_movie)
    b_u <- shrunk(train$rating - mu - b_i[mi] - b_a[ai], ui, nrow(U), l_user)
    if (use_age) b_a <- shrunk(train$rating - mu - b_i[mi] - b_u[ui], ai, 41L, l_age)
  }
  set(M, j = "b_i", value = b_i); set(U, j = "b_u", value = b_u)
  list(mu = mu, M = M, U = U, b_a = b_a)
}

predict_base <- function(fit, d) {
  b_i <- fit$M$b_i[match(d$movieId, fit$M$movieId)]; b_i[is.na(b_i)] <- 0
  b_u <- fit$U$b_u[match(d$userId, fit$U$userId)];   b_u[is.na(b_u)] <- 0
  fit$mu + b_i + b_u + fit$b_a[d$age + 1L]
}

# What each user thinks of each genre: one small ridge regression per user on the
# leftover error. Ratings are first summed by (user, genre combination).
genre_stats <- function(train, fit, movies) {
  X <- genre_matrix(movies)
  combo <- match(movies$genres, unique(movies$genres))
  Xc <- X[!duplicated(movies$genres), , drop = FALSE]
  z <- data.table(userId = train$userId,
                  combo = combo[match(train$movieId, movies$movieId)],
                  res = train$rating - predict_base(fit, train))
  agg <- z[, .(n = .N, s = sum(res)), by = .(userId, combo)]
  setorder(agg, userId)
  list(X = X, Xc = Xc, agg = agg)
}

fit_genre <- function(st, l_genre) {
  agg <- st$agg; Xc <- st$Xc; p <- ncol(Xc)
  users <- unique(agg$userId)
  end <- c(which(diff(agg$userId) != 0), nrow(agg)); start <- c(1L, head(end, -1) + 1L)
  B <- matrix(0, length(users), p, dimnames = list(users, colnames(Xc)))
  ridge <- diag(l_genre, p)
  combo <- agg$combo; n <- agg$n; s <- agg$s
  for (k in seq_along(users)) {
    j <- start[k]:end[k]
    Z <- Xc[combo[j], , drop = FALSE]
    B[k, ] <- solve(crossprod(Z, Z * n[j]) + ridge, crossprod(Z, s[j]))
  }
  list(users = users, B = B, X = st$X)
}

predict_genre <- function(g, d) {
  ui <- match(d$userId, g$users)
  mi <- match(d$movieId, as.integer(rownames(g$X)))
  out <- numeric(nrow(d))
  for (k in seq_len(ncol(g$B))) out <- out + g$B[ui, k] * g$X[mi, k]   # one column at a time
  out[is.na(out)] <- 0
  out
}

clip <- function(x) pmin(pmax(x, 0.5), 5)

# 95% interval for (RMSE of a - RMSE of b), resampling whole users
boot_diff <- function(user, y, a, b, n_boot = 1000) {
  z <- data.table(user, a = (y - a)^2, b = (y - b)^2)[, .(a = sum(a), b = sum(b), n = .N), by = user]
  set.seed(2)
  d <- replicate(n_boot, {
    i <- sample.int(nrow(z), replace = TRUE)
    sqrt(sum(z$a[i]) / sum(z$n[i])) - sqrt(sum(z$b[i]) / sum(z$n[i]))
  })
  unname(quantile(d, c(0.025, 0.975)))
}
