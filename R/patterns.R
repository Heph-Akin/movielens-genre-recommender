# Each user's rating habits, measured on training data only.
HALF_START <- 1045071094   # first half-star rating in MovieLens 10M (12 Feb 2003)

user_patterns <- function(train, base, l_agree = 5) {
  bi <- base$M$b_i[match(train$movieId, base$M$movieId)]
  bu <- base$U$b_u[match(train$userId, base$U$userId)]
  z <- data.table(userId = train$userId, rating = train$rating, x = bi,
                  y = train$rating - base$mu - bu, era = train$timestamp >= HALF_START)
  U <- z[, .(n = .N, spread = if (.N > 1) sd(rating) else NA_real_,
             n_era = sum(era), n_half = sum(era & rating %% 1 != 0),
             agree = (sum(x * y) + l_agree) / (sum(x * x) + l_agree)), by = userId]
  overall <- U[, sum(n_half) / sum(n_era)]
  U[, half_share := (n_half + 10 * overall) / (n_era + 10)]   # shrunk towards the average user
  U[is.na(spread), spread := median(U$spread, na.rm = TRUE)]
  M <- train[, .(n_m = .N, m_spread = if (.N > 1) sd(rating) else NA_real_), by = movieId]
  M[is.na(m_spread), m_spread := median(M$m_spread, na.rm = TRUE)]
  list(U = U, M = M, overall = overall)
}

pattern_features <- function(d, base, pat, stage1) {
  u <- pat$U[match(d$userId, pat$U$userId)]
  m <- pat$M[match(d$movieId, pat$M$movieId)]
  bi <- base$M$b_i[match(d$movieId, base$M$movieId)]
  era <- as.numeric(d$timestamp >= HALF_START)
  f <- data.table(
    stage1 = stage1,
    follows_crowd = (u$agree - 1) * bi,          # does this user agree with everyone else?
    user_spread = u$spread,
    spread_x_movie = (u$spread - 1) * bi,        # does this user use the whole scale?
    half_era = era,
    half_habit = era * (u$half_share - pat$overall),
    log_user_n = log(u$n), log_movie_n = log(m$n_m), movie_spread = m$m_spread)
  for (j in names(f)) set(f, which(is.na(f[[j]])), j, 0)
  f
}
