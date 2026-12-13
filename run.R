# Usage: Rscript run.R [data_dir]     (data_dir holds ratings.dat and movies.dat)
source("R/functions.R"); source("R/patterns.R"); source("R/original_approach.R")
args <- commandArgs(trailingOnly = TRUE)
dir <- if (length(args)) args[1] else "data/ml-10M100K"
out <- Sys.getenv("OUT_DIR", ".")
dir.create(file.path(out, "results"), showWarnings = FALSE, recursive = TRUE)
if (!file.exists(file.path(dir, "ratings.dat"))) {
  dir.create("data", showWarnings = FALSE)
  zip <- "data/ml-10m.zip"
  options(timeout = 600)
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", zip, mode = "wb")
  unzip(zip, exdir = "data")
}
t0 <- Sys.time()
d <- load_ml10m(dir); movies <- d$movies
s <- course_split(d$ratings); rm(d)
edx <- add_age(s$edx, movies); val <- add_age(s$validation, movies); rm(s)

## 1. Choose the shrinkage strengths inside edx only (the hold-out is not touched)
set.seed(3)
i <- sample.int(nrow(edx), round(0.2 * nrow(edx)))
tr <- edx[-i]; te <- edx[i]
te <- te[movieId %in% tr$movieId & userId %in% tr$userId]
grid <- CJ(l_movie = c(0.5, 1, 2, 4, 6), l_user = c(2, 4, 6, 8, 10))
grid[, rmse := mapply(function(a, b) RMSE(te$rating, clip(predict_base(fit_base(tr, a, b), te))), l_movie, l_user)]
best <- grid[which.min(rmse)]
base <- fit_base(tr, best$l_movie, best$l_user)
st <- genre_stats(tr, base, movies)
gg <- data.table(l_genre = c(1, 2, 5, 10, 20, 40, 80))
gg[, rmse := sapply(l_genre, function(l) RMSE(te$rating, clip(predict_base(base, te) + predict_genre(fit_genre(st, l), te))))]
l_genre <- gg$l_genre[which.min(gg$rmse)]
# Rating habits: their weights are learnt on the inner test rows, which the features never saw
g1 <- fit_genre(st, l_genre)
s1 <- predict_base(base, te) + predict_genre(g1, te)
blend <- lm(res ~ ., data = cbind(res = te$rating - s1, pattern_features(te, base, user_patterns(tr, base), s1)))
fwrite(data.table(term = names(coef(blend)), weight = unname(coef(blend))), file.path(out, "results/habit_weights.csv"))
# How much worse the inner-test error gets when one group of habits is left out
ft <- pattern_features(te, base, user_patterns(tr, base), s1); ft$res <- te$rating - s1
groups <- list("Agreement with the crowd" = "follows_crowd", "How much of the scale the user uses" = c("user_spread", "spread_x_movie"),
               "Half-star habit" = c("half_era", "half_habit"), "How much the user and movie are rated" = c("log_user_n", "log_movie_n"),
               "How divisive the movie is" = "movie_spread")
full <- RMSE(ft$res, predict(blend))
abl <- data.table(habit = names(groups), rmse_increase = sapply(groups, function(g)
  RMSE(ft$res, fitted(lm(res ~ ., data = ft[, setdiff(names(ft), g), with = FALSE]))) - full))
fwrite(abl, file.path(out, "results/habit_ablation.csv"))
rm(ft)
fwrite(grid, file.path(out, "results/tuning_movie_user.csv"))
fwrite(gg, file.path(out, "results/tuning_genre.csv"))
rm(tr, te, st, base, g1, s1); invisible(gc())

## 2. Refit on all of edx and score the hold-out
y <- val$rating
preds <- list()
preds[["Mean rating only"]] <- rep(mean(edx$rating), nrow(val))
no_age <- fit_base(edx, best$l_movie, best$l_user, use_age = FALSE)
preds[["Movie + user effects"]] <- clip(predict_base(no_age, val))
full_base <- fit_base(edx, best$l_movie, best$l_user)
preds[["+ movie age at rating"]] <- clip(predict_base(full_base, val))
genre <- fit_genre(genre_stats(edx, full_base, movies), l_genre)
preds[["+ each user's genre taste"]] <- clip(predict_base(full_base, val) + predict_genre(genre, val))
s1 <- predict_base(full_base, val) + predict_genre(genre, val)
pat <- user_patterns(edx, full_base)
preds[["+ each user's rating habits"]] <- clip(s1 + predict(blend, pattern_features(val, full_base, pat, s1)))
orig <- original_model(edx, val, movies)
preds[["2022 model, leak removed"]] <- orig$clean

res <- data.table(model = names(preds), rmse = sapply(preds, RMSE, y = y))
res <- rbind(res, data.table(model = "2022 model as written (leaks, not valid)", rmse = RMSE(y, orig$leaky)))
ci <- boot_diff(val$userId, y, preds[["+ movie age at rating"]], preds[["+ each user's genre taste"]])
gain <- res[model == "+ movie age at rating", rmse] - res[model == "+ each user's genre taste", rmse]
ci2 <- boot_diff(val$userId, y, preds[["+ each user's genre taste"]], preds[["+ each user's rating habits"]])
gain2 <- res[model == "+ each user's genre taste", rmse] - res[model == "+ each user's rating habits", rmse]
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
fwrite(res, file.path(out, "results/holdout_rmse.csv"))
fwrite(data.table(n_edx = nrow(edx), n_validation = nrow(val), l_movie = best$l_movie, l_user = best$l_user,
                  l_genre = l_genre, genre_gain = gain, genre_gain_low = ci[1], genre_gain_high = ci[2], habit_gain = gain2, habit_gain_low = ci2[1], habit_gain_high = ci2[2],
                  minutes = mins), file.path(out, "results/run_summary.csv"))
source("R/figures.R")
make_figures(edx, val, movies, preds, gg, res, genre, file.path(out, "figures"))
habit_figures(edx, pat, genre, file.path(out, "figures"))
print(res); cat(sprintf("\nGenre gain %.4f (95%% CI %.4f to %.4f); %.1f minutes\n", gain, ci[1], ci[2], mins))
cat(sprintf("Rating habits gain %.4f (95%% CI %.4f to %.4f)\n", gain2, ci2[1], ci2[2]))
