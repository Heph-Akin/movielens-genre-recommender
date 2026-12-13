# MovieLens 10M: rating prediction with genre taste

An update of my 2022 HarvardX capstone ([movie-lens](https://github.com/Heph-Akin/movie-lens)), written in R. It predicts how a user will rate a film.

## Results

RMSE on the course hold-out set (999,999 ratings; lower is better), trained on 9,000,055.

| Model | RMSE |
|---|---|
| Mean rating only | 1.0612 |
| 2022 linear model, leak removed | 0.8785 |
| Movie + user effects | 0.8632 |
| + movie age at rating | 0.8628 |
| + each user's genre taste | 0.8430 |
| **+ each user's rating habits** | **0.8327** |

- Genre taste lowers RMSE by 0.0198 (95% interval 0.0192 to 0.0205).
- Rating habits lower it by a further 0.0103 (95% interval 0.0100 to 0.0107).
- Movie age adds very little (0.0004).
- The habits step was added after the genre model had already been scored once on the hold-out set. Its weights were fitted on training data only.
- The course target was 0.87750. The 2022 model only met it because of the leak; this one meets it without.
- The full run, including tuning, took about 4 minutes with about 4.5 GB of memory on 2 CPU cores.

![What each step adds](figures/eval_models.png)

## What changed since 2022

- **Genre is now used properly.** The old model turned each genre *combination* into an arbitrary number. This one learns how much each user likes each of the genres.
- **Cheap to compute.** Genre text is parsed once per film, not once per rating, and each user's taste is a small ridge regression.
- **A leak is fixed.** In the 2022 code, the movie and user averages for the final hold-out set were calculated from that set's own ratings, so its reported RMSE of 0.8446 is not a valid score. `run.R` reproduces that figure (0.84457) and then scores the same model without the leak (0.8785).

## Method

`rating = mean + movie + user + movie age at rating + user's genre taste + a correction from rating habits`

The habits are: how closely the user agrees with the crowd, how much of the scale they use, whether they give half stars (only possible from February 2003), how many ratings the user and film have, and how divisive the film is. A small linear model weighs them.

Each effect is shrunk towards zero when there is little data. Shrinkage strengths are chosen on a split of the training data only. The hold-out set (the course's 10% split) is only used for scoring. A 95% interval for each gain comes from resampling users.

Movie effects already contain each film's genre, so genre can only add something through *who* is watching. That is why the genre term is per user.

## Which habits matter

How much the error on training-only test rows rises when one group is left out:

| Habit left out | RMSE increase |
|---|---|
| Agreement with the crowd | 0.0082 |
| How often the user and film are rated | 0.0001 |
| How divisive the film is | 0.00002 |
| Half-star habit | 0.000005 |
| How much of the scale the user uses | 0.000003 |

Half stars turn out to add almost nothing. Whether a user tends to agree with everyone else is what counts.

## Charts

| Data | Model |
|---|---|
| ![](figures/eda_ratings.png) | ![](figures/eval_genre_tuning.png) |
| ![](figures/eda_ratings_per_movie.png) | ![](figures/eval_by_movie_popularity.png) |
| ![](figures/eda_genre_volume.png) | ![](figures/eval_by_user_activity.png) |
| ![](figures/eda_genre_mean.png) | ![](figures/eval_predicted_vs_actual.png) |
| ![](figures/eda_half_stars_over_time.png) | ![](figures/eda_user_half_habit.png) |
| ![](figures/eda_user_spread.png) | ![](figures/eda_favourite_genre.png) |

## Run it

Needs R with `data.table`, `caret`, `ggplot2`, `scales` and (for tests) `testthat`.

```
Rscript run.R                      # downloads MovieLens 10M into data/
cd tests && Rscript -e 'testthat::test_file("test_functions.R")'
```

Scores are written to `results/`, charts to `figures/`.

## Data

MovieLens 10M from [GroupLens](https://grouplens.org/datasets/movielens/10m/). Their terms do not allow redistribution, so the data is not in this repository.

F. Maxwell Harper and Joseph A. Konstan (2015). The MovieLens Datasets: History and Context. ACM Transactions on Interactive Intelligent Systems 5(4).

## Limits

- The split is random, not by time, to stay comparable with the course. Real recommenders predict the future, which is harder.
- New users and new films get only the parts of the model that have data.
- Matrix factorisation would probably score better; this version favours a model that is easy to explain.

## AI assistance

The 2026 update was written with Claude (Anthropic).

## Licence

MIT for the code.
