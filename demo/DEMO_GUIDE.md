# Steam model demo · speaker guide

Suggested runtime is **6 minutes plus questions**. The speaker assignments are a starting point for the group to adjust.

| Time | Speaker | Dashboard action and talking points |
|----|----|----|
| 0:00–1:10 | De’Ante | Open **Overview**. “We asked whether a few easy-to-understand Steam features help predict price, reviews, or playtime.” Describe the May 2019 Steam Store and SteamSpy snapshot, one row per title, and the units. Click **Run all five models** and let the status update. |
| 1:10–2:10 | De’Ante | Open **Price**, then expand **Show model-building code**. Point out the ownership filter, `lm(price ~ owners)`, and `predict()` on the held-out rows. A categorical predictor gives one fitted price per bracket. Point at the four vertical bands and explain that a positive residual means the actual price was higher. |
| 2:10–3:35 | Wes | Open **Playtime & ratings**, then **Platforms**. Playtime is numeric, so show the fitted slope and the scatter around it. Platform support gives two group means, so show the boxplots of held-out errors. Explain that both review models use titles with at least 50 reviews. Describe the 80/20 split and the training-mean baseline. |
| 3:35–4:55 | Dylan | Open **Release year**, then **Achievements**. Explain why each numeric predictor gives a straight line. Point out that the 2019 snapshot gives only part of that release year, and that the achievement model covers a restricted playtime and achievement range. |
| 4:55–6:00 | Dylan, then all | Open **Compare & discuss**. Report the largest relative MSE reduction and how closely the baseline matches the price model. Invite classmates to suggest another predictor, pause for answers, and let the speaker responsible for the relevant model respond. |

## What to say when showing results

- **MSE** is the average of squared prediction errors on held-out titles. Squaring gives big misses more weight. **RMSE** takes the square root to put error back in GBP, percentage points, or minutes.
- **Baseline** means guessing the average outcome in the training data for every test title. Compare model and baseline on the same rows. The filtered samples and outcome units vary, so interpret each model within its own sample.
- All five models extend an exploratory figure from the group’s report. Figure 3 counted games by genre and remains a descriptive result. The demo follows the fitted models in the supplied R script.

## Results to rehearse

These are the held-out results from the bundled CSV and seed 438.

| Model                      | Test titles |  Test MSE | Baseline MSE | MSE reduction |
|----------------------------|------------:|----------:|-------------:|--------------:|
| Price from ownership       |       4,947 |     47.01 |        47.09 |         0.18% |
| Ratings from playtime      |       1,014 |    282.22 |       285.16 |         1.03% |
| Ratings from platforms     |       2,363 |    284.08 |       293.30 |         3.14% |
| Ratings from release year  |       2,039 |    299.66 |       301.89 |         0.74% |
| Playtime from achievements |       1,086 | 33,597.97 |    34,916.59 |         3.78% |

“All five models beat their own baseline on these splits, but the improvements were small. Achievements gave the largest relative reduction, about 3.8%, and the model still had an RMSE of about 183 minutes. Ownership improved price prediction by less than 0.2%.”

## Feedback and rehearsal

Ask “Which additional feature would you try, and why?” Follow up by restating the suggestion and naming how you would test it. For example, “You’d add genre because games in different genres may have different typical playtimes. We could compare an achievements-plus-genre model with the same held-out baseline and see if the error drops.”

If someone asks whether the results apply to games launching today, explain that the data are a historical snapshot and the split holds out random titles. A chronological holdout would answer a different question about predictions for later releases.

Before presenting, open the dashboard, verify all five plots, and practice each handoff aloud. Keep the Overview ready when screen sharing. If a live refit is slow, use the results that were computed at startup. If Shiny fails, show the bundled PNGs in `outputs/figures/` and use the results table below alongside the model scripts. After the demo, each member can record the feedback they heard and how they would act on it for their individual reflection.
