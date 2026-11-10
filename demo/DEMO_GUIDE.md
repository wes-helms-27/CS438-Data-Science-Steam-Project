# Steam Store Games · Demo speaker notes

**Timing:** About 6 minutes, followed by class feedback.

| Time       | Speaker  | Dashboard                              |
|------------|----------|----------------------------------------|
| 0:00–2:10  | Wes      | Overview and Model 1                   |
| 2:10–3:35  | De’Ante  | Models 2 and 3                         |
| 3:35–6:00  | Dylan    | Models 4 and 5, then Compare & discuss |
| After 6:00 | Everyone | Class feedback                         |

## Wes · Project overview and Model 1

**Open Overview.** “We wanted to see whether a few basic Steam features could help us predict a game’s price, how positively it was reviewed, or how long people played it.”

- The dataset has **27,075 titles** from a May 2019 Steam Store and SteamSpy snapshot. Each row is one title. Ownership is an estimated bracket, prices are in GBP, and playtime is in minutes.
- We built five single-predictor linear regressions. Each model splits its eligible titles roughly in half for training and testing. Our baseline is the training-set average, used as the prediction for every test title.
- Click **Run all five models**. Once the completion message appears, open **Models → Price**.

**Model 1 · Can estimated ownership predict price?** Open **1. Price** and expand **Show model-building code**. Point to the four ownership brackets and `lm(price ~ owners)`. Then collapse the code and walk through the plot.

1.  **Point to a blue box.** “Each row is an estimated ownership bracket. The box shows the middle half of the actual prices for games we held out. The line inside is the median.”
2.  **Point to an orange dot and the dashed line.** “Our model learns one average price per bracket from the training games. That’s the orange dot. Our baseline makes one guess for every game, shown by the dashed line.”
3.  **Compare the dots with the line and the width of the boxes.** “The guesses change a little by bracket, but actual prices vary much more. Test MSE was **43.66** for the model and **43.81** for the baseline. That’s just **0.33%** lower. On this split, ownership bracket alone barely improved our predictions.”

**If someone asks about the old chart:** The x-axis showed predicted price, so all games in the same ownership bracket shared an x-coordinate. Their actual prices varied, which made their errors stack vertically. The new chart labels the brackets directly. Prices beyond the whiskers are hidden for readability and still count in the error calculation.

**Handoff.** “De’Ante will show how we used the same approach to predict positive reviews.”

## De’Ante · Models 2 and 3

**Model 2 · Can median playtime predict positive-review percentage?** Open **Playtime & ratings**. We kept titles with at least 50 reviews and 1–1,000 minutes of recorded median playtime. Show the fitted line and point to how widely the dots spread around it. The model reduced test MSE by **0.82%**, so playtime alone improved predictions only slightly on this split.

**Model 3 · Can platform support predict positive-review percentage?** Open **Platforms**. With at least 50 reviews per title, we compare Windows-only titles with titles available on multiple platforms. The model predicts one review percentage for each group. Point to the boxplots, which show held-out prediction errors around the zero line. The MSE reduction was **3.28%**. The outlier markers are hidden in the plot, and those errors are still counted in the metric.

**Handoff.** “Dylan will cover release year and achievements, then compare all five results.”

## Dylan · Models 4 and 5

**Model 4 · Can release year predict positive-review percentage?** Open **Release year**. We used releases from 2014 onward with at least 50 reviews. The line estimates how positive-review percentage changes with each additional release year. The data only capture part of 2019. The model reduced test MSE by **1.74%**.

**Model 5 · Can achievement count predict median playtime?** Open **Achievements**. We kept titles with up to 100 achievements and 1–1,000 minutes of recorded median playtime. Point to the fitted line and the variation around it. The model reduced test MSE by **3.03%** and had an RMSE of about **196 minutes**.

**Open Compare & discuss.** “All five models improved on their own baseline, but the gains were small. Platform support gave the biggest relative improvement at 3.28%. MSE is the average squared prediction error, so a lower value is better. We compare each model with its own baseline because the outcomes and samples differ.”

## Class feedback

Pick one or two questions and give classmates time to answer.

- What extra feature would you add, and which model do you think it would help?
- Would you model free-to-play and paid games separately? What would you compare?
- How might the results change if we trained on older releases and tested on newer ones?
- Would you judge price predictions by MSE or by mean absolute error in pounds? Which would you rather explain to a game developer?
- Which plot made the result clearest? What would you change in one of the other plots?

Restate a classmate’s suggestion and explain how you could test it. For example, compare a price model with and without genre on the same held-out titles to see whether adding genre improves predictions.

If asked whether this would work on games released today, explain that we tested on random titles held out from a historical snapshot. A later-release holdout would test how well the model predicts newer games.

## Results and backup

| Model                       | Test titles |  Test MSE | Baseline MSE | MSE reduction |
|-----------------------------|------------:|----------:|-------------:|--------------:|
| 1\. Ownership → price       |      12,368 |     43.66 |        43.81 |         0.33% |
| 2\. Playtime → reviews      |       2,535 |    289.44 |       291.83 |         0.82% |
| 3\. Platforms → reviews     |       5,909 |    287.93 |       297.70 |         3.28% |
| 4\. Release year → reviews  |       5,098 |    297.94 |       303.22 |         1.74% |
| 5\. Achievements → playtime |       2,714 | 38,247.73 |    39,441.66 |         3.03% |

Before presenting, open the app, check all five plots, and rehearse the handoffs. If the live refit is slow, use the results loaded at startup. If Shiny fails, use the plots in `outputs/figures/`, the model scripts in `R/models/`, and the table above. Afterward, jot down a classmate’s suggestion and how you would test it for the individual reflection.
