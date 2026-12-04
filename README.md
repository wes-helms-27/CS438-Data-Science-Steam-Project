# Steam Store Games · CS 438

De’Ante Agleham, Wes Helms, and Dylan Sprigg

This project looks at what Steam’s catalog data can tell us about game prices, player reviews, and playtime. We took five questions from our exploratory analysis and built a simple prediction model for each. The Shiny dashboard brings together the R code, plots, and test results.

## Getting started

1.  Extract the project and open the folder containing `app.R` in RStudio. Set that folder as your working directory.
2.  Install Shiny once by running `install.packages("shiny")` in the R console.
3.  Open `app.R` and click **Run App**, or run `shiny::runApp()` from the project folder.

The project uses R, Shiny, and the included `data/steam.csv`. The dashboard runs locally. To run the original analysis in the R console, use:

``` r
source("archive/steam_five_visualization_models.R")
```

This prints the model summaries and errors and draws the five plots in RStudio.

## Using the dashboard

- **Overview** introduces the dataset and evaluation method. The five models are fitted at startup. Click **Run all five models** to fit them again and see how long the run takes.
- **Models** lets you switch between the five analyses. Each view shows a plot, the test errors, the fitted coefficients, and an expandable section with the R code used to build and evaluate the model.
- **Compare & discuss** shows how much each model improved on its own baseline.

## Data and models

The dataset contains 27,075 titles from a May 2019 snapshot of the Steam catalog. It combines Steam Store and SteamSpy data and includes price in British pounds, estimated ownership ranges, platforms, release dates, achievement counts, review counts, and recorded median playtime in minutes. We calculate each title’s positive-review percentage from its positive and total review counts.

Data source: [Steam Store Games by Nik Davis](https://www.kaggle.com/datasets/nikdavis/steam-store-games).

| Model | What it predicts | Titles included |
|----|----|----|
| 1\. Ownership | Price from estimated ownership range | Titles in the four lowest ownership brackets |
| 2\. Playtime | Positive-review percentage from median playtime | At least 50 reviews and 1–1,000 minutes of recorded median playtime |
| 3\. Platforms | Positive-review percentage from platform support | Windows-only or multi-platform titles with at least 50 reviews |
| 4\. Review tree | Whether reviews are at least 80% positive, using price, platforms, genres, and player modes | At least 50 reviews, including free games |
| 5\. K-means | Groups with similar playtime and review percentage | At least 50 reviews, 1–1,000 playtime minutes, and the selected ownership threshold |

Each model uses one predictor in a linear regression. A numeric predictor gives a fitted line. A categorical predictor gives a fitted average for each group. After filtering, Each model uses a roughly 50/50 train/test split. Each split uses a fixed random seed. The baseline predicts the training-set average for every test title.

Mean squared error (MSE) averages squared prediction errors, giving larger misses more weight. Root mean squared error (RMSE) expresses the error in the original units. Each model beat its own baseline by a small margin on its test split. The platform support model had the largest MSE reduction at 3.28%. The achievements model reduced MSE by 3.03%, with a test RMSE of about 196 minutes. These results describe the filtered samples from the 2019 snapshot.

## Project files

| Path | Contents |
|----|----|
| `app.R` | Shiny dashboard |
| `R/data.R` | Loads the CSV and calculates shared fields |
| `R/models/` | Five scripts for fitting, evaluating, and plotting the models |
| `data/steam.csv` | Dataset used by all five models |
| `demo/DEMO_GUIDE.md` | Speaker notes and test results |
| `outputs/figures/` | Exported model plots |
| `archive/steam_five_visualization_models.R` | Original combined analysis script |

For the wider project repository, keep the exploratory script in `analysis/` and the proposal, exploration report, and assignment materials in `docs/`. Use the root `data/` directory for shared data files.
