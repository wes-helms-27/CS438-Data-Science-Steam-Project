# Steam model demo · CS 438

De’Ante Agleham, Wes Helms, and Dylan Sprigg

## Run the dashboard

1.  Extract the ZIP and open the `steam-model-demo` folder as your working directory in RStudio.
2.  Install Shiny once with `install.packages("shiny")`.
3.  Run `shiny::runApp()` in the R console, or open `app.R` and click **Run App**.

The dataset is bundled at `data/steam.csv`. The dashboard fits the models when it starts. Click **Run all five models** in the Overview to demonstrate a fresh fit. Use **Models** for the plots, held-out metrics, and expandable R snippets, then **Compare & discuss** for the results and audience questions.

To run the original analysis from the same project directory, use `source("archive/steam_five_visualization_models.R")` in RStudio. It prints the original summaries and creates the five plots in the Plots pane.

## Suggested repository layout

| Path | What belongs there |
|----|----|
| `app.R` | Shiny dashboard entry point |
| `R/data.R` | Shared loading and derived columns |
| `R/models/` | One R script per model, numbered in demo order |
| `data/steam.csv` | Single canonical copy used by the models and dashboard |
| `analysis/eda.R` | Your existing exploratory script |
| `docs/` | Assignment PDFs, proposal, and exploration report |
| `demo/` | Speaker notes and rehearsal materials |
| `outputs/figures/` | Generated plots for reports or as a presentation fallback |
| `archive/` | Original combined model script and retired starter/template files |
| `DataScience.Rproj` | Existing RStudio project file at the root |

The package contains the dashboard, model scripts, bundled dataset, demo guide, fallback figures, and original model script. The other paths above show where existing repository material can go. Use one active dashboard entry point and remove the extra copy of `steam.csv` after checking that scripts point to the root `data/` folder. Move the five existing PNGs into `outputs/figures/`. Keep the other source CSVs together under `data/` if another part of the project uses them.

## Files for the code submission

Include `app.R`, `R/data.R`, and all five files under `R/models/`. Include `data/steam.csv` with the runnable project if the submission system allows it. The rubric lists a separate individual reflection. Each person should complete theirs using their own contribution and the feedback heard during the demo.
