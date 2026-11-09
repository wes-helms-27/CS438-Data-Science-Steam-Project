# Steam Games Explorer

A Shiny starter for the CS438 Steam project. This is an implementation scaffold, not a completed analysis. No data or trained models are bundled.

## Run
1. Install R and open RStudio.
2. Install packages: `install.packages(c("shiny", "ggplot2"))`.
3. Create a `data` folder beside `app.R` and place your dataset at `data/steam.csv`.
4. Open app.R and select Run App, or run `shiny::runApp("path/to/steam-dashboard")`. The app loads the local CSV automatically, bypassing the browser upload size limit.
5. The sidebar upload is an optional override and retains Shiny's upload size limit. Restart the app after replacing the local CSV.

## Dashboard mockup for the exploration report
The page has a title and historical dataset description. The left sidebar contains CSV upload, genre, platform, free/paid filters, axis selections, a log transform toggle, and filtered-data download. The main area has tabs for Overview, Relationships, Genre comparisons, Platforms and releases, Data quality, and planned Models.

Capture screenshots after loading your dataset and insert them into the team's exploration PDF. Explain each chart's connection to a proposal question. Add your names, project title, descriptive statistics, findings written in full paragraphs, and intended models with named owners. The starter does not replace that written submission.

## Mapping to proposal questions
1. Price versus owners: Relationships, price versus estimated owners.
2. Reviews versus owners/playtime: Relationships, select review share and owner or playtime metrics. Extend with total review count to distinguish volume from sentiment.
3. Genres/categories versus engagement: Genre comparisons; add a category selector using the same semicolon-splitting approach.
4. Platform support versus owners/ratings: Platforms and releases.
5. Release date versus success: Platforms and releases, release-year medians.
6. Achievements versus playtime/ratings: Relationships, achievements versus playtime or review share.

## Future project work
- October 2 exploration: load and inspect data; resolve missing values and duplicate app IDs; export descriptive statistics and charts; write supported findings; include mockups and model owners.
- November 9 models: define an operational success target. A manageable first model predicts log1p owner-range midpoint from metadata. Compare a linear model with a tree-based model using the same held-out split and a simple baseline. Report MAE/RMSE, including original-unit interpretation, and inspect residuals. Fit preprocessing only on training data. Keep review/playtime metrics out if the claimed use is forecasting at launch; those are post-release measurements. Clearly label retrospective analyses if including them.
- December 4 final code/dashboard: integrate model results, add category/year/price-range filters, tooltips, sample counts per group, distributions, error handling, reproducible dependencies, and a README documenting how to run the code and who contributed each part.
- December 8 at noon video: prepare the required 9–11 minute presentation, cover domain, cleaning, analysis, dashboard, model evaluation, recommendations, limitations, and comparisons with published work. Divide delivery approximately equally among members.
- December 9 at 8am demo: rehearse common filter combinations and explanations of model choices.

## Interpretation limits
Owners are reported in ranges; their midpoints are approximate ownership estimates, not confirmed unit sales or revenue. This is the historical snapshot described in the proposal, not the current Steam market. Multi-label genres overlap. Review percentages with very few reviews are unstable. Release year mixes game age and cohort effects. Associations do not show that price, platform support, or genre causes success. Required age zero should not automatically be interpreted as suitable for children.

## Validation
This environment did not have R installed, so the app has not been executed. Test in RStudio with the real CSV before relying on its output. Check empty filter results, unrated games, missing values, owner range parsing, duplicate IDs, and chart units. Independently spot-check summary statistics against your existing analysis.
