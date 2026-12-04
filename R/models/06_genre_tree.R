# Model 6: Predict a mutually exclusive gameplay genre.
# This file is sourced automatically by app.R. It does not change R/data.R
# or depend on helper functions from the earlier dashboard implementation.

# Candidate predictors. Genre labels and SteamSpy tags are excluded to avoid
# giving the classifier the answer. Post-release measurements are optional.
# PREDICTOR DEFINITIONS
# Names are human-readable UI labels; values are internal data columns.
# Only the first eight are selected by default, avoiding post-release
# measurements in the initial model.
genre_tree_features <- c(
  "Price (GBP)" = "price",
  "Achievements" = "achievements",
  "Release year" = "year",
  "Platform count" = "platform_count",
  "Single-player support" = "singleplayer",
  "Multiplayer / co-op support" = "multiplayer",
  "Required age (0 = unspecified)" = "required_age",
  "English support" = "english",
  "Estimated owners (lower bound)" = "owner_lower",
  "Positive review percentage" = "positive_percent",
  "Total reviews" = "total_reviews",
  "Median playtime (minutes)" = "median_playtime"
)
# Remove display names to obtain the actual column names used in formulas.
genre_tree_defaults <- unname(genre_tree_features[1:8])

# Prepare only the fields needed by this model, leaving the other models' data
# untouched. This works with the original steam.csv and the existing load_steam().
# DATA PREPROCESSING
# Create a model-specific data frame without mutating the shared dataset.
# The Shiny server caches the prepared result for subsequent fits.
genre_tree_prepare <- function(steam) {
  d <- steam
  # Validate the source schema before deriving features. A clear missing
  # column error is preferable to a later obscure fitting failure.
  required <- c("genres", "categories", "platforms", "owners", "price",
                "achievements", "release_date", "required_age", "english",
                "positive_ratings", "negative_ratings", "median_playtime")
  missing <- setdiff(required, names(d))
  if (length(missing)) stop("Missing Steam fields: ", paste(missing, collapse = ", "))

  # Convert numeric fields safely, including fields stored as factors or
  # character strings. Invalid, infinite and negative values become NA;
  # valid zeros (e.g., free games or no achievements) are retained.
  for (v in intersect(c("price", "achievements", "required_age", "english",
                         "positive_ratings", "negative_ratings", "median_playtime"), names(d))) {
    x <- suppressWarnings(as.numeric(as.character(d[[v]])))
    x[!is.finite(x) | x < 0] <- NA_real_
    d[[v]] <- x
  }
  # English support is a binary indicator, so discard other numeric codes.
  d$english[!d$english %in% c(0, 1)] <- NA_real_
  # Extract release year from the leading four characters of the date.
  # Unparseable years become NA rather than interrupting the model.
  d$year <- suppressWarnings(as.integer(substr(as.character(d$release_date), 1, 4)))
  # Combine positive and negative review counts. Review percentages are
  # undefined for titles with no reviews, so use NA instead of dividing by zero.
  d$total_reviews <- d$positive_ratings + d$negative_ratings
  d$positive_percent <- ifelse(d$total_reviews > 0,
                               100 * d$positive_ratings / d$total_reviews, NA_real_)

  # SteamSpy reports ownership intervals, so filtering uses the lower bound.
  # Trim surrounding spaces and validate the ownership interval syntax.
  # The lower endpoint is used as a conservative filter, not an exact count.
  owners <- trimws(as.character(d$owners))
  valid <- !is.na(owners) & grepl("^[0-9]+-[0-9]+$", owners)
  d$owner_lower <- rep(NA_real_, nrow(d))
  d$owner_lower[valid] <- as.numeric(sub("-.*", "", owners[valid]))

  # Split semicolon-delimited categories into individual labels.
  # Normalize each semicolon-separated string into a vector of unique,
  # nonempty tags. Missing fields become empty vectors.
  tokens <- function(x) {
    x <- ifelse(is.na(x), "", as.character(x))
    lapply(strsplit(x, ";", fixed = TRUE), function(z) {
      z <- trimws(z)
      unique(z[nzchar(z)])
    })
  }
  # Lowercase platform and category labels for consistent matching.
  # Preserve genre capitalization to match the priority vector below.
  platform_list <- tokens(tolower(d$platforms))
  category_list <- tokens(tolower(d$categories))
  genre_list <- tokens(d$genres)
  # Count distinct supported platforms; an empty list represents missing
  # information, not a confirmed zero-platform title.
  d$platform_count <- lengths(platform_list)
  d$platform_count[d$platform_count == 0] <- NA_integer_
  # Convert category membership to numeric 0/1 indicators. The multiplayer
  # regular expression also recognizes co-op and alternate spellings.
  d$singleplayer <- as.integer(vapply(category_list, function(z) "single-player" %in% z, logical(1)))
  d$multiplayer <- as.integer(vapply(category_list, function(z) any(grepl("multi-player|multiplayer|co-op", z)), logical(1)))
  # Distinguish missing category information from an explicit absence
  # of single-player or multiplayer support.
  d$singleplayer[lengths(category_list) == 0] <- NA_integer_
  d$multiplayer[lengths(category_list) == 0] <- NA_integer_
  # Reassemble the cleaned genre tokens before assigning a single class.
  d$genres <- vapply(genre_list, paste, character(1), collapse = ";")
  # Classify once, not every time the filters or leaf slider change.
  d$game_genre <- factor(classify_game_genre(d$genres), levels = genre_priority)
  # Return only the columns needed by the classifier, reducing the size
  # of data frames passed around during reactive updates.
  d[, unique(c(unname(genre_tree_features), "game_genre")), drop = FALSE]
}

# Assign one gameplay class per title. More specific genres take priority
# over broad labels; publishing status and content descriptors are ignored.
# Titles with no recognized gameplay genre are excluded, not called "Other".
# TARGET CLASSIFICATION
# The order is a project-defined heuristic, not an official Steam
# hierarchy. It maps overlapping labels to mutually exclusive classes.
genre_priority <- c("Racing", "Sports", "RPG", "Simulation", "Strategy",
                    "Adventure", "Action", "Casual")
# For each game, find recognized labels in priority order. For example,
# Action;Adventure;RPG becomes RPG. Unrecognized labels produce NA.
classify_game_genre <- function(genres) {
  vapply(strsplit(as.character(genres), ";", fixed = TRUE), function(z) {
    matches <- genre_priority[genre_priority %in% trimws(z)]
    if (length(matches)) matches[1] else NA_character_
  }, character(1))
}

# Grow the full tree only when filters or candidate predictors change.
# Input is the already prepared, compact model data frame.
# TRAINING STAGE
# Validate predictors, filter the prepared rows, split into train/test
# sets and grow the full CART tree. Leaf-limit changes bypass this stage.
grow_genre_tree <- function(prepared, features = genre_tree_defaults,
                            min_owners = 0, min_reviews = 0) {
  if (!length(features) || !all(features %in% unname(genre_tree_features))) {
    stop("Select at least one valid predictor.")
  }
  # Work on a local copy. Zero thresholds disable their respective filters;
  # positive thresholds restrict ownership lower bounds and review counts.
  d <- prepared
  if (min_owners > 0) d <- subset(d, owner_lower >= min_owners)
  if (min_reviews > 0) d <- subset(d, total_reviews >= min_reviews)
  # Keep only selected predictors and response for training and testing.
  # When playtime is selected, exclude zero recorded playtime. Then keep
  # only the selected predictors and target, dropping incomplete rows.
  if ("median_playtime" %in% features) d <- subset(d, median_playtime > 0)
  d <- d[, c(features, "game_genre"), drop = FALSE]
  d <- d[complete.cases(d), , drop = FALSE]
  # Count observations in each of the eight factor levels, including levels
  # with no remaining observations after filtering.
  counts <- table(d$game_genre)
  # Keep the class definitions stable across filter settings; do not silently
  # discard rare classes or change the meaning of the target.
  if (any(counts < 10)) {
    stop("Need at least 10 games per genre. Relax filters or remove predictors with missing data. Low-count genres: ",
         paste(names(counts)[counts < 10], collapse = ", "))
  }

  # Sample within each class to retain genre representation in both splits.
  # Set the RNG seed for reproducible sampling with unchanged inputs.
  set.seed(438)
  # Group row indices by genre and sample floor(n/2) from each group.
  # The remaining rows form the held-out test set; stratification retains
  # representation of each genre in both partitions.
  groups <- split(seq_len(nrow(d)), d$game_genre)
  train_idx <- sort(unlist(lapply(groups, function(idx) sample(idx, floor(length(idx) / 2)))))
  train <- d[train_idx, , drop = FALSE]
  test <- d[-train_idx, , drop = FALSE]
  # A constant feature cannot produce an informative split. Check variation
  # using training rows only, then remove unusable predictors.
  features <- features[vapply(train[, features, drop = FALSE],
                              function(x) length(unique(x)) > 1, logical(1))]
  if (!length(features)) stop("Selected predictors have no variation in the training data.")

  # Grow a tree using training data only. CART chooses useful split variables
  # and thresholds. Retain its pruning path for later slider adjustments.
  # reformulate constructs game_genre ~ predictor1 + predictor2 + ... .
  # method = "class" requests multiclass classification. cp = 0 allows
  # growth without an initial positive complexity cutoff; minsplit = 40
  # requires 40 observations to attempt a split, minbucket = 20 requires
  # 20 in a terminal node, maxdepth = 6 caps depth, and xval = 0 disables
  # internal cross-validation because a separate test set is retained.
  full <- rpart::rpart(reformulate(features, response = "game_genre"),
                       data = train, method = "class",
                       control = rpart::rpart.control(cp = 0, minsplit = 40,
                                                      minbucket = 20, maxdepth = 6, xval = 0))
  # Return the unpruned fit and test rows together with the training
  # majority class and metadata needed for subsequent evaluation.
  list(full = full, test = test, rows = nrow(d), train = nrow(train),
       majority = names(which.max(table(train$game_genre))),
       counts = counts, features = features)
}

# Changing the leaf limit only prunes and evaluates the existing tree.
# PRUNING AND EVALUATION STAGE
# Validate the requested cap and prune the existing fit rather than
# retraining it. This keeps the test partition fixed for leaf adjustments.
evaluate_genre_tree <- function(grown, max_leaves = 8) {
  if (length(max_leaves) != 1 || !is.finite(max_leaves) || max_leaves < 1) {
    stop("Maximum leaves must be at least 1.")
  }
  full <- grown$full
  # The cost-complexity table describes nested candidate subtrees. In a
  # binary tree, the number of leaves equals the number of splits plus one.
  cp <- full$cptable
  # Identify candidate subtrees within the requested leaf cap and choose
  # the one with the largest number of splits among those candidates.
  eligible <- which(cp[, "nsplit"] + 1 <= max_leaves)
  chosen <- eligible[which.max(cp[eligible, "nsplit"])]
  fit <- rpart::prune(full, cp = cp[chosen, "CP"])
  # Tied pruning thresholds may skip some sizes; enforce the cap explicitly.
  if (sum(fit$frame$var == "<leaf>") > max_leaves) {
    for (i in rev(eligible[order(cp[eligible, "nsplit"])])) {
      fit <- rpart::prune(full, cp = cp[i, "CP"] + .Machine$double.eps)
      if (sum(fit$frame$var == "<leaf>") <= max_leaves) break
    }
  }

  # Predict class labels for held-out observations, then construct an
  # 8-by-8 confusion matrix with fixed row and column class order.
  # Rows are actual genres and columns are predicted genres.
  pred <- predict(fit, newdata = grown$test, type = "class")
  actual <- grown$test$game_genre
  confusion <- table(Actual = factor(actual, levels = genre_priority),
                     Predicted = factor(pred, levels = genre_priority))
  # Return one shared results object. Accuracy is the overall fraction
  # correct; baseline accuracy uses the training majority class; balanced
  # accuracy averages per-genre recall, giving rare genres equal weight.
  # Variable importance comes from rpart and is not a causal estimate.
  list(fit = fit, rows = grown$rows, train = grown$train, test = nrow(grown$test),
       accuracy = mean(pred == actual), baseline = mean(actual == grown$majority),
       balanced_accuracy = mean(diag(confusion) / rowSums(confusion)),
       confusion = confusion, leaves = sum(fit$frame$var == "<leaf>"),
       importance = fit$variable.importance, features = grown$features,
       counts = grown$counts)
}

# Keep the original public function available for standalone scripts.
# STANDALONE ENTRY POINT
# Run all three stages when called outside Shiny. Inside Shiny the
# stages are separate reactives so their results can be reused.
fit_genre_tree <- function(steam, features = genre_tree_defaults,
                           max_leaves = 8, min_owners = 0, min_reviews = 0) {
  grown <- grow_genre_tree(genre_tree_prepare(steam), features,
                            min_owners, min_reviews)
  evaluate_genre_tree(grown, max_leaves)
}

# The canvas expands with the actual number of terminal nodes and depth.
# Do not squeeze a large tree into a fixed-width browser panel.
# VISUALIZATION
# CART node IDs follow a binary numbering scheme: floor(log2(id))
# recovers depth. Use actual leaves and depth to determine image size
# with minimum dimensions for small trees.
genre_tree_canvas <- function(model) {
  node_ids <- as.numeric(row.names(model$fit$frame))
  depth <- max(floor(log2(node_ids)))
  list(width = as.integer(max(950, 180 * model$leaves + 100)),
       height = as.integer(max(520, 135 * (depth + 1) + 100)))
}

# Use a native-size PNG. Browser resizing and scrolling do not redraw it.
# Create a temporary native-resolution PNG for Shiny renderImage.
# Drawing to an independent graphics device avoids automatic plot
# compression when the browser panel is too narrow.
genre_tree_image <- function(model) {
  size <- genre_tree_canvas(model)
  path <- tempfile(fileext = ".png")
  finished <- FALSE
  device <- NULL
  # Register cleanup for errors as well as normal returns. Close the
  # opened device if necessary and delete incomplete output files.
  on.exit({
    if (!is.null(device) && device %in% grDevices::dev.list()) {
      grDevices::dev.off(device)
    }
    if (!finished) unlink(path)
  }, add = TRUE)
  # Open a raster graphics device using the dynamically calculated pixel
  # dimensions and a fixed 96 DPI resolution.
  grDevices::png(path, width = size$width, height = size$height, res = 96)
  device <- grDevices::dev.cur()
  # A root-only tree has no branches to draw. Show its predicted class
  # in a readable text fallback instead of calling the plotting routine.
  if (model$leaves == 1) {
    plot.new()
    text(0.5, 0.5, paste("No splits at this complexity. Predicted genre:",
                         names(model$counts)[model$fit$frame$yval[1L]]))
  } else {
    # Draw split labels and observation counts, with terminal nodes aligned
    # at the bottom. The plotting library chooses the class display colors.
    rpart.plot::rpart.plot(model$fit, type = 2, extra = 1, under = TRUE,
                          fallen.leaves = TRUE,
                          main = "Gameplay genre classification")
  }
  # Finish writing the image before handing its path back to Shiny.
  # Mark success so on.exit leaves the completed PNG available.
  grDevices::dev.off(device)
  device <- NULL
  finished <- TRUE
  # Return renderImage metadata: source path, MIME type, native size and
  # accessible alternate text. Shiny deletes the temporary file after use.
  list(src = path, contentType = "image/png", width = size$width,
       height = size$height,
       alt = paste("Gameplay genre decision tree with", model$leaves, "leaves"))
}

# UI and server use a separate prefix to avoid collisions with tree_ui(),
# tree_server(), kmeans_ui(), and the existing regression outputs.
# SHINY USER INTERFACE
# Build Model 6 as a reusable tagList embedded by app.R. Input and
# output identifiers use the genre_tree_ prefix to avoid collisions.
genre_tree_ui <- function() {
  tagList(
    h4("Which game attributes help predict gameplay genre?"),
    helpText("The tree predicts one of eight gameplay genres. Multi-genre games are assigned the first matching class in this priority order: Racing, Sports, RPG, Simulation, Strategy, Adventure, Action, Casual. Indie, Early Access, Free to Play and content descriptors are not gameplay classes. Titles without a matching genre are excluded."),
    # Place the complexity and ownership controls side by side. The leaf
    # limit controls pruning, while the ownership filter controls training data.
    fluidRow(
      column(6, sliderInput("genre_tree_leaves", "Maximum leaves:", min = 1, max = 20, value = 12, step = 1)),
      column(6, selectInput("genre_tree_owners", "Minimum estimated owners:",
                            choices = c("All games" = 0, "20,000" = 20000, "50,000" = 50000,
                                        "100,000" = 100000, "200,000" = 200000), selected = 0))
    ),
    # Set the minimum number of reviews for inclusion in the training and
    # test population. Zero disables this filter.
    sliderInput("genre_tree_reviews", "Minimum reviews:", min = 0, max = 500, value = 0, step = 25),
    # Allow multiple predictors; the tree chooses actual split variables
    # from this candidate set rather than forcing every variable into a split.
    selectizeInput("genre_tree_predictors", "Candidate predictors:",
                   choices = genre_tree_features, selected = genre_tree_defaults, multiple = TRUE),
    helpText("The algorithm selects splits automatically. Owners, reviews and playtime are post-release metrics; they are excluded from the default predictors."),
    helpText("The tree expands with its complexity. Scroll horizontally or vertically to inspect all branches. Click Update Model in the sidebar to apply changes."),
    # The fit-to-panel checkbox is a browser-side display control. The CSS
    # in app.R changes image sizing without fitting another tree.
    tags$input(id = "genre_tree_fit_view", type = "checkbox"),
    tags$label(`for` = "genre_tree_fit_view", "Fit tree to panel (overview)",
               style = "margin-left: 6px; font-weight: normal;"),
    # Wrap the native-size image in a scrollable container; larger trees
    # can extend beyond the panel instead of shrinking their text.
    div(class = "genre-tree-scroll",
        imageOutput("genre_tree_plot", width = "100%", height = "auto")),
    # Provide placeholders for summary metrics and diagnostic tables. All
    # are derived from the same committed model evaluation.
    verbatimTextOutput("genre_tree_metrics"),
    fluidRow(
      column(12, h4("Confusion matrix (test set)"), div(style = "overflow-x:auto;", tableOutput("genre_tree_confusion"))),
      column(6, h4("Feature importance"), tableOutput("genre_tree_importance")),
      column(6, h4("Genre distribution and test recall"), tableOutput("genre_tree_distribution"))
    ),
    helpText("Accuracy is compared with always predicting the training majority class. Balanced accuracy averages the recall across all eight classes. A tree may have fewer leaves than the selected limit."),
    helpText("Genre prediction identifies associations; it does not establish that a genre or attribute causes commercial success.")
  )
}

# SHINY SERVER AND REACTIVE DEPENDENCIES
# Here input is app.R’s committed reactiveValues object, not the live
# browser input. Pending settings do not invalidate model computations.
genre_tree_server <- function(input, output, session, steam) {
  # Lazy, cached preprocessing: evaluated once per session, on first use.
  prepared <- reactive({ genre_tree_prepare(steam) })

  # Inputs are committed by the shared Update Model button in app.R.
  # Group only training-related settings into one dependency. The full
  # tree must be rebuilt if predictors or data filters change.
  settings <- reactive({
    list(features = input$genre_tree_predictors,
         owners = input$genre_tree_owners,
         reviews = input$genre_tree_reviews)
  })
  # Keep the leaf cap separate so pruning can run without rebuilding
  # the full classifier.
  leaf_limit <- reactive(input$genre_tree_leaves)

  # This reactive deliberately has NO dependency on the leaf slider or model
  # selector. Shiny reuses the grown tree when switching away and back.
  # Read the committed training settings and wait until required controls
  # are initialized. Errors are converted to user-facing validation messages.
  grown <- reactive({
    s <- settings()
    req(s$owners, !is.null(s$reviews))
    validate(need(length(s$features) > 0, "Choose at least one predictor."))
    tryCatch(grow_genre_tree(prepared(), features = s$features,
                             min_owners = as.numeric(s$owners),
                             min_reviews = s$reviews),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  # All outputs share one evaluation. No repeated training during rendering.
  # Evaluate only while Model 6 is selected, and share the result among
  # all renderers. A changed leaf limit invalidates this stage, not grown().
  result <- reactive({
    req(input$model_idx == "6", leaf_limit())
    g <- grown()
    tryCatch(evaluate_genre_tree(g, max_leaves = leaf_limit()),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  # Render the tree at native dimensions. deleteFile instructs Shiny
  # to clean up the temporary image after sending it.
  output$genre_tree_plot <- renderImage({
    genre_tree_image(result())
  }, deleteFile = TRUE)
  # Format model statistics into a compact text summary, converting
  # proportions to percentages and adding thousands separators to counts.
  output$genre_tree_metrics <- renderText({
    m <- result()
    sprintf(paste0("Eligible games: %s | Train/Test: %s / %s | Leaves: %d\n",
                   "Test accuracy: %.1f%% | Majority baseline: %.1f%% | Balanced accuracy: %.1f%%\n",
                   "Classes: %d"),
            format(m$rows, big.mark = ","), format(m$train, big.mark = ","),
            format(m$test, big.mark = ","), m$leaves, 100*m$accuracy,
            100*m$baseline, 100*m$balanced_accuracy, length(m$counts))
  })
  # Convert the confusion matrix into a table with explicit actual-class
  # labels. The predicted classes remain column names.
  output$genre_tree_confusion <- renderTable({
    cm <- result()$confusion
    data.frame(Actual = rownames(cm), as.data.frame.matrix(cm),
               row.names = NULL, check.names = FALSE)
  }, digits = 0, striped = TRUE)
  # Show filtered population counts and held-out recall for each genre.
  # Recall equals correctly predicted games divided by actual games of
  # that genre; it is not the same as precision.
  output$genre_tree_distribution <- renderTable({
    m <- result()
    data.frame(Genre = names(m$counts), Games = as.integer(m$counts),
               `Test recall (%)` = 100 * diag(m$confusion) / rowSums(m$confusion),
               row.names = NULL, check.names = FALSE)
  }, digits = 1, striped = TRUE)
  # Handle root-only trees, which have no split importance. Otherwise
  # map internal column names to display labels and normalize importance
  # values to sum to 100% for easier comparison.
  output$genre_tree_importance <- renderTable({
    imp <- result()$importance
    if (!length(imp)) return(data.frame(Predictor = "No splits", Importance = NA_real_))
    labels <- names(genre_tree_features)[match(names(imp), genre_tree_features)]
    data.frame(Predictor = labels, `Importance (%)` = 100 * unname(imp) / sum(imp), check.names = FALSE)
  }, digits = 1, striped = TRUE)
}
