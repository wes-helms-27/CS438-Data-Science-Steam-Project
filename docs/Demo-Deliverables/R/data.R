load_steam <- function(path = "data/steam.csv") {
  # Resolve the CSV path from the project root by default.
  # Each row represents a title in the May 2019 catalog snapshot.
  steam = read.csv(path)

  # Positive and negative ratings together give the review count per title.
  steam$total_reviews = steam$positive_ratings + steam$negative_ratings

  # Convert the positive share to a percentage. A title with no reviews
  # yields NaN, and the rating models exclude it with their 50-review filter.
  steam$positive_percent = 100 * steam$positive_ratings / steam$total_reviews

  # Extract the first four characters of the release date as a numeric year.
  steam$year = as.numeric(substr(steam$release_date, 1, 4))

  # Pass the prepared table to the model functions.
  steam
}
