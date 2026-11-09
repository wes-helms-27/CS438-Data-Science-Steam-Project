load_steam <- function(path = "data/steam.csv") {
  steam = read.csv(path)
  steam$total_reviews = steam$positive_ratings + steam$negative_ratings
  steam$positive_percent = 100 * steam$positive_ratings / steam$total_reviews
  steam$year = as.numeric(substr(steam$release_date, 1, 4))
  steam
}
