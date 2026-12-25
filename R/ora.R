ora_outline <- function(n = 48, radius = 142, depth = 5) {
  clock <- 12 * seq_len(n) / n
  tip <- clock_to_xy(clock, radius)                    # Spitzen nach außen
  bay <- clock_to_xy(clock - 6 / n, radius - 2 * depth)  # Buchten dazwischen

  start <- sprintf("M%.2f,%.2f", tip$x[n], tip$y[n])
  waves <- sprintf("Q%.2f,%.2f %.2f,%.2f", bay$x, bay$y, tip$x, tip$y)
  paste(c(start, waves, "Z"), collapse = " ")
}
