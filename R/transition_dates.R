transition_dates <- function(clusters) {
  clusters |>
    group_by(cluster) |>
    filter(date == max(date)) |>
    ungroup() |>
    filter(row_number() <= n() - 1)
}