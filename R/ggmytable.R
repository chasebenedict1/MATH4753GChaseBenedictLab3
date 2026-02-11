#' ggmytable
#'
#' @param data Parameter for mtbe data frame
#' @param x Parameter for 'MTBE-Detect'
#' @param y Parameter for 'Aquifier'
#' @param z Parameter for 'MTBE-Level'

#' @importFrom rlang .data
#' @importFrom ggplot2 ggplot aes geom_bar facet_wrap labs
#' @importFrom dplyr group_by summarize n
#'
#' @returns Summarized mtbe data
#' @export
#'
#' @examples
#' df <- data.frame(x = 1:10, y = rnorm(10), z = 1:10)
#' ggmytable(df, "x", "y", "z")

ggmytable <- function(data, x, y, z) {
  data |>
    ggplot(aes(x = .data[[x]])) +
    geom_bar() +
    facet_wrap(c(y)) +
    labs(title = "Chase Benedict")

  data |>
    group_by(.data[[y]]) |>
    summarize(mean = mean(.data[[z]]), n = n())
}
