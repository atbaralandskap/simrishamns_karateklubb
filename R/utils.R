suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
})

normalize_text <- function(x) {
  x |>
    iconv(from = "", to = "ASCII//TRANSLIT") |>
    tolower() |>
    str_replace_all("[^a-z0-9]+", " ") |>
    str_squish()
}

assert_required_columns <- function(df, required_cols, context = "data frame") {
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(sprintf("%s is missing required columns: %s", context, paste(missing_cols, collapse = ", ")))
  }
}
