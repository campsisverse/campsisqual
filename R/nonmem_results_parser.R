#' Read all sorts of NONMEM tables (extensions ext, tab, cov, etc, ...).
#'
#' @param file the file to be read
#' @return a list of tibbles, one per table found in the file (tables start
#'   with a 'TABLE NO.' line). Column names are taken from the table header and
#'   all values are converted to numeric.
#' @examples
#' file <- tempfile(fileext = ".tab")
#' writeLines(
#'   c(
#'     "TABLE NO.     1",
#'     " ID          TIME        CP",
#'     "  1.0000E+00  0.0000E+00  0.0000E+00",
#'     "  1.0000E+00  1.0000E+00  1.2345E+01"
#'   ),
#'   file
#' )
#' read.nonmem(file)
#' @export
read.nonmem <- function(file) {
  # Read all lines from NONMEM results file (*.ext, *.tab, *.cov, etc, ...)
  file_conn <- file(file)
  all_lines <- readLines(con = file_conn)
  close(file_conn)

  # Retrieve all table indexes
  all_table_indexes <- grep("^TABLE NO\\. .*$", x = all_lines, ignore.case = T)

  if (length(all_table_indexes) == 0) {
    stop("No NONMEM table was recognised")
  }

  # Extract tables
  tables <- purrr::map2(
    .x = all_table_indexes,
    .y = c(all_table_indexes[-1], length(all_lines) + 1),
    .f = ~ read.nonmemtable(all_lines[seq(.x, .y - 1, by = 1)])
  )
  return(tables)
}

#' Read a NONMEM table.
#'
#' @param content table content
#' @return a dataframe
#' @importFrom purrr map_df
read.nonmemtable <- function(content) {
  # Skip first line
  content <- content[-1]

  # Retrieve headers
  trim <- function(x) gsub("^\\s+|\\s+$", "", x)
  headers <- trim(content[1])
  headers <- gsub("\\s+", " ", headers)
  headers <- strsplit(headers, " ")[[1]]
  content <- content[-1]

  # Extract values
  data <- content %>%
    purrr::map_df(.f = function(.x) {
      .x <- trim(.x)
      .x <- gsub("\\s+", " ", .x)
      .x <- strsplit(.x, " ")[[1]]
      .x <- as.numeric(.x)
      names(.x) <- headers
      return(.x)
    })

  return(data)
}
