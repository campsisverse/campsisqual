#_______________________________________________________________________________
#----                     qualification_summary class                       ----
#_______________________________________________________________________________
#'
#' Qualification summary class.
#'
#' @slot ids list of subject ID's being qualified
#' @slot original_ids list of original ID's
#' @slot variables variables from dataset that were qualified
#' @slot summary qualification summary, data frame
#' @slot plots list of qualification plots
#' @slot tables list of qualification tables
#' @slot ipred_source source of individual predictions, e.g. "NONMEM"
#' @slot dest destination engine, e.g. "rxode2"
#' @slot model_name name of the model being qualified, e.g. "RUN001"
#' @slot tolerance relative tolerance used for qualification, numeric
#'
#' @importFrom methods is new
#' @export
setClass(
  "qualification_summary",
  representation(
    ids = "integer",
    original_ids = "character",
    variables = "character",
    summary = "data.frame",
    plots = "list",
    tables = "list",
    ipred_source = "character",
    dest = "character",
    model_name = "character",
    tolerance = "numeric"
  ),
  prototype(
    ipred_source = "<SOURCE>",
    model_name = "<MODEL_NAME>",
    dest = "<SIMULATION_ENGINE>",
    tolerance = as.numeric(NA)
  ),
)

#_______________________________________________________________________________
#----                            get_plot                                   ----
#_______________________________________________________________________________

#' Get qualification plot for given subject ID and variable.
#'
#' @param summary summary object
#' @param id subject ID
#' @param variable compared variable
#' @return a `ggplot` object showing, for the given subject and variable, the
#'   reference predictions and the Campsis predictions over time (one facet
#'   each). Points are coloured according to whether both predictions agree
#'   ('OK') or not ('NOK'), given the tolerance. NULL if the subject ID or
#'   variable is not part of the summary.
#' @examples
#' ipred <- data.frame(ID = rep(1:2, each = 3), TIME = rep(0:2, 2), CONC = c(0, 8, 6, 0, 9, 7))
#' campsis <- ipred
#' campsis$CONC[campsis$ID == 2] <- campsis$CONC[campsis$ID == 2] * 1.05
#' summary <- compare(ipred, campsis, variables = "CONC", tolerance = 0.01)
#' get_plot(summary, 2, "CONC")
#' @export
#' @rdname get_plot
get_plot <- function(summary, id, variable) {
  stop("No default function is provided")
}

setGeneric("get_plot", function(summary, id, variable) {
  standardGeneric("get_plot")
})

#' @rdname get_plot
setMethod(
  "get_plot",
  signature = c("qualification_summary", "numeric", "character"),
  definition = function(summary, id, variable) {
    id <- as.character(id)
    list <- summary@plots[[id]]
    return(list[[variable]])
  }
)

#_______________________________________________________________________________
#----                            get_table                                  ----
#_______________________________________________________________________________

#' Get qualification results (table form) for given subject ID.
#'
#' @param summary summary object
#' @param id subject ID
#' @return a tibble with one row per observation and compared variable for the
#'   given subject, with the following columns: 'ID', the observation times
#'   of the reference and of Campsis (e.g. 'Time NONMEM' and 'Time rxode2'),
#'   'Variable', 'Pass' ('OK' if both predictions agree given the tolerance,
#'   'NOK' otherwise), and the reference and Campsis predictions (e.g. 'NONMEM'
#'   and 'rxode2'). NULL if the subject ID is not part of the summary.
#' @examples
#' ipred <- data.frame(ID = rep(1:2, each = 3), TIME = rep(0:2, 2), CONC = c(0, 8, 6, 0, 9, 7))
#' campsis <- ipred
#' campsis$CONC[campsis$ID == 2] <- campsis$CONC[campsis$ID == 2] * 1.05
#' summary <- compare(ipred, campsis, variables = "CONC", tolerance = 0.01)
#' get_table(summary, 2)
#' @export
#' @rdname get_table
get_table <- function(summary, id) {
  stop("No default function is provided")
}

setGeneric("get_table", function(summary, id) {
  standardGeneric("get_table")
})

#' @rdname get_table
setMethod("get_table", signature = c("qualification_summary", "numeric"), definition = function(summary, id) {
  id <- as.character(id)
  table <- summary@tables[[id]]
  return(table)
})

#_______________________________________________________________________________
#----                               passed                                  ----
#_______________________________________________________________________________

#' Say if the qualification passed or not.
#'
#' @param summary qualification summary object
#' @return a single logical value: TRUE if the predictions of all subjects and
#'   all variables agree given the tolerance, FALSE otherwise
#' @examples
#' ipred <- data.frame(ID = rep(1:2, each = 3), TIME = rep(0:2, 2), CONC = c(0, 8, 6, 0, 9, 7))
#' campsis <- ipred
#' campsis$CONC[campsis$ID == 2] <- campsis$CONC[campsis$ID == 2] * 1.05
#' summary <- compare(ipred, campsis, variables = "CONC", tolerance = 0.01)
#' passed(summary)
#' @export
#' @rdname passed
passed <- function(summary) {
  stop("No default function is provided")
}

setGeneric("passed", function(summary) {
  standardGeneric("passed")
})

#' @rdname passed
setMethod("passed", signature = c("qualification_summary"), definition = function(summary) {
  vector <- as.vector(as.matrix(summary@summary %>% dplyr::select(-"ID")))
  return(all(vector == "PASS"))
})

#_______________________________________________________________________________
#----                                 write                                 ----
#_______________________________________________________________________________

#' Write generic object to files.
#'
#' @param object generic object
#' @param file path of the output file or directory
#' @param ... extra arguments
#' @return depends on the method, see
#'   [write,qualification_summary,character-method]
#' @export
#' @rdname write
write <- function(object, file, ...) {
  stop("No default function is provided")
}

setGeneric("write", function(object, file, ...) {
  standardGeneric("write")
})

#' Export qualification summary to PDF file.
#'
#' @param object qualification summary object
#' @param file output file name
#' @param original_model original model that was imported (e.g. RUN001.ctl), character, default is NULL
#' @param failed_only if TRUE, only failed subjects will be included in the report, default is TRUE
#' @param debug_tables if TRUE, include debug tables in the report with detailed results (only for failing subjects), default is TRUE
#' @param notes additional notes to be included in the report, character, default is NULL
#' @param ... additional parameters, unused
#' @return the path to the generated PDF file (character), invisibly. The file
#'   is written as a side effect.
#' @examples
#' ipred <- data.frame(ID = rep(1:2, each = 3), TIME = rep(0:2, 2), CONC = c(0, 8, 6, 0, 9, 7))
#' campsis <- ipred
#' campsis$CONC[campsis$ID == 2] <- campsis$CONC[campsis$ID == 2] * 1.05
#' summary <- compare(ipred, campsis, variables = "CONC", tolerance = 0.01)
#' \donttest{
#' if (rmarkdown::pandoc_available() && (tinytex::is_tinytex() || nzchar(Sys.which("pdflatex")))) {
#'   write(summary, file = file.path(tempdir(), "qualification.pdf"), original_model = "RUN001.ctl")
#' }
#' }
#' @importFrom rmarkdown render
setMethod(
  "write",
  signature = c("qualification_summary", "character"),
  definition = function(
    object,
    file,
    original_model = NULL,
    failed_only = TRUE,
    debug_tables = TRUE,
    notes = NULL,
    ...
  ) {
    # Export Rmd to temporary file
    tmp_file <- tempfile(fileext = ".Rmd")
    file_conn <- file(tmp_file)
    writeLines(text = campsisqual::model_qualification_template, con = file_conn)
    close(file_conn)

    # Filename and output directory
    output_dir <- dirname(file)
    output_file <- basename(file)

    title <- sprintf("Qualification of Campsis model against %s predictions", object@ipred_source)

    # Render with Rmd
    report <- rmarkdown::render(
      input = tmp_file,
      output_format = "pdf_document",
      output_file = output_file,
      output_dir = output_dir,
      params = list(
        set_title = title,
        qual_summary = object,
        original_model = original_model,
        failed_only = failed_only,
        debug_tables = debug_tables,
        notes = notes
      ),
      quiet = TRUE
    )
    return(invisible(report))
  }
)
