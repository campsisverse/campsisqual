#' Check TinyTeX installation
#'
#' Compile a minimal LaTeX document (in a temporary directory) to check that
#' TinyTeX is installed and works correctly.
#'
#' @return a single logical value: TRUE if the minimal document could be
#'   compiled into a PDF, FALSE otherwise (in that case, the reason is reported
#'   with a message)
#' @examples
#' \donttest{
#' check_tinytex_installation()
#' }
#' @importFrom tinytex pdflatex
#' @export
check_tinytex_installation <- function() {
  template <- "
\\documentclass{article}
\\begin{document}
Well done. Your installation works well.
\\end{document}"

  tmp_dir <- tempdir()
  output_file <- "check_tinytex.pdf"
  tex_file <- "check_tinytex.tex"

  out <- tryCatch(
    {
      with_dir(tmp_dir, {
        file_conn <- file(tex_file)
        writeLines(template, file_conn)
        close(file_conn)
        tinytex::pdflatex(tex_file, pdf_file = output_file)
      })
    },
    error = function(e) {
      message("TinyTeX check failed: ", conditionMessage(e))
      return(e)
    }
  )

  if (is(out, "error")) {
    return(FALSE)
  } else if (is.character(out)) {
    return(out == output_file)
  } else {
    message("TinyTeX check failed: unknown error")
    return(FALSE)
  }
}
