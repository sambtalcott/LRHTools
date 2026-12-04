

#' LRH CSV writer
#'
#' Wraps [data.table::fwrite()] with some standard defaults. Uses the `write.csv`
#' date-time handling, which writes date-times in their current timezone (rather than
#' translating to UTC). This is necessary for Tableau.
#'
#' @param x the object to be written, preferably a matrix or data frame. If not,
#'   it is attempted to coerce x to a data frame.
#' @param file either a character string naming a file or a connection open for
#'   writing. "" indicates output to the console.
#' @param na the string to use for missing values in the data.
#' @param row.names either a logical value indicating whether the row names of x
#'   are to be written along with x, or a character vector of row names to be written.
#' @param sep Separator. Defaults to ","
#' @param qmethod Quote method. Defaults to "double"
#' @param dateTimeAs How date time items are written.
#' @param ... Additional arguments passed on to `write.table()`
#'
#' @returns `x`, invisibly
#' @export
#' @md
lrh_csv <- function(x, file, na = "", row.names = FALSE, sep = ",",
                    qmethod = "double", dateTimeAs = "write.csv", ...) {

  data.table::fwrite(x = x, file = file, na = na, row.names = row.names,
                     sep = sep, qmethod = qmethod, dateTimeAs = dateTimeAs, ...)
  invisible(x)
}

#' LRH Excel Writer
#'
#' Uses `openxlsx2` to write to an excel file. Accepts a single data frame or a
#' list of data frames for multiple tabs. Data is written as a table, and column
#' widths are set to "auto" by default.
#'
#' By default, writes to a tempfile and opens the file, but can also be used to
#' write to specified location with the `file` parameter
#'
#' @param x a dataframe or list of dataframes. Lazy tibbles are accepted and will
#' be fetched using `collect()`
#' @param widths column widths: either `"auto"` (default) or a numeric vector,
#' recycled across columns, applied to every sheet. Or a list with one such
#' element per sheet, e.g. `list(c(10, 15, 20), "auto")`.
#' @param table_style Excel table style (default: gray/striped)
#' @param wrap Should columns be word-wrapped? (default: TRUE)
#' @param file path to write to (defaults to tempfile)
#' @param open open the file after writing? By default, opens tempfiles but not
#' other files
#' @param na what NA values are written as
#' @param return_wb Should this return the openxlsx2 workbook object? If FALSE
#' returns the path instead.
#' @param overwrite Should an existing file be overwritten? (default: TRUE)
#'
#' @returns the path, invisibly
#' @export
#'
#' @md
lrh_excel <- function(x, widths = "auto", table_style = "TableStyleMedium1",
                      wrap = TRUE, file = NULL, open = is.null(file), na = "",
                      return_wb = FALSE, overwrite = TRUE) {

  # Evaluate now (before temp file is created)
  force(open)

  # `widths` is the 2nd positional argument and `file` the 4th, so a path passed
  # positionally silently binds to `widths` and then dies deep inside
  # openxlsx2::calc_col_width() with "missing value where TRUE/FALSE needed"
  # (as.numeric() of a non-numeric string is NA, and there is no NA guard there).
  # Fail here, naming the argument, instead.
  check_widths <- function(w) {
    if (!identical(w, "auto") && !is.numeric(w)) {
      cli::cli_abort(c(
        "{.arg widths} must be {.val auto} or numeric, not {.obj_type_friendly {w}}.",
        i = if (is.character(w) && length(w) == 1 &&
                grepl("\\.(xlsx|csv)$", w)) {
          "Did you mean {.code file = \"{w}\"}?"
        }
      ), call = rlang::caller_env(2))
    }
  }

  # Get x to be a list of dataframes (if only a single dataframe was provided)
  if (!inherits(x, "list")) x <- list(x)

  # A list of widths applies one element per sheet, in order; anything else
  # applies to every sheet.
  if (is.list(widths)) {
    if (length(widths) != length(x)) {
      cli::cli_abort(
        "A list of {.arg widths} needs one element per sheet ({length(x)}), not {length(widths)}."
      )
    }
  } else {
    widths <- rep(list(widths), length(x))
  }
  purrr::walk(widths, check_widths)


  # Make valid sheet names (max 31 chars, no invalid characters)
  if (!is.null(names(x))) {
    names(x) <- names(x) |>
      stringr::str_replace_all("[\\\\/?*\\[\\]:]", "") |>
      stringr::str_trunc(31, ellipsis = "")
  }

  # Collect any lazy tables
  x <- purrr::map(x, dplyr::collect)

  wb <- openxlsx2::wb_workbook()

  sheet_names <- if (is.null(names(x))) seq_along(x) else names(x)

  purrr::pwalk(list(x, sheet_names, widths), \(df, nm, widths) {
    wb$add_worksheet(nm)$
      add_data_table(x = df, table_style = table_style, na.strings = na)$
      set_col_widths(cols = 1:ncol(df), widths = widths)

    if (wrap) {
      if (isTRUE(widths == "auto")) {
        # Estimate new col widths
        col_widths <- df |>
          purrr::keep(~any(grepl("\n", .x))) |> # Only columns with a line break
          purrr::imap(\(vec, name) { # Get maximum width
            stringr::str_split(vec, "\n") |> unlist() |>
              c(name) |> sapply(stringr::str_length) |> max(na.rm = TRUE)
          })

        # Apply new col widths
        purrr::iwalk(col_widths, \(w, col) {
          wb$set_col_widths(cols = which(names(df) == col), widths = w)
        })
      }

      # Wrap cells
      wb$add_cell_style(dims = openxlsx2::wb_dims(x = df), wrap_text = TRUE)

    }
  })

  if (is.null(file)) file <- tempfile(fileext = ".xlsx")

  # Save with retries (transient AV/endpoint-security locks on fresh zips)
  wb_save_retry(wb, file, overwrite = overwrite)

  if (open) shell.exec(normalizePath(file))

  if (return_wb) invisible(wb) else invisible(file)
}
