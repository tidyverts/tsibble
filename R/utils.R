## helpers
is_ascending <- Negate(is.unsorted)

min0 <- function(...) {
  min(..., na.rm = TRUE)
}

max0 <- function(...) {
  max(..., na.rm = TRUE)
}

is_even <- function(x) {
  (abs(x) %% 2) == 0
}

# ref: tibble:::big_mark
big_mark <- function(x, ...) {
  mark <- if (identical(getOption("OutDec"), ",")) "." else ","
  ret <- formatC(x, big.mark = mark, format = "d", ...)
  ret[is.na(x)] <- "??"
  ret
}

# ref: tibble:::cat_line
cat_line <- function(...) {
  cat(paste0(..., "\n"), sep = "")
}

dim_tbl_ts <- function(x) {
  dim_x <- dim(x)
  format_dim <- map_chr(dim_x, big_mark)
  paste(format_dim, collapse = " x ")
}

comma <- function(...) {
  paste(..., collapse = ", ")
}

backticks <- function(x) {
  paste0("`", x, "`")
}

brackets <- function(x) {
  paste0("[", x, "]")
}

angle_brackets <- function(x) {
  paste0("<", x, ">")
}

# inlined from https://github.com/r-lib/cli/blob/master/R/utf8.R
is_utf8_output <- function() {
  opt <- getOption("cli.unicode", NULL)
  if (!is_null(opt)) {
    isTRUE(opt)
  } else {
    l10n_info()$`UTF-8` && !is_latex_output()
  }
}

is_latex_output <- function() {
  if (!("knitr" %in% loadedNamespaces())) {
    return(FALSE)
  }
  get("is_latex_output", asNamespace("knitr"))()
}

format_tz <- function(x) {
  tz <- attr(x, "tzone")[[1]]
  if (is_null(tz) || is.character(tz) && !nzchar(tz)) {
    "?"
  } else {
    tz
  }
}

#' @importFrom anytime getFormats addFormats removeFormats
with_anytime_formats <- function(expr, formats_before = NULL, formats_after = NULL){
  on.exit(removeFormats(c(formats_before, formats_after)))
  old_formats <- getFormats()
  removeFormats(old_formats)
  addFormats(rev(c(formats_before, old_formats, formats_after)))
  expr
}

# anytime::assertDate() and assertTime() signal a warning about NA conversion
# immediately before raising their own (more informative) error. Muffle only
# that redundant warning, so any other warning still surfaces.
assert_anytime <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("^Input conversion", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
