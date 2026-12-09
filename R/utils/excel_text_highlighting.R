# Excel Text Highlighting Utilities

#' Highlight search terms in a string
#'
#' Formats text matching any of the terms in bold red, for use as rich text in
#' an Excel cell written with openxlsx2.
#'
#' @param text A single string to search.
#' @param terms Regular expressions to highlight, combined with `|`. Where two
#'   terms match at the same position, the one listed first wins. An inline
#'   `(?i)` ignores case from that point onwards, including later terms. Escape
#'   special characters to match them literally, e.g. `"1\\.5"`. `NA` and empty
#'   terms are ignored.
#' @param ignore_case If `TRUE`, all terms ignore case. Defaults to `FALSE`.
#' @param font Font applied to the whole string. Defaults to `"Arial"`.
#'
#' @return An openxlsx2 `fmt_txt` object. `NA` or empty `text` gives an empty
#'   string.

highlight_text <- function(text, terms, ignore_case = FALSE, font = "Arial") {

  stopifnot(length(text) == 1)
  terms <- as.character(unlist(terms))

  # drop unusable terms
  terms <- terms[!is.na(terms) & nzchar(terms)]

  if (is.na(text) || !nzchar(text)) {
    return(openxlsx2::fmt_txt("", font = font))
  }

  if (length(terms) == 0) {
    return(openxlsx2::fmt_txt(text, font = font))
  }

  matches <- stringr::str_locate_all(
    text,
    stringr::regex(
      paste(terms, collapse = "|"),
      ignore_case = ignore_case
    )
  )[[1]]

  # cut points for alternating unmatched and matched pieces
  breaks <- c(
    1,
    t(cbind(matches[, "start"], matches[, "end"] + 1)),
    stringr::str_length(text) + 1
  )

  pieces <- stringr::str_sub(text, breaks[-length(breaks)], breaks[-1] - 1)
  keep <- nzchar(pieces)

  Reduce(`+`, Map(
    function(piece, is_match) {
      openxlsx2::fmt_txt(
        piece,
        bold = is_match,
        color = if (is_match) openxlsx2::wb_color("#B40000"),
        font = font
      )
    },
    pieces[keep],
    seq_along(pieces)[keep] %% 2 == 0
  ))
}
