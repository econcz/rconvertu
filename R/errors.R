#' Conditions signaled by rconvertu
#'
#' @description
#' Invalid inputs and unusable classification files are signaled as R
#' conditions of class \code{c("convertuError", "error", "condition")} (the
#' counterpart of \code{ConvertUError} in the Python package
#' \pkg{pyconvertu} and the Julia package \pkg{ConvertU.jl} and of the error
#' identifier \code{convertu:error} in the MATLAB package \pkg{mconvertu}).
#' They can be caught selectively, e.g.,
#' \code{tryCatch(cconv(...), convertuError = function(e) ...)}, or with
#' \code{error = function(e) ...} like any other error. The condition
#' carries the elements \code{message}, \code{call} (\code{NULL}), and
#' \code{code} (\code{NULL}; reserved for an error code, which is then
#' appended to the message as \code{[Code: ...]}).
#'
#' An input that matches nothing is not an error and is returned unchanged,
#' and a record whose \code{regex} does not compile is skipped without
#' notice. The one warning of \pkg{rconvertu}, \emph{PCRE could not finish
#' matching <n> input(s) against a pattern (match limit exceeded); they were
#' treated as not matching it.}, is an ordinary warning, given at most once
#' per call (see \code{\link{cconv}}, \emph{Warnings and troubleshooting}).
#' Errors that do not come from \pkg{rconvertu} are not converted.
#'
#' @section Messages:
#' Each item gives the message (or messages) and its cause and remedy; the
#' messages of \code{data} are also those of
#' \code{\link{check_classification}}, whose argument is \code{x}.
#' \itemize{
#'   \item \strong{`data` must be a list}. \code{data} is not a list, e.g.,
#'     a string or a number.
#'   \item \strong{a named list `data` needs the elements `records`,
#'     `metadata`, and `sources`}. A named list (a JSON object) lacks one of
#'     the three elements; an unnamed list is the layout of a classification
#'     file.
#'   \item \strong{exactly one `metadata` / exactly one `sources`}. The
#'     unnamed list has no \code{metadata} or \code{sources} entry or several
#'     of them (likewise a named list with two elements of that name).
#'   \item \strong{`metadata` must be a non-empty named list}.
#'     \code{metadata} is empty or not a named list, e.g., a JSON array.
#'   \item \strong{`sources` must be a non-empty character vector}.
#'     \code{sources} is empty, contains \code{NA} or a value that is not a
#'     string, or is a named list (a JSON object).
#'   \item \strong{need at least one record}. There are no records, or
#'     \code{records} is not an unnamed list.
#'   \item \strong{a record cannot have a `metadata` or `sources` key}. A
#'     record of a named list has a \code{metadata} or \code{sources} key,
#'     which would make it a \code{metadata} or \code{sources} entry in the
#'     layout of a classification file.
#'   \item \strong{at least one record needs non-empty `regex`}. No record
#'     has a pattern (a string that is not empty or \code{NA}).
#'   \item \strong{Classification file not found: ...}. \code{json_file}
#'     does not exist or is a folder (the path is shown after the expansion
#'     of \code{~}).
#'   \item \strong{Unable to read ...: ...}. \code{json_file} exists but
#'     cannot be read, e.g., \emph{Permission denied}.
#'   \item \strong{Invalid JSON in ...: ...}. \code{json_file} is not valid
#'     JSON, e.g., an empty or truncated file or a file that contains
#'     \code{NaN}, \code{Infinity}, or \code{-Infinity} (the message of
#'     \pkg{jsonlite} follows), or is not valid UTF-8 (\emph{Invalid JSON in
#'     ...: not valid UTF-8}).
#'   \item \strong{Invalid JSON in ...: R strings cannot hold NUL
#'     (\\u0000)}. A key or a value of \code{json_file} holds the character
#'     NUL (escaped as \code{\\u0000} or as a raw byte), which R strings
#'     cannot hold (an R-specific limit).
#'   \item \strong{Mapping JSON must be a list of objects}. \code{json_file}
#'     holds a JSON object or a single value (a string, a number,
#'     \code{true}, \code{false}, or \code{null}) instead of an array.
#'   \item \strong{Unable to write to ...: ...}. The file of
#'     \code{cconv(data = ..., json_file = ...)} cannot be written, e.g., its
#'     folder does not exist or is not writable, the file is read-only
#'     (\emph{Permission denied}), or the disk is full (R's \emph{problem
#'     writing to connection}), or a value of \code{data} cannot be written
#'     as JSON, e.g., an environment, a string that is not valid UTF-8, a
#'     complex number (\emph{complex numbers are not valid JSON}), or
#'     \code{NaN}, \code{Inf}, or \code{-Inf} (\emph{NaN and Infinity are
#'     not valid JSON}; \code{NA} is written as \code{null}). The text is
#'     written to a temporary file in the folder of the file and then renamed
#'     over it, so a failure leaves an existing file unchanged and no
#'     temporary file behind.
#'   \item \strong{`info` must be TRUE or FALSE / `dump` must be TRUE or
#'     FALSE}. A flag that is not a single \code{TRUE}, \code{FALSE},
#'     \code{0}, or \code{1}, e.g., \code{NA} or \code{"yes"}.
#'   \item \strong{`to` must be a non-empty string}. \code{to} is missing,
#'     empty, \code{NA}, not a string, or longer than one string.
#'   \item \strong{`text` must be a character vector or a list of strings}.
#'     \code{text} is of another type, e.g., a number or a factor, or a list
#'     with an element that is not a single string or a missing value.
#' }
#'
#' @seealso \code{\link{cconv}}, \code{\link{check_classification}}
#'
#' @examples
#' e <- tryCatch(cconv(to = "", text = "Czechia"),
#'               convertuError = function(e) e)
#' class(e)
#' conditionMessage(e)
#'
#' @noMd
#' @name convertuError
#' @aliases convertuError
NULL
################################################################################
# Ancillary functions
################################################################################
# A condition of class c("convertuError", "error", "condition"), signaled by
# stop(.error(...)); an error code, if given, is appended to the message
.error <- function(message = "An error occurred in rconvertu", code = NULL) {
  full <- if (is.null(code)) message else sprintf("%s [Code: %s]", message,
                                                  as.character(code))
  structure(class = c("convertuError", "error", "condition"),
            list(message = full, call = NULL, code = code))
}
