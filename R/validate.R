#' Validate a classification
#'
#' @description
#' Checks the structure of a classification, e.g., one read with
#' \code{jsonlite::read_json(..., simplifyVector = FALSE)}, as
#' \code{check_classification()} does in pyconvertu, ConvertU.jl, and
#' mconvertu. It returns \code{TRUE} or signals a \code{convertuError}.
#' \code{\link{cconv}} checks its argument \code{data} with the same rules
#' and messages.
#'
#' @details
#' Two shapes are accepted:
#' \itemize{
#'   \item \strong{The file layout.} An unnamed list (a JSON array) of
#'     records with one \code{metadata} entry and one \code{sources} entry,
#'     as in the bundled \code{classification.json}; an element with a
#'     \code{metadata} or \code{sources} key is that entry.
#'   \item \strong{The named layout.} A named list (a JSON object) with the
#'     elements \code{records}, \code{metadata}, and \code{sources}; a
#'     record cannot have a \code{metadata} or \code{sources} key, which
#'     would make it such an entry in the file layout.
#' }
#' \code{metadata} must be a non-empty named list (a JSON object),
#' \code{sources} a non-empty character vector or unnamed list of strings (a
#' JSON array of strings; a single string is accepted), \code{records} a
#' non-empty unnamed list, and at least one record must have a non-empty
#' \code{regex}; no other keys are enforced. Keys are matched exactly (a key
#' such as \code{regex_old} is not \code{regex}), and a key repeated in a
#' record or in the \code{metadata} or \code{sources} entry keeps its last
#' value, as in the other versions. Elements that are not named lists (e.g.,
#' a string, a number, \code{NULL}, or an unnamed list), in either layout, do
#' not fail the check; \code{cconv()} ignores them and leaves them out of a
#' written file.
#'
#' This is a structural check. It does not prove that every pattern
#' compiles, that each record is reachable, that matches are unique, or that
#' all field values can be written to a file (e.g., \code{NaN} and
#' \code{Inf} cannot); \code{cconv(json_file = ...)} does not apply it to a
#' file it reads. Neither a successful check nor a conversion establishes a
#' unique identification.
#'
#' @param x list.
#'   The classification to validate, in the file layout or the named layout.
#'
#' @return \code{TRUE} if the classification is valid; otherwise a
#'   \code{convertuError} is signaled.
#'
#' @section Errors:
#' An invalid classification signals a condition of class
#' \code{c("convertuError", "error", "condition")} (see
#' \code{\link{convertuError}}) at the first failed check, in this order;
#' each item gives the message and its cause. The messages say
#' \code{`data`}, the name of the argument of \code{cconv()}.
#' \enumerate{
#'   \item \strong{`data` must be a list}. \code{x} is not a list, e.g., a
#'     string.
#'   \item \strong{a named list `data` needs the elements `records`,
#'     `metadata`, and `sources`}. \code{x} is a named list (a JSON object)
#'     without one of the three elements.
#'   \item \strong{exactly one `metadata` / exactly one `sources`}. The file
#'     layout has no \code{metadata} or \code{sources} entry or several of
#'     them (likewise the named layout with two elements of that name).
#'   \item \strong{`metadata` must be a non-empty named list}.
#'     \code{metadata} is empty or not a named list, e.g., a JSON array.
#'   \item \strong{`sources` must be a non-empty character vector}.
#'     \code{sources} is empty, contains \code{NA} or a value that is not a
#'     string, or is a named list (a JSON object).
#'   \item \strong{need at least one record}. There are no records, or
#'     \code{records} is not an unnamed list.
#'   \item \strong{a record cannot have a `metadata` or `sources` key}. A
#'     record of the named layout has a \code{metadata} or \code{sources}
#'     key, which would make it a \code{metadata} or \code{sources} entry
#'     in the file layout.
#'   \item \strong{at least one record needs non-empty `regex`}. No record
#'     has a pattern (a string that is not empty or \code{NA}).
#' }
#'
#' @seealso \code{\link{cconv}}, \code{\link{convertuError}}
#'
#' @examples
#' # the bundled classification
#' path    <- system.file("extdata", "classification.json",
#'                        package = "rconvertu")
#' print(check_classification(jsonlite::read_json(path,
#'                                                simplifyVector = FALSE)))
#'
#' # a classification of your own: the file layout and the named layout
#' regions <- list(
#'   list(regex = "^(.*czech.*|\\s*CZE?\\s*)$", iso3 = "CZE",
#'        region = "Europe"),
#'   list(regex = "^(.*afgh.*|\\s*AFG?\\s*)$",  iso3 = "AFG",
#'        region = "Asia"),
#'   list(metadata = list(iso3   = "ISO 3166-1 alpha-3 code",
#'                        region = "Continent")),
#'   list(sources  = list(
#'     "[https://unstats.un.org/unsd/methodology/m49/](UN M49)"))
#' )
#' print(check_classification(regions))
#' print(check_classification(list(records  = regions[1:2],
#'                                 metadata = regions[[3]]$metadata,
#'                                 sources  = regions[[4]]$sources)))
#'
#' # an invalid classification: no metadata
#' e       <- tryCatch(check_classification(regions[-3]),
#'                     convertuError = function(e) e)
#' writeLines(conditionMessage(e))
#'
#' @noMd
#' @export
check_classification <- function(x) {
  .validate(x)                                       # signals the error
  TRUE
}
################################################################################
# Ancillary functions
################################################################################
# Validate a classification for check_classification() and the `data` of
# cconv() (the same rules and messages), and return it in the file layout:
# shape A (an unnamed list of records with one `metadata` and one `sources`
# entry) as given, shape B (a named list with `records`, `metadata`, and
# `sources`) as its records followed by list(metadata = md) and
# list(sources = src); `sources` (its last value) as an unnamed list
.validate  <- function(x) {
  if (! is.list(x)) stop(.error("`data` must be a list"))

  if (.is_object(x)) {
    # shape B: named top level (a JSON object), keys present (exact names)
    if (! all(c("records", "metadata", "sources") %in% names(x))) {
      stop(.error(paste("a named list `data` needs the elements `records`,",
                        "`metadata`, and `sources`")))
    }
    i_meta  <- which(names(x) == "metadata")
    i_src   <- which(names(x) == "sources")
  } else {
    # shape A: tail wrappers inside an array (exact keys)
    i_meta  <- which(vapply(x, .has, logical(1), "metadata"))
    i_src   <- which(vapply(x, .has, logical(1), "sources"))
  }
  if (! identical(length(i_meta), 1L)) stop(.error("exactly one `metadata`"))
  if (! identical(length(i_src),  1L)) stop(.error("exactly one `sources`"))
  if (.is_object(x)) {
    md      <- x[[i_meta]]
    src     <- x[[i_src]]
    records <- x[["records", exact = TRUE]]
  } else {
    md      <- .get(x[[i_meta]], "metadata")
    src     <- .get(x[[i_src]],  "sources")
    records <- x[setdiff(seq_along(x), c(i_meta, i_src))]
  }

  # type checks (no enforced keys); records may hold non-objects
  if (! .is_object(md) || length(md) == 0L    ) {
    stop(.error("`metadata` must be a non-empty named list"))
  }
  if (is.null(.sources(src))                  ) {
    stop(.error("`sources` must be a non-empty character vector"))
  }
  if (! .is_array(records) || ! length(records)) {
    stop(.error("need at least one record"))
  }

  # shape B: no record with a wrapper key (it would be a `metadata` or
  # `sources` entry in shape A, the layout in which it is written)
  if (.is_object(x) && any(vapply(records, function(d) {
    .has(d, "metadata") || .has(d, "sources")
  }, logical(1)))) {
    stop(.error("a record cannot have a `metadata` or `sources` key"))
  }

  # at least one record has non-empty regex
  if (! any(vapply(records, .has_regex, logical(1)))) {
    stop(.error("at least one record needs non-empty `regex`"))
  }

  # `sources` as an unnamed list of strings, as read from a file (a single
  # string or a character vector becomes a list)
  src     <- as.list(.sources(src))
  if (.is_object(x)) {
    x <- c(records, list(list(metadata = md), list(sources = src)))
  } else {
    k <- which(names(x[[i_src]]) == "sources")
    x[[i_src]][[k[length(k)]]] <- src
  }
  x
}

# JSON read with `jsonlite` (`simplifyVector = FALSE`): an object is a named
# list (`{}` is `Named list()`), an array an unnamed list
.is_object <- function(d) is.list(d) && ! is.null(names(d))
.is_array  <- function(d) is.list(d) &&   is.null(names(d))

# exact key lookup in an object (`d$k` also matches a longer key, e.g.,
# `d$regex` returns `regex_old`); a key repeated in an object keeps its last
# value, as in Python
.has       <- function(d, k) .is_object(d) && k %in% names(d)
.get       <- function(d, k) {
  i <- if (.is_object(d)) which(names(d) == k)
  if (length(i)) d[[i[length(i)]]] else NULL
}

# a record with a pattern: a non-empty string that is not NA (a JSON null
# or an NA never matches broadly)
.has_regex <- function(d) .is_regex(.get(d, "regex"))
.is_regex  <- function(r) {
  is.character(r) && length(r) == 1L && ! is.na(r) && nzchar(r)
}

# `sources`: a non-empty array of strings (a character vector or an unnamed
# list of single strings; a single string is accepted) as a character
# vector; NULL otherwise
.sources   <- function(src) {
  if (is.character(src) && length(src) && ! anyNA(src)) {
    return(unname(src))
  }
  if (.is_array(src) && length(src) && all(vapply(src, function(s) {
    is.character(s) && length(s) == 1L && ! is.na(s)
  }, logical(1)))) {
    return(unlist(src, use.names = FALSE))
  }
  NULL
}
