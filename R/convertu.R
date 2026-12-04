.validate.data <- function(obj) {
  # Top-level must be a list/array
  if (!is.list(obj)) {
    stop("`data` must be a list/array", call. = FALSE)
  }
  
  # Locate the single metadata and sources wrappers
  i_meta <- which(vapply(
    obj, function(d) is.list(d) && !is.null(d$metadata), logical(1)
  ))
  i_src  <- which(vapply(
    obj, function(d) is.list(d) && !is.null(d$sources),  logical(1)
  ))
  
  if (! identical(length(i_meta), 1L)) {
    stop("`data` must contain exactly one `metadata` entry", call. = FALSE)
  }
  if (! identical(length(i_src), 1L)) {
    stop("`data` must contain exactly one `sources` entry",  call. = FALSE)
  }
  
  md  <- obj[[i_meta]]$metadata
  src <- obj[[i_src]]$sources
  
  # metadata: non-empty named list
  if (!is.list(md) || length(md) == 0L) {
    stop("`metadata` must be a non-empty named list", call. = FALSE)
  }
  
  # sources: allow character or list-of-character; normalize to character
  if (is.list(src)) src <- unlist(src, use.names = FALSE)
  if (!is.character(src) || length(src) == 0L) {
    stop("`sources` must be a non-empty character vector", call. = FALSE)
  }
  
  # Records are all other elements (may be unnamed)
  rec_ix <- setdiff(seq_along(obj), c(i_meta, i_src))
  if (length(rec_ix) == 0L) {
    stop("`data` must contain at least one record element", call. = FALSE)
  }
  
  # At least one record has a non-empty regex
  has_regex <- any(vapply(obj[rec_ix], function(d) {
    is.list(d) && is.character(d$regex) &&
      length(d$regex) == 1L && nzchar(d$regex)
  }, logical(1)))
  if (!has_regex) {
    stop("`data` must contain at least one entry with a non-empty `regex`",
         call. = FALSE)
  }
  
  invisible(NULL)
}

# Code points removed from both ends of an input before matching: the
# characters Python's str.strip() removes (str.isspace()), as in Stata's
# pyconvertu and cconv: U+0009-U+000D, U+001C-U+0020, U+0085, U+00A0, U+1680,
# U+2000-U+200A, U+2028, U+2029, U+202F, U+205F and U+3000
.space <- c(0x09:0x0d, 0x1c:0x20, 0x85, 0xa0, 0x1680, 0x2000:0x200a,
            0x2028, 0x2029, 0x202f, 0x205f, 0x3000)

# The copy of the input that is matched: Unicode NFC (e + U+0301 as U+00E9)
# without outer whitespace; invalid UTF-8 is returned as NA (never matched)
.clean <- function(s) {
  s  <- enc2utf8(s)
  ok <- !is.na(s) & utf8::utf8_valid(s)
  t  <- rep(NA_character_, length(s))
  t[ok] <- vapply(utf8::utf8_normalize(s[ok]), function(z) {
    cp <- utf8ToInt(z)
    i  <- which(! cp %in% .space)
    if (length(i) == 0L) "" else intToUtf8(cp[i[1L]:i[length(i)]])
  }, character(1), USE.NAMES = FALSE)
  enc2utf8(t)
}

# Write data as Python's json.dump(data, f, ensure_ascii = FALSE, indent = 2)
# does: UTF-8, quotes and backslashes escaped, no final newline, NULL and NA
# as null; `sources` is always an array
.write.json <- function(data, json_file) {
  data <- lapply(data, function(d) {
    if (is.list(d) && ! is.null(d[["sources"]])) {
      d[["sources"]] <- as.list(unlist(d[["sources"]], use.names = FALSE))
    }
    d
  })
  json <- jsonlite::toJSON(data, auto_unbox = TRUE, pretty = TRUE,
                           digits = NA, null = "null", na = "null")
  con  <- file(json_file, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(as.character(json))), con)
  invisible(json_file)
}

#' Convert text into target classifications (e.g., ISO 3166-1) using a JSON
#' mapping with regular expressions.
#'
#' Pure-R implementation of the **convertu** API.
#' Converts text into a target classification using a JSON mapping, or
#' returns mapping/metadata (`info` / `dump` modes).
#'
#' Behavior:
#' * `info = TRUE` → returns only metadata and sources entries (no conversion).
#' * `dump = TRUE` → returns the full classification (no metadata/sources).
#' * Otherwise → converts `text` using regex-based matching and returns the
#'   value from the requested field `to`.
#'
#' Matching works as in the Stata commands `pyconvertu` (1.4.2) and `cconv`
#' (1.1.3) and the Python package pyconvertu (1.2.0):
#' * every input is matched in Unicode normalization form C (NFC) and without
#'   leading or trailing whitespace (the characters Python's `str.strip()`
#'   removes), so decomposed accents (e.g. `e` followed by U+0301) and padding
#'   give the same result as the composed, trimmed text;
#' * the regular expressions are Perl-compatible (PCRE), case-insensitive,
#'   without a multiline flag and with Unicode `\w`, `\W` and `\s`
#'   (`(*UCP)`), and the first entry whose `regex` matches wins;
#' * an input that matches nothing is returned unchanged (not normalized or
#'   trimmed), and `NA` stays `NA`.
#'
#' The bundled classification is the ISO 3166-1 list of countries and
#' territories: alpha-2 (`iso2`), alpha-3 (`iso3`) and numeric codes (`isoN`,
#' three digits as text, e.g. `"004"`; Kosovo has none) and short names in
#' English, French, Czech, Russian and Chinese (`name_en`, `name_fr`,
#' `name_cs`, `name_ru`, `name_zh`). The regular expressions recognize the
#' codes and the English and French names; the Czech, Russian and Chinese
#' names are output fields (a name in these languages is matched only where
#' it is spelled like the English or French one). It is the same file as the
#' default dictionary of the Stata commands.
#'
#' @param data list of named lists (optional). A complete classification
#'   mapping provided directly. If supplied without `json_file`, this data will
#'   be used in-memory for conversions without reading from disk. If both
#'   `data` and `json_file` are supplied, the data is written to `json_file`
#'   (UTF-8, formatted as Python's `json.dump(..., ensure_ascii = FALSE,
#'   indent = 2)`) and the file path is returned invisibly.
#' @param json_file character(1). Path to the classification JSON file.
#'   If not provided, the default bundled `classification.json` is used
#'   (resolved via `system.file("extdata", "classification.json",
#'   package="rconvertu")`). When `data` is not supplied, this file is loaded
#'   and used as the source mapping. When `data` is supplied along with 
#'   `json_file`, the data is written to `json_file`.
#' @param info logical(1). If `TRUE`, return only metadata/sources entries.
#'   No conversion is performed.
#' @param dump logical(1). If `TRUE`, return the full mapping (filtered of
#'   metadata/sources). No conversion is performed.
#' @param to character(1). Target field name to return from matched records
#'   (e.g., `"iso3"`).
#' @param text character(). One or more input strings to convert. A single
#'   string input yields a single string output; a vector yields a character
#'   vector of converted results. Inputs are matched as NFC without outer
#'   whitespace.
#'
#' @return
#' If `info = TRUE` or `dump = TRUE`, returns a list of records.
#' Otherwise, returns a character vector of converted values:
#' \itemize{
#'   \item If `length(text) == 1`, returns a length-one character scalar.
#'   \item If no match is found for an input, the original value is returned
#'     unchanged.
#' }
#'
#' @examples
#' # Single conversion
#' cconv(to = "iso3", text = "Czech Republic")
#'
#' # Multiple conversions
#' cconv(to = "iso3", text = c("Czech Republic", "Slovakia"))
#'
#' # Decomposed accents and padding are ignored; unmatched text is kept
#' cconv(to = "isoN", text = c(" Re\u0301union ", "Atlantis"))
#'
#' # Show bundled metadata
#' cconv(info = TRUE)
#'
#' # Dump classification mapping only
#' cconv(dump = TRUE)
#'
#' @section Data template (list of named lists):
#' The classification is a top-level list with three kinds of elements:
#'
#' 1) Many record elements (unnamed or named) with fields:
#'    \itemize{
#'      \item \code{regex}   (chr): pattern matching the input text.
#'      \item \code{name_en} (chr): English short name.
#'      \item \code{name_fr} (chr): French short name (optional).
#'      \item \code{iso3}    (chr): alpha-3 code (example field).
#'      \item \code{iso2}    (chr): alpha-2 code (example field).
#'      \item \code{isoN}    (chr): numeric code, three digits (example field).
#'    }
#'
#' 2) One element \code{metadata} (named list) mapping field names to their
#'    human-readable descriptions:
#'    \preformatted{
#'    metadata = list(
#'      iso2    = "ISO 3166-1 alpha-2 code",
#'      iso3    = "ISO 3166-1 alpha-3 code",
#'      isoN    = "ISO 3166-1 numeric (numeric-3) code",
#'      name_en = "English short name",
#'      name_fr = "Nom court français"
#'    )
#'    }
#'
#' 3) One element \code{sources} (character vector) with references:
#'    \preformatted{
#'    sources = list(
#'      "[https://www.iso.org/obp/ui/#search](ISO 3166-1 Country Codes)",
#'      "[https://en.wikipedia.org/wiki/List_of_alternative_country_names](Wikipedia)"
#'    )
#'    }
#'
#' For a file that works the same in the Stata, Python, R and Julia versions,
#' write word boundaries as `(.*\W)?x(\W.*)?` rather than `\b`, and
#' accented letters as `\xe9` escapes (PCRE has no `\u00e9`).
#'
#' @export
cconv          <- function(data = NULL, json_file = NULL, info = FALSE,
                           dump = FALSE, to = NULL, text = character()) {
  # retrieve the metadata/sources and classification
  if (! is.null(data)) {                             # read from the argument
    .validate.data(data)
    if (! is.null(json_file)) {
      return(.write.json(data, json_file))
    }
  } else {                                           # read from the file
    if (is.null(json_file)) {
      json_file <- system.file("extdata", "classification.json",
                               package = "rconvertu", mustWork = TRUE )
    }
    data <- jsonlite::read_json(json_file, simplifyVector = FALSE)
  }
  if (! is.list(data)) {
    stop("Mapping JSON must be a list of objects",  call. = FALSE)
  }
  metadata       <- Filter(function(d) is.list(d) && (! is.null(d$metadata) ||
                                                        ! is.null(d$sources)),
                           data)
  classification <- Filter(function(d) is.list(d) && (  is.null(d$metadata) &&
                                                          is.null(d$sources)),
                           data)
  
  # return metadata/sources or classification
  if (isTRUE(info)         ) return(metadata      )
  if (isTRUE(dump)         ) return(classification)
  
  # process arguments
  if (!is.character(to) || length(to) != 1L || !nzchar(to)) {
    stop("'to' must be a non-empty character(1)", call. = FALSE)
  }
  if (length(text)     == 0) return(character())
  if (is.character(text)) {
  } else if (is.list(text) && length(text) > 0L &&
             all(vapply(text, function(z) is.character(z) && length(z) == 1L,
                        logical(1)))) {
    text <- unlist(text, use.names = FALSE)
  } else {
    stop("'text' must be a character vector or a list of character(1)",
         call. = FALSE)
  }  
  
  # precompile patterns once: (*UCP) gives \w, \W and \s their Unicode
  # meaning, as in Python; entries whose regex does not compile are skipped
  compiled <- Filter(function(d) {
    is.character(d[["regex"]]) && length(d[["regex"]]) == 1L              &&
      nzchar(d[["regex"]]) && to %in% names(d)                             &&
      isTRUE(tryCatch(suppressWarnings({
        grepl(paste0("(*UCP)", d[["regex"]]), "", perl = TRUE); TRUE
      }), error = function(e) FALSE))
  }, classification)
  text <- as.character(text)
  if (length(compiled) == 0) return(text)

  # convert compiled: match Unicode NFC (e + U+0301 as U+00E9) without outer
  # whitespace, as Stata's pyconvertu and cconv do, and keep the original
  # text for the unmatched case (NA stays NA); the first entry that matches
  # wins
  result <- text
  t      <- .clean(text)
  todo   <- ! is.na(t)
  for (d in compiled) {
    if (! any(todo)) break
    i   <- which(todo)
    hit <- grepl(paste0("(*UCP)", d[["regex"]]), t[i], perl = TRUE,
                 ignore.case = TRUE)
    if (! any(hit)) next
    val <- d[[to]]
    if (! is.null(val) && length(val) == 1L && ! is.na(val)) {
      result[i[hit]] <- as.character(val)            # return converted text
    }                                                # or original text
    todo[i[hit]] <- FALSE
  }
  if (length(text) == 1) result[1] else result
}

#' @rdname cconv
#' @export
convertu       <- cconv                                # alias
