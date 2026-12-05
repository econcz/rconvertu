# tests/testthat/test-errors.R
# The arguments and files of cconv() as in pyconvertu, ConvertU.jl, and
# mconvertu: every error is a convertuError with the message of the other
# versions (with the R type words), and no R warning is shown
small <- list(list(regex = "^(.*czech.*|cze?)$", iso3 = "CZE", n = 203,
                   nul = NULL),
              list(regex = "^(.*afgh.*|afg?)$",  iso3 = "AFG", n = 4,
                   nul = NULL),
              list(metadata = list(iso3 = "code")),
              list(sources  = list("src")))
json_file <- function(text) {
  f <- tempfile(fileext = ".json")
  writeBin(charToRaw(text), f)
  f
}

test_that("errors are convertuError conditions without a call", {
  e <- tryCatch(cconv(to = "", text = "Czechia"),
                convertuError = function(e) e)
  expect_s3_class(e, c("convertuError", "error", "condition"), exact = TRUE)
  expect_identical(conditionMessage(e), "`to` must be a non-empty string")
  expect_null(conditionCall(e))
  expect_null(e$code)
  expect_error(stop(.error("m", code = 7)), "m [Code: 7]", fixed = TRUE,
               class = "convertuError")
  e <- tryCatch(check_classification("x"), error = function(e) e)
  expect_s3_class(e, "convertuError")
})

test_that("`to` must be a non-empty string", {
  for (to in list(NULL, "", NA, NA_character_, c("iso3", "iso2"), 1,
                  list("iso3"), character())) {
    expect_error(cconv(to = to, text = "Czechia"),
                 "`to` must be a non-empty string", fixed = TRUE,
                 class = "convertuError")
    expect_error(cconv(data = small, to = to, text = "Czechia"),
                 "`to` must be a non-empty string", fixed = TRUE,
                 class = "convertuError")
  }
  expect_length(cconv(info = TRUE), 2L)                   # `to` not needed
  expect_length(cconv(dump = TRUE), 250L)
  f <- tempfile(fileext = ".json")
  expect_identical(cconv(data = small, json_file = f), f)
  unlink(f)
})

test_that("`text`: missing values are kept, other types are errors", {
  expect_identical(cconv(to = "iso3", text = c("Czechia", NA)), c("CZE", NA))
  expect_identical(cconv(to = "iso3", text = list("Czechia", NULL, NA,
                                                  NA_character_, "AF")),
                   c("CZE", NA, NA, NA, "AFG"))
  expect_identical(cconv(to = "iso3", text = NA), NA_character_)
  expect_identical(cconv(to = "iso3", text = c(NA, NA)), rep(NA_character_, 2))
  expect_identical(cconv(to = "iso3", text = list(NULL)), NA_character_)
  expect_identical(cconv(data = small, to = "nofield", text = list("x", NULL)),
                   c("x", NA))                            # nothing to match
  expect_identical(cconv(to = "iso3", text = NULL), character())
  expect_identical(cconv(to = "iso3", text = list()), character())
  for (text in list(1, 1:2, factor("Czechia"), TRUE, c(NA, TRUE),
                    list("Czechia", 1), list(c("a", "b")), list(list("a")),
                    list(a = 1))) {
    expect_error(cconv(to = "iso3", text = text),
                 "`text` must be a character vector or a list of strings",
                 fixed = TRUE, class = "convertuError")
  }
})

test_that("`info` and `dump` must be TRUE or FALSE (or 1 or 0)", {
  expect_identical(cconv(info = 1), cconv(info = TRUE))
  expect_identical(cconv(dump = 1L), cconv(dump = TRUE))
  expect_identical(cconv(info = 0, dump = 0, to = "iso3", text = "CZ"), "CZE")
  for (flag in c("info", "dump")) {
    for (v in list(NA, "yes", "TRUE", 2, -1, 0.5, c(TRUE, FALSE), NULL,
                   logical(), list(TRUE))) {
      args <- list(to = "iso3", text = "CZ")
      args[flag] <- list(v)
      expect_error(do.call(cconv, args),
                   sprintf("`%s` must be TRUE or FALSE", flag), fixed = TRUE,
                   class = "convertuError")
    }
  }
})

test_that("`data` as a named list (shape B) is the layout of a file", {
  b    <- list(records = small[1:2], metadata = small[[3]]$metadata,
               sources = "src")
  a    <- c(small[1:2], list(list(metadata = small[[3]]$metadata),
                             list(sources  = "src")))
  text <- c("Czechia", "afg", "Atlantis")
  expect_identical(cconv(data = b, to = "iso3", text = text),
                   c("CZE", "AFG", "Atlantis"))
  # `sources` as a list, as read from a file (list("src") for "src")
  expect_identical(cconv(data = b, info = TRUE),
                   list(a[[3]], list(sources = list("src"))))
  expect_identical(cconv(data = a, info = TRUE), cconv(data = b, info = TRUE))
  expect_identical(cconv(data = b, dump = TRUE), small[1:2])
  fa   <- tempfile(fileext = ".json")
  fb   <- tempfile(fileext = ".json")
  cconv(data = a, json_file = fa)
  cconv(data = b, json_file = fb)                         # written as shape A
  expect_identical(readBin(fb, "raw", 1e5), readBin(fa, "raw", 1e5))
  back <- jsonlite::read_json(fb, simplifyVector = FALSE)
  expect_true(check_classification(back))
  expect_identical(back[[4]], list(sources = list("src")))
  expect_identical(cconv(json_file = fb, to = "iso3", text = text),
                   c("CZE", "AFG", "Atlantis"))
  unlink(c(fa, fb))
})

test_that("non-object elements are ignored and keys are exact", {
  data <- c(small[1], list("junk", list(1, 2)), small[2:4])
  expect_identical(cconv(data = data, to = "iso3", text = c("CZ", "AF")),
                   c("CZE", "AFG"))
  expect_identical(cconv(data = data, dump = TRUE), small[1:2])
  expect_identical(cconv(data = data, info = TRUE), small[3:4])
  # a key that begins like `metadata` or `sources` is a field of a record
  # (`d$sources` matched `sources_url` partially)
  data <- c(list(list(regex = "^cz$", iso3 = "CZE", sources_url = "u",
                      metadata_note = "m")), small[3:4])
  expect_identical(cconv(data = data, to = "iso3", text = "CZ"), "CZE")
  expect_identical(cconv(data = data, to = "sources_url", text = "CZ"), "u")
  expect_length(cconv(data = data, info = TRUE), 2L)
  expect_identical(cconv(data = data, dump = TRUE), data[1])
  f <- tempfile(fileext = ".json")
  cconv(data = data, json_file = f)
  expect_identical(cconv(json_file = f, to = "iso3", text = "CZ"), "CZE")
  expect_identical(cconv(json_file = f, dump = TRUE),
                   jsonlite::read_json(f, simplifyVector = FALSE)[1])
  unlink(f)
})

test_that("a null, NA, or empty regex is skipped, never matched broadly", {
  data <- c(list(list(regex = NULL, iso3 = "NUL"),
                 list(regex = NA_character_, iso3 = "NA"),
                 list(regex = "", iso3 = "EMP"),
                 list(regex = c("a", "b"), iso3 = "VEC"),
                 list(regex = "(", iso3 = "BAD")), small)
  text <- c("Canada", "NA", "", "na", "Czechia", "a")
  expect_identical(cconv(data = data, to = "iso3", text = text),
                   c("Canada", "NA", "", "na", "CZE", "a"))
  f <- json_file(paste0('[{"regex": null, "iso3": "NUL"},',
                        ' {"regex": "^cz$", "iso3": "CZE"},',
                        ' {"metadata": {"a": "b"}}, {"sources": ["s"]}]'))
  expect_identical(cconv(json_file = f, to = "iso3", text = c("null", "CZ")),
                   c("null", "CZE"))
  unlink(f)
})

test_that("classification files: not found, unreadable, invalid, not an array", {
  expect_silent(expect_error(
    cconv(json_file = "/nonexistent/x.json", to = "iso3", text = "CZ"),
    "Classification file not found: /nonexistent/x.json", fixed = TRUE,
    class = "convertuError"))
  expect_error(cconv(json_file = "~/nonexistent-rconvertu-x.json",
                     to = "iso3", text = "CZ"),
               paste0("Classification file not found: ",
                      path.expand("~/nonexistent-rconvertu-x.json")),
               fixed = TRUE, class = "convertuError")
  expect_error(cconv(json_file = tempdir(), to = "iso3", text = "CZ"),
               "Classification file not found: ", fixed = TRUE,
               class = "convertuError")
  for (text in c("", "[", '{"a": ', "[1] x", "nonsense")) {
    f <- json_file(text)
    expect_error(cconv(json_file = f, to = "iso3", text = "CZ"),
                 paste0("Invalid JSON in ", f, ": "), fixed = TRUE,
                 class = "convertuError")
    unlink(f)
  }
  for (text in c('{"regex": "^cz$", "iso3": "CZE"}', "{}", '"text"', "1",
                 "true", "null")) {
    f <- json_file(text)
    for (args in list(list(to = "iso3", text = "CZ"), list(info = TRUE),
                      list(dump = TRUE))) {
      expect_error(do.call(cconv, c(list(json_file = f), args)),
                   "Mapping JSON must be a list of objects", fixed = TRUE,
                   class = "convertuError")
    }
    unlink(f)
  }
  f <- json_file(paste0('[{"regex": "^cz$", "iso3": "CZE"}, "junk", 1,',
                        ' [2], {"metadata": {"a": "b"}}, {"sources": "s"}]'))
  expect_identical(cconv(json_file = f, to = "iso3", text = "CZ"), "CZE")
  expect_length(cconv(json_file = f, dump = TRUE), 1L)
  unlink(f)
  skip_on_os("windows")
  f <- json_file("[]")
  Sys.chmod(f, "000")
  if (file.access(f, 4L) == 0L) {
    unlink(f)
    skip("the file is readable without permission (e.g., as root)")
  }
  expect_silent(expect_error(
    cconv(json_file = f, to = "iso3", text = "CZ"),
    paste0("Unable to read ", f, ": Permission denied"), fixed = TRUE,
    class = "convertuError"))
  unlink(f)
})

test_that("writing a classification file: unwritable path", {
  f <- file.path(tempfile(), "x.json")                    # no such folder
  expect_silent(expect_error(cconv(data = small, json_file = f),
                                 paste0("Unable to write to ", f, ": "),
                                 fixed = TRUE, class = "convertuError"))
  expect_false(file.exists(f))
})
