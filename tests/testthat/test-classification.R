# tests/testthat/test-classification.R
# check_classification() and the `data` of cconv(): one validator, one message
test_that("bundled classification is valid", {
  pkg  <- utils::packageName()
  if (is.null(pkg)) pkg <- "rconvertu"
  path <- system.file("extdata", "classification.json", package = pkg)
  if (! nzchar(path)) {
    path <- testthat::test_path("..", "..", "inst", "extdata",
                                "classification.json")
  }
  expect_true(file.exists(path), info = paste("Missing:", path))
  
  cls <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  
  expect_error(check_classification(cls), NA)   # no error
  expect_identical(check_classification(cls), TRUE)
})

test_that("check_classification accepts both shapes", {
  md  <- list(code = "a code")
  src <- list("[https://example.org](Example)")
  rec <- list(list(regex = "^(x)$", code = "X"))
  expect_true(check_classification(list(records = rec, metadata = md,
                                        sources = src)))          # shape B
  expect_true(check_classification(list(records = rec, metadata = md,
                                        sources = src[[1]])))     # a string
  expect_true(check_classification(c(rec, list(list(metadata = md),
                                                list(sources  = src)))))
})

test_that("check_classification rejects what Python and Julia reject", {
  json <- function(s) jsonlite::fromJSON(s, simplifyVector = FALSE)
  rec  <- '{"regex": "^(x)$", "code": "X"}'
  md   <- '{"metadata": {"code": "a code"}}'
  src  <- '{"sources": ["[https://example.org](Example)"]}'
  arr  <- function(...) json(paste0("[", paste(..., sep = ", "), "]"))
  needs <- paste("a named list `data` needs the elements `records`,",
                 "`metadata`, and `sources`")
  bad  <- list(
    "`data` must be a list"           = json('"text"'),
    "`data` must be a list"           = 1,
    "exactly one `metadata`"          = arr(rec, src),
    "exactly one `metadata`"          = list(),
    "exactly one `sources`"           = arr(rec, md, src, src),
    "`metadata` must be a non-empty named list" =
      arr(rec, '{"metadata": {}}', src),
    "`metadata` must be a non-empty named list" =        # JSON array
      arr(rec, '{"metadata": ["a"]}', src),
    "`sources` must be a non-empty character vector" =
      arr(rec, md, '{"sources": [1]}'),
    "`sources` must be a non-empty character vector" =   # JSON object
      arr(rec, md, '{"sources": {"a": "b"}}'),
    "`sources` must be a non-empty character vector" =   # not all strings
      arr(rec, md, '{"sources": ["a", 1]}'),
    "`sources` must be a non-empty character vector" =   # JSON null
      arr(rec, md, '{"sources": null}'),
    "need at least one record"        = arr(md, src),
    "need at least one record"        =                  # records object
      json(paste0('{"records": {"a": ', rec, '}, "metadata": {"code": "c"},',
                  ' "sources": ["s"]}')),
    "need at least one record"        =                  # records null
      json('{"records": null, "metadata": {"code": "c"}, "sources": ["s"]}'),
    "at least one record needs non-empty `regex`" =
      arr('{"regex": "", "code": "X"}', md, src),
    "at least one record needs non-empty `regex`" =      # exact key only
      arr('{"regex_old": "^(x)$", "code": "X"}', md, src),
    "at least one record needs non-empty `regex`" =      # null and NA
      c(arr('{"regex": null, "code": "X"}', md, src),
        list(list(regex = NA_character_, code = "Y"))),
    "at least one record needs non-empty `regex`" =      # not an object
      arr('"junk"', md, src),
    "exactly one `sources`"           =                  # exact keys
      arr(rec, md, '{"sources_url": "u"}'),
    "exactly one `metadata`"          =                  # two in shape B
      list(records = list(json(rec)), metadata = list(code = "c"),
           sources = "s", metadata = list(code = "d")),
    needs                             =                  # object, no records
      json(paste0('{"a": ', rec, ', "b": ', md, ', "c": ', src, '}')),
    needs                             =                  # partial names
      json('{"record": [], "metadata": {"code": "c"}, "sources": ["s"]}'),
    needs                             = json("{}")
  )
  for (i in seq_along(bad)) {
    expect_error(check_classification(bad[[i]]), names(bad)[i], fixed = TRUE,
                 class = "convertuError")
    expect_error(cconv(data = bad[[i]], to = "code", text = "x"),
                 names(bad)[i], fixed = TRUE, class = "convertuError")
  }
})

test_that("cconv(data = ...) accepts what check_classification accepts", {
  json <- function(s) jsonlite::fromJSON(s, simplifyVector = FALSE)
  good <- list(
    json(paste0('[{"regex": "^(x)$", "code": "X"}, {"metadata": {"code":',
                ' "c"}}, {"sources": ["s"]}]')),
    json(paste0('[{"regex": "^(x)$", "code": "X"}, {"metadata": {"code":',
                ' "c"}}, {"sources": "s"}]')),                 # a string
    json(paste0('{"records": [{"regex": "^(x)$", "code": "X"}],',
                ' "metadata": {"code": "c"}, "sources": ["s"]}')),  # shape B
    json(paste0('{"records": [{"regex": "^(x)$", "code": "X"}],',
                ' "metadata": {"code": "c"}, "sources": "s"}')),
    json(paste0('[{"regex": "^(x)$", "code": "X"}, "junk", [1, 2], 3,',
                ' {"metadata": {"code": "c"}}, {"sources": ["s"]}]'))
  )
  for (g in good) {
    expect_true(check_classification(g))
    expect_identical(cconv(data = g, to = "code", text = c("x", "y")),
                     c("X", "y"))
  }
})

test_that("a record of the named list cannot have `metadata` or `sources`", {
  json <- function(s) jsonlite::fromJSON(s, simplifyVector = FALSE)
  msg  <- "a record cannot have a `metadata` or `sources` key"
  bad  <- list(
    json(paste0('{"records": [{"regex": "a", "x": "X", "metadata":',
                ' {"note": "user"}}], "metadata": {"x": "label"},',
                ' "sources": ["s"]}')),                   # the review's case
    list(records = list(list(regex = "a", x = "X"),
                        list(regex = "b", x = "Y", sources = list("s"))),
         metadata = list(x = "label"), sources = "s"),    # a later record
    list(records = list(list(regex = "a", x = "X", metadata = NULL)),
         metadata = list(x = "label"), sources = "s"),    # the key counts
    list(records = list(list(x = "X", sources = "s")),    # before `regex`
         metadata = list(x = "label"), sources = "s")
  )
  for (d in bad) {
    expect_error(check_classification(d), msg, fixed = TRUE,
                 class = "convertuError")
    expect_error(cconv(data = d, to = "x", text = "a"), msg, fixed = TRUE,
                 class = "convertuError")
    expect_error(cconv(data = d, info = TRUE), msg, fixed = TRUE,
                 class = "convertuError")
    expect_error(cconv(data = d, dump = TRUE), msg, fixed = TRUE,
                 class = "convertuError")
    f <- tempfile(fileext = ".json")
    expect_error(cconv(data = d, json_file = f), msg, fixed = TRUE,
                 class = "convertuError")
    expect_false(file.exists(f))                          # nothing written
  }
  # after `need at least one record`
  expect_error(check_classification(list(records = list(),
                                         metadata = list(x = "label"),
                                         sources = "s")),
               "need at least one record", fixed = TRUE,
               class = "convertuError")
  # keys are exact, and in the file layout such an element is the entry
  expect_true(check_classification(
    list(records = list(list(regex = "a", x = "X", metadata_note = "m",
                             sources_url = "u")),
         metadata = list(x = "label"), sources = "s")))
  expect_error(check_classification(c(bad[[1]]$records,
                                      list(list(metadata = list(x = "l")),
                                           list(sources = list("s"))))),
               "exactly one `metadata`", fixed = TRUE,
               class = "convertuError")
})

test_that("`sources` given as a string or a vector is returned as a list", {
  rec  <- list(list(regex = "a", x = "A"))
  md   <- list(x = "l")
  f    <- tempfile(fileext = ".json")
  writeLines('[{"regex": "a", "x": "A"}, {"metadata": {"x": "l"}},
              {"sources": ["src"]}]', f)
  file <- cconv(json_file = f, info = TRUE)
  expect_identical(file, list(list(metadata = md),
                              list(sources = list("src"))))
  for (src in list("src", list("src"), c(name = "src"))) {
    expect_identical(cconv(data = list(records = rec, metadata = md,
                                       sources = src), info = TRUE), file)
    expect_identical(cconv(data = c(rec, list(list(metadata = md),
                                              list(sources = src))),
                           info = TRUE), file)
  }
  expect_identical(cconv(data = list(records = rec, metadata = md,
                                     sources = c("a", "b")),
                         info = TRUE)[[2]],
                   list(sources = list("a", "b")))
  unlink(f)
})
