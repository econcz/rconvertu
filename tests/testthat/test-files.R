# tests/testthat/test-files.R
# Classification files as in pyconvertu, ConvertU.jl, and mconvertu: UTF-8
# only; no NUL (R strings cannot hold it); big integers and doubles read and
# written exactly; a key repeated in a record keeps its last value; a failed
# write leaves an existing file unchanged (a temporary file in the same
# folder is renamed over it); the writer writes the bytes of Python's
# json.dump(..., ensure_ascii=False, indent=2) (see .read.json(),
# .write.json(), and .write.file() in R/convertu.R)
tail_md    <- ', {"metadata": {"out": "value"}}, {"sources": ["local"]}]'
md         <- list(list(metadata = list(out = "value")),
                   list(sources  = list("local")))
raw_file   <- function(...) {                       # a file with these bytes
  f <- tempfile(fileext = ".json")
  writeBin(c(...), f)
  f
}
txt_file   <- function(...) raw_file(charToRaw(enc2utf8(paste0(...))))
bytes      <- function(f) readBin(f, "raw", file.size(f))
text_of    <- function(f) {                         # the file as UTF-8 text
  s <- rawToChar(bytes(f))
  Encoding(s) <- "UTF-8"
  s
}
message_of <- function(expr) {                      # a convertuError message
  tryCatch({ force(expr); NA_character_ },
           convertuError = function(e) conditionMessage(e))
}
new_dir    <- function() {                          # an empty folder
  d <- tempfile("w")
  dir.create(d)
  d
}
files_in   <- function(d) {                         # its files, also hidden
  sort(list.files(d, all.files = TRUE, no.. = TRUE))
}

test_that("a file that is not valid UTF-8 is invalid JSON, without warning", {
  f <- raw_file(charToRaw('[{"regex": "^a$", "out": "'), as.raw(0xe9),
                charToRaw(paste0('"}', tail_md)))      # e-acute in Latin-1
  for (args in list(list(to = "out", text = "a"), list(dump = TRUE),
                    list(info = TRUE))) {
    expect_silent(m <- message_of(do.call(cconv, c(list(json_file = f),
                                                   args))))
    expect_identical(m, paste0("Invalid JSON in ", f, ": not valid UTF-8"))
  }
  g <- raw_file(charToRaw('[{"regex": "^a$", "out": "'),
                as.raw(c(0xc3, 0xa9)), charToRaw(paste0('"}', tail_md)))
  expect_identical(cconv(json_file = g, to = "out", text = "a"), "\u00e9")
  unlink(c(f, g))
})

test_that("NUL, escaped or raw, is invalid JSON: R strings cannot hold it", {
  nul <- "R strings cannot hold NUL (\\u0000)"
  for (json in c('[{"regex": "^a\\u0000b$", "out": "MATCH"}',      # pattern
                 '[{"regex": "^a$", "out": "before\\u0000after"}',  # value
                 '[{"regex": "^a$", "o\\u0000ut": "x"}',            # key
                 '[{"regex": "^a$", "out": "x\\\\\\u0000"}')) {     # \\ + NUL
    f <- txt_file(json, tail_md)
    for (args in list(list(to = "out", text = c("a", "ab")),
                      list(dump = TRUE))) {
      expect_silent(m <- message_of(do.call(cconv, c(list(json_file = f),
                                                     args))))
      expect_identical(m, paste0("Invalid JSON in ", f, ": ", nul))
    }
    unlink(f)
  }
  f <- raw_file(charToRaw('[{"regex": "^a$", "out": "x'), as.raw(0),
                charToRaw(paste0('"}', tail_md)))      # a raw NUL byte
  expect_identical(message_of(cconv(json_file = f, to = "out", text = "a")),
                   paste0("Invalid JSON in ", f, ": ", nul))
  # an escaped backslash followed by u0000 is text, not NUL
  g <- txt_file('[{"regex": "^a$", "out": "C:\\\\u0000"}', tail_md)
  expect_identical(cconv(json_file = g, to = "out", text = "a"), "C:\\u0000")
  unlink(c(f, g))
})

test_that("numbers: big integers exactly, doubles with the fewest digits", {
  json <- paste0('[\n  {\n    "regex": "^a$",\n',
                 '    "big": 9007199254740993,\n',
                 '    "neg": -9007199254740993,\n',
                 '    "huge": 12345678901234567890,\n',
                 '    "e15": 1000000000000000,\n',
                 '    "int": 3000000000,\n',
                 '    "frac": 1.2345678901234567,\n',
                 '    "tenth": 0.1,\n',
                 '    "tiny": 1e-09,\n',
                 '    "large": 1e+20,\n',
                 '    "third": 0.3333333333333333,\n',
                 '    "nz": -0.0,\n',
                 '    "n": 203,\n',
                 '    "slash": "</script>"\n  },\n',
                 '  {\n    "metadata": {\n      "out": "value"\n    }\n',
                 '  },\n  {\n    "sources": [\n      "local"\n    ]\n',
                 '  }\n]')                          # as Python writes it
  f  <- txt_file(json)
  to <- c("big", "neg", "huge", "e15", "int", "frac", "tenth", "tiny",
          "large", "third", "nz", "n", "slash")
  expect_identical(vapply(to, function(k) cconv(json_file = f, to = k,
                                                text = "a"), ""),
                   c(big = "9007199254740993", neg = "-9007199254740993",
                     huge = "12345678901234567890", e15 = "1000000000000000",
                     int = "3000000000", frac = "1.2345678901234567",
                     tenth = "0.1", tiny = "1e-09", large = "1e+20",
                     third = "0.3333333333333333", nz = "-0.0", n = "203",
                     slash = "</script>"))
  rec <- cconv(json_file = f, dump = TRUE)[[1]]
  expect_s3_class(rec$big, "json")
  expect_identical(unclass(rec$big), "9007199254740993")
  expect_identical(unclass(rec$huge), "12345678901234567890")  # beyond int64
  expect_identical(rec$frac, 1.2345678901234567)
  expect_identical(rec$n, 203L)
  g  <- tempfile(fileext = ".json")                 # written back as read
  expect_identical(cconv(data = c(cconv(json_file = f, dump = TRUE),
                                  cconv(json_file = f, info = TRUE)),
                         json_file = g), g)
  expect_identical(bytes(g), bytes(f))
  # doubles made in R read back to the same doubles
  x  <- c(1 / 3, 0.1 + 0.2, 1e-8, 100, -0, 2^60)
  cconv(data = c(list(list(regex = "^a$", x = x, one = 1, int = 7L)), md),
        json_file = g)
  expect_true(grepl(paste0('"x": [\n      0.3333333333333333,\n',
                           '      0.30000000000000004,\n      1e-08,\n',
                           '      100,\n      -0.0,\n',
                           '      1.152921504606847e+18\n    ],\n',
                           '    "one": 1,\n    "int": 7\n'),
                    text_of(g), fixed = TRUE))
  back <- as.double(unlist(jsonlite::read_json(g)[[1]]$x))
  expect_identical(back, x)
  expect_identical(1 / back[5], -Inf)                # the sign of -0.0
  unlink(c(f, g))
})

test_that("strings are written as Python writes them; / is not escaped", {
  s <- paste0("a/b </script> \"q\" \\ ",
              intToUtf8(c(1, 8, 9, 10, 12, 13, 0x1c, 0x1f, 0x7f, 0x2028,
                          0xe9)))
  g <- tempfile(fileext = ".json")
  cconv(data = c(list(list(regex = "^a$", out = s)), md), json_file = g)
  expect_identical(strsplit(text_of(g), "\n", fixed = TRUE)[[1]][4],
                   paste0('    "out": "a/b </script> \\"q\\" \\\\ ',
                          '\\u0001\\b\\t\\n\\f\\r\\u001c\\u001f',
                          intToUtf8(c(0x7f, 0x2028, 0xe9)), '"'))
  expect_identical(cconv(json_file = g, to = "out", text = "a"), s)
  unlink(g)
})

test_that("a key repeated in a record keeps its last value, as in Python", {
  f <- txt_file('[{"regex": "^x$", "out": "first", "regex": "^a$", "n": 1, ',
                '"out": "last", "obj": {"k": 1, "k": 2}}, ',
                '{"metadata": {"out": "old"}, "metadata": {"out": "value"}},',
                ' {"sources": ["old"], "sources": ["local"]}]')
  expect_identical(cconv(json_file = f, to = "out", text = c("a", "x")),
                   c("last", "x"))
  expect_identical(cconv(json_file = f, dump = TRUE),
                   list(list(regex = "^a$", out = "last", n = 1L,
                             obj = list(k = 2L))))
  expect_identical(cconv(json_file = f, info = TRUE), md)
  g <- tempfile(fileext = ".json")
  cconv(data = c(cconv(json_file = f, dump = TRUE),
                 cconv(json_file = f, info = TRUE)), json_file = g)
  expect_identical(cconv(json_file = g, dump = TRUE),
                   cconv(json_file = f, dump = TRUE))
  # the same rule for `data` in R: the regex, the field, metadata, sources
  d <- list(list(regex = "^x$", out = "first", regex = "^a$", out = "last"),
            list(metadata = list(out = "old"), metadata = list(out = "new")),
            list(sources  = list(1), sources = list("local")))
  expect_true(check_classification(d))
  expect_identical(cconv(data = d, to = "out", text = c("a", "x")),
                   c("last", "x"))
  d[[2]] <- list(metadata = list(out = "old"), metadata = list())
  expect_error(check_classification(d),
               "`metadata` must be a non-empty named list", fixed = TRUE,
               class = "convertuError")
  unlink(c(f, g))
})

test_that("a failed write leaves an existing file unchanged", {
  f <- tempfile(fileext = ".json")
  cconv(data = c(list(list(regex = "^a$", out = "x")), md), json_file = f)
  before  <- bytes(f)
  invalid <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))  # not UTF-8
  Encoding(invalid) <- "bytes"
  for (v in list(new.env(), invalid, list(1, new.env()))) {
    data <- c(list(list(regex = "^a$", out = v)), md)
    expect_silent(expect_error(cconv(data = data, json_file = f),
                               paste0("Unable to write to ", f, ": "),
                               fixed = TRUE, class = "convertuError"))
    expect_identical(bytes(f), before)
  }
  expect_identical(message_of(cconv(data = c(list(list(regex = "^a$",
                                                       out = invalid)), md),
                                    json_file = f)),
                   paste0("Unable to write to ", f,
                          ": a string is not valid UTF-8"))
  expect_identical(cconv(json_file = f, to = "out", text = "a"), "x")
  unlink(f)
})

test_that("a failure after the temporary file was written changes nothing", {
  data <- c(list(list(regex = "^a$", out = "x")), md)
  g    <- tempfile(fileext = ".json")
  cconv(data = data, json_file = g)
  ref  <- bytes(g)                                  # the bytes to be written
  unlink(g)
  dir  <- new_dir()
  f    <- file.path(dir, "x.json")
  seen <- NULL                                      # the injected rename
  fail <- function(from, to) {
    seen <<- list(from = from, to = to, bytes = bytes(from),
                  files = files_in(dir))
    warning("cannot rename file '", from, "' to '", to,
            "', reason 'Injected failure'")
    FALSE
  }
  cases <- list(                                    # .put() and .rename()
    list(put = .put, rename = fail, why = "Injected failure"),
    list(put = .put, rename = function(from, to) FALSE,  # no warning
         why = "cannot rename the temporary file"),
    list(put = function(bytes, con) {               # a disk that fills up
      writeBin(bytes[seq_len(length(bytes) %/% 2L)], con)
      warning("problem writing to connection")
    }, rename = fail, why = "problem writing to connection"),
    list(put = function(bytes, con) stop("Injected error"), rename = fail,
         why = "Injected error"))
  for (case in cases) {
    for (existing in c(TRUE, FALSE)) {
      if (existing) writeBin(charToRaw("ORIGINAL"), f)
      seen <- NULL
      expect_silent(m <- with_mocked_bindings(
        message_of(cconv(data = data, json_file = f)),
        .put = case$put, .rename = case$rename))
      expect_identical(m, paste0("Unable to write to ", f, ": ", case$why))
      if (! identical(case$put, .put)) {            # no rename after a
        expect_null(seen)                           # failed write
      }
      if (existing) {                               # unchanged
        expect_identical(bytes(f), charToRaw("ORIGINAL"))
        expect_identical(files_in(dir), "x.json")   # no temporary file
      } else {                                      # not created
        expect_identical(files_in(dir), character())
      }
      unlink(f)
    }
  }
  # the temporary file was complete, in the folder of the destination
  with_mocked_bindings(message_of(cconv(data = data, json_file = f)),
                       .rename = fail)
  expect_identical(seen$bytes, ref)
  expect_identical(seen$to, f)
  expect_identical(dirname(seen$from), dirname(f))
  expect_match(basename(seen$from), "^\\.x\\.json\\.[0-9a-f]+\\.tmp$")
  expect_identical(seen$files, basename(seen$from))
  expect_identical(files_in(dir), character())
  # without a failure, the file is written and the folder holds only it
  expect_identical(cconv(data = data, json_file = f), f)
  expect_identical(bytes(f), ref)
  expect_identical(files_in(dir), "x.json")
  unlink(dir, recursive = TRUE)
})

test_that("a symbolic link is written through and stays a link", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  sub  <- file.path(dir, "sub")
  dir.create(sub)
  t    <- file.path(sub, "target.json")
  writeBin(charToRaw("ORIGINAL"), t)
  l1   <- file.path(dir, "link.json")               # relative links:
  l2   <- file.path(dir, "link2.json")              # link2 -> link -> target
  file.symlink(file.path("sub", "target.json"), l1)
  file.symlink("link.json", l2)
  for (l in c(l1, l2)) {
    expect_identical(cconv(data = data, json_file = l), l)
    expect_identical(Sys.readlink(c(l1, l2)),
                     c(file.path("sub", "target.json"), "link.json"))
    expect_identical(cconv(json_file = t, to = "out", text = "a"), "x")
    expect_identical(files_in(dir), c("link.json", "link2.json", "sub"))
    expect_identical(files_in(sub), "target.json")
    writeBin(charToRaw("ORIGINAL"), t)
  }
  ref  <- { cconv(data = data, json_file = t); bytes(t) }
  # an absolute link, and a link to a file that does not exist yet
  a    <- file.path(dir, "abs.json")
  file.symlink(normalizePath(t), a)
  writeBin(charToRaw("ORIGINAL"), t)
  cconv(data = data, json_file = a)
  expect_identical(bytes(t), ref)
  expect_identical(Sys.readlink(a), normalizePath(t))
  n    <- file.path(dir, "dangling.json")
  file.symlink(file.path("sub", "new.json"), n)
  cconv(data = data, json_file = n)
  expect_identical(Sys.readlink(n), file.path("sub", "new.json"))
  expect_identical(bytes(file.path(sub, "new.json")), ref)
  # a loop of links is refused
  file.symlink("loop2", file.path(dir, "loop1"))
  file.symlink("loop1", file.path(dir, "loop2"))
  expect_identical(message_of(cconv(data = data,
                                    json_file = file.path(dir, "loop1"))),
                   paste0("Unable to write to ", file.path(dir, "loop1"),
                          ": Too many levels of symbolic links"))
  expect_identical(files_in(sub), c("new.json", "target.json"))
  unlink(dir, recursive = TRUE)
})

test_that("a read-only destination or a folder is refused and unchanged", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  f    <- file.path(dir, "ro.json")
  l    <- file.path(dir, "link.json")
  writeBin(charToRaw("ORIGINAL"), f)
  file.symlink("ro.json", l)
  Sys.chmod(f, "444", use_umask = FALSE)
  if (file.access(f, 2L) == 0L) {
    Sys.chmod(f, "644", use_umask = FALSE)
    unlink(dir, recursive = TRUE)
    skip("the file is writable despite its mode (e.g., as root)")
  }
  for (p in c(f, l)) {                              # also through a link
    expect_silent(m <- message_of(cconv(data = data, json_file = p)))
    expect_identical(m, paste0("Unable to write to ", p,
                               ": Permission denied"))
    expect_identical(bytes(f), charToRaw("ORIGINAL"))
    expect_identical(format(file.mode(f)), "444")
    expect_identical(Sys.readlink(l), "ro.json")
    expect_identical(files_in(dir), c("link.json", "ro.json"))
  }
  Sys.chmod(f, "644", use_umask = FALSE)
  expect_identical(message_of(cconv(data = data, json_file = dir)),
                   paste0("Unable to write to ", dir, ": Is a directory"))
  expect_identical(files_in(dir), c("link.json", "ro.json"))
  unlink(dir, recursive = TRUE)
})

test_that("an existing file keeps its permission bits", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  f    <- file.path(dir, "x.json")
  for (mode in c("600", "640", "664", "755")) {
    writeBin(charToRaw("ORIGINAL"), f)
    Sys.chmod(f, mode, use_umask = FALSE)
    expect_identical(cconv(data = data, json_file = f), f)
    expect_identical(format(file.mode(f)), mode)
    expect_identical(cconv(json_file = f, to = "out", text = "a"), "x")
    expect_identical(files_in(dir), "x.json")
  }
  # a new file gets the mode of any new file: 666 less the umask
  g    <- file.path(dir, "new.json")
  cconv(data = data, json_file = g)
  expect_identical(as.integer(file.mode(g)),
                   bitwAnd(strtoi("666", 8L), bitwNot(as.integer(Sys.umask()))))
  # a device cannot be replaced: it is written directly
  expect_identical(cconv(data = data, json_file = "/dev/null"), "/dev/null")
  unlink(dir, recursive = TRUE)
})

test_that("the temporary file of a replaced file is never more open", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  f    <- file.path(dir, "x.json")
  um   <- Sys.umask("022")
  seen <- NULL                                      # modes of the temporary
  put  <- function(bytes, con) {                    # file: before and after
    tmp  <- summary(con)$description                # its bytes are written
    seen <<- c(seen, format(file.mode(tmp)))
    writeBin(bytes, con)
    flush(con)
    seen <<- c(seen, format(file.mode(tmp)))
  }
  ren  <- function(from, to) {                      # and before the rename
    seen <<- c(seen, format(file.mode(from)))
    file.rename(from, to)
  }
  tryCatch({
    for (mode in c("600", "640")) {
      writeBin(charToRaw("ORIGINAL"), f)
      Sys.chmod(f, mode, use_umask = FALSE)
      seen <- NULL
      with_mocked_bindings(cconv(data = data, json_file = f), .put = put,
                           .rename = ren)
      expect_identical(seen, rep(mode, 3L))
      expect_identical(format(file.mode(f)), mode)
    }
    unlink(f)                                       # a new file: its final
    seen <- NULL                                    # mode, 666 less the umask
    with_mocked_bindings(cconv(data = data, json_file = f), .put = put,
                         .rename = ren)
    expect_identical(seen, rep("644", 3L))
    expect_identical(files_in(dir), "x.json")
  }, finally = Sys.umask(um))
  unlink(dir, recursive = TRUE)
})

test_that("a file of the temporary name is never opened, moved, or removed", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  f    <- file.path(dir, "x.json")
  tmp  <- file.path(dir, ".x.json.0123abcd.tmp")    # the name always chosen
  for (existing in c(TRUE, FALSE)) {
    writeBin(charToRaw("SENTINEL"), tmp)
    if (existing) writeBin(charToRaw("ORIGINAL"), f)
    expect_silent(m <- with_mocked_bindings(
      message_of(cconv(data = data, json_file = f)),
      .tmpname = function(dest) tmp))
    expect_identical(m, paste0("Unable to write to ", f, ": File exists"))
    expect_identical(bytes(tmp), charToRaw("SENTINEL"))   # byte for byte
    if (existing) {
      expect_identical(bytes(f), charToRaw("ORIGINAL"))
      expect_identical(files_in(dir), sort(c(basename(tmp), "x.json")))
    } else {
      expect_identical(files_in(dir), basename(tmp))
    }
    unlink(f)
  }
  # the real name is another one, so the write succeeds
  expect_identical(cconv(data = data, json_file = f), f)
  expect_identical(cconv(json_file = f, to = "out", text = "a"), "x")
  expect_identical(bytes(tmp), charToRaw("SENTINEL"))
  unlink(dir, recursive = TRUE)
})

test_that("a long name (248 characters, or non-ASCII) is written", {
  skip_on_os("windows")
  data  <- c(list(list(regex = "^a$", out = "x")), md)
  dir   <- new_dir()
  seen  <- NULL
  ren   <- function(from, to) {
    seen <<- basename(from)
    file.rename(from, to)
  }
  names <- c(paste0(strrep("a", 243L), ".json"),    # 248 bytes
             paste0(strrep("ž", 120L), ".json"),          # 245 bytes
             paste0(strrep("\U0001f600", 61L), ".json"))       # 249 bytes
  for (n in names) {
    f <- file.path(dir, n)
    for (existing in c(FALSE, TRUE)) {
      expect_identical(with_mocked_bindings(cconv(data = data, json_file = f),
                                            .rename = ren), f)
      expect_identical(cconv(json_file = f, to = "out", text = "a"), "x")
      expect_true(validUTF8(seen))                  # whole characters
      expect_true(startsWith(seen, paste0(".", substr(n, 1L, 50L), ".")))
      expect_lte(nchar(seen, type = "bytes"), 255L)
      expect_identical(files_in(dir), n)
    }
    unlink(f)
  }
  unlink(dir, recursive = TRUE)
})

test_that("links are followed by their text, one at a time, up to 40", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  dir  <- new_dir()
  v    <- file.path(dir, "victim")
  writeBin(charToRaw("VICTIM"), v)
  # `..` is not resolved before the system resolves it: `absent` does not
  # exist, so absent/../victim names no file; a final "/" names a folder
  file.symlink("absent/../victim", file.path(dir, "l1"))
  file.symlink("victim/", file.path(dir, "l2"))
  before <- files_in(dir)
  for (case in list(c("l1", "No such file or directory"),
                    c("l2", "Not a directory"),
                    c("victim/", "Not a directory"),
                    c("new/", "No such file or directory"))) {
    p <- file.path(dir, case[1L])
    expect_silent(m <- message_of(cconv(data = data, json_file = p)))
    expect_identical(m, paste0("Unable to write to ", p, ": ", case[2L]))
    expect_identical(bytes(v), charToRaw("VICTIM"))
    expect_identical(files_in(dir), before)         # nothing created
  }
  expect_identical(Sys.readlink(file.path(dir, c("l1", "l2"))),
                   c("absent/../victim", "victim/"))
  # a chain of 32 or 40 links is followed; 41 are too many
  sub  <- file.path(dir, "chain")
  dir.create(sub)
  t    <- file.path(sub, "t.json")
  writeBin(charToRaw("ORIGINAL"), t)
  file.symlink("t.json", file.path(sub, "c1"))
  for (i in 2:41) file.symlink(paste0("c", i - 1L), file.path(sub,
                                                               paste0("c", i)))
  for (n in c(32L, 40L)) {
    writeBin(charToRaw("ORIGINAL"), t)
    l <- file.path(sub, paste0("c", n))
    expect_identical(cconv(data = data, json_file = l), l)
    expect_identical(cconv(json_file = t, to = "out", text = "a"), "x")
    expect_identical(Sys.readlink(l), paste0("c", n - 1L))
  }
  writeBin(charToRaw("ORIGINAL"), t)
  l    <- file.path(sub, "c41")
  expect_identical(message_of(cconv(data = data, json_file = l)),
                   paste0("Unable to write to ", l,
                          ": Too many levels of symbolic links"))
  expect_identical(bytes(t), charToRaw("ORIGINAL"))
  expect_identical(length(files_in(sub)), 42L)      # t.json and 41 links
  unlink(dir, recursive = TRUE)
})

test_that("only a device is written directly, however the path is spelled", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  g    <- tempfile(fileext = ".json")
  cconv(data = data, json_file = g)
  ref  <- bytes(g)                                  # the bytes to be written
  unlink(g)
  dir  <- new_dir()
  f    <- file.path(dir, "out.json")
  p    <- paste0("/dev/..", f)                      # an ordinary file
  seen <- NULL
  fail <- function(from, to) {
    seen <<- from
    stop("Injected error")
  }
  half <- function(bytes, con) {                    # a file-size limit
    writeBin(bytes[seq_len(32L)], con)
    warning("problem writing to connection")
  }
  for (put in list(half, function(bytes, con) stop("Injected error"))) {
    for (existing in c(TRUE, FALSE)) {
      if (existing) writeBin(charToRaw("ORIGINAL"), f)
      expect_silent(m <- with_mocked_bindings(
        message_of(cconv(data = data, json_file = p)), .put = put,
        .rename = fail))
      expect_true(startsWith(m, paste0("Unable to write to ", p, ": ")))
      if (existing) {                               # unchanged
        expect_identical(bytes(f), charToRaw("ORIGINAL"))
        expect_identical(files_in(dir), "out.json") # no temporary file
      } else {                                      # not created
        expect_identical(files_in(dir), character())
      }
      unlink(f)
    }
  }
  # it goes through a temporary file in its folder
  for (existing in c(TRUE, FALSE)) {
    if (existing) writeBin(charToRaw("ORIGINAL"), f)
    seen <- NULL
    expect_identical(with_mocked_bindings(
      message_of(cconv(data = data, json_file = p)), .rename = fail),
      paste0("Unable to write to ", p, ": Injected error"))
    expect_identical(dirname(seen), paste0("/dev/..", dir))
    expect_identical(files_in(dir), if (existing) "out.json" else character())
    expect_identical(cconv(data = data, json_file = p), p)
    expect_identical(bytes(f), ref)
    expect_identical(files_in(dir), "out.json")
    unlink(f)
  }
  # /dev/null and a link to it are written directly (no temporary file and
  # no rename); /dev/null/ names no file
  none <- function(...) stop("not a device")
  l    <- file.path(dir, "null")
  file.symlink("/dev/null", l)
  for (d in c("/dev/null", l)) {
    expect_identical(with_mocked_bindings(cconv(data = data, json_file = d),
                                          .tmpname = none, .rename = none), d)
  }
  expect_identical(Sys.readlink(l), "/dev/null")
  expect_identical(files_in(dir), "null")
  expect_identical(message_of(cconv(data = data, json_file = "/dev/null/")),
                   "Unable to write to /dev/null/: Not a directory")
  unlink(dir, recursive = TRUE)
})

test_that("a link in a device folder is not followed: it is written to", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  g    <- tempfile(fileext = ".json")
  cconv(data = data, json_file = g)
  ref  <- bytes(g)
  unlink(g)
  dir  <- new_dir()
  proc <- file.path(dir, "proc")                    # a folder like /proc/1/fd
  dir.create(proc)
  t    <- file.path(dir, "target.json")
  l    <- file.path(proc, "1")                      # proc/1 -> ../target.json
  file.symlink(file.path("..", "target.json"), l)
  real <- .devfolder
  devf <- function(path) {                          # proc counts as /proc
    identical(normalizePath(dirname(path)), normalizePath(proc)) ||
      real(path)
  }
  none <- function(...) stop("not written directly")
  writeBin(charToRaw("ORIGINAL"), t)
  expect_identical(with_mocked_bindings(cconv(data = data, json_file = l),
                                        .devfolder = devf, .tmpname = none,
                                        .rename = none), l)
  expect_identical(bytes(t), ref)                   # written through the link
  expect_identical(Sys.readlink(l), file.path("..", "target.json"))
  expect_identical(files_in(dir), c("proc", "target.json"))
  # without the mock, the link is followed: a temporary file and a rename
  writeBin(charToRaw("ORIGINAL"), t)
  expect_identical(with_mocked_bindings(
    message_of(cconv(data = data, json_file = l)),
    .rename = function(from, to) stop("renamed")),
    paste0("Unable to write to ", l, ": renamed"))
  expect_identical(bytes(t), charToRaw("ORIGINAL"))
  # a file that does not exist there is not written directly
  n    <- file.path(proc, "new.json")
  seen <- NULL
  expect_identical(with_mocked_bindings(cconv(data = data, json_file = n),
                                        .devfolder = devf,
                                        .rename = function(from, to) {
                                          seen <<- from
                                          file.rename(from, to)
                                        }), n)
  expect_identical(dirname(seen), proc)
  expect_identical(bytes(n), ref)
  unlink(dir, recursive = TRUE)
})

test_that("/dev/stdout, or a link to it, to a file or a pipe gets the JSON", {
  skip_on_os("windows")
  data <- c(list(list(regex = "^a$", out = "x")), md)
  g    <- tempfile(fileext = ".json")
  cconv(data = data, json_file = g)
  ref  <- bytes(g)
  unlink(g)
  dir  <- new_dir()
  so   <- file.path(dir, "so")                      # a link of the user
  file.symlink("/dev/stdout", so)
  # a child R with the same rconvertu (the source folder under load_all, or
  # the installed package) writes to its standard output
  pkg  <- getNamespaceInfo("rconvertu", "path")
  load <- if (file.exists(file.path(pkg, "R", "convertu.R"))) {
    sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(pkg))
  } else {
    sprintf("library(rconvertu, lib.loc = %s)", deparse(dirname(pkg)))
  }
  r    <- file.path(dir, "child.R")
  writeLines(enc2utf8(c(load,
    "md <- list(list(metadata = list(out = 'value')),",
    "           list(sources  = list('local')))",
    "data <- c(list(list(regex = '^a$', out = 'x')), md)",
    "invisible(cconv(data = data, json_file = commandArgs(TRUE)[1L]))")), r,
    useBytes = TRUE)
  rs   <- file.path(R.home("bin"), "Rscript")
  out  <- file.path(dir, "out.txt")
  err  <- file.path(dir, "err.txt")
  for (target in c("/dev/stdout", so)) {
    args <- c("--no-site-file", "--no-init-file", shQuote(r), shQuote(target))
    rc   <- system2(rs, args, stdout = out, stderr = err)        # a file
    expect_identical(rc, 0L, info = paste(readLines(err), collapse = "\n"))
    expect_identical(bytes(out), ref)
    txt  <- system2(rs, args, stdout = TRUE, stderr = err)       # a pipe
    expect_null(attr(txt, "status"))
    expect_identical(paste(txt, collapse = "\n"), rawToChar(ref))
  }
  expect_identical(Sys.readlink(so), "/dev/stdout")
  expect_identical(files_in(dir),
                   sort(c("child.R", "err.txt", "out.txt", "so")))
  unlink(dir, recursive = TRUE)
})

test_that("NaN and Infinity are not JSON: a file with them is refused", {
  for (tok in c("NaN", "Infinity", "-Infinity")) {
    f <- txt_file('[{"regex": "^a$", "other": ', tok, ', "out": "ACCEPTED"}',
                  tail_md)
    for (args in list(list(to = "out", text = "a"), list(dump = TRUE),
                      list(info = TRUE))) {
      expect_silent(m <- message_of(do.call(cconv, c(list(json_file = f),
                                                     args))))
      expect_true(startsWith(m, paste0("Invalid JSON in ", f, ": ")))
    }
    unlink(f)
  }
  # the review's fixture (the same file as verify4/nan.json)
  f <- txt_file('[{"regex":"^a$","other":NaN,"x":"ACCEPTED"},',
                '{"metadata":{"x":"x"}},{"sources":["s"]}]')
  expect_error(cconv(json_file = f, to = "x", text = "a"),
               paste0("Invalid JSON in ", f, ": "), fixed = TRUE,
               class = "convertuError")
  unlink(f)
})

test_that("NaN, Inf, and -Inf are not written; NA is written as null", {
  f      <- tempfile(fileext = ".json")
  writeBin(charToRaw("[]"), f)                      # an existing file
  msg    <- paste0("Unable to write to ", f,
                   ": NaN and Infinity are not valid JSON")
  values <- list(NaN, Inf, -Inf, c(1, NaN), list(1, list(k = -Inf)),
                 matrix(c(1, Inf), 1L), data.frame(v = c(1, NaN)))
  for (v in values) {
    data <- c(list(list(regex = "^a$", out = "x", v = v)), md)
    expect_silent(m <- message_of(cconv(data = data, json_file = f)))
    expect_identical(m, msg)
    expect_identical(bytes(f), charToRaw("[]"))     # left unchanged
  }
  d   <- list(records = list(list(regex = "^a$", out = "x")),
              metadata = list(out = NaN), sources = "local")  # shape B
  expect_identical(message_of(cconv(data = d, json_file = f)), msg)
  g   <- file.path(tempfile(), "x.json")            # not created
  expect_identical(message_of(cconv(data = c(list(list(regex = "^a$",
                                                       v = Inf)), md),
                                    json_file = g)),
                   paste0("Unable to write to ", g,
                          ": NaN and Infinity are not valid JSON"))
  expect_false(file.exists(g))
  # NA is not affected: written as null
  cconv(data = c(list(list(regex = "^a$", out = "x", v = NA_real_,
                           w = c(1, NA), i = NA_integer_)), md),
        json_file = f)
  expect_true(grepl(paste0('"v": null,\n    "w": [\n      1,\n      null\n',
                           '    ],\n    "i": null\n'), text_of(f),
                    fixed = TRUE))
  # in memory (no file), as before: NaN, like NA, returns the input
  data <- c(list(list(regex = "^a$", out = NaN), list(regex = "^b$",
                                                    out = -Inf)), md)
  expect_identical(cconv(data = data, to = "out", text = c("a", "b")),
                   c("a", "-Inf"))
  # a NaN in an element that is not written (not a named list) is no error
  expect_identical(cconv(data = c(list(NaN, list(regex = "^a$", out = "x")),
                                  md), json_file = f), f)
  expect_identical(cconv(json_file = f, dump = TRUE),
                   list(list(regex = "^a$", out = "x")))
  unlink(f)
})

test_that("complex numbers are not written, also with NaN; in memory as is", {
  f      <- tempfile(fileext = ".json")
  writeBin(charToRaw("[]"), f)                      # an existing file
  msg    <- paste0("Unable to write to ", f,
                   ": complex numbers are not valid JSON")
  values <- list(1i, complex(real = 1, imaginary = 2), complex(real = NaN),
                 complex(real = 1, imaginary = Inf), NA_complex_, c(1, 2i),
                 list(1, list(k = 3i)), matrix(c(1i, 2i), 1L),
                 data.frame(v = c(1i, 2i)))
  for (v in values) {
    data <- c(list(list(regex = "^a$", out = "x", v = v)), md)
    expect_silent(m <- message_of(cconv(data = data, json_file = f)))
    expect_identical(m, msg)
    expect_identical(bytes(f), charToRaw("[]"))     # left unchanged
  }
  # the review's case (verify5/cx.R); the complex message wins over NaN
  for (v in list(complex(real = NaN), complex(real = 1, imaginary = 2))) {
    data <- list(list(regex = "a", x = "A", v = v),
                 list(metadata = list(x = "l")), list(sources = list("s")))
    expect_identical(message_of(cconv(data = data, json_file = f)), msg)
  }
  data   <- c(list(list(regex = "^a$", n = NaN, v = 1i, w = Inf)), md)
  expect_identical(message_of(cconv(data = data, json_file = f)), msg)
  d      <- list(records = list(list(regex = "^a$", out = "x")),
                 metadata = list(out = 1i), sources = "local")  # shape B
  expect_identical(message_of(cconv(data = d, json_file = f)), msg)
  g      <- file.path(tempfile(), "x.json")         # before the file: no
  expect_identical(message_of(cconv(data = data, json_file = g)),  # folder
                   paste0("Unable to write to ", g,
                          ": complex numbers are not valid JSON"))
  expect_false(file.exists(g))
  expect_identical(bytes(f), charToRaw("[]"))
  # in memory (no file), as before; an element that is not written (not a
  # named list) is no error
  data   <- c(list(list(regex = "^a$", out = 1+2i)), md)
  expect_identical(cconv(data = data, to = "out", text = "a"), "1+2i")
  expect_identical(cconv(data = c(list(1i, list(regex = "^a$", out = "x")),
                                  md), json_file = f), f)
  expect_identical(cconv(json_file = f, dump = TRUE),
                   list(list(regex = "^a$", out = "x")))
  unlink(f)
})

test_that("elements that are not named lists are left out of a written file", {
  f   <- tempfile(fileext = ".json")
  # the review's case: the first element of the file is the record
  cconv(data = list(7, list(regex = "a", x = "A"),
                    list(metadata = list(x = "label")),
                    list(sources = list("s"))), json_file = f)
  back <- jsonlite::read_json(f, simplifyVector = FALSE)
  expect_identical(back, list(list(regex = "a", x = "A"),
                              list(metadata = list(x = "label")),
                              list(sources = list("s"))))
  expect_true(check_classification(back))
  ref <- bytes(f)
  # every kind of non-object, in the file layout and in `records`
  junk <- list(7, "junk", NULL, TRUE, NA, list(), list(1, 2), c(1, 2))
  rec  <- list(regex = "a", x = "A")
  for (d in list(c(junk[1:4], list(rec), junk[5:8],
                   list(list(metadata = list(x = "label")),
                        list(sources = list("s")))),
                 list(records = c(junk, list(rec)),
                      metadata = list(x = "label"), sources = "s"))) {
    g <- tempfile(fileext = ".json")
    expect_identical(cconv(data = d, json_file = g), g)
    expect_identical(bytes(g), ref)
    expect_identical(cconv(json_file = g, to = "x", text = "a"), "A")
    unlink(g)
  }
  # an empty record ({}) is an object and is kept
  e <- structure(list(), names = character())
  cconv(data = c(list(e, rec), back[2:3]), json_file = f)
  expect_identical(length(jsonlite::read_json(f)), 4L)
  unlink(f)
})
