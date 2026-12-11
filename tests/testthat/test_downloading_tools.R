
# A fake httr2 http condition, carrying a response the way req_perform() raises one.
http_cond <- function(status, body = NULL, content_type = "application/json") {
  resp <- httr2::response(status_code = status,
                          headers = list(`content-type` = content_type),
                          body = if(is.null(body)) raw() else charToRaw(body))
  structure(
    class = c(paste0("httr2_http_", status), "httr2_http", "httr2_error",
              "rlang_error", "error", "condition"),
    list(message = paste0("HTTP ", status, "."), status = status, resp = resp,
         call = NULL)
  )
}

test_that("hgf_fail reports the service's own explanation for a 400", {
  body <- paste0('{"type":"InvalidParameterValue","description":"Error executing ',
                 'process: Flowtrace intersected a nodata FDR value; cannot ',
                 'continue downhill."}')

  w <- tryCatch(hgf_fail("features", "http://example.org/split", http_cond(400, body)),
                warning = function(w) w)

  expect_s3_class(w, "warning")
  expect_match(conditionMessage(w), "Flowtrace intersected a nodata FDR value")
  expect_match(conditionMessage(w), "InvalidParameterValue")
  expect_match(conditionMessage(w), "http://example.org/split", fixed = TRUE)
})

test_that("a 400 is permanent and a 503 is not", {
  perm <- tryCatch(hgf_fail("features", "u", http_cond(400, '{"description":"nope"}')),
                   warning = function(w) w)
  expect_s3_class(perm, "hgf_permanent_error")
  expect_match(conditionMessage(perm), "retrying will not help")

  transient <- tryCatch(hgf_fail("features", "u", http_cond(503)),
                        warning = function(w) w)
  expect_s3_class(transient, "hgf_request_failure")
  expect_false(inherits(transient, "hgf_permanent_error"))
  expect_no_match(conditionMessage(transient), "retrying will not help")
})

test_that("429 and 408 stay retryable, other 4xx do not", {
  for(s in c(408, 429)) {
    w <- tryCatch(hgf_fail("features", "u", http_cond(s)), warning = function(w) w)
    expect_false(inherits(w, "hgf_permanent_error"), label = paste("status", s))
  }
  for(s in c(400, 404, 422)) {
    w <- tryCatch(hgf_fail("features", "u", http_cond(s)), warning = function(w) w)
    expect_s3_class(w, "hgf_permanent_error")
  }
})

test_that("a non-http failure warns without claiming to be permanent", {
  e <- simpleError("Could not resolve host: example.org")
  w <- tryCatch(hgf_fail("features", "u", e), warning = function(w) w)

  expect_s3_class(w, "hgf_request_failure")
  expect_false(inherits(w, "hgf_permanent_error"))
  expect_match(conditionMessage(w), "Could not resolve host")
})

test_that("an unparseable body still reaches the caller", {
  w <- tryCatch(hgf_fail("features", "u", http_cond(400, "<html>gateway said no</html>",
                                                    content_type = "text/html")),
                warning = function(w) w)
  expect_match(conditionMessage(w), "gateway said no")
})

test_that("get_split_catchment drops its boundary advice on a permanent failure", {
  # the advice is about where the point is, which is not the problem when the flow
  # direction grid has a hole under it
  local_mocked_bindings(
    hgf_sf = function(...) {
      hgf_fail("features", "u", http_cond(400, '{"description":"nodata FDR"}'))
      NULL
    },
    make_json_input_split = function(...) "{}",
    check_point = function(point, ...) list(point),
    get_nldi_url = function(...) "http://example.org/"
  )

  msgs <- character()
  out <- withCallingHandlers(
    suppressWarnings(get_split_catchment(sf::st_sfc(sf::st_point(c(-111.8, 40.7)),
                                                    crs = 4326))),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )

  expect_null(out)
  expect_false(any(grepl("get_raindrop_trace", msgs)))
})

test_that("get_split_catchment keeps its boundary advice on a transient failure", {
  local_mocked_bindings(
    hgf_sf = function(...) {
      hgf_fail("features", "u", http_cond(503))
      NULL
    },
    make_json_input_split = function(...) "{}",
    check_point = function(point, ...) list(point),
    get_nldi_url = function(...) "http://example.org/"
  )

  msgs <- character()
  out <- withCallingHandlers(
    suppressWarnings(get_split_catchment(sf::st_sfc(sf::st_point(c(-111.8, 40.7)),
                                                    crs = 4326))),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )

  expect_null(out)
  expect_true(any(grepl("get_raindrop_trace", msgs)))
})

test_that("zip entries that leave the extraction directory are detected", {
  entries <- c("a.gdb/b", "a..b/c", "a/../../b", "../b", "..\\b", "/etc/x",
               "C:/x", "\\\\host\\x")
  expect_equal(zip_entry_escapes(entries),
               c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE))
})

test_that("the unzip fallback does not extract an archive with a '..' entry", {
  src <- tempfile()
  dir.create(file.path(src, "xx"), recursive = TRUE)
  writeLines("escaped", file.path(src, "xx", "escaped.txt"))
  bad <- tempfile(fileext = ".zip")
  zip::zip(bad, "xx/escaped.txt", root = src)

  # rename the entry from xx/escaped.txt to ../escaped.txt in the local header
  # and the central directory
  bytes <- readBin(bad, "raw", file.size(bad))
  for(p in grepRaw("xx/escaped.txt", bytes, fixed = TRUE, all = TRUE)) {
    bytes[p + 0:1] <- charToRaw("..")
  }
  writeBin(bytes, bad)

  local_mocked_bindings(
    read_xml = function(...) xml2::read_xml(
      "<r><Key>StagedProducts/Hydrography/NHDPlusHR/Beta/GDB/NHDPLUS_H_0101_HU4_GDB.zip</Key></r>"),
    hgf_download = function(url, path, ...) { file.copy(bad, path); path }
  )

  nhd_dir <- file.path(tempfile(), "nhd")
  w <- capture_warnings(download_nhdplushr(nhd_dir, "01"))

  expect_true(any(grepl("outside the target directory", w, fixed = TRUE,
                        useBytes = TRUE)))
  expect_false(file.exists(file.path(nhd_dir, "escaped.txt")))
  expect_length(list.files(nhd_dir, recursive = TRUE), 0)
})

test_that("download_nhdplusv2 extracts into a directory with a space in its name", {
  z <- tryCatch(check7z(), error = function(e) NULL)
  skip_if(is.null(z), "7zip not available")

  gdb <- file.path(tempfile(), "NHDPlus_space.gdb")
  dir.create(gdb, recursive = TRUE)
  writeLines("x", file.path(gdb, "a.txt"))

  outdir <- file.path(tempfile(), "out dir & more")
  dir.create(outdir, recursive = TRUE)
  system2(z, c("a", shQuote(file.path(outdir, "NHDPlus_space.7z")), shQuote(gdb)),
          stdout = FALSE)

  out <- suppressMessages(
    download_nhdplusv2(outdir, url = "https://example.org/NHDPlus_space.7z",
                       progress = FALSE))

  expect_true(file.exists(file.path(outdir, "NHDPlus_space.gdb", "a.txt")))
  expect_match(out, "NHDPlus_space.gdb", fixed = TRUE)
})
