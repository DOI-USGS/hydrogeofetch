#####################################################################
# File contains general downloading tools and API utility functions #
#####################################################################

#' Download NHDPlus HiRes
#' @param nhd_dir character directory to save output into
#' @param hu_list character vector of hydrologic region(s) to download.
#' Use \link{get_huc} to find HU codes of interest. Accepts two digit
#' and four digit codes.
#' @param download_files boolean if FALSE, only URLs to files will be returned
#' can be hu02s and/or hu04s
#' @param archive pull data from the "archive" folder rather than "current".
#' The archive contains the original releases of NHDPlusHR data that were updated
#' in subsequent processing. Not all subsets of NHDPlusHR were updated. See:
#' https://www.usgs.gov/national-hydrography/access-national-hydrography-products
#' for more details.
#'
#' @return character Paths to geodatabases created.
#' @export
#' @examples
#' \donttest{
#' hu <- get_huc(sf::st_sfc(sf::st_point(c(-73, 42)), crs = 4326),
#'                             type = "huc08")
#' if(inherits(hu, "sf")) {
#' (hu <- substr(hu$huc8, 1, 2))
#'
#' download_nhdplushr(tempdir(), c(hu, "0203"), download_files = FALSE)
#'
#' download_nhdplushr(tempdir(), c(hu, "0203"), download_files = FALSE, archive = TRUE)
#' }
#' }
download_nhdplushr <- function(nhd_dir, hu_list, download_files = TRUE, archive = FALSE) {

  list_source <- get("nhdhr_file_list", envir = hydrogeofetch_env)

  if(archive) list_source <- get("archive_nhdhr_file_list", envir = hydrogeofetch_env)

  download_nhd_internal(get("nhd_bucket", envir = hydrogeofetch_env),
               list_source,
               "NHDPLUS_H_", nhd_dir, hu_list, download_files)
}

#' Download NHD
#' @inheritParams download_nhdplushr
#'
#' @return character Paths to geodatabases created.
#' @export
#' @examples
#' \donttest{
#' hu <- get_huc(sf::st_sfc(sf::st_point(c(-73, 42)), crs = 4326),
#'                             type = "huc08")
#'
#' (hu <- substr(hu$huc8, 1, 2))
#'
#' download_nhd(tempdir(), c(hu, "0203"), download_files = FALSE)
#' }
download_nhd <- function(nhd_dir, hu_list, download_files = TRUE) {

  download_nhd_internal(get("nhd_bucket", envir = hydrogeofetch_env),
               get("nhd_file_list", envir = hydrogeofetch_env),
               "NHD_H_",
               nhd_dir, hu_list, download_files)
}

#' @importFrom xml2 read_xml xml_ns_strip xml_find_all xml_text
#' @importFrom utils download.file
#' @importFrom zip unzip
download_nhd_internal <- function(bucket, file_list_snip, prefix, nhd_dir, hu_list, download_files = TRUE) {
  hu02_list <- unique(substr(hu_list, 1, 2))
  hu04_list <- hu_list[which(nchar(hu_list) == 4)]
  subset_hu02 <- sapply(hu02_list, function(x)
    sapply(x, function(y) any(grepl(y, hu04_list))))

  out <- c()

  for(h in 1:length(hu02_list)) {
    hu02 <- hu02_list[h]

    if(download_files) {
      out <- c(out, file.path(nhd_dir, hu02))
    }

    if(download_files) {
      dir.create(out[length(out)], recursive = TRUE, showWarnings = FALSE)
    }

    file_list <- tryCatch({
      read_xml(paste0(bucket, file_list_snip,
                      prefix, hu02)) |>
        xml_ns_strip() |>
        xml_find_all(xpath = "//Key") |>
        xml_text()
    }, error= function(e) {
      NULL
    })

    if(is.null(file_list)) {
      warning("Something went wrong retrieving the nhdhr file list.")
      return(NULL)
    }

    file_list <- file_list[grepl("_GDB.zip", file_list)]

    if(subset_hu02[h]) {
      file_list <- file_list[sapply(file_list, function(f)
        any(sapply(hu04_list, grepl, x = f)))]
    }

    for(key in file_list) {
      dir_out <- ifelse(is.null(out[length(out)]), "", out[length(out)])
      out_file <- file.path(dir_out, basename(key))
      url <- paste0(bucket, key)

      hu04 <- regexec("[0-9][0-9][0-9][0-9]", out_file)[[1]]
      hu04 <- substr(out_file, hu04, hu04 + 3)

      gdb_in_dir <- list.files(dirname(out_file), full.names = TRUE)
      gdb_in_dir <- gdb_in_dir[grepl(paste0(".*", hu04, "_.*\\.gdb"), gdb_in_dir, ignore.case = TRUE)]

      if(download_files & !dir.exists(gsub(".zip", ".gdb", out_file)) &
         !(length(gdb_in_dir) > 0 && !dir.exists(gdb_in_dir))) {

        if(file.exists(out_file)) {
          unlink(out_file)
        }

        if(is.null(hgf_download(url, out_file))) return(NULL)

        # zip (3.0.2) and utils::unzip (before R 4.5.1) write an entry with a
        # ".." component outside exdir, so look at the listing before extracting.
        entries <- try(zip::zip_list(out_file)$filename, silent = TRUE)
        if(inherits(entries, "try-error")) {
          entries <- try(utils::unzip(out_file, list = TRUE)$Name, silent = TRUE)
        }

        if(!inherits(entries, "try-error") && any(zip_entry_escapes(entries))) {
          warning("not extracting\n", out_file,
                  "\nit has entries that would be written outside the target directory.",
                  immediate. = TRUE)
        } else tryCatch({zip::unzip(out_file, exdir = out[length(out)])},
                 error = function(e) {
                   warning("error unzipping with zip::unzip \n",
                           out_file, "\n", e, "\ntrying a different way", immediate. = TRUE)
                   files <- if(inherits(entries, "try-error")) entries else
                     try(utils::unzip(out_file, exdir = out[length(out)]))
                   if(!inherits(files, "try-error")) {
                     warning("Success with utils::unzip", immediate. = TRUE)
                   } else {
                     warning("unzip of\n", out_file,
                             "\nfailed with utils and zip packages.\n",
                             "Try manually unzipping?", immediate. = TRUE)}
                 })

        unlink(out_file)
      } else if(!download_files) {
        out <- c(out, url)
      }
    }
  }
  return(out)
}

#' @noRd
#' @description TRUE for zip entry names that are absolute paths or that climb
#' out of the extraction directory with a ".." component.
zip_entry_escapes <- function(x) {
  grepl("^([A-Za-z]:|[/\\\\])", x) |
    vapply(strsplit(x, "[/\\\\]"), function(p) ".." %in% p, logical(1))
}

#' @title Download seamless National Hydrography Dataset Version 2 (NHDPlusV2)
#' @description This function downloads and decompresses staged seamless NHDPlusV2 data.
#' The following requirements are needed: p7zip (MacOS), 7zip (windows) Please see:
#' https://www.epa.gov/waterdata/get-nhdplus-national-hydrography-dataset-plus-data
#' for more information and metadata about this data.
#'
#' Default downloads lower-48 only. Pass the island archive URL to `url` to get
#' Hawaii, Puerto Rico, the Virgin Islands, and the Pacific Islands instead. No
#' Alaska data are available.
#'
#' The lower-48 archive is roughly 8 GB and extraction needs 7zip installed, so
#' this function has no example. Pass any writable directory as \code{outdir};
#' the archive is downloaded there, extracted in place, and the path to the
#' geodatabase returned:
#' 
#' \preformatted{
#' download_nhdplusv2(file.path(tempdir(), "nhdplusv2"))}
#'
#' @param outdir The folder path where data should be downloaded and extracted
#' @param url the location of the online resource
#' @param progress boolean display download progress?
#' @return character path to the local geodatabase
#' @export

download_nhdplusv2 <- function(outdir,
                               url = paste0("https://dmap-data-commons-ow.s3.amazonaws.com/NHDPlusV21/",
                                            "Data/NationalData/NHDPlusV21_NationalData_Seamless",
                                            "_Geodatabase_Lower48_07.7z"),
                               progress = TRUE) {

  tryCatch({
  if(!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
  file <- file.path(outdir, basename(url))
  if(!file.exists(file)) {
    message("Downloading ", basename(url))
    if(is.null(hgf_download(url, file, progress))) return(NULL)
  }

  if(!any(grepl("gdb", list.dirs(outdir)))) {

    try_7z <- try(check7z())
    if(inherits(try_7z, "try-error")) {
      message("couldn't find 7zip, won't try to extract data")
      message("check for data in: ", outdir)
      return(outdir)
    }

    message("Extracting data ...")

    # each path is quoted so a space or shell character in outdir stays inside
    # one argument
    system(paste(shQuote(try_7z),
                 shQuote(paste0("-o", normalizePath(outdir, winslash = "/"))),
                 "x", shQuote(path.expand(file))),
           intern = TRUE)

  }

  path <- list.dirs(outdir)[grepl("gdb", list.dirs(outdir))]
  path <- path[grepl("NHDPlus", path)]

  message(paste("NHDPlusV2 data available at:", path))

  return(invisible(path))
  }, error = function(e) {
    warning("Something went wrong downloading nhd data.")
    return(NULL)
  })
}

#' @title Download the seamless Watershed Boundary Dataset (WBD)
#' @description This function downloads and decompresses staged seamless WBD data.
#' Please see:
#' https://prd-tnm.s3.amazonaws.com/StagedProducts/Hydrography/WBD/National/GDB/WBD_National_GDB.xml
#' for metadata.
#'
#' The national archive is roughly 3 GB, so this function has no example. The
#' "hydrogeofetch Data Access Overview" article works through a download in its
#' Watershed Boundary Dataset section.
#' 
#' @inheritParams download_nhdplusv2
#' @return character path to the local geodatabase
#' @export
#' @importFrom zip unzip

download_wbd <- function(outdir,
                         url = paste0("https://prd-tnm.s3.amazonaws.com/StagedProducts/",
                                      "Hydrography/WBD/National/GDB/WBD_National_GDB.zip"),
                         progress = TRUE) {

  tryCatch({
  if(!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
  file <- file.path(outdir, basename(url))
  if(!file.exists(file)) {
    message("Downloading ", basename(url))
    if(is.null(hgf_download(url, file, progress))) return(NULL)
  }

  message("Extracting data ...")

  try(suppressWarnings(zip::unzip(file, exdir = outdir, overwrite = FALSE)))

  path <- list.dirs(outdir)[grepl("gdb", list.dirs(outdir))]
  path <- path[grepl("WBD", path)]

  message(paste("WBD data extracted to:", path))

  return(invisible(path))
  }, error = function(e) {
    warning("Something went wrong trying to download WBD data.")
    return(NULL)
  })
}

#' @noRd
#' @description gunzip a file in place. Leaves the .gz file intact. Skips if
#' the destination already exists. Replaces R.utils::gunzip(remove = FALSE,
#' skip = TRUE) so we don't carry R.utils as a dependency for one call.
gunzip_keep <- function(file) {
  out <- sub("\\.gz$", "", file)
  if(file.exists(out)) return(invisible(out))
  con_in <- gzfile(file, "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(out, "wb")
  on.exit(close(con_out), add = TRUE)
  repeat {
    chunk <- readBin(con_in, what = "raw", n = 1e6)
    if(length(chunk) == 0) break
    writeBin(chunk, con_out)
  }
  invisible(out)
}

#' @title Download the seamless Reach File (RF1) Database
#' @description This function downloads and decompresses staged RF1 data.
#' See: https://water.usgs.gov/GIS/metadata/usgswrd/XML/erf1_2.xml for metadata.
#'
#' The archive is roughly 46 MB and the server is slow, so this function has no
#' example. Pass any writable directory as \code{outdir}; the gzipped e00 is
#' downloaded there, decompressed in place, and the path to the e00 returned:
#' \preformatted{
#' download_rf1(file.path(tempdir(), "rf1"))}
#' @inheritParams download_nhdplusv2
#' @return character path to the local e00 file
#' @export

download_rf1 <- function(outdir,
                         url = "https://water.usgs.gov/GIS/dsdl/erf1_2.e00.gz",
                         progress = TRUE){
  tryCatch({
  if(!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
  file <- file.path(outdir, basename(url))
  if(!file.exists(file)) {
    message("Downloading ", basename(url))
    if(is.null(hgf_download(url, file, progress))) return(NULL)
  }

  message("Extracting data ...")

  gunzip_keep(file)

  path     <- list.files(outdir, full.names = TRUE)[!grepl("gz", list.files(outdir))]
  path     <- path[grepl("rf1", path)]

  message(paste("RF1 data extracted to:", path))

  return(invisible(path))
  }, error = function(e) {
    warning("Something went wrong trying to download RF1 data.")
    return(NULL)
  })

}

#' @title Utility to see in 7z is local
#' @description Checks if 7z is on system. If not, provides an informative error
#' @return character path to the 7z executable to call
#' @noRd
check7z <- function() {

  tryCatch({
    system("7z", intern = TRUE)
    "7z"
  }, error = function(e) {
    # 7z not on PATH; check default Windows install location
    win_path <- "C:/Program Files/7-Zip/7z.exe"
    if(.Platform$OS.type == "windows" && file.exists(win_path)) {
      return(win_path)
    }
    stop(simpleError(
      "Please Install 7zip (Windows) or p7zip (MacOS/Unix). Choose accordingly:
        Windows: https://www.7-zip.org/download.html
        Mac: 'brew install p7zip' or 'sudo port install p7zip'
        Linux: https://sourceforge.net/projects/p7zip/"
    ))
  })

}

#################################################################
# httr2 helpers — all HTTP in the package flows through these  #
#################################################################

#' @description builds a request with a bounded lifetime so a hung service
#' cannot stall a call indefinitely. `timeout` caps the whole request and is
#' used for the API calls; bulk downloads pass NULL so a slow-but-progressing
#' transfer is not cut off, and rely on the connect timeout alone.
#' @importFrom httr2 request req_perform
#' @noRd
build_hgf_req <- function(url, body = NULL, content_type = NULL, encode = NULL,
                          timeout = 300) {
  req <- httr2::request(url) |>
    httr2::req_user_agent(
      paste0("hydrogeofetch/", utils::packageVersion("hydrogeofetch"))
    ) |>
    httr2::req_retry(max_tries = 3)

  # req_timeout() covers connection setup too, and zeroes connecttimeout, so
  # the two are set as alternatives rather than together.
  req <- if(is.null(timeout)) {
    httr2::req_options(req, connecttimeout = 30)
  } else {
    httr2::req_timeout(req, timeout)
  }

  if(nhdplus_debug()) {
    message(if(is.null(body)) "GET " else "POST ", url)
    if(!is.null(body) && is.character(body)) message(body)
  }

  if(!is.null(body)) {
    if(identical(encode, "form")) {
      req <- do.call(httr2::req_body_form, c(list(req), body))
    } else {
      ct <- if(is.null(content_type)) "application/octet-stream" else content_type
      req <- httr2::req_body_raw(req, charToRaw(body), type = ct)
    }
  }

  req
}

#' Warn about a failed request, saying what the service said and whether retrying can help
#'
#' @description The httr2 condition carries the status line but not the response body, and
#' pygeoapi puts its reason in the body: a split catchment over a hole in the flow direction
#' grid comes back as `{"type":"InvalidParameterValue","description":"Error executing process:
#' Flowtrace intersected a nodata FDR value; cannot continue downhill."}`. Without the body all
#' the caller sees is `HTTP 400 Bad Request`, which reads like a transient fault.
#'
#' A 4xx other than 408 and 429 is determined by the request, so the same input will get the
#' same response and a caller that retries only spends time. Those are signalled with class
#' `hgf_permanent_error` so a retry loop can stop. Everything else keeps the previous
#' behaviour and stays worth retrying.
#'
#' @return NULL, invisibly, after signalling the warning.
#' @noRd
hgf_fail <- function(what, url, e) {
  status <- NULL
  detail <- NULL

  if(inherits(e, "httr2_http")) {
    status <- e$status
    detail <- tryCatch({
      b <- httr2::resp_body_json(e$resp)
      paste(unlist(b[c("type", "description", "detail")]), collapse = ": ")
    }, error = function(...) NULL)

    if(is.null(detail) || !nzchar(detail))
      detail <- tryCatch(substr(httr2::resp_body_string(e$resp), 1, 500),
                         error = function(...) NULL)
  }

  permanent <- !is.null(status) && status >= 400 && status < 500 &&
    !status %in% c(408, 429)

  msg <- paste0("Failed to get ", what, " from ", url, ": ", conditionMessage(e),
                if(!is.null(detail) && nzchar(detail)) paste0("\n  ", detail) else "",
                if(permanent) "\n  This response is determined by the request; retrying will not help."
                else "")

  warning(structure(
    class = c(if(permanent) "hgf_permanent_error", "hgf_request_failure",
              "warning", "condition"),
    list(message = msg, call = NULL)
  ))

  invisible(NULL)
}

#' @noRd
hgf_json <- function(url, body = NULL, content_type = NULL, encode = NULL,
                      simplifyVector = TRUE, ...) {
  tryCatch({
    resp <- httr2::req_perform(build_hgf_req(url, body, content_type, encode))
    httr2::resp_body_json(resp, simplifyVector = simplifyVector, ...)
  }, error = function(e) {
    hgf_fail("JSON", url, e)
    NULL
  })
}

#' @noRd
hgf_sf <- function(url, body = NULL, content_type = NULL, encode = NULL) {
  tryCatch({
    resp <- httr2::req_perform(build_hgf_req(url, body, content_type, encode))
    sf::st_zm(sf::read_sf(httr2::resp_body_string(resp)))
  }, error = function(e) {
    hgf_fail("features", url, e)
    NULL
  })
}

#' @noRd
hgf_download <- function(url, path, progress = TRUE) {
  tryCatch({
    req <- build_hgf_req(url, timeout = NULL)
    if(progress && interactive()) req <- httr2::req_progress(req)
    httr2::req_perform(req, path = path)
    invisible(path)
  }, error = function(e) {
    warning("Failed to download from ", url, ": ", conditionMessage(e),
            call. = FALSE)
    NULL
  })
}

#' @noRd
mem_get_json_cached <- memoise::memoise(\(url) hgf_json(url, simplifyVector = FALSE))

#' get json through the memoise cache, retrying failures on the next call
#' @description hgf_json() returns NULL on a failed request. Caching that NULL
#' would make every later call for the url fail for the rest of the session.
#' @noRd
mem_get_json <- function(url) {
  out <- mem_get_json_cached(url)
  if(is.null(out)) memoise::drop_cache(mem_get_json_cached)(url)
  out
}

#' round a lon/lat bounding box outward
#' @description Coordinate transforms differ in their last few digits between
#' PROJ builds, so a bbox derived from one carries platform-specific noise into
#' the request URL. Rounding to a fixed precision makes the request
#' reproducible; rounding outward keeps it from ever shrinking the search area.
#' 1e-6 degrees is roughly 0.1 m.
#' @param bb bbox or length-4 numeric in xmin, ymin, xmax, ymax order.
#' @param digits integer. Decimal places to round to.
#' @return length-4 numeric in xmin, ymin, xmax, ymax order.
#' @noRd
round_bbox_out <- function(bb, digits = 6) {
  s <- 10^digits
  # round before floor/ceiling so representation error in an already-exact
  # coordinate can't push it a whole unit outward
  v <- round(as.numeric(bb) * s, 3)
  c(floor(v[1:2]), ceiling(v[3:4])) / s
}

#' @importFrom sf st_make_valid st_as_sfc st_bbox st_buffer st_transform st_crs
check_query_params <- function(AOI, ids, type, where, source, t_srs, buffer) {
  # If t_src is not provided set to AOI CRS
  if(is.null(t_srs)){ t_srs  <- st_crs(AOI) }
  # If AOI CRS is NA (e.g st_crs(NULL)) then set to 4326
  if(is.na(t_srs))  { t_srs  <- 4326 }

  if(!is.null(AOI) & !is.null(ids)) {
    # Check if AOI and IDs are both given
    stop("Either IDs or a spatial AOI can be passed.", call. = FALSE)
  } else if(is.null(AOI) & is.null(ids) & !(!is.null(where) && grepl("IN", where))) {
    # Check if AOI and IDs are both NULL
    stop("IDs or a spatial AOI must be passed.", call. = FALSE)
  } else if(!(type %in% source$user_call)) {
    # Check that "type" is valid
    stop(paste("Type not available must be one of:",
               paste(source$user_call, collapse = ", ")),
         call. = FALSE)
  }

  if(!is.null(AOI)){

    if(length(st_geometry(AOI)) > 1) {
      stop("AOI must be one an only one feature.")
    }

    if(st_geometry_type(AOI) == "POINT"){
      # If input is a POINT, buffer by 1/2 meter (in equal area projection)
      AOI = st_transform(AOI, 5070) |>
        st_buffer(buffer) |>
        st_bbox() |>
        st_as_sfc() |>
        st_make_valid() |>
        st_transform(st_crs(AOI))
    }
  }

  return(list(AOI = AOI, t_srs = t_srs))
}
