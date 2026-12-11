
# Update JavaScript libraries used by billboarder ------------------------
#
# - billboard.js (script + CSS themes), from https://naver.github.io/billboard.js
# - d3-format (script + locales), from npm via jsDelivr
#
# Run from the root of the package:
#   source("data-raw/update-js-libs.R")
#
# Versions declared in R/billboarder.R and inst/htmlwidgets/*.yaml are updated
# from the headers of the downloaded files, then check NEWS.md and run tests.


lib_dir <- "inst/htmlwidgets/lib"
stopifnot("Run this script from the root of the package" = dir.exists(lib_dir))


# Utils ----

download_asset <- function(url, destfile) {
  message("Downloading ", url)
  tmp <- tempfile()
  on.exit(unlink(tmp))
  utils::download.file(url = url, destfile = tmp, quiet = TRUE, mode = "wb")
  dir.create(dirname(destfile), recursive = TRUE, showWarnings = FALSE)
  file.copy(from = tmp, to = destfile, overwrite = TRUE)
}

# Version from the header of a JavaScript file, e.g. "@version 4.1.5" or "d3-format/ v3.1.3"
js_version <- function(file, pattern) {
  header <- readLines(file, n = 20, warn = FALSE)
  version <- regmatches(header, regexpr(pattern, header, perl = TRUE))
  if (length(version) < 1)
    stop("Version not found in ", file)
  regmatches(version[1], regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", version[1]))
}

# Read / write lines keeping line endings of the file (LF or CRLF)
read_lines <- function(file) {
  readLines(file, warn = FALSE, encoding = "UTF-8")
}
write_lines <- function(text, file) {
  raw <- readBin(file, what = "raw", n = file.size(file))
  eol <- if (length(grepRaw(as.raw(13), raw)) > 0) "\r\n" else "\n"
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeLines(text, con, sep = eol, useBytes = TRUE)
}

# Replace version in lines matching pattern: pattern must capture what's before the version in group 1
set_version <- function(file, pattern, version) {
  content <- read_lines(file)
  new <- sub(pattern = pattern, replacement = paste0("\\1", version), x = content, perl = TRUE)
  if (!identical(content, new)) {
    write_lines(new, file)
    message("  ", file, ": version set to ", version)
  }
}

# Replace version in the line following a marker, e.g. in htmlDependency():
#   name = "billboard",
#   version = "4.1.5",
set_version_after <- function(file, marker, version) {
  content <- read_lines(file)
  i <- grep(pattern = marker, x = content, fixed = TRUE)
  if (length(i) != 1)
    stop("Marker '", marker, "' not found (or found several times) in ", file)
  new <- content
  new[i + 1] <- sub('(version = ")[0-9.]+(")', paste0("\\1", version, "\\2"), content[i + 1])
  if (!identical(content, new)) {
    write_lines(new, file)
    message("  ", file, ": version set to ", version)
  }
}


# billboard.js ----

billboard_url <- "https://naver.github.io/billboard.js/release/latest/dist"
billboard_files <- c(
  "billboard.pkgd.min.js",
  "billboard.min.css",
  "theme/datalab.min.css",
  "theme/graph.min.css",
  "theme/insight.min.css",
  "theme/modern.min.css"
)
for (f in billboard_files) {
  download_asset(
    url = file.path(billboard_url, f),
    destfile = file.path(lib_dir, "billboard", basename(f))
  )
}

billboard_version <- js_version(
  file = file.path(lib_dir, "billboard/billboard.pkgd.min.js"),
  pattern = "@version [0-9.]+"
)
set_version_after(file = "R/billboarder.R", marker = 'name = "billboard",', version = billboard_version)


# d3-format ----

d3_format_api <- "https://data.jsdelivr.com/v1/packages/npm/d3-format"
d3_format_version <- jsonlite::fromJSON(paste0(d3_format_api, "/resolved?specifier=latest"))$version
d3_format_files <- jsonlite::fromJSON(
  paste0(d3_format_api, "@", d3_format_version, "?structure=flat")
)$files$name
d3_format_cdn <- paste0("https://cdn.jsdelivr.net/npm/d3-format@", d3_format_version)

download_asset(
  url = paste0(d3_format_cdn, "/dist/d3-format.min.js"),
  destfile = file.path(lib_dir, "d3-format/d3-format.min.js")
)
d3_locales <- grep(pattern = "^/locale/.+\\.json$", x = d3_format_files, value = TRUE)
for (f in d3_locales) {
  download_asset(
    url = paste0(d3_format_cdn, f),
    destfile = file.path(lib_dir, "d3-format", f)
  )
}

d3_format_version <- js_version(
  file = file.path(lib_dir, "d3-format/d3-format.min.js"),
  pattern = "d3-format/ v[0-9.]+"
)
for (yaml in c("inst/htmlwidgets/billboarder.yaml", "inst/htmlwidgets/bauge.yaml")) {
  set_version(file = yaml, pattern = "^(\\s*version: )[0-9.]+", version = d3_format_version)
}
set_version_after(file = "R/billboarder.R", marker = 'name = "billboarder-d3-locale",', version = d3_format_version)

message("billboard.js: ", billboard_version, " - d3-format: ", d3_format_version)
