# Package startup hooks

.onAttach <- function(libname, pkgname) {
  packageStartupMessage("cramerdb: R interface for the CramerDB API")
  # Skip the network check in scripts/CI, or when switched off with
  # options(cramerdb.check_updates = FALSE)
  if (interactive() && isTRUE(getOption("cramerdb.check_updates", TRUE))) {
    .check_for_updates()
  }
}

.check_for_updates <- function() {
  tryCatch({
    current <- utils::packageVersion("cramerdb")
    req <- httr2::request(
      "https://raw.githubusercontent.com/ConnerSwineford/CramerDb_R/main/DESCRIPTION"
    )
    req <- httr2::req_timeout(req, 2)
    txt <- httr2::resp_body_string(httr2::req_perform(req))
    latest <- .parse_description_version(txt)
    if (!is.null(latest) && latest > current) {
      packageStartupMessage(sprintf(
        "\nA new version of cramerdb is available: %s (installed: %s)",
        latest, current
      ))
      packageStartupMessage(
        "Update with: pak::pak(\"ConnerSwineford/CramerDb_R\")\n"
      )
    }
  }, error = function(e) invisible(NULL))
}

# "Version: x.y.z" line of a DESCRIPTION file -> package_version, or NULL
.parse_description_version <- function(txt) {
  m <- regmatches(txt, regexpr("(?m)^Version:\\s*\\S+", txt, perl = TRUE))
  if (length(m) != 1) return(NULL)
  package_version(trimws(sub("Version:\\s*", "", m)))
}
