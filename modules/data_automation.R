# Where the pages read bit-in-that/data-automation's files from.
#
# Online, a page reads the file from GitHub, as it always has, so a render picks up the latest data.
# Offline (on a plane), GitHub cannot be reached, so the page reads the same path from a local
# clone of data-automation instead and the site still renders.
#
# The local clone is the folder BIT_DATA_AUTOMATION names, else a data-automation folder beside
# this repo. BIT_DATA_SOURCE=local or BIT_DATA_SOURCE=github forces one or the other.
#
# Usage in a page:  read_parquet(data_automation("2026/output/player_data.parquet"))

DATA_AUTOMATION_URL <- "https://github.com/bit-in-that/data-automation/raw/main/"

# The site's root: Quarto names it while rendering; otherwise walk up to _quarto.yml.
site_root <- function() {
  dir <- Sys.getenv("QUARTO_PROJECT_DIR")
  if (nzchar(dir)) return(normalizePath(dir, winslash = "/"))
  dir <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(dir, "_quarto.yml")) && dirname(dir) != dir) dir <- dirname(dir)
  dir
}

data_automation_root <- function() {
  root <- Sys.getenv("BIT_DATA_AUTOMATION")
  if (nzchar(root)) return(root)
  file.path(dirname(site_root()), "data-automation")
}

# Checked once per R session: offline, the lookup fails at once; online, it answers in well under a second.
github_reachable <- local({
  reachable <- NULL
  function() {
    if (is.null(reachable)) {
      reachable <<- tryCatch({
        handle <- curl::new_handle(nobody = TRUE, connecttimeout = 3, timeout = 5)
        curl::curl_fetch_memory("https://github.com", handle = handle)$status_code < 500
      }, error = function(e) FALSE)
    }
    reachable
  }
})

data_automation <- function(path) {
  local_path <- file.path(data_automation_root(), path)
  use_local <- switch(
    Sys.getenv("BIT_DATA_SOURCE", unset = "auto"),
    local = TRUE,
    github = FALSE,
    file.exists(local_path) && !github_reachable()
  )
  if (use_local) {
    if (!file.exists(local_path)) stop("No local copy of ", path, " in ", data_automation_root())
    local_path
  } else {
    paste0(DATA_AUTOMATION_URL, path)
  }
}
