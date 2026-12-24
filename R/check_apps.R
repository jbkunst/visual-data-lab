# Run from the repository root before installing app dependencies.
dirs <- list.dirs(".", recursive = FALSE, full.names = FALSE)
apps <- dirs[file.exists(file.path(dirs, "app.R")) |
             file.exists(file.path(dirs, "ui.R")) |
             file.exists(file.path(dirs, "server.R")) |
             file.exists(file.path(dirs, "global.R")) |
             file.exists(file.path(dirs, "credits.md"))]
if (!length(apps)) stop("No apps found. Run Rscript R/check_apps.R from the repository root.")

check_app <- function(app) {
  path <- function(file) file.path(app, file)
  require_files <- function(files) {
    missing <- files[!file.exists(path(files))]
    if (length(missing)) stop("Missing ", paste(missing, collapse = ", "))
  }

  require_files(c("DESCRIPTION", "readme.md", "credits.md"))
  entry <- if (file.exists(path("app.R"))) "app.R" else "ui.R"
  if (entry == "ui.R") require_files(c("global.R", "ui.R", "server.R"))
  meta <- read.dcf(path("DESCRIPTION"))
  if (nrow(meta) != 1L) stop("Expected one DESCRIPTION record")
  field <- function(key, default = "") {
    if (key %in% colnames(meta)) trimws(meta[1, key]) else default
  }
  for (key in c("Title", "Description", "ImageAlt", "Categories")) {
    if (!nzchar(field(key))) stop("Missing ", key)
  }
  categories <- trimws(strsplit(field("Categories"), ",", fixed = TRUE)[[1]])
  if (!length(categories) || any(!nzchar(categories)) || anyDuplicated(tolower(categories))) {
    stop("Empty or duplicate category")
  }

  draft <- tolower(field("Status")) == "draft"
  if (startsWith(app, "draft-") && !draft) stop("Expected Status: draft")
  runtime <- tolower(field("Runtime", "shinylive"))
  if (!runtime %in% c("server", "shinylive")) stop("Invalid Runtime")
  if (!draft && app != "app-template") {
    require_files("screenshot.png")
    if (!identical(readBin(path("screenshot.png"), "raw", 8), charToRaw("\x89PNG\r\n\x1a\n"))) {
      stop("Invalid PNG header in screenshot.png")
    }
    if (runtime == "server" && !grepl("^https://[^ /]+", field("AppURL"))) stop("Invalid AppURL")
    if (runtime == "shinylive" && !grepl("^[a-z0-9][a-z0-9-]*$", field("ShinylivePool"))) {
      stop("Missing or invalid ShinylivePool")
    }
  }

  for (file in c("readme.md", "resources.md")) {
    if (!file.exists(path(file))) next
    lines <- trimws(readLines(path(file), warn = FALSE, encoding = "UTF-8"))
    words <- sum(lengths(strsplit(lines, "[[:space:]]+")))
    limit <- if (file == "readme.md") 80L else 60L
    if (!words || words > limit) stop(file, " must contain 1–", limit, " words")
    if (file == "readme.md" && sum(rle(nzchar(lines))$values) > 2L) stop("More than two paragraphs")
    if (file == "resources.md" && sum(grepl("^[-*+] ", lines)) > 4L) stop("More than four references")
  }

  # Inspect calls without executing the app. Dynamic paths need a runtime check.
  inspect <- function(x) {
    if (!is.call(x)) return(invisible(NULL))
    fun <- sub("^.*::", "", deparse1(x[[1]]))
    if (fun == "sidebar" && !identical(x$position, "right")) {
      if (is.character(x$title) && x$title != field("Title")) stop("Sidebar title differs from Title")
    }
    readers <- c("source", "readRDS", "includeMarkdown", "include_md", "includeCSS", "includeScript", "load_uwot")
    if (fun %in% readers && length(x) > 1L) {
      file <- x[[2]]
      if (is.call(file) && identical(file[[1]], quote(file.path)) &&
          length(file) == 3L && identical(file[[2]], quote(app_dir))) file <- file[[3]]
      if (is.character(file)) require_files(file)
    }
    invisible(lapply(as.list(x)[-1L], inspect))
  }
  for (file in list.files(app, pattern = "[.][Rr]$", full.names = TRUE)) {
    code <- parse(file, keep.source = FALSE, encoding = "UTF-8")
    if (grepl("^(app(_.*)?|ui|global|server)[.][Rr]$", basename(file))) lapply(code, inspect)
  }
  if (draft) "draft" else if (app == "app-template") "template" else "public"
}

status <- vapply(apps, function(app) {
  tryCatch(check_app(app), error = function(e) paste0(app, ": ", conditionMessage(e)))
}, character(1))
errors <- status[!status %in% c("public", "draft", "template")]
if (length(errors)) stop(paste(errors, collapse = "\n"), call. = FALSE)
message("Checked ", sum(status == "public"), " public apps, ", sum(status == "draft"), " drafts and the template.")
