# Shared by tests/run_findings_*.R (findings B26 to B55). Every check runs on its own, so one failure does not hide
# the next one, and findings_finish() ends the script with an error when a check failed.
# PP_APP_DIR runs the same checks on another copy of the app, for example on the version before a change.
findings_app <- function() {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  root <- dirname(dirname(normalizePath(script)))
  other <- Sys.getenv("PP_APP_DIR")
  app <- if (nzchar(other)) normalizePath(other) else root
  suppressPackageStartupMessages(library(shiny))
  for (file in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(file, envir = globalenv())
  list(root = root, app = app, fixtures = file.path(root, "tests", "fixtures", "findings"))
}

findings <- new.env()
findings$passed <- 0L
findings$failed <- character()

check <- function(name, code) {
  problem <- tryCatch({ force(code); NULL }, error = function(e) paste(conditionMessage(e), collapse = " "))
  if (is.null(problem)) { findings$passed <- findings$passed + 1L; cat("PASS ", name, "\n", sep = "") }
  else { findings$failed <- c(findings$failed, name); cat("FAIL ", name, " | ", gsub("\n", " ", problem), "\n", sep = "") }
  invisible(is.null(problem))
}

findings_finish <- function() {
  cat(sprintf("\n%d checks passed, %d failed.\n", findings$passed, length(findings$failed)))
  if (length(findings$failed)) stop(paste(c("Failed checks:", findings$failed), collapse = "\n"), call. = FALSE)
}

# Compares a value with what is expected and shows both when they differ.
same <- function(got, want, tolerance = 1e-8) {
  ok <- if (is.numeric(want) && is.numeric(got)) length(got) == length(want) && identical(unname(is.na(got)), unname(is.na(want))) &&
      all(abs(as.numeric(got) - as.numeric(want)) <= tolerance * pmax(1, abs(want)), na.rm = TRUE)
    else identical(as.vector(got), as.vector(want))
  if (!isTRUE(ok)) {
    show <- function(x) paste(utils::head(if (is.list(x)) utils::capture.output(utils::str(x)) else format(x, digits = 12), 8L), collapse = ", ")
    stop(sprintf("expected %s but got %s", show(want), if (length(got)) show(got) else "nothing"), call. = FALSE)
  }
  invisible(TRUE)
}
has <- function(text, part) if (!any(grepl(part, paste(unlist(text), collapse = " "), fixed = TRUE))) stop(sprintf(
  "'%s' is missing in '%s'", part, substr(paste(unlist(text), collapse = " "), 1L, 300L)), call. = FALSE)
lacks <- function(text, part) if (any(grepl(part, paste(unlist(text), collapse = " "), fixed = TRUE))) stop(sprintf("'%s' is shown", part), call. = FALSE)
message_of <- function(expr) tryCatch({ force(expr); "no error" }, error = conditionMessage)

upload_file <- function(path, name = basename(path)) data.frame(name = name, size = file.info(path)$size, type = "", datapath = path, stringsAsFactors = FALSE)
csv_file <- function(..., name = "data.csv") {
  folder <- tempfile("findings-"); dir.create(folder)
  path <- file.path(folder, name)
  # Written as bytes, so the encoding of the lines does not depend on the session.
  writeBin(charToRaw(paste0(paste(c(...), collapse = "\n"), "\n")), path)
  path
}
# A session that keeps the values the server selects in the browser, by input name.
recording_session <- function(seen) {
  session <- shiny::MockShinySession$new()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) {
    key <- sub("^mock-session-", "", inputId)
    if (!is.null(message$value)) assign(key, message$value, envir = seen)
    assign("messages", c(get0("messages", seen, inherits = FALSE), list(list(id = key, message = message))), envir = seen)
  }
  session
}
# Runs code inside a module test: names of the calling check come first, then the module's own.
run_inside <- function(code, caller, module) eval(code, list2env(as.list(caller, all.names = TRUE), envir = new.env(parent = module)))
html_of <- function(expr) paste(tryCatch(unlist(expr$html), error = function(e) ""), collapse = "")
