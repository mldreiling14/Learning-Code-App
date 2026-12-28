# Sets up tidyverse-style verbs from poorman (plain R) plus small versions of common stringr, tidyr and lubridate helpers.
.tidy <- new.env(parent = globalenv())
.tidy$setNames <- stats::setNames; .tidy$na.omit <- stats::na.omit; .tidy$head <- utils::head
sys.source("/tmp/poorman.R", envir = .tidy, keep.source = FALSE)
local({
  gens <- c("arrange","default_missing","distinct","fill","filter","glimpse","group_by","group_by_drop_default","group_data","mutate","nest_by","nest_join","recode","relocate","rename","rename_with","replace_na","slice","slice_head","slice_max","slice_min","slice_sample","slice_tail","summarise","summarize","transmute","ungroup","union_all")
  cls <- c("data.frame","grouped_df","default","character","factor","numeric")
  # R looks for methods in the caller first, so they live in the global environment
  for (g in gens) for (k in cls) { f <- paste(g, k, sep = "."); if (exists(f, .tidy, inherits = FALSE)) assign(f, get(f, .tidy), envir = globalenv()) }
  if (exists("print.grouped_df", .tidy, inherits = FALSE)) registerS3method("print", "grouped_df", get("print.grouped_df", .tidy), envir = baseenv())
})
local({
  str_trim <- function(string, side = c("both", "left", "right")) trimws(string, match.arg(side))
  str_squish <- function(string) trimws(gsub("\\s+", " ", string))
  str_to_lower <- function(string) tolower(string)
  str_to_upper <- function(string) toupper(string)
  str_to_title <- function(string) gsub("\\b([a-z])", "\\U\\1", tolower(string), perl = TRUE)
  str_detect <- function(string, pattern, negate = FALSE) { x <- grepl(pattern, string, perl = TRUE); x[is.na(string)] <- NA; if (negate) !x else x }
  str_starts <- function(string, pattern) str_detect(string, paste0("^(", pattern, ")"))
  str_ends <- function(string, pattern) str_detect(string, paste0("(", pattern, ")$"))
  str_replace <- function(string, pattern, replacement) sub(pattern, replacement, string, perl = TRUE)
  str_replace_all <- function(string, pattern, replacement) gsub(pattern, replacement, string, perl = TRUE)
  str_remove <- function(string, pattern) sub(pattern, "", string, perl = TRUE)
  str_remove_all <- function(string, pattern) gsub(pattern, "", string, perl = TRUE)
  str_length <- function(string) nchar(string)
  str_c <- function(..., sep = "", collapse = NULL) paste(..., sep = sep, collapse = collapse)
  str_sub <- function(string, start = 1L, end = -1L) { n <- nchar(string); s <- ifelse(start < 0, n + start + 1, start); e <- ifelse(end < 0, n + end + 1, end); substr(string, s, e) }
  str_pad <- function(string, width, side = "left", pad = " ") { fill <- strrep(pad, pmax(0, width - nchar(string))); if (side == "right") paste0(string, fill) else paste0(fill, string) }
  parse_number <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", x)))
  .date <- function(x, re, fmt) { if (inherits(x, "Date")) return(x); x <- gsub("[/. ]", "-", trimws(x)); d <- as.Date(rep(NA, length(x))); ok <- grepl(re, x); d[ok] <- as.Date(x[ok], fmt); d }
  ymd <- function(x) .date(x, "^\\d{4}-\\d{1,2}-\\d{1,2}$", "%Y-%m-%d")
  mdy <- function(x) .date(x, "^\\d{1,2}-\\d{1,2}-\\d{4}$", "%m-%d-%Y")
  dmy <- function(x) .date(x, "^\\d{1,2}-\\d{1,2}-\\d{4}$", "%d-%m-%Y")
  as_date <- function(x) as.Date(x)
  year <- function(x) as.numeric(format(as.Date(x), "%Y"))
  month <- function(x) as.numeric(format(as.Date(x), "%m"))
  day <- function(x) as.numeric(format(as.Date(x), "%d"))
  tibble <- function(...) data.frame(..., stringsAsFactors = FALSE, check.names = FALSE)
  as_tibble <- function(x, ...) as.data.frame(x, stringsAsFactors = FALSE)
  drop_na <- function(data, ...) {
    vars <- as.character(substitute(list(...)))[-1]
    if (!length(vars)) vars <- names(data)
    bad <- setdiff(vars, names(data)); if (length(bad)) stop("there is no column called ", bad[1], call. = FALSE)
    data[stats::complete.cases(as.data.frame(data)[, vars, drop = FALSE]), , drop = FALSE]
  }
  coalesce <- function(...) { v <- list(...); out <- v[[1]]; for (x in v[-1]) { i <- is.na(out); if (any(i)) out[i] <- if (length(x) == 1) x else x[i] }; out }
  library <- function(package, ...) { p <- as.character(substitute(package)); if (p %in% .fake) invisible(p) else base::library(p, character.only = TRUE, ...) }
  require <- function(package, ...) { p <- as.character(substitute(package)); if (p %in% .fake) invisible(TRUE) else base::require(p, character.only = TRUE, ...) }
  `::` <- function(pkg, name) { p <- as.character(substitute(pkg)); n <- as.character(substitute(name)); if (p %in% .fake) get(n, .tidy) else getExportedValue(p, n) }
}, envir = .tidy)
.tidy$.fake <- c("dplyr", "tidyr", "tidyverse", "stringr", "lubridate", "tibble", "readr", "magrittr")
attach(.tidy, name = "tidyverse", warn.conflicts = FALSE)
.tables <- new.env()
.load <- function(name, path, types) assign(name, utils::read.csv(path, colClasses = types, na.strings = "\001NA", check.names = FALSE, encoding = "UTF-8"), envir = .tables)
.run <- function(code) {
  env <- new.env(parent = globalenv())
  for (n in ls(.tables)) assign(n, get(n, .tables), envir = env)
  err <- NULL; line <- NA; notes <- character(); out <- character(); val <- NULL; vis <- FALSE; assigned <- FALSE
  con <- textConnection("out", "w", local = TRUE); sink(con)
  tryCatch(withCallingHandlers({
    ex <- parse(text = code, keep.source = TRUE); refs <- attr(ex, "srcref")
    for (i in seq_along(ex)) {
      line <- refs[[i]][1]
      r <- withVisible(eval(ex[[i]], env)); val <- r$value; vis <- r$visible
      assigned <- is.call(ex[[i]]) && as.character(ex[[i]][[1]])[1] %in% c("<-", "=", "->", "<<-")
      if (vis && !is.data.frame(val)) print(val)
    }
  }, warning = function(w) { notes <<- c(notes, conditionMessage(w)); invokeRestart("muffleWarning") },
     message = function(m) invokeRestart("muffleMessage")),
  error = function(e) err <<- conditionMessage(e))
  sink(); close(con)
  if (!is.null(err)) return(list(error = err, line = line, out = paste(out, collapse = "\n")))
  res <- list(out = paste(out, collapse = "\n"), notes = paste(unique(notes), collapse = "\n"), noshow = assigned)
  if (is.data.frame(val) && !assigned) {
    res$names <- names(val); res$n <- nrow(val)
    res$cols <- unname(lapply(as.list(as.data.frame(val)), function(x) {
      if (inherits(x, c("Date", "POSIXct"))) format(x, "%Y-%m-%d") else if (is.factor(x)) as.character(x) else if (is.logical(x)) x
      else if (is.numeric(x)) { x <- as.numeric(x); x[!is.finite(x)] <- NA; x } else if (is.list(x)) vapply(x, toString, "") else as.character(x) }))
  }
  res
}
