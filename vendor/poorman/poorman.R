# poorman 0.3.1 by Nathan Eastwood and Etienne Bacher, MIT license. All of its R files, joined in order.
#' Apply a function (or functions) across multiple columns
#'
#' @description
#' `across()` makes it easy to apply the same transformation to multiple columns, allowing you to use [select()]
#' semantics inside in "data-masking" functions like [summarise()] and [mutate()].
#'
#' `if_any()` and `if_all()` are used to apply the same predicate function to a selection of columns and combine the
#' results into a single logical vector.
#'
#' `across()` supersedes the family of `dplyr` "scoped variants" like `summarise_at()`, `summarise_if()`, and
#' `summarise_all()` and therefore these functions will not be implemented in `poorman`.
#'
#' @param cols,.cols <[`poor-select`][select_helpers]> Columns to transform. Because `across()` is used within functions
#' like `summarise()` and `mutate()`, you can't select or compute upon grouping variables: positions count the other
#' columns, and `where()` does not test the grouping variables. Unlike `dplyr` 1.0.10, where `group_cols()` gives an
#' error within `across()`, `group_cols()` selects no columns, so `-group_cols()` selects every column.
#' @param .fns Functions to apply to each of the selected columns.
#' Possible values are:
#'
#' - `NULL`, to returns the columns untransformed.
#' - A function, e.g. `mean`.
#' - A lambda, e.g. `~ mean(.x, na.rm = TRUE)`
#' - A list of functions/lambdas, e.g. `list(mean = mean, n_miss = ~ sum(is.na(.x))`
#'
#' Within these functions you can use [cur_column()] and [cur_group()] to access the current column and grouping keys
#' respectively.
#'
#' `.fns` is evaluated in each group, as any other code of the expression is, so it can depend on the group, e.g.
#' `if (cur_group_id() == 1L) min else max`. This differs from `dplyr` 1.0.10, which evaluates the `.fns` of a call
#' made directly in the verb once, before any group, where `cur_group_id()` gives `0`, but evaluates the `.fns` of a
#' call made from a function in each group.
#' @param ... Additional arguments for the function calls in `.fns`.
#' @param .names A gluestick specification that describes how to name the output
#'  columns. This can use `{.col}` to stand for the selected column name, and `{.fn}`
#'  to stand for the name of the function being applied. The default (`NULL`) is
#'  equivalent to "`{.col}`" for the single function case and "`{.col}_{.fn}`" for
#'  the case where a list is used for `.fns`.
#'
#' @return
#' `across()` returns a `data.frame` with one column for each column in `.cols` and each function in `.fns`.
#'
#' `if_any()` and `if_all()` return a logical vector.
#'
#' @examples
#' # across() -----------------------------------------------------------------
#' iris %>%
#'   group_by(Species) %>%
#'   summarise(across(starts_with("Sepal"), mean))
#' iris %>%
#'   mutate(across(where(is.factor), as.character))
#'
#' # Additional parameters can be passed to functions
#' iris %>%
#'   group_by(Species) %>%
#'   summarise(across(starts_with("Sepal"), mean, na.rm = TRUE))
#'
#' # A named list of functions
#' iris %>%
#'   group_by(Species) %>%
#'   summarise(across(starts_with("Sepal"), list(mean = mean, sd = sd)))
#'
#' # Use the .names argument to control the output names
#' iris %>%
#'   group_by(Species) %>%
#'   summarise(
#'     across(starts_with("Sepal"),
#'     mean,
#'     .names = c("mean_sepal_length", "mean_sepal_width"))
#'   )
#'
#' # if_any() and if_all() ----------------------------------------------------
#' iris %>%
#'   filter(if_any(ends_with("Width"), ~ . > 4))
#' iris %>%
#'   filter(if_all(ends_with("Width"), ~ . > 2))
#'
#' @export
across <- function(.cols = everything(), .fns = NULL, ..., .names = NULL) {
  across_columns(substitute(.cols), .fns, ..., .names = .names, .env = parent.frame(), .call = sys.call())
}

#' @rdname across
#' @export
if_any <- function(.cols, .fns = NULL, ..., .names = NULL) {
  df <- across_columns(substitute(.cols), .fns, ..., .names = .names, .env = parent.frame(), .call = sys.call())
  if (ncol(df) == 0L) return(TRUE)
  check_if_types(df)
  Reduce(`|`, df)
}

#' @rdname across
#' @export
if_all <- function(.cols, .fns = NULL, ..., .names = NULL) {
  df <- across_columns(substitute(.cols), .fns, ..., .names = .names, .env = parent.frame(), .call = sys.call())
  if (ncol(df) == 0L) return(TRUE)
  check_if_types(df)
  Reduce(`&`, df)
}

check_if_types <- function(df) {
  types <- vapply(df, class, NA_character_)
  not_logical <- types != "logical"
  if (any(not_logical)) {
    stop(
      "Cannot convert the following columns to <logical>:\n    ",
      paste0(colnames(df)[not_logical], " <", types, "> ", collapse = "\n    ")
    )
  }
}

# -- helpers -----------------------------------------------------------------------------------------------------------

#' Apply functions across columns, the body of `across()`, `if_any()` and `if_all()`
#'
#' @param .cols The unevaluated selection of columns.
#' @param .fns,...,.names As in `across()`.
#' @param .env The `environment` in which `across()` was called, where the objects that the selection uses are found,
#' e.g. a vector of names given to `all_of()` or a predicate given to `where()`.
#' @param .call The call to `across()`, `if_any()` or `if_all()`, which identifies it amongst the calls of the
#' expression.
#' @return A `data.frame` with a column for each selected column and each function.
#' @noRd
across_columns <- function(.cols, .fns, ..., .names, .env, .call) {
  setup <- across_setup(.cols, .fns, .names, .env, .call)
  # The functions are the same objects in every group unless they are made in the expression, e.g. a lambda, which
  # must then be taken from each group so that it sees the columns of its group
  funs <- if (identical(.fns, setup$fns)) setup$funs else across_group_funs(.fns, setup)
  cols <- setup$cols
  n_cols <- length(cols)
  if (n_cols == 0L) {
    return(new_data_frame(list(), context$get_nrow()))
  }
  names <- setup$names
  if (is.null(funs)) {
    # The columns are taken as they are, as `data.frame()` would repair names which are not syntactic
    data <- context$get_columns(cols)
    data <- new_data_frame(as.list(data), nrow(data))
    if (is.null(names)) {
      return(data)
    } else {
      return(setNames(data, names))
    }
  }
  # Within a grouped verb the columns are read from the data mask of the group, which is faster than building `.data`
  mask <- context$mask
  data <- if (is.null(mask)) as.list(context$get_columns(cols)) else mget(cols, envir = mask, inherits = FALSE)
  n_fns <- length(funs)
  res <- vector(mode = "list", length = n_fns * n_cols)
  k <- 1L
  for (i in seq_len(n_cols)) {
    context$cur_column <- cols[[i]]
    col <- data[[i]]
    for (j in seq_len(n_fns)) {
      res[[k]] <- funs[[j]](col, ...)
      k <- k + 1L
    }
  }
  names(res) <- names
  across_data_frame(res)
}

#' Find the columns of an `across()` call and the names of its results
#'
#' Within a grouped verb, the selection is made in the first group that the call is evaluated in and kept in
#' `context$across_setups` for the other groups of the expression. The columns are therefore the same in
#' every group, and `where()` tests the full columns rather than those of one group. A call is identified by its
#' expression, the number and names of its functions and `.names`. Only calls evaluated directly in the expression,
#' whose environment is the data mask of each group, are kept; a call made from a function is set up each time.
#'
#' @param .cols,.fns,.names,.env,.call As in `across_columns()`.
#' @return A `list` with `cols`, the names of the selected columns, `names`, the names of the results, and `fns` and
#' `funs`, the `.fns` that the setup was made with and its functions, as returned by `across_funs()`.
#' @noRd
across_setup <- function(.cols, .fns, .names, .env, .call) {
  mask <- context$mask
  # Only a call made directly in the expression is kept. A call made from a function, e.g. a helper or a loop within
  # one, is evaluated in a new frame in each group, or in the same frame with objects that change between calls, so
  # its selection is made again each time
  cached <- !is.null(mask) && identical(.env, mask)
  key <- list(
    call = .call,
    # The names of the results depend on how many functions there are and on their names, not on the functions
    fns = if (is.list(.fns)) list(length(.fns), names(.fns)) else is.null(.fns),
    names = .names
  )
  if (cached) for (setup in context$across_setups) if (identical(setup$key, key)) return(setup)
  cols <- across_select(.cols, .env)
  funs <- across_funs(.fns)
  if (!is.null(funs) && length(funs) == 0L) cols <- character()
  names <- across_names(cols, funs, .names)
  check_unique_names(names)
  setup <- list(key = key, cols = cols, names = names, fns = .fns, funs = funs)
  if (cached) context$across_setups <- c(context$across_setups, list(setup))
  setup
}

#' Select the columns of an `across()` call
#'
#' @param .cols,.env As in `across_columns()`.
#' @return `character(n)`. The names of the selected columns, which are never grouping columns.
#' @noRd
across_select <- function(.cols, .env) {
  # Called directly in the expression, `across()` is evaluated in the data mask of the group, where a grouping column
  # is a variable. The objects that the selection uses are found where the verb was called instead, so that a grouping
  # column is not selected by its values
  mask <- context$mask
  if (!is.null(mask) && identical(.env, mask)) .env <- parent.env(mask)
  data <- context$.data
  if (context$is_grouped()) {
    keep <- setdiff(names(data), group_vars(data))
    data <- new_data_frame(.subset(data, keep), nrow(data))
  }
  cols <- eval_select_pos(.data = data, .cols, .group_pos = FALSE, .env = .env, .values = context$full_data)
  names(data)[cols]
}

#' Turn the `.fns` of `across()` into a named `list` of functions
#'
#' @param .fns As in `across()`.
#' @return A `list` of functions named by their names in `.fns`, or by their position where they have none, or `NULL`
#' if `.fns` is `NULL`. Its `"single"` attribute is `TRUE` if `.fns` is one function rather than a list.
#' @noRd
across_funs <- function(.fns) {
  if (is.null(.fns)) return(NULL)
  funs <- if (!is.list(.fns)) list(.fns) else .fns
  f_nms <- names(funs)
  if (is.null(f_nms)) {
    names(funs) <- seq_along(funs)
  } else if (any(nchar(f_nms) == 0L)) {
    miss <- which(nchar(f_nms) == 0L)
    names(funs)[miss] <- miss
  }
  structure(lapply(funs, as_function), single = !is.list(.fns))
}

#' Turn the `.fns` of `across()` in a group into functions, reusing those of the setup
#'
#' A lambda written in the expression is a new formula in each group, whose environment is the data mask of the group.
#' Rather than building its function again, the function built from the same formula by `across_setup()` is given the
#' environment of the new formula. Any other function which differs from that of the setup is converted as usual.
#'
#' @param .fns As in `across()`.
#' @param setup The setup of the call, as returned by `across_setup()`, made with `.fns` of the same length and names.
#' @return As `across_funs()`.
#' @noRd
across_group_funs <- function(.fns, setup) {
  funs <- setup$funs
  if (is.null(.fns) || is.null(funs)) return(across_funs(.fns))
  fns <- if (is.list(.fns)) .fns else list(.fns)
  first <- if (is.list(setup$fns)) setup$fns else list(setup$fns)
  for (i in seq_along(fns)) {
    fn <- fns[[i]]
    if (identical(fn, first[[i]])) next
    if (is_same_lambda(fn, first[[i]])) {
      f <- funs[[i]]
      environment(f) <- attr(fn, ".Environment", exact = TRUE)
      funs[[i]] <- f
    } else {
      funs[[i]] <- as_function(fn)
    }
  }
  funs
}

#' Name the results of an `across()` call
#'
#' @param cols `character(n)`. The selected columns.
#' @param funs The functions, as returned by `across_funs()`.
#' @param .names As in `across()`.
#' @return `character()` with the name of each result, or `NULL` to keep the names of the columns.
#' @noRd
across_names <- function(cols, funs, .names) {
  if (is.null(funs)) return(fill_names_template(.names, cols, "1"))
  if (!is.null(.names)) return(fill_names_template(.names, cols, unique(names(funs))))
  if (isTRUE(attr(funs, "single"))) return(cols)
  nms <- do.call(paste, c(rev(expand.grid(names(funs), cols)), sep = "_"))
  if (length(nms) == 0L) NULL else nms
}

#' Check that the names of the results of an `across()` call are unique
#'
#' @param names `character()`. The names of the results, or `NULL`.
#' @return `NULL`, invisibly, or gives an error.
#' @noRd
check_unique_names <- function(names) {
  dups <- unique(names[duplicated(names)])
  if (length(dups) == 0L) return(invisible())
  locations <- vapply(dups, function(dup) {
    at <- which(names == dup)
    last <- length(at)
    if (last == 2L) paste(at, collapse = " and ") else paste0(paste(at[-last], collapse = ", "), ", and ", at[last])
  }, NA_character_)
  stop(
    "Names must be unique.\nx These names are duplicated:\n",
    paste0("  * \"", dups, "\" at locations ", locations, ".", collapse = "\n"),
    call. = FALSE
  )
}

#' Fill in a `.names` template of `across()`
#'
#' @param .names As in `across()`.
#' @param cols `character(n)`. The selected columns.
#' @param fn_names `character()`. The names of the functions.
#' @return `character()`. The name of each result, or `.names` as it is if it is not a template using `{.col}` or
#' `{.fn}`.
#' @noRd
fill_names_template <- function(.names, cols, fn_names) {
  if (length(.names) != 1L || !grepl("\\{\\.col\\}|\\{\\.fn\\}", .names) || length(cols) == 0L) return(.names)
  # gluestick() fills in every name at once, as `.col` and `.fn` are vectors
  gluestick(.names, src = list(.col = rep(cols, each = length(fn_names)), .fn = rep(fn_names, times = length(cols))))
}

#' Build the data frame of the results of an `across()` call
#'
#' Each result is one column, whatever its type: a list, data frame or matrix result is not split into
#' several columns as `as.data.frame()` would. Results of size one are recycled to the size of the others. The names
#' are kept as they are, even when they are not syntactic, e.g. `"mean of x"`.
#'
#' @param x A named `list` with the result of each function for each column.
#' @return A `data.frame` with a column for each result.
#' @noRd
across_data_frame <- function(x) {
  sizes <- vapply(x, NROW, 1L)
  n <- max(sizes)
  recycle <- which(sizes != n)
  # Results of other sizes give the error of `as.data.frame()`
  if (any(sizes[recycle] != 1L)) return(as.data.frame(x))
  x[recycle] <- lapply(x[recycle], vec_slice, rep(1L, n))
  new_data_frame(x, n)
}

#' Arrange rows by variables
#'
#' Order rows of a `data.frame` by an expression involving its variables.
#'
#' @param .data A `data.frame`.
#' @param ... A comma separated vector of unquoted name(s) or expressions to order the data by. Use [desc()] to sort a
#' variable in descending order. Use [across()] to sort by a selection of columns.
#'
#' @examples
#' arrange(mtcars, mpg)
#' mtcars %>% arrange(mpg)
#' mtcars %>% arrange(cyl, mpg)
#' mtcars %>% arrange(desc(mpg))
#' mtcars %>% arrange(across(starts_with("c")))
#' mtcars %>% arrange(across(starts_with("c"), desc))
#'
#' @return
#' A `data.frame`.
#'
#' @export
arrange <- function(.data, ...) {
  UseMethod("arrange")
}

#' @export
arrange.data.frame <- function(.data, ..., .by_group = FALSE) {
  dots <- dotdotdot(...)
  is_grouped <- has_groups(.data)
  if (isTRUE(.by_group)) dots <- c(groups(.data), dots)
  rows <- arrange_rows(.data = .data, dots = dots, env = parent.frame())
  row_number <- attr(.data, "row.names") # row.names returns a character vector
  out <- .data[rows, , drop = FALSE]
  if (is.numeric(row_number)) {
    row.names(out) <- row_number
  }
  if (is_grouped) {
    attr(out, "groups") <- calculate_groups(out, group_vars(out))
  }
  out
}

## -- Helpers ------------------------------------------------------------------

arrange_rows <- function(.data, dots, env = parent.frame()) {

  if (length(dots) == 0L) return(seq_len(nrow(.data)))

  # A top level desc() sets the direction rather than being evaluated. A top level unary minus is treated in
  # the same way so that it can be used with non-numeric columns (#99).
  descending <- vapply(dots, is_desc_call, NA)
  dots[descending] <- lapply(dots[descending], `[[`, 2L)

  .data <- ungroup(.data)
  context$setup(.data)
  on.exit(context$clean(), add = TRUE)
  mask <- new.env(parent = env)
  mask$.data <- .data

  n <- nrow(.data)
  keys <- vector(mode = "list", length = length(dots))
  for (i in seq_along(dots)) {
    res <- eval(dots[[i]], envir = context$as_env(), enclos = mask)
    keys[[i]] <- arrange_keys(res, descending[[i]], n, dots[[i]])
  }
  keys <- unlist(keys, recursive = FALSE, use.names = FALSE)
  if (length(keys) == 0L) return(seq_len(n))
  do.call(order, c(keys, list(decreasing = FALSE, na.last = TRUE)))

}

is_desc_call <- function(expr) {
  if (!is.call(expr) || length(expr) != 2L) return(FALSE)
  fn <- expr[[1L]]
  if (is.call(fn) && (identical(fn[[1L]], as.name("::")) || identical(fn[[1L]], as.name(":::")))) fn <- fn[[3L]]
  identical(fn, as.name("desc")) || identical(fn, as.name("-"))
}

# Convert the result of an arrange() expression into a list of sort keys for order(). Data frames, such as the output
# of across(), and matrices are split into one key per column.
arrange_keys <- function(x, descending, n, expr) {
  if (is.data.frame(x) || is.matrix(x)) {
    cols <- if (is.data.frame(x)) unname(as.list(x)) else lapply(seq_len(ncol(x)), function(j) x[, j])
    return(unlist(lapply(cols, arrange_keys, descending, n, expr), recursive = FALSE))
  }
  size <- NROW(x)
  if (size != n) {
    if (size != 1L) {
      stop(sprintf("`%s` must be size %d or 1, not %d.", paste(deparse(expr), collapse = " "), n, size))
    }
    x <- rep(x, length.out = n)
  }
  if (is.list(x) && !inherits(x, "POSIXlt")) {
    x <- match(x, unique(x))
  } else if (is.character(x)) {
    # Sorting strings in the current locale is slow, so only rank the unique values and sort by their integer rank.
    uniq <- unique(x)
    x <- rank(uniq, na.last = "keep", ties.method = "min")[match(x, uniq)]
  }
  if (descending) x <- -xtfrm(x)
  list(x)
}

#' Do values in a numeric vector fall in specified range?
#'
#' This is a shortcut for `x >= left & x <= right`.
#'
#' @param x A `numeric` vector of values.
#' @param left,right Boundary values.
#'
#' @examples
#' between(1:12, 7, 9)
#'
#' x <- rnorm(1e2)
#' x[between(x, -1, 1)]
#'
#' @return A `logical` vector the same length as `x`.
#'
#' @export
between <- function(x, left, right) {
  if (!is.null(attr(x, "class")) && !inherits(x, c("Date", "POSIXct"))) {
    warning("`between()` called on numeric vector with S3 class")
  }
  if (!is.double(x)) x <- as.numeric(x)
  x >= as.numeric(left) & x <= as.numeric(right)
}

#' Efficiently bind multiple `data.frame`s by row and column
#'
#' @param ... `data.frame`s to combine.
#'
#' Each argument can either be a `data.frame`, a `list` that could be a `data.frame`, or a `list` of `data.frame`s.
#'
#' When row-binding, columns are matched by name, and any missing columns will be filled with `NA`.
#'
#' When column-binding, rows are matched by position, so all `data.frame`s must have the same number of rows. To match
#' by value, not position, see [mutate_joins].
#' @param .id `character(1)`. `data.frame` identifier.
#'
#' When `.id` is supplied, a new column of identifiers is created to link each row to its original `data.frame`. The
#' labels are taken from the named arguments to `bind_rows()`. When a `list` of `data.frame`s is supplied, the labels
#' are taken from the names of the `list`. If no names are found a numeric sequence is used instead.
#'
#' @examples
#' one <- mtcars[1:4, ]
#' two <- mtcars[9:12, ]
#'
#' # You can supply data frames as arguments:
#' bind_rows(one, two)
#'
#' # The contents of lists are spliced automatically:
#' bind_rows(list(one, two))
#' bind_rows(split(mtcars, mtcars$cyl))
#' bind_rows(list(one, two), list(two, one))
#'
#' # In addition to data frames, you can supply vectors. In the rows
#' # direction, the vectors represent rows and should have inner
#' # names:
#' bind_rows(
#'   c(a = 1, b = 2),
#'   c(a = 3, b = 4)
#' )
#'
#' # You can mix vectors and data frames:
#' bind_rows(
#'   c(a = 1, b = 2),
#'   data.frame(a = 3:4, b = 5:6),
#'   c(a = 7, b = 8)
#' )
#'
#' # When you supply a column name with the `.id` argument, a new
#' # column is created to link each row to its original data frame
#' bind_rows(list(one, two), .id = "id")
#' bind_rows(list(a = one, b = two), .id = "id")
#' bind_rows("group 1" = one, "group 2" = two, .id = "groups")
#'
#' \dontrun{
#' # Rows need to match when column-binding
#' bind_cols(data.frame(x = 1:3), data.frame(y = 1:2))
#'
#' # even with 0 columns
#' bind_cols(data.frame(x = 1:3), data.frame())
#' }
#'
#' bind_cols(one, two)
#' bind_cols(list(one, two))
#'
#' @name bind
NULL

#' @rdname bind
#' @export
bind_cols <- function(...) {
  lsts <- list(...)
  lsts <- squash(lsts)
  lsts <- Filter(Negate(is.null), lsts)
  if (length(lsts) == 0L) return(data.frame())
  lapply(lsts, function(x) is_df_or_vector(x))
  lsts <- do.call(cbind, lsts)
  if (!is.data.frame(lsts)) lsts <- as.data.frame(lsts)
  lsts
}

#' @rdname bind
#' @export
bind_rows <- function(..., .id = NULL) {
  lsts <- list(...)
  lsts <- flatten(lsts)
  lsts <- Filter(Negate(is.null), lsts)
  lapply(lsts, function(x) is_df_or_vector(x))
  lapply(lsts, function(x) if (is.atomic(x) && !is_named(x)) stop("Vectors must be named."))
  first <- if (length(lsts) > 0L) lsts[[1L]]

  if (!missing(.id)) {
    lsts <- lapply(seq_along(lsts), function(i) {
      nms <- names(lsts)
      id_df <- data.frame(id = if (is.null(nms)) as.character(i) else nms[i], stringsAsFactors = FALSE)
      colnames(id_df) <- .id
      cbind(id_df, lsts[[i]])
    })
  }

  nms <- unique(unlist(lapply(lsts, names)))
  lsts <- lapply(
    lsts,
    function(x) {
      if (!is.data.frame(x)) x <- data.frame(as.list(x), stringsAsFactors = FALSE)
      for (i in nms[!nms %in% names(x)]) x[[i]] <- NA
      x
    }
  )
  names(lsts) <- NULL
  out <- do.call(rbind, lsts)
  if (inherits(first, "grouped_df")) out <- reconstruct_attrs(out, first)
  out
}

# -- Helpers -------------------------------------------------------------------

#' Move entries within a list up one level
#' @noRd
flatten <- function(lst) {
  nested <- is_nested(lst)
  res <- c(lst[!nested], unlist(lst[nested], recursive = FALSE))
  if (sum(nested)) Recall(res) else return(res)
}

#' Check whether the input is an atomic vector or a data.frame
#' @noRd
is_df_or_vector <- function(x) {
  res <- is.data.frame(x) || is.atomic(x)
  if (!isTRUE(res)) stop("You must pass vector(s) and/or data.frame(s).")
  TRUE
}

is_named <- function(x) {
  nms <- names(x)
  if (is.null(nms)) return(FALSE)
  if (any(names_are_invalid(nms))) return(FALSE)
  TRUE
}

#' A General Vetorised `if()`
#'
#' This function allows you to vectorise multiple [if_else()] statements. It is an R equivalent of the SQL `CASE WHEN`
#' statement. If no cases match, `NA` is returned.
#'
#' @param ... A sequence of two-sided formulas. The left hand side (LHS) determines which values match this case. The
#' right hand side (RHS) provides the replacement value.
#'
#' The LHS must evaluate to a logical vector. The RHS does not need to be logical, but all RHSs must evaluate to the
#' same type of vector.
#'
#' Both LHS and RHS may have the same length of either 1 or n. The value of n must be consistent across all cases. The
#' case of `n == 0` is treated as a variant of `n != 1`.
#'
#' `NULL` inputs are ignored.
#'
#' @return
#' A vector of length 1 or n, matching the length of the logical input or output vectors, with the type (and attributes)
#' of the first RHS. Inconsistent lengths or types will generate an error.
#'
#' @examples
#' x <- 1:50
#' case_when(
#'   x %% 35 == 0 ~ "fizz buzz",
#'   x %% 5 == 0 ~ "fizz",
#'   x %% 7 == 0 ~ "buzz",
#'   TRUE ~ as.character(x)
#' )
#'
#' # Like an if statement, the arguments are evaluated in order, so you must
#' # proceed from the most specific to the most general. This won't work:
#' case_when(
#'   TRUE ~ as.character(x),
#'   x %%  5 == 0 ~ "fizz",
#'   x %%  7 == 0 ~ "buzz",
#'   x %% 35 == 0 ~ "fizz buzz"
#' )
#'
#' # If none of the cases match, NA is used:
#' case_when(
#'   x %%  5 == 0 ~ "fizz",
#'   x %%  7 == 0 ~ "buzz",
#'   x %% 35 == 0 ~ "fizz buzz"
#' )
#'
#' # Note that NA values in the vector x do not get special treatment. If you want
#' # to explicitly handle NA values you can use the `is.na` function:
#' x[2:4] <- NA_real_
#' case_when(
#'   x %% 35 == 0 ~ "fizz buzz",
#'   x %% 5 == 0 ~ "fizz",
#'   x %% 7 == 0 ~ "buzz",
#'   is.na(x) ~ "nope",
#'   TRUE ~ as.character(x)
#' )
#'
#' # All RHS values need to be of the same type. Inconsistent types will throw an error.
#' # This applies also to NA values used in RHS: NA is logical, use
#' # typed values like NA_real_, NA_complex, NA_character_, NA_integer_ as appropriate.
#' case_when(
#'   x %% 35 == 0 ~ NA_character_,
#'   x %% 5 == 0 ~ "fizz",
#'   x %% 7 == 0 ~ "buzz",
#'   TRUE ~ as.character(x)
#' )
#' case_when(
#'   x %% 35 == 0 ~ 35,
#'   x %% 5 == 0 ~ 5,
#'   x %% 7 == 0 ~ 7,
#'   TRUE ~ NA_real_
#' )
#'
#' # case_when() evaluates all RHS expressions, and then constructs its
#' # result by extracting the selected (via the LHS expressions) parts.
#' # In particular NaN are produced in this case:
#' y <- seq(-2, 2, by = .5)
#' case_when(
#'   y >= 0 ~ sqrt(y),
#'   TRUE   ~ y
#' )
#'
#' \dontrun{
#' case_when(
#'   x %% 35 == 0 ~ 35,
#'   x %% 5 == 0 ~ 5,
#'   x %% 7 == 0 ~ 7,
#'   TRUE ~ NA
#' )
#' }
#'
#' # case_when is particularly useful inside mutate when you want to
#' # create a new variable that relies on a complex combination of existing
#' # variables
#' mtcars %>%
#'   mutate(
#'     efficient = case_when(
#'       mpg > 25 ~ TRUE,
#'       TRUE ~ FALSE
#'     )
#'   )
#'
#' @export
case_when <- function(...) {
  fs <- list(...)
  lapply(fs, function(x) if (!inherits(x, "formula")) stop("`case_when()` requires formula inputs."))
  n <- length(fs)
  if (n == 0L) stop("No cases provided.")
  query <- vector("list", n)
  value <- vector("list", n)
  default_env <- parent.frame()
  for (i in seq_len(n)) {
    query[[i]] <- eval(fs[[i]][[2]], envir = default_env)
    value[[i]] <- eval(fs[[i]][[3]], envir = default_env)
    if (!is.logical(query[[i]])) stop(fs[[i]][[2]], " does not return a `logical` vector.")
  }
  m <- validate_case_when_length(query, value, fs)
  out <- value[[1]][rep(NA_integer_, m)]
  replaced <- rep(FALSE, m)
  for (i in seq_len(n)) {
    out <- replace_with(out, query[[i]] & !replaced, value[[i]], NULL)
    replaced <- replaced | (query[[i]] & !is.na(query[[i]]))
  }
  out
}

validate_case_when_length <- function(query, value, fs) {
  lhs_lengths <- lengths(query)
  rhs_lengths <- lengths(value)
  all_lengths <- unique(c(lhs_lengths, rhs_lengths))
  if (length(all_lengths) <= 1L) return(all_lengths[[1L]])
  non_atomic_lengths <- all_lengths[all_lengths != 1L]
  len <- non_atomic_lengths[[1L]]
  if (length(non_atomic_lengths) == 1L) return(len)
  inconsistent_lengths <- non_atomic_lengths[-1L]
  lhs_problems <- lhs_lengths %in% inconsistent_lengths
  rhs_problems <- rhs_lengths %in% inconsistent_lengths
  problems <- lhs_problems | rhs_problems
  if (any(problems)) {
    stop(
      "The following formulas must be length ", len, " or 1, not ",
      paste(inconsistent_lengths, collapse = ", "), ".\n    ",
      paste(fs[problems], collapse = "\n    ")
    )
  }
}

#' Find first non-missing element
#'
#' Given a set of vectors, `coalesce()` finds the first non-missing value at each position. This is inspired by the SQL
#' `COALESCE` function which does the same thing for `NULL`s.
#'
#' @details
#' Currently, `coalesce()` type checking does not take place.
#'
#' @param ... Vectors. Inputs should be recyclable (either be length `1L` or `n`) and coercible to a common type.
#'
#' @seealso
#' [na_if()] to replace specified values to a `NA`.
#'
#' [replace_na()] to replace a `NA` with a value.
#'
#' @examples
#' # Use a single value to replace all missing vectors
#' x <- sample(c(1:5, NA, NA, NA))
#' coalesce(x, 0L)
#'
#' # Or match together a complete vector from missing pieces
#' y <- c(1, 2, NA, NA, 5)
#' z <- c(NA, NA, 3, 4, 5)
#' coalesce(y, z)
#'
#' @export
coalesce <- function(...) {
  if (missing(..1)) stop("At least one argument must be supplied.")

  vectors <- list(...)
  vectors_lens <- unique(lengths(vectors))
  if (length(vectors_lens) > 2L || (length(vectors_lens) == 2L && !1 %in% vectors_lens)) {
    stop("Vectors must all be of length 1 and/or n")
  }
  max_len <- max(vectors_lens)

  len_one <- lengths(vectors) == 1L
  vectors[len_one] <- lapply(vectors[len_one], function(x) rep(x, max_len))

  x <- vectors[[1]]
  vectors <- vectors[-1]

  for (i in seq_along(vectors)) {
    x_miss <- is.na(x)
    x[x_miss] <- vectors[[i]][x_miss]
  }
  x
}

#' Combine the values of each group into one vector
#'
#' Values without attributes are combined directly; `POSIXct`s, with any `Date`s, use `combine_datetimes()`; factors,
#' plain `Date`s and unclassed lists use `combine_columns()`, so they follow the type rules of `pivot_longer()` and
#' incompatible types are an error; data frames and matrices are bound by row; anything else falls back to `rbind()`.
#'
#' @param x A `list` of values, one for each group, none of them `NULL`.
#' @return The combined values.
#' @noRd
combine_values <- function(x) {
  if (is_plain_values(x)) return(unlist(x, recursive = FALSE, use.names = FALSE))
  if (is_datetime_mix(x)) return(combine_datetimes(x))
  if (all(vapply(x, is_simple_column, NA))) return(combine_columns(x))
  if (all(vapply(x, is.data.frame, NA))) return(combine_data_frames(x))
  if (all(vapply(x, is.matrix, NA))) return(do.call(rbind, unname(x)))
  x <- lapply(x, function(v) new_data_frame(list(x = v), NROW(v)))
  .subset2(do.call(rbind, x), 1L)
}

#' Bind data frames by row, for `combine_values()`
#'
#' Data frames such as the results of `across()`, with the same names, automatic row names and columns without
#' attributes, are bound column by column with `unlist()`, which is much faster than `rbind()` when there are many
#' groups and gives the same result. Any other data frames are bound with `rbind()`.
#'
#' @param x A `list` of data frames, one for each group.
#' @return A `data.frame`.
#' @noRd
combine_data_frames <- function(x) {
  x <- unname(x)
  nms <- names(x[[1L]])
  simple <- all(vapply(
    x,
    function(df) identical(class(df), "data.frame") && identical(names(df), nms) && .row_names_info(df) <= 0L,
    NA
  ))
  if (simple) {
    cols <- lapply(seq_along(nms), function(j) lapply(x, .subset2, j))
    # unlist() would also combine types which rbind() does not, e.g. raw and integer, so those are left to rbind()
    simple <- all(vapply(cols, function(vals) {
      types <- plain_types(vals)
      is_one_type(types) && types[[1L]] != "list"
    }, NA))
  }
  if (!simple) {
    res <- do.call(rbind, x)
    # rbind() gives a matrix column empty dimnames, which a matrix result of an expression does not have
    for (j in which(vapply(res, function(col) is.matrix(col) && all(vapply(dimnames(col), is.null, NA)), NA))) {
      dimnames(res[[j]]) <- NULL
    }
    return(res)
  }
  cols <- lapply(cols, unlist, recursive = FALSE, use.names = FALSE)
  names(cols) <- nms
  new_data_frame(cols, sum(vapply(x, .row_names_info, 1L, type = 2L)))
}

#' Find the types of values without attributes
#'
#' @param x A `list` of values.
#' @return `character(n)`. The `typeof()` of each value, or `NA` where the value has attributes.
#' @noRd
plain_types <- function(x) {
  vapply(x, function(v) if (is.null(attributes(v))) typeof(v) else NA_character_, NA_character_)
}

#' Check whether types are all the same, or all logical, integer or double
#'
#' @param types `character()`, as returned by `plain_types()`.
#' @return `logical(1)`. `FALSE` if any type is `NA`.
#' @noRd
is_one_type <- function(types) {
  types <- unique(types)
  !anyNA(types) && (length(types) == 1L || all(types %in% c("logical", "integer", "double")))
}

#' Check whether values can be combined with `unlist()`, for `combine_values()`
#'
#' @param x A `list` of values, one for each group.
#' @return `logical(1)`. `TRUE` if no value has attributes and the values are all atomic vectors or all lists.
#' @noRd
is_plain_values <- function(x) {
  if (!all(lengths(lapply(x, attributes)) == 0L)) return(FALSE)
  is_atomic <- vapply(x, is.atomic, NA)
  all(is_atomic) || !any(is_atomic) && all(vapply(x, is.list, NA))
}

#' Check whether a column can be combined by `combine_columns()` in `combine_values()`
#'
#' @param col A column of a `data.frame`.
#' @return `logical(1)`. `TRUE` for a factor, a plain `Date`, or an atomic vector or unclassed list with no attributes
#' other than names.
#' @noRd
is_simple_column <- function(col) {
  if (is.factor(col)) return(TRUE)
  attrs <- names(attributes(col))
  (is.atomic(col) || (is.list(col) && is.null(attr(col, "class")))) && all(attrs %in% "names") ||
    inherits(col, "Date") && all(attrs %in% "class") && identical(class(col), "Date")
}

#' Check whether values are datetimes, possibly with dates, for `combine_datetimes()`
#'
#' @param x A `list` of values, one for each group.
#' @return `logical(1)`. `TRUE` if at least one value is a `POSIXct` and the others are `POSIXct`, `Date` or logical
#' vectors of only `NA`.
#' @noRd
is_datetime_mix <- function(x) {
  any(vapply(x, inherits, NA, "POSIXct")) &&
    all(vapply(x, function(v) inherits(v, c("Date", "POSIXct")) || is_all_na_logical(v), NA))
}

#' Combine dates and datetimes into one datetime vector
#'
#' The result has the time zone of the first datetime which has one, or the local time zone if none has,
#' and each date is the midnight that starts it in that time zone, so that no datetime loses its time.
#'
#' @param x A `list` of `POSIXct` and `Date` vectors and logical vectors of only `NA`, at least one of them `POSIXct`.
#' @return A `POSIXct` vector.
#' @noRd
combine_datetimes <- function(x) {
  zones <- unlist(lapply(x, function(v) if (inherits(v, "POSIXct")) attr(v, "tzone", exact = TRUE)[1L]))
  zones <- zones[!is.na(zones) & nzchar(zones)]
  tz <- if (length(zones) > 0L) zones[[1L]] else ""
  secs <- lapply(x, function(v) {
    if (inherits(v, "Date")) return(as.numeric(as.POSIXct(format(v), tz = tz)))
    if (is.logical(v)) return(rep(NA_real_, length(v)))
    as.numeric(v)
  })
  structure(unlist(secs, use.names = FALSE), class = c("POSIXct", "POSIXt"), tzone = tz)
}

#' Combine a list of columns into one vector
#'
#' Logical, integer and double columns are combined into the richest of those types,
#' factors into a factor with the union of their levels, factors and characters into a character and columns of the
#' same class keep that class. Columns which are entirely `NA` are compatible with any type. Other combinations are an
#' error. Used by `pivot_longer()`, `pivot_wider()` and, through `combine_values()`, the grouped verbs.
#'
#' @param cols A `list` of vectors, optionally named; the names are used in the error message.
#' @return The combined vector.
#' @noRd
combine_columns <- function(cols) {
  unspecified <- vapply(cols, function(x) is.logical(x) && is.null(attributes(x)) && all(is.na(x)), NA)
  if (all(unspecified)) return(unlist(cols, use.names = FALSE))
  typed <- cols[!unspecified]
  template <- typed[[1L]]
  cols[unspecified] <- lapply(cols[unspecified], function(x) vec_slice(template, rep(NA_integer_, length(x))))

  is_plain <- function(x) is_bare_atomic(x) && is.null(dim(x))
  same_attrs <- function(x) identical(attributes(x)[names(attributes(x)) != "names"], attrs)
  attrs <- attributes(template)
  attrs <- attrs[names(attrs) != "names"]

  if (all(vapply(typed, is_plain, NA))) {
    if (all(vapply(typed, is.character, NA)) || !any(vapply(typed, is.character, NA))) {
      return(unlist(lapply(cols, as.vector), use.names = FALSE))
    }
  } else if (all(vapply(typed, is.factor, NA))) {
    if (all(vapply(typed, same_attrs, NA))) {
      res <- unlist(lapply(cols, as.integer), use.names = FALSE)
      attributes(res) <- attrs
      return(res)
    }
    lvls <- unique(unlist(lapply(typed, levels), use.names = FALSE))
    return(factor(unlist(lapply(cols, as.character), use.names = FALSE), levels = lvls))
  } else if (all(vapply(typed, function(x) is.factor(x) || (is_plain(x) && is.character(x)), NA))) {
    return(unlist(lapply(cols, as.character), use.names = FALSE))
  } else if (all(vapply(typed, function(x) is.list(x) && !is.object(x), NA))) {
    return(unlist(cols, recursive = FALSE, use.names = FALSE))
  } else if (is.atomic(template) && is.null(dim(template)) && all(vapply(typed, same_attrs, NA))) {
    res <- unlist(lapply(cols, unclass), use.names = FALSE)
    attributes(res) <- attrs
    return(res)
  }

  types <- vapply(typed, class_name, NA_character_)
  other <- which(types != types[1L])[1L]
  if (is.na(other)) other <- 2L
  stop(
    "Can't combine `", names(typed)[1L], "` <", types[1L], "> and `", names(typed)[other], "` <", types[other], ">.",
    call. = FALSE
  )
}

#' Cast a vector to the type of a prototype
#'
#' Casts between logical, integer and double when no information is lost,
#' between character and factor, and between objects of the same class. Other casts are an error.
#'
#' @param x The vector to cast.
#' @param to The prototype, e.g. `integer()` or `factor(levels = c("a", "b"))`.
#' @param x_arg `character(1)`. The name of `x`, used in error messages.
#'
#' @noRd
cast_ptype <- function(x, to, x_arg = "x") {
  # Any factor, ordered or not, is cast in the same way, so it is named as a factor
  type_name <- function(y) if (is.factor(y)) "factor" else class_name(y)
  fail <- function(reason = "") {
    stop("Can't convert `", x_arg, "` <", type_name(x), "> to <", type_name(to), ">", reason, ".", call. = FALSE)
  }
  # Vectors which are entirely `NA` can be cast to any type
  if (is.logical(x) && !is.object(x) && all(is.na(x))) return(vec_slice(to, rep(NA_integer_, length(x))))
  if (is.factor(to)) {
    if (!(is.factor(x) || (is_bare_atomic(x) && is.character(x)))) fail()
    x_chr <- as.character(x)
    lvls <- if (length(levels(to)) == 0L) unique(x_chr[!is.na(x_chr)]) else levels(to)
    if (!all(is.na(x_chr) | x_chr %in% lvls)) fail(" due to loss of generality")
    return(structure(match(x_chr, lvls), levels = lvls, class = class(to)))
  }
  if (is.object(to)) {
    if (!identical(class(x), class(to))) fail()
    return(x)
  }
  if (is.character(to)) {
    if (is.factor(x)) return(as.character(x))
    if (!(is_bare_atomic(x) && is.character(x))) fail()
    return(as.vector(x))
  }
  if (is.list(to)) {
    if (!is.list(x) || is.object(x)) fail()
    return(x)
  }
  if (!(is_bare_atomic(x) && (is.logical(x) || is.numeric(x)))) fail()
  res <- as.vector(x, mode = typeof(to))
  lossy <- !is.na(x) & (is.na(res) | res != x)
  if (any(lossy)) fail(" due to loss of precision")
  res
}

#' Is a vector a logical vector of only missing values?
#'
#' Such a vector has no type of its own and can be combined with a vector of any type, taking that type.
#' An empty, classed or matrix logical vector does not count.
#'
#' @param x A vector.
#' @return `logical(1)`.
#' @noRd
is_all_na_logical <- function(x) {
  is.logical(x) && !is.object(x) && is.null(dim(x)) && length(x) > 0L && all(is.na(x))
}

#' Find the kind of a result, for `check_group_types()`
#'
#' Results of the same kind can be combined: logical, integer, double and complex vectors, see `find_type_clash()`;
#' factors and character vectors; `Date`
#' and `POSIXct` vectors; unclassed lists; data frames; or objects of the same class. A matrix or array is of the kind
#' of its base type.
#'
#' @param x A result of an expression for one group.
#' @return `character(1)`, or `""` for a logical vector of only `NA`, which can be combined with any kind.
#' @noRd
result_kind <- function(x) {
  if (is_all_na_logical(x)) return("")
  if (is.data.frame(x)) return("data.frame")
  if (is.factor(x)) return("character")
  if (inherits(x, c("Date", "POSIXct"))) return("datetime")
  if (is.object(x)) return(paste(class(x), collapse = "/"))
  # A matrix is not a kind of its own: a vector of the same base type is combined with it, each element filling a row
  type <- typeof(x)
  if (type %in% c("logical", "integer", "double", "complex")) "number" else type
}

#' Find the first result which cannot be combined with the results of the groups before it
#'
#' The groups are followed in order, and the type of the results so far is given by the earliest group
#' whose result raised it, e.g. from integer to double; a logical vector of only `NA` takes the type of the result that
#' follows it. Durations of different units combine to seconds, but keep the earlier group.
#'
#' @param vals A `list` with the result of the expression for each group.
#' @param kinds `character(n)`. The kind of each result, as given by `result_kind()`.
#' @return `NULL` if every result can be combined, otherwise a `list` with `ref`, the group which gave the type of the
#' results so far, `ref_type`, that type, `g`, the group of the incompatible result, and `type`, its type.
#' @noRd
find_type_clash <- function(vals, kinds) {
  ref <- 1L
  ref_kind <- kinds[[1L]]
  ref_type <- type_label(vals[[1L]])
  for (g in seq_along(vals)[-1L]) {
    if (!nzchar(kinds[[g]])) next
    type <- type_label(vals[[g]])
    if (!nzchar(ref_kind)) {
      ref_kind <- kinds[[g]]
      ref_type <- type
      next
    }
    if (kinds[[g]] != ref_kind || is_complex_logical(ref_type, type)) {
      return(list(ref = ref, ref_type = ref_type, g = g, type = type))
    }
    common <- richer_type(ref_type, type)
    if (common != ref_type) {
      if (!startsWith(common, "duration<")) ref <- g
      ref_type <- common
    }
  }
  NULL
}

# Are two types, as given by `type_label()`, a complex and a logical, which are not combined?
is_complex_logical <- function(a, b) {
  setequal(sub("[[].*", "", c(a, b)), c("complex", "logical"))
}

#' Name the type of a result in an error message
#'
#' Base types are given by `typeof()`, `Date` as `date`, `POSIXct` as `datetime<tz>` and `difftime` as
#' `duration<units>`. A matrix or array adds its dimensions other than the rows, e.g. `integer[,2]`, or
#' `[1d]` if it has one dimension. Other objects are given by their first class.
#'
#' @param x A result of an expression for one group.
#' @return `character(1)`.
#' @noRd
type_label <- function(x) {
  if (is.object(x)) return(object_type_label(x))
  dims <- dim(x)
  if (length(dims) == 1L) return(paste0(typeof(x), "[1d]"))
  if (length(dims) > 1L) return(sprintf("%s[,%s]", typeof(x), paste(dims[-1L], collapse = ",")))
  typeof(x)
}

#' Name the type of a result with a class in an error message, for `type_label()`
#'
#' @param x A result of an expression for one group, with a class.
#' @return `character(1)`.
#' @noRd
object_type_label <- function(x) {
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXct")) {
    tz <- attr(x, "tzone", exact = TRUE)[1L]
    return(sprintf("datetime<%s>", if (is.null(tz) || is.na(tz) || !nzchar(tz)) "local" else tz))
  }
  if (inherits(x, "difftime")) return(sprintf("duration<%s>", attr(x, "units", exact = TRUE)))
  class(x)[1L]
}

#' Find the type of two combined results of the same kind
#'
#' @param a,b `character(1)`. The types of the results, as given by `type_label()`.
#' @return `character(1)`. The type of the combined results.
#' @noRd
richer_type <- function(a, b) {
  # A matrix combined with a vector keeps its dimensions, e.g. an integer matrix and a double give `double[,2]`
  dims <- sub("^[^[]*", "", c(a, b))
  dims <- c(dims[nzchar(dims)], "")[[1L]]
  a <- sub("[[].*", "", a)
  b <- sub("[[].*", "", b)
  numbers <- c("logical", "integer", "double", "complex")
  type <- if (a %in% numbers && b %in% numbers) {
    numbers[max(match(c(a, b), numbers))]
  } else if (startsWith(a, "duration<") && a != b) {
    # Durations of different units are combined in seconds
    "duration<secs>"
  } else if (b == "character" || a == "date") {
    # A factor combined with a character vector gives a character vector, and a date combined with a datetime a
    # datetime
    b
  } else {
    a
  }
  paste0(type, dims)
}

#' Name the type of a vector in the errors of `cast_ptype()` and `combine_columns()`
#' @param x A vector.
#' @return `character(1)`. The first class of `x`, or its base type if it has no class.
#' @noRd
class_name <- function(x) {
  if (is.object(x)) class(x)[1L] else typeof(x)
}

#' Check whether a vector is atomic and has no class
#' @param x A vector.
#' @return `logical(1)`.
#' @noRd
is_bare_atomic <- function(x) {
  is.atomic(x) && !is.object(x)
}

context <- new.env()

# Data
# A verb sets the data of the context with `setup()` and removes it with `clean()` when it exits. The data and column of
# any outer verb are kept and restored by `clean()`, so that a verb can be used inside the expressions of another.
#
# Verbs which evaluate through `eval_groups()` also set, for `across()`:
# * `mask`, the data mask of the group being evaluated;
# * `across_setups`, the setups of the `across()` calls of the expression being evaluated, so that the columns are
#   selected once for each expression rather than once for each group;
# * `full_data`, a function which gives the full columns of the data, for `where()`.
context$setup <- function(.data) {
  context$outer <- list(
    data = get0(".data", envir = context, inherits = FALSE),
    cur_column = context$cur_column,
    mask = context$mask,
    across_setups = context$across_setups,
    full_data = context$full_data,
    outer = context$outer
  )
  context$.data <- .data
  context$mask <- NULL
  context$across_setups <- NULL
  context$full_data <- NULL
}
context$get_data <- function() context$.data
context$get_columns <- function(cols) context$.data[, cols, drop = FALSE]
context$cur_column <- NULL
context$mask <- NULL
context$across_setups <- NULL
context$full_data <- NULL
context$get_nrow <- function() nrow(context$.data)
context$get_colnames <- function() colnames(context$.data)
context$is_grouped <- function() has_groups(context$.data)
context$as_env <- function() {
  if (any(is_nested(context$.data))) {
    lapply(as.list(context$.data), function(x) if (is.data.frame(x[[1]])) x[[1]] else x)
  } else {
    context$.data
  }
}
context$clean <- function() {
  outer <- context$outer
  context$outer <- outer$outer
  if (is.null(outer$data)) rm(list = ".data", envir = context) else context$.data <- outer$data
  context$cur_column <- outer$cur_column
  context$mask <- outer$mask
  context$across_setups <- outer$across_setups
  context$full_data <- outer$full_data
}

#' Context dependent expressions
#'
#' @description
#' These functions return information about the "current" group or "current" variable, so only work inside specific
#' contexts like [summarise()] and [mutate()].
#'
#' @section `data.table`:
#' If you're familiar with `data.table`:
#'
#' * `cur_data()` <-> `.SD`
#' * `cur_group_id()` <-> `.GRP`
#' * `cur_group()` <-> `.BY`
#' * `cur_group_rows()` <-> `.I`
#'
#' @examples
#' df <- data.frame(
#'   g = sample(rep(letters[1:3], 1:3)),
#'   x = runif(6),
#'   y = runif(6),
#'   stringsAsFactors = FALSE
#' )
#' gf <- df %>% group_by(g)
#'
#' gf %>% summarise(n = n())
#'
#' gf %>% mutate(id = cur_group_id())
#' gf %>% summarise(row = cur_group_rows())
#' gf %>% summarise(data = list(cur_group()))
#' gf %>% summarise(data = list(cur_data()))
#' gf %>% summarise(data = list(cur_data_all()))
#'
#' gf %>% mutate(across(everything(), ~ paste(cur_column(), round(.x, 2))))
#'
#' @seealso
#' See [group_data()] for equivalent functions that return values for all groups.
#'
#' @name context
NULL

#' @description
#' * `n()` gives the number of observations in the current group.
#' @rdname context
#' @export
n <- function() {
  check_context("`n()`", context$.data)
  context$get_nrow()
}

#' @description
#' * `cur_data()` gives the current data for the current group (excluding grouping variables).
#' @rdname context
#' @export
cur_data <- function() {
  check_context("`cur_data()`", context$.data)
  data <- context$get_data()
  res <- data[, !(colnames(data) %in% group_vars(data)), drop = FALSE]
  attr(res, "group_id") <- NULL
  res
}

#' @description
#' * `cur_data_all()` gives the current data for the current group (including grouping variables).
#' @rdname context
#' @export
cur_data_all <- function() {
  check_context("`cur_data_all()`", context$.data)
  res <- ungroup(context$get_data())
  attr(res, "group_id") <- NULL
  res
}

#' @description
#' * `cur_group()` gives the group keys, a single row `data.frame` containing a column for each grouping variable and
#'   its value.
#' @rdname context
#' @export
cur_group <- function() {
  check_context("`cur_group()`", context$.data)
  data <- context$get_data()
  id <- attr(data, "group_id", exact = TRUE)
  # An empty group has no rows to take the keys from
  res <- if (!is.null(id) && !is.na(id)) {
    get_group_details(data)[id, group_vars(data), drop = FALSE]
  } else {
    data[1L, group_vars(data), drop = FALSE]
  }
  rownames(res) <- NULL
  res
}

#' @description
#' * `cur_group_id()` gives a unique numeric identifier for the current group.
#' @rdname context
#' @export
cur_group_id <- function() {
  check_context("`cur_group_id()`", context$.data)
  data <- context$get_data()
  if (!has_groups(data)) return(1L)
  id <- attr(data, "group_id", exact = TRUE)
  if (!is.null(id) && !is.na(id)) return(id)
  res <- data[1L, group_vars(data), drop = FALSE]
  details <- get_group_details(data)
  details[, ".group_id"] <- seq_len(nrow(details))
  res <- suppressMessages(semi_join(details, res))
  res[, ".group_id"]
}

#' @description
#' * `cur_group_rows()` gives the rows the groups appear in the data.
#' @rdname context
#' @export
cur_group_rows <- function() {
  check_context("`cur_group_rows()`", context$.data)
  data <- context$get_data()
  if (!has_groups(data)) return(seq_len(nrow(data)))
  id <- attr(data, "group_id", exact = TRUE)
  if (!is.null(id) && !is.na(id)) return(get_group_details(data)[[".rows"]][[id]])
  res <- data[1L, group_vars(data), drop = FALSE]
  res <- suppressMessages(semi_join(get_group_details(data), res))
  unlist(res[, ".rows"])
}

#' @description
#' * `cur_column()` gives the name of the current column (in [across()] only).
#' @rdname context
#' @export
cur_column <- function() {
  check_context("`cur_column()`", context$cur_column, "`across`")
  context$cur_column
}

## -- Helpers ----------------------------------------------------------------------------------------------------------

check_context <- function(fn, context, name = NULL) {
  if (is.null(context)) {
    stop(fn, " must only be used inside ", if (is.null(name)) "poorman verbs" else name)
  }
}

#' Count observations by group
#'
#' `count()` lets you quickly count the unique values of one or more variables:
#' `df %>% count(a, b)` is roughly equivalent to
#' `df %>% group_by(a, b) %>% summarise(n = n())`.
#' `count()` is paired with `tally()`, a lower-level helper that is equivalent to `df %>% summarise(n = n())`. Supply
#' `wt` to perform weighted counts, switching the summary from from `n = n()` to `n = sum(wt)`.
#' `add_count()` and `add_tally()` are equivalent to `count()` and `tally()` but use `mutate()` instead of `summarise()`
#' so that they add a new column with group-wise counts.
#'
#' @param x A `data.frame`.
#' @param ... Variables to group by.
#' @param wt Frequency weights. If `NULL`, the default, the rows of each group are counted. Otherwise, the weighted
#' count of each group is the sum of the (non-missing) values of `wt`, which may be a column or an expression of
#' columns and variables of the calling environment, e.g. `wt = price * k`. A column named `n` is not used as a
#' weight unless it is given as `wt`.
#' @param sort `logical(1)`. If `TRUE`, will show the largest groups at the top.
#' @param name `character(1)`. The name of the new column in the output. If omitted, it will default to `n`. If `n`
#' would clash with a column that the output keeps, i.e. a grouping variable for `count()` and `tally()` or any column
#' of the input for `add_count()` and `add_tally()`, `n` is repeated until the name is unique (`nn`, `nnn`, ...) and a
#' message gives the name used. A column `n` that is not kept, e.g. a column summarised away by `count()`, does not
#' clash, and the count is stored in `n`. An explicit `name` is used as given and replaces any column of that name.
#'
#' @examples
#' # count() is a convenient way to get a sense of the distribution of
#' # values in a dataset
#' mtcars %>% count(cyl)
#' mtcars %>% count(cyl, sort = TRUE)
#' mtcars %>% count(cyl, am, sort = TRUE)
#' # Note that if the data are already grouped, count() adds an additional grouping variable
#' # which is removed afterwards
#' mtcars %>% group_by(gear) %>% count(cyl)
#'
#' # tally() is a lower-level function that assumes you've done the grouping
#' mtcars %>% tally()
#' mtcars %>% group_by(cyl) %>% tally()
#'
#' # both count() and tally() have add_ variants that work like mutate() instead of summarise
#' mtcars %>% add_count(cyl, wt = am)
#' mtcars %>% add_tally(wt = am)
#'
#' @return A `data.frame`. `count()` and `add_count()` have the same groups as the input.
#'
#' @importFrom stats setNames
#'
#' @export
count <- function(x, ..., wt = NULL, sort = FALSE, name = NULL) {
  groups <- group_vars(x)
  drop <- group_by_drop_default(x)
  env <- parent.frame()
  if (!missing(...)) x <- group_by_caller(x, ..., .add = TRUE, .env = env)
  # `wt` is passed on unevaluated and `tally()` is called from the caller's environment, so `tally()` finds the
  # variables of `wt` where `count()` would
  res <- do.call(tally, list(x, substitute(wt), sort, name), envir = env)
  restore_groups(res, groups, drop)
}

#' @rdname count
#' @export
tally <- function(x, wt = NULL, sort = FALSE, name = NULL) {
  # the summary keeps only the grouping variables, so only these can clash with the default name
  name <- check_name(name, group_vars(x))
  n <- count_expr(substitute(wt))
  old <- options(poorman.summarise.inform = FALSE)
  on.exit(options(old), add = TRUE)
  res <- do.call(summarise, setNames(list(x, n), c(".data", name)), envir = parent.frame())
  if (isTRUE(sort)) res <- do.call(arrange, list(res, call("desc", as.name(name))))
  rownames(res) <- NULL
  res
}

#' @export
#' @rdname count
add_count <- function(x, ..., wt = NULL, sort = FALSE, name = NULL) {
  env <- parent.frame()
  wt <- substitute(wt)
  if (missing(...)) return(do.call(add_tally, list(x, wt, sort, name), envir = env))
  groups <- group_vars(x)
  drop <- group_by_drop_default(x)
  x <- group_by_caller(x, ..., .add = TRUE, .env = env)
  res <- do.call(add_tally, list(x, wt, sort, name), envir = env)
  restore_groups(res, groups, drop)
}

#' @export
#' @rdname count
add_tally <- function(x, wt = NULL, sort = FALSE, name = NULL) {
  # `mutate()` keeps every column. `add_count()` checks the name here, after grouping, so that a grouping variable it
  # creates, e.g. `n = cyl`, is seen
  name <- check_name(name, colnames(x))
  n <- count_expr(substitute(wt))
  res <- do.call(mutate, setNames(list(x, n), c(".data", name)), envir = parent.frame())

  if (isTRUE(sort)) {
    do.call(arrange, list(res, call("desc", as.name(name))))
  } else {
    res
  }
}

#' Build the expression which counts the rows of a group
#'
#' The expression is evaluated by `summarise()` or `mutate()` in the environment of the user, where `n` and `sum` may
#' be undefined, e.g. when poorman is not attached, or may be other objects. So the functions themselves are put in
#' the call, rather than their names.
#'
#' @param wt The unevaluated `wt` argument of the verb: `NULL` to count rows, or an expression of the weights.
#' @return A `call`, `n()` or `sum(<wt>, na.rm = TRUE)`.
#' @noRd
count_expr <- function(wt) {
  if (identical(wt, quote(n()))) {
    warning("`wt = n()` is deprecated\ni You can now omit the `wt` argument", call. = FALSE)
    wt <- NULL
  }
  if (is.null(wt)) as.call(list(n)) else as.call(list(sum, wt, na.rm = TRUE))
}

#' Restore the groups of the input of a counting verb
#'
#' `count()` and `add_count()` group by their `...` only to count, so their result has the groups of their input. The
#' groups are rebuilt from scratch, as the result may still carry the groups added for counting.
#'
#' @param res A `data.frame`, the result of the count.
#' @param groups A `character` vector of the grouping variables of the input.
#' @param drop `logical(1)`. The `.drop` setting of the input, as from `group_by_drop_default()`.
#' @return `res`, grouped by `groups` with `.drop = drop`, or ungrouped when `groups` is empty.
#' @noRd
restore_groups <- function(res, groups, drop) {
  res <- ungroup(res)
  if (length(groups) > 0L) res <- do.call(group_by, c(list(res), lapply(groups, as.name), list(.drop = drop)))
  res
}

#' Choose the name of the count column
#'
#' An explicit `name` is used as given, even when it replaces a column. The default `n` is extended with further `n`s
#' until it is not one of `vars`, the columns the result keeps, and the user is told which name was used.
#'
#' @param name The `name` argument of the verb: `NULL` or a single string.
#' @param vars A `character` vector of the columns of the input that the result keeps.
#' @return `character(1)`, the name of the count column.
#' @noRd
check_name <- function(name, vars) {
  if (is.null(name)) {
    name <- "n"
    while (name %in% vars) name <- paste0(name, "n")
    if (name != "n") {
      message(
        "Storing counts in `", name, "`, as `n` already present in input\n",
        "i Use `name = \"new_name\"` to pick a new name."
      )
    }
    return(name)
  }

  if (!is.character(name) || length(name) != 1L) {
    stop("`name` must be a single string")
  }

  name
}

#' Cumulative versions of any, all, and mean
#'
#' {poorman} provides `cumall()`, `cumany()`, and `cummean()` to complete R's set of cumulative functions.
#'
#' @section Cumulative logical functions:
#'
#' These are particularly useful in conjunction with `filter()`:
#'
#' * `cumall(x)`: all cases until the first `FALSE`.
#' * `cumall(!x)`: all cases until the first `TRUE`.
#' * `cumany(x)`: all cases after the first `TRUE`.
#' * `cumany(!x)`: all cases after the first `FALSE`.
#'
#' @param x For `cumall()` and `cumany()`, a logical vector; for `cummean()` an integer or numeric vector.
#'
#' @return A vector the same length as `x`.
#'
#' @examples
#' # `cummean()` returns a numeric/integer vector of the same length
#' # as the input vector.
#' x <- c(1, 3, 5, 2, 2)
#' cummean(x)
#' cumsum(x) / seq_along(x)
#'
#' # `cumall()` and `cumany()` return logicals
#' cumall(x < 5)
#' cumany(x == 3)
#'
#' # `cumall()` vs. `cumany()`
#' df <- data.frame(
#'   date = as.Date("2020-01-01") + 0:6,
#'   balance = c(100, 50, 25, -25, -50, 30, 120)
#' )
#' # all rows after first overdraft
#' df %>% filter(cumany(balance < 0))
#' # all rows until first overdraft
#' df %>% filter(cumall(!(balance < 0)))
#'
#' @export
cummean <- function(x) {
  res <- vector(mode = "numeric", length = length(x))
  for (i in seq_along(x)) {
    res[[i]] <- mean(x[seq(from = 1, to = i, by = 1)])
  }
  res
}

#' @rdname cummean
#' @export
cumany <- function(x) {
  x <- as.logical(x)
  res <- vector(mode = "logical", length = length(x))
  for (i in seq_along(x)) {
    res[[i]] <- any(x[seq(from = 1, to = i, by = 1)] == TRUE)
  }
  res
}

#' @rdname cummean
#' @export
cumall <- function(x) {
  if (any(!is.logical(x))) return(rep(NA, length(x)))
  res <- vector(mode = "logical", length = length(x))
  for (i in seq_along(x)) {
    res[[i]] <- all(x[seq(from = 1, to = i, by = 1)] == TRUE)
  }
  res
}

#' Descending order
#'
#' Transform a vector into a format that will be sorted in descending order. This is useful within [arrange()].
#'
#' @param x A vector to transform.
#'
#' @examples
#' desc(1:10)
#' desc(factor(letters))
#'
#' first_day <- seq(as.Date("1910/1/1"), as.Date("1920/1/1"), "years")
#' desc(first_day)
#'
#' mtcars %>% arrange(desc(mpg))
#'
#' @return
#' A vector of the same length as `x`.
#'
#' @export
desc <- function(x) -xtfrm(x)

#' Subset distinct/unique rows
#'
#' Select only distinct/unique rows from a `data.frame`.
#'
#' @param .data A `data.frame`.
#' @param ... Optional variables to use when determining uniqueness. If there are multiple rows for a given combination
#' of inputs, only the first row will be preserved. If omitted, will use all variables.
#' @param .keep_all `logical(1)`. If `TRUE`, keep all variables in `.data`. If a combination of `...` is not distinct,
#' this keeps the first row of values.
#'
#' @examples
#' df <- data.frame(
#'   x = sample(10, 100, rep = TRUE),
#'   y = sample(10, 100, rep = TRUE)
#' )
#' nrow(df)
#' nrow(distinct(df))
#' nrow(distinct(df, x, y))
#'
#' distinct(df, x)
#' distinct(df, y)
#'
#' # You can choose to keep all other variables as well
#' distinct(df, x, .keep_all = TRUE)
#' distinct(df, y, .keep_all = TRUE)
#'
#' # You can also use distinct on computed variables
#' distinct(df, diff = abs(x - y))
#'
#' # The same behaviour applies for grouped data frames,
#' # except that the grouping variables are always included
#' df <- data.frame(
#'   g = c(1, 1, 2, 2),
#'   x = c(1, 1, 2, 1)
#' ) %>% group_by(g)
#' df %>% distinct(x)
#'
#' @return
#' A `data.frame` with the following properties:
#'
#' * Rows are a subset of the input but appear in the same order.
#' * Columns are not modified if `...` is empty or `.keep_all` is `TRUE`. Otherwise, `distinct()` first calls `mutate()`
#'   to create new columns.
#' * Groups are not modified.
#' * `data.frame` attributes are preserved.
#'
#' @export
distinct <- function(.data, ..., .keep_all = FALSE) {
  UseMethod("distinct")
}

#' @export
distinct.data.frame <- function(.data, ..., .keep_all = FALSE) {
  if (ncol(.data) == 0L) return(.data[1, ])
  dots <- dotdotdot(..., .env = parent.frame())
  mut <- mutate_df(.data, dots, parent.frame())
  data <- mut$data
  cols <- if (length(dots) == 0L) names(data) else intersect(names(data), c(group_vars(.data), mut$new_cols))
  keep <- which(!distinct_duplicated(.subset(data, cols), nrow(data)))
  if (!isTRUE(.keep_all)) data <- data[, cols, drop = FALSE]
  res <- subset_rows(data, keep)
  if (is.numeric(attr(.data, "row.names"))) attr(res, "row.names") <- .set_row_names(length(keep))
  if (has_groups(.data)) res <- groups_set(res, group_vars(.data), group_by_drop_default(.data))
  res
}

#' Find the rows which repeat an earlier row
#'
#' @param cols A `list` of the columns which decide whether rows are distinct.
#' @param n `integer(1)`. The number of rows.
#' @return `logical(n)`. `TRUE` for each row whose values in `cols` are those of an earlier row.
#' @noRd
distinct_duplicated <- function(cols, n) {
  # `group_ids()` is faster but only handles vectors whose values it can compare
  simple <- vapply(cols, function(col) is.atomic(col) && is.null(dim(col)), NA)
  if (all(simple)) return(duplicated(group_ids(cols, n)))
  duplicated(new_data_frame(cols, n))
}

#' Capture unevaluated dots
#'
#' Gather the unevaluated dots into a list, storing them as is. An argument written `name := value` is stored as
#' `value`, named `name`.
#'
#' @param ... Arguments to be stored in the list.
#' @param .impute_names `logical(1)`. Whether to fill any missing names of the list with the automatic names of
#' `auto_label()`.
#' @param .env `environment`. The environment from which `gluestick()` templates on the left of `:=` are filled in,
#' i.e. the environment of the user calling the verb.
#'
#' @noRd
dotdotdot <- function(..., .impute_names = FALSE, .env = parent.frame(2L)) {
  dots <- name_colon_equals(eval(substitute(alist(...))), .env)
  if (isTRUE(.impute_names) && length(dots) > 0L) names(dots) <- expression_labels(dots, .env)$labels
  dots
}

#' Name the arguments written with `:=`
#'
#' `name := value` is another way to write `name = value`, which also allows a name which is not known in advance.
#' The name on the left is either a symbol, taken as it is, or a string, which is a `gluestick()` template filled in
#' from `env`, e.g. `"{var}_mean" := mean(x)`.
#'
#' @param dots A `list` of unevaluated expressions.
#' @param env An `environment` from which to fill in `gluestick()` templates.
#' @return `dots`, with each `:=` call replaced by its right side and named after its left side.
#' @noRd
name_colon_equals <- function(dots, env) {
  is_colon_equals <- vapply(dots, function(x) is.call(x) && identical(x[[1L]], as.name(":=")), NA)
  if (!any(is_colon_equals)) return(dots)
  dot_names <- names(dots)
  if (is.null(dot_names)) dot_names <- character(length(dots))
  for (i in which(is_colon_equals)) {
    if (nzchar(dot_names[i])) stop("Can't supply both `=` and `:=`", call. = FALSE)
    lhs <- dots[[i]][[2L]]
    dot_names[i] <- if (is.symbol(lhs)) {
      as.character(lhs)
    } else if (is.character(lhs) && length(lhs) == 1L) {
      gluestick(lhs, src = env)
    } else {
      stop("The LHS of `:=` must be a string or a symbol.", call. = FALSE)
    }
    dots[i] <- list(dots[[i]][[3L]])
  }
  names(dots) <- dot_names
  dots
}

#' Capture unevaluated dots
#'
#' Gather the unevaluated dots into a list, storing them as characters.
#'
#' @param ... Arguments to be stored in the list.
#'
#' @noRd
deparse_dots <- function(...) {
  vapply(substitute(...()), deparse, NA_character_)
}

#' Capture variable
#'
#' Deparse a variable's value
#'
#' @param var An R object.
#' @param frame An `environment` in which `var` should be evaluated.
#'
#' @noRd
deparse_var <- function(var, frame = parent.frame()) {
  sub_var <- eval(substitute(substitute(var)), frame)
  if (is.symbol(sub_var)) var <- as.character(sub_var)
  var
}

#' Name the expressions given to a verb
#'
#' @param dots A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @return A `list` with `labels`, the name of each expression, and `unnamed`, whether the name was made automatically
#' by `auto_label()`.
#' @noRd
expression_labels <- function(dots, env) {
  dot_names <- names(dots)
  if (is.null(dot_names)) dot_names <- character(length(dots))
  unnamed <- !nzchar(dot_names)
  labels <- dot_names
  labels[unnamed] <- vapply(dots[unnamed], auto_label, NA_character_, env = env)
  list(labels = labels, unnamed = unnamed)
}

#' Evaluate expressions for each group
#'
#' This is the engine of the grouped verbs. Each column of `.data` is split by group once, rather than splitting
#' `.data` into a `data.frame` per group. Each group gets its own data mask, an environment holding the columns of the
#' group whose parent is `env`, the caller's environment, so that local variables are found and the variables of this
#' function never are. Each expression is evaluated for every group before the next expression, and each
#' result is available to the expressions that follow it, both as a variable and through `.data`, `across()` and the
#' other context functions. Empty groups are evaluated too, and data with no groups is evaluated once, on the empty
#' data, so that the type of each result is known.
#'
#' @param .data A `data.frame`.
#' @param dots A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @param size_rule The rule which the sizes of the results must follow: `group_size_rule`, where each result has the
#' size of its group or size one, as in `mutate()`, or `common_size_rule`, where the results of a group which are not
#' of size one have the same size, as in `summarise()`.
#' @param drop_null `logical(1)`. Does a `NULL` result remove the variable of that name, as in `mutate()`? If not, it is
#' ignored, as in `summarise()`.
#' @param transform A `function(value, size, group, details)` which is given each result as soon as it is evaluated and
#' returns the value to keep in its place, or `NULL` to keep each result as it is. It is given the size of the group,
#' its position `group` in `details` (`NULL` if `.data` is not grouped or has no groups) and `details`, for error
#' messages.
#' @return A `list` with:
#' * `rows`, the rows of each group that was evaluated;
#' * `details`, the grouping structure of `.data` (`NULL` if it is not grouped) and `groups`, the grouping columns;
#' * `empty`, whether `.data` has no groups and was evaluated once on its empty data;
#' * `numbered`, whether `.data` has groups, so that a group can be named by its position in `details`;
#' * `exprs`, the expressions, `labels`, the name of each, and `unnamed`, whether the name was made automatically;
#' * `values`, a `list` with an element for each expression, itself a `list` with the result for each group (`NULL`
#'   results are kept as `NULL`);
#' * `sizes`, the size of the results of each group: the size of its results which are not of size one, or one.
#' @noRd
eval_groups <- function(.data, dots, env, size_rule, drop_null = FALSE, transform = NULL) {
  layout <- group_layout(.data)
  # Grouped data with no groups is evaluated once, as a single empty group, so that the type of each result is known
  if (layout$empty) layout$rows <- list(integer())
  labels <- expression_labels(dots, env)
  # The columns that `.data` holds, in order: those of `.data`, followed by the results of the expressions
  seen <- new.env(hash = FALSE, parent = emptyenv())
  seen$col_names <- names(.data)
  # The columns made by the expressions, and the size of the results of each group so far
  seen$results <- character()
  masks <- group_masks(.data, layout, env, seen)

  context$setup(.data)
  on.exit(context$clean(), add = TRUE)

  values <- vector(mode = "list", length = length(dots))
  sizes <- size_rule$start(layout$rows)
  seen$sizes <- sizes$sizes
  for (i in seq_along(dots)) {
    # The columns made by earlier expressions are fixed while this one is evaluated, so the reader keeps those it builds
    context$full_data <- full_data_reader(.data, masks, layout, seen, size_rule$aligned)
    dot <- list(expr = dots[[i]], position = i, label = labels$labels[[i]], unnamed = labels$unnamed[[i]])
    vals <- eval_expression(dot, masks, layout, seen, drop_null, transform)
    sizes <- size_rule$check(sizes, vals, dot, layout)
    seen$sizes <- sizes$sizes
    values[[i]] <- vals
  }

  list(
    rows = layout$rows, details = layout$details, groups = layout$groups, empty = layout$empty,
    numbered = layout$numbered, exprs = dots, labels = labels$labels, unnamed = labels$unnamed, values = values,
    sizes = sizes$sizes
  )
}

#' Build the data mask of each group
#'
#' Most expressions never look at `.data`, so each mask holds it as an active binding which builds it from the mask
#' when it is used. As poorman has no `rowwise()`, a list column holding a single data.frame, such as the nested data of
#' a group made by `nest_by()`, is seen as that data.frame.
#'
#' @param .data A `data.frame`.
#' @param layout The groups of `.data`, as returned by `group_layout()`.
#' @param env An `environment`, the parent of each mask.
#' @param seen An `environment` whose `col_names` are the columns, in order, that `.data` holds. The evaluation adds the
#' results of the expressions to it.
#' @return A `list` with an `environment` for each group.
#' @noRd
group_masks <- function(.data, layout, env, seen) {
  chunks <- if (layout$grouped) split_columns(.data, layout$rows) else lapply(.data, list)
  mask_attrs <- mask_attributes(.data, layout)
  list_cols <- which(vapply(.data, function(col) is.list(col) && !is.data.frame(col), NA))
  lapply(seq_along(layout$rows), function(g) {
    cols <- lapply(chunks, .subset2, g)
    for (j in list_cols) {
      if (length(cols[[j]]) == 1L && is.data.frame(cols[[j]][[1L]])) cols[[j]] <- cols[[j]][[1L]]
    }
    mask <- list2env(cols, envir = new.env(hash = FALSE, parent = env))
    makeActiveBinding(".data", function() {
      res <- mget(seen$col_names, envir = mask, inherits = FALSE, ifnotfound = list(NULL))
      res <- res[!vapply(res, is.null, NA)]
      attributes(res) <- c(list(names = names(res)), mask_attrs(g))
      res
    }, mask)
    mask
  })
}

#' Build the attributes of the data each group sees as `.data`
#'
#' @param .data A `data.frame`.
#' @param layout The groups of `.data`, as returned by `group_layout()`.
#' @return A `function(g)` which gives the attributes, other than its names, of the data of group `g` as seen through
#' `.data` and the context functions.
#' @noRd
mask_attributes <- function(.data, layout) {
  if (!layout$grouped) {
    attrs <- attributes(.data)
    attrs[["names"]] <- NULL
    return(function(g) attrs)
  }
  rows <- layout$rows
  details <- layout$details
  empty <- layout$empty
  auto_row_names <- .row_names_info(.data) < 0L
  function(g) {
    list(
      class = "data.frame",
      row.names = if (auto_row_names) as.integer(rows[[g]]) else attr(.data, "row.names")[rows[[g]]],
      groups = details,
      group_id = if (empty) NA_integer_ else g
    )
  }
}

#' Evaluate one expression for each group
#'
#' Each result is stored in the mask of its group, so that the expressions which follow can use it.
#'
#' @param dot A `list` describing the expression: `expr`, the unevaluated expression, `position`, its position in the
#' `dots`, `label`, its name, and `unnamed`, whether the name was made automatically.
#' @param masks A `list` of the data mask of each group, as returned by `group_masks()`.
#' @param layout The groups, as returned by `group_layout()`.
#' @param seen An `environment` whose `col_names` are the columns that `.data` holds, updated with the result.
#' @param drop_null,transform As in `eval_groups()`.
#' @return A `list` with the result for each group.
#' @noRd
eval_expression <- function(dot, masks, layout, seen, drop_null, transform) {
  rows <- layout$rows
  details <- layout$details
  numbered <- layout$numbered
  expr <- dot$expr
  label <- dot$label
  # An unnamed data frame result, e.g. from `across()`, gives its columns rather than a column of its own
  spread <- dot$unnamed
  vals <- vector(mode = "list", length = length(masks))
  # Each `across()` call of the expression selects its columns in the first group it is evaluated in and keeps them for
  # the other groups
  context$across_setups <- list()
  for (g in seq_along(masks)) {
    mask <- masks[[g]]
    context$mask <- mask
    # The data of the context functions is a promise, so that it is only built if one of them uses it. It reads the
    # `.data` of `mask` when it is forced, which can only happen while this group is evaluated
    delayedAssign(".data", get(".data", envir = mask, inherits = FALSE), eval.env = environment(), assign.env = context)
    value <- eval(expr, mask)
    if (!is.null(transform)) value <- transform(value, length(rows[[g]]), if (numbered) g, details)
    if (is.null(value)) {
      if (drop_null && exists(label, envir = mask, inherits = FALSE)) rm(list = label, envir = mask)
      next
    }
    vals[g] <- list(value)
    if (spread && is.data.frame(value)) {
      list2env(value, envir = mask)
    } else {
      assign(label, value, envir = mask)
    }
  }
  track_result(seen, vals, dot, drop_null)
  vals
}

#' Add the result of an expression to the columns that `.data` holds
#'
#' @param seen An `environment` whose `col_names` are the columns that `.data` holds.
#' @param vals A `list` with the result of the expression for each group.
#' @param dot A `list` describing the expression, as given to `eval_expression()`.
#' @param drop_null `logical(1)`. Does a `NULL` result remove the variable of that name?
#' @return `NULL`, invisibly; `seen` is updated in place.
#' @noRd
track_result <- function(seen, vals, dot, drop_null) {
  # The columns of a data frame result are spread into the masks, so `.data` holds them. They are added once all of
  # the groups are evaluated: until then, a group only holds the columns of its own result
  is_df <- vapply(vals, is.data.frame, NA)
  if (dot$unnamed && any(is_df)) {
    seen$col_names <- union(seen$col_names, unlist(lapply(vals[is_df], names), use.names = FALSE))
  }
  if (drop_null && all(vapply(vals, is.null, NA))) {
    seen$col_names <- setdiff(seen$col_names, dot$label)
  } else if (!dot$unnamed || !all(is_df)) {
    seen$col_names <- union(seen$col_names, dot$label)
    seen$results <- union(seen$results, dot$label)
  } else {
    seen$results <- union(seen$results, unlist(lapply(vals, names), use.names = FALSE))
  }
  invisible()
}

#' Build the full columns of the data that the expressions see
#'
#' `where()` in `across()` applies its predicate to each full column, rather than to the rows of one group.
#' The columns of `.data` are already whole; a column made by an earlier expression is only built, by combining the
#' results of the groups, when it is asked for.
#'
#' @param .data,layout As in `eval_expression()`.
#' @param masks A `list` of the data mask of each group, as returned by `group_masks()`.
#' @param seen An `environment` with `col_names`, the columns that the expressions see, `results`, the columns made by
#' the expressions, and `sizes`, the size of the results of each group so far.
#' @param aligned `logical(1)`. Do the results of a group line up with its rows, as in `mutate()`? If so, a column made
#' by an expression is put in the order of the rows of `.data`; otherwise its results are in the order of the groups.
#' @return A `function(names)` which gives a `list` of the full columns called `names`.
#' @noRd
full_data_reader <- function(.data, masks, layout, seen, aligned) {
  # A call to `across()` made from a function selects its columns in every group, so a column made by an earlier
  # expression is only combined once
  built <- new.env(hash = TRUE, parent = emptyenv())
  # The order of the rows is found when the first column is built, as most expressions build none
  order <- NULL
  ordered <- FALSE
  build <- function(name) {
    vals <- lapply(masks, function(mask) get0(name, envir = mask, inherits = FALSE))
    sizes <- seen$sizes
    recycle <- which(vapply(vals, NROW, 1L) == 1L & sizes != 1L)
    vals[recycle] <- lapply(recycle, function(g) vec_slice(vals[[g]], rep(1L, sizes[[g]])))
    col <- if (length(vals) == 1L) vals[[1L]] else combine_values(vals)
    if (!aligned) return(col)
    if (!ordered) {
      order <<- ungroup_order(layout$rows, .row_names_info(.data, 2L))
      ordered <<- TRUE
    }
    if (is.null(order)) col else vec_slice(col, order)
  }
  function(names) {
    cols <- lapply(names, function(name) {
      if (!(name %in% seen$results)) return(.subset2(.data, name))
      if (!exists(name, envir = built, inherits = FALSE)) assign(name, build(name), envir = built)
      get(name, envir = built, inherits = FALSE)
    })
    names(cols) <- names
    cols
  }
}

#' Rules for the sizes of the results of each group
#'
#' A size rule is a `list` of `aligned`, whether the results of each group line up with its rows, and two functions,
#' used by `eval_groups()`:
#' * `start(rows)` gives the sizes before any expression is evaluated, as a `list` with `sizes`, the size of each
#'   group's results;
#' * `check(sizes, vals, dot, layout)` checks the results `vals` of an expression for each group against `sizes`, gives
#'   an error for a result of the wrong size and returns the sizes for the expressions which follow. `dot` describes the
#'   expression, as given to `eval_expression()`, and `layout` gives the groups, as returned by `group_layout()`.
#'
#' With `group_size_rule`, as in `mutate()`, each result must have the size of its group or size one. With
#' `common_size_rule`, as in `summarise()`, the results of a group which are not of size one must have the same size,
#' which is set by the first of them; `start()` also gives `from`, the name of the expression which set the size of
#' each group, or `""`.
#' @noRd
group_size_rule <- list(
  aligned = TRUE,
  start = function(rows) list(sizes = lengths(rows)),
  check = function(sizes, vals, dot, layout) {
    vals_size <- vapply(vals, NROW, 1L)
    wrong <- which(!vapply(vals, is.null, NA) & vals_size != 1L & vals_size != sizes$sizes)
    if (length(wrong) > 0L) {
      g <- wrong[[1L]]
      stop_group_size(dot, sizes$sizes[[g]], vals_size[[g]], if (layout$numbered) g, layout$details)
    }
    sizes
  }
)

#' The size rule of `summarise()`
#'
#' See `group_size_rule`.
#' @noRd
common_size_rule <- list(
  aligned = FALSE,
  start = function(rows) list(sizes = rep(1L, length(rows)), from = character(length(rows))),
  check = function(sizes, vals, dot, layout) {
    vals_size <- vapply(vals, NROW, 1L)
    unsized <- vapply(vals, function(v) is.null(v) || (dot$unnamed && is.data.frame(v) && length(v) == 0L), NA)
    resized <- !unsized & vals_size != 1L & vals_size != sizes$sizes
    wrong <- which(resized & sizes$sizes != 1L)
    if (length(wrong) > 0L) {
      g <- wrong[[1L]]
      stop_common_size(dot$label, sizes$sizes[[g]], vals_size[[g]], sizes$from[[g]], if (layout$numbered) g)
    }
    sizes$sizes[resized] <- vals_size[resized]
    sizes$from[resized] <- dot$label
    sizes
  }
)

#' Give the error for a result which does not have the size of its group or size one
#'
#' @param dot A `list` describing the expression, as given to `eval_expression()`.
#' @param size `integer(1)`. The size of the group.
#' @param value_size `integer(1)`. The size of the result.
#' @param group `integer(1)`. The group of the result, or `NULL` if the data is not grouped.
#' @param details A `data.frame` of the groups, as returned by `get_groups()`.
#' @return Does not return; gives an error.
#' @noRd
stop_group_size <- function(dot, size, value_size, group, details) {
  name <- if (dot$unnamed) paste0("..", dot$position) else dot$label
  stop(
    computing_problem(dot),
    # When the group has one row, the size is given once
    sprintf("x `%s` must be size %s, not %d.", name, if (size == 1L) "1" else paste(size, "or 1"), value_size),
    error_group(group, details),
    call. = FALSE
  )
}

#' Give the error for a result whose size differs from the earlier results of its group
#'
#' @param name `character(1)`. The name of the expression.
#' @param size `integer(1)`. The size the result should have.
#' @param value_size `integer(1)`. The size of the result.
#' @param size_from `character(1)`. The name of the earlier expression which set `size`, or `""` if none did.
#' @param group `integer(1)`. The group of the result, or `NULL` if the data is not grouped.
#' @return Does not return; gives an error.
#' @noRd
stop_common_size <- function(name, size, value_size, size_from, group) {
  stop(
    sprintf("`%s` must be size %d or 1, not %d.", name, size, value_size),
    if (nzchar(size_from)) sprintf(" An earlier column, `%s`, had size %d.", size_from, size),
    if (!is.null(group)) sprintf(" The error occurred in group %d.", group),
    call. = FALSE
  )
}

#' Give the first line of an error in an expression
#'
#' The line calls an unnamed expression by its position, e.g. "Problem while computing `..1 = 1:2`.".
#'
#' @param dot A `list` describing the expression, as given to `eval_expression()`.
#' @return `character(1)`, ending with a new line.
#' @noRd
computing_problem <- function(dot) {
  name <- if (dot$unnamed) paste0("..", dot$position) else dot$label
  sprintf("Problem while computing `%s = %s`.\n", name, paste(deparse(dot$expr), collapse = " "))
}

#' Give the line of an error message which names the group where the error occurred
#'
#' @param group `integer(1)`. The position of the group in `details`, or `NULL` if the data is not grouped.
#' @param details A `data.frame` of the groups, as returned by `get_groups()`.
#' @return `character(1)`, starting with a new line, or `NULL` if `group` is `NULL`.
#' @noRd
error_group <- function(group, details) {
  if (!is.null(group)) sprintf("\ni The error occurred in group %d: %s.", group, describe_group(details, group))
}

#' Describe a group by its keys
#'
#' Each key is given as `name = value`, with character values in quotes, e.g.
#' `g = "a", h = 1`.
#'
#' @param details A `data.frame` of the groups, as returned by `get_groups()`.
#' @param g `integer(1)`. The position of the group in `details`.
#' @return `character(1)`.
#' @noRd
describe_group <- function(details, g) {
  keys <- setdiff(names(details), ".rows")
  values <- vapply(keys, function(key) {
    value <- .subset2(details, key)[g]
    if (is.character(value)) encodeString(value, quote = "\"") else as.character(value)
  }, NA_character_)
  paste0(keys, " = ", values, collapse = ", ")
}

#' Combine the results of an expression across the groups
#'
#' Results of size one are recycled to the size of their group. `NULL` results are ignored, but `NULL`
#' results cannot be combined with other results, and results of incompatible types are an error.
#'
#' @param res The result of `eval_groups()`.
#' @param i `integer(1)`. The position of the expression whose results are combined.
#' @param sizes `integer(n)`. The size of each group's results.
#' @return The combined results, in group order, or `NULL` if every result was `NULL`.
#' @noRd
combine_groups <- function(res, i, sizes = res$sizes) {
  vals <- res$values[[i]]
  is_null <- vapply(vals, is.null, NA)
  if (all(is_null)) return(NULL)
  dot <- list(expr = res$exprs[[i]], position = i, label = res$labels[[i]], unnamed = res$unnamed[[i]])
  if (any(is_null)) {
    name <- if (dot$unnamed) paste0("..", i) else dot$label
    stop(
      computing_problem(dot),
      sprintf("x `%s` must return compatible vectors across groups.\n", name),
      "x Can't combine NULL and non NULL results.",
      call. = FALSE
    )
  }
  if (length(vals) > 1L) check_group_types(vals, dot, res$details)
  recycle <- which(vapply(vals, NROW, 1L) != sizes)
  vals[recycle] <- lapply(recycle, function(g) vec_slice(vals[[g]], rep(1L, sizes[[g]])))
  if (length(vals) == 1L) vals[[1L]] else combine_values(vals)
}

#' Check that the results of an expression can be combined across the groups
#'
#' Results are compatible when they are of the same kind, as given by `result_kind()`. Within a kind, the existing rules
#' of `combine_values()` apply, e.g. integers and doubles combine to a double. A logical vector of only `NA` is
#' compatible with any kind. A complex result is a number, but the results so far cannot be complex when
#' the next is logical, nor logical when the next is complex.
#'
#' Data frames are compatible when each of their columns is, so the columns of `across()` follow the same rules as any
#' other result.
#'
#' @param vals A `list` with the result of the expression for each group, none of them `NULL`.
#' @param dot A `list` describing the expression, as given to `eval_expression()`.
#' @param details A `data.frame` of the groups, as returned by `get_groups()`.
#' @param name `character(1)`. The name of the results in the error message.
#' @return `NULL`, invisibly, or gives an error.
#' @noRd
check_group_types <- function(vals, dot, details, name = dot$label) {
  # Most results are plain vectors of one type, or of numbers, which can always be combined; this is checked first as
  # it is much faster than finding the kind of each result
  if (is_one_type(plain_types(vals))) return(invisible())
  kinds <- vapply(vals, result_kind, NA_character_)
  # Whether a complex result can be combined depends on the types before it, so the groups are followed in order
  if (length(unique(kinds[nzchar(kinds)])) > 1L || "complex" %in% vapply(vals, typeof, NA_character_)) {
    clash <- find_type_clash(vals, kinds)
    if (!is.null(clash)) stop_group_types(clash, dot, details, name)
  }
  if (all(kinds == "data.frame")) check_frame_types(vals, dot, details)
  invisible()
}

#' Check that the columns of data frame results can be combined across the groups, for `check_group_types()`
#'
#' The error for an unnamed result, e.g. from `across()`, names the column; a named result keeps its name.
#' Data frames with different columns are left to `combine_values()`.
#'
#' @param vals A `list` with the data frame result of the expression for each group.
#' @param dot,details As in `check_group_types()`.
#' @return `NULL`, invisibly, or gives an error.
#' @noRd
check_frame_types <- function(vals, dot, details) {
  nms <- names(vals[[1L]])
  if (!all(vapply(vals, function(df) identical(names(df), nms), NA))) return(invisible())
  for (j in seq_along(nms)) {
    check_group_types(lapply(vals, .subset2, j), dot, details, name = if (dot$unnamed) nms[[j]] else dot$label)
  }
  invisible()
}

#' Give the error for results of incompatible types
#'
#' The error names two groups: the group whose result gave the type of the results before the first
#' incompatible one, and the group of that incompatible result.
#'
#' @param clash The incompatible results, as returned by `find_type_clash()`.
#' @param dot A `list` describing the expression, as given to `eval_expression()`.
#' @param details A `data.frame` of the groups, as returned by `get_groups()`.
#' @param name `character(1)`. The name of the results, as in `check_group_types()`.
#' @return Does not return; gives an error.
#' @noRd
stop_group_types <- function(clash, dot, details, name = dot$label) {
  line <- "\ni Result type for group %d (%s): <%s>."
  stop(
    computing_problem(dot),
    "Caused by error:\n",
    sprintf("! `%s` must return compatible vectors across groups.", name),
    sprintf(line, clash$ref, describe_group(details, clash$ref), clash$ref_type),
    sprintf(line, clash$g, describe_group(details, clash$g), clash$type),
    call. = FALSE
  )
}

#' Fill in missing values with previous or next value
#'
#' Fills missing values in selected columns using the next or previous entry. This is useful in the common output format
#' where values are not repeated, and are only recorded when they change.
#'
#' Missing values are replaced in atomic vectors; `NULL`s are replaced in lists.
#'
#' @param data A `data.frame`.
#' @param ... Columns to fill.
#' @param .direction Direction in which to fill missing values. Currently either `"down"` (the default), `"up"`,
#' `"downup"` (i.e. first down and then up) or `"updown"` (first up and then down).
#'
#' @examples
#' # Value (year) is recorded only when it changes
#' sales <- data.frame(
#'   quarter = c(
#'     "Q1", "Q2", "Q3", "Q4", "Q1", "Q2", "Q3", "Q4", "Q1", "Q2",
#'     "Q3", "Q4", "Q1", "Q2", "Q3", "Q4"
#'   ),
#'   year = c(2000, NA, NA, NA, 2001, NA, NA, NA, 2002, NA, NA, NA, 2004, NA, NA, NA),
#'   sales = c(
#'     66013, 69182, 53175, 21001, 46036, 58842, 44568, 50197, 39113, 41668, 30144,
#'     52897, 32129, 67686, 31768, 49094
#'   )
#' )
#'
#' # `fill()` defaults to replacing missing data from top to bottom
#' sales %>% fill(year)
#'
#' # Value (pet_type) is missing above
#' tidy_pets <- data.frame(
#'   rank = c(1L, 2L, 3L, 4L, 5L, 6L, 1L, 2L, 3L, 4L, 5L, 6L),
#'   pet_type = c(NA, NA, NA, NA, NA, "Dog", NA, NA, NA, NA, NA, "Cat"),
#'   breed = c(
#'     "Boston Terrier", "Retrievers (Labrador)", "Retrievers (Golden)",
#'     "French Bulldogs", "Bulldogs", "Beagles", "Persian", "Maine Coon",
#'     "Ragdoll", "Exotic", "Siamese", "American Short"
#'   )
#' )
#'
#' # For values that are missing above you can use `.direction = "up"`
#' tidy_pets %>%
#'   fill(pet_type, .direction = "up")
#'
#' # Value (n_squirrels) is missing above and below within a group
#' squirrels <- data.frame(
#'   group = c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3),
#'   name = c(
#'     "Sam", "Mara", "Jesse", "Tom", "Mike", "Rachael", "Sydekea",
#'     "Gabriela", "Derrick", "Kara", "Emily", "Danielle"
#'   ),
#'   role = c(
#'     "Observer", "Scorekeeper", "Observer", "Observer", "Observer",
#'     "Observer", "Scorekeeper", "Observer", "Observer", "Scorekeeper",
#'     "Observer", "Observer"
#'   ),
#'   n_squirrels = c(NA, 8, NA, NA, NA, NA, 14, NA, NA, 9, NA, NA)
#' )
#'
#' # The values are inconsistently missing by position within the group
#' # Use .direction = "downup" to fill missing values in both directions
#' squirrels %>%
#'   group_by(group) %>%
#'   fill(n_squirrels, .direction = "downup") %>%
#'   ungroup()
#'
#' # Using `.direction = "updown"` accomplishes the same goal in this example
#'
#' @name fill
#' @export
fill <- function(data, ..., .direction = c("down", "up", "downup", "updown")) {
  UseMethod("fill")
}

#' @export
fill.data.frame <- function(data, ..., .direction = c("down", "up", "downup", "updown")) {
  col_pos <- select_positions(data, ...)
  if (length(col_pos) == 0L) return(data)
  .direction <- match.arg(.direction)
  # "downup" fills down and then fills what is left up, rather than filling each missing value from its nearest value
  steps <- switch(
    .direction,
    "up" = "up",
    "down" = "down",
    "updown" = c("up", "down"),
    "downup" = c("down", "up")
  )
  # Each group is filled on its own, so the rows are put into group order and filled in one pass
  rows <- group_layout(data)$rows
  idx <- unlist(rows, use.names = FALSE)
  first <- logical(length(idx))
  first[cumsum(c(1L, lengths(rows)[-length(rows)]))[lengths(rows) > 0L]] <- TRUE
  for (i in unname(col_pos)) {
    x <- .subset2(data, i)[idx]
    for (step in steps) x <- fill_values(x, first, up = step == "up")
    data[[i]][idx] <- x
  }
  data
}

#' Fill the missing values of a vector with the previous value in its group
#'
#' @param x A vector, in group order. Missing values are `NA` in atomic vectors and `NULL` in lists.
#' @param first `logical(n)`. Whether each element of `x` is the first of its group.
#' @param up `logical(1)`. Fill with the next value instead?
#' @return `x`, with each missing value replaced by the nearest earlier (or later) value in its group, if there is one.
#' @noRd
fill_values <- function(x, first, up) {
  missing <- if (is.list(x)) vapply(x, is.null, NA) else is.na(x)
  if (!any(missing)) return(x)
  n <- length(x)
  if (up) {
    # The first element of a group in reverse order is the last element of the group
    rev_idx <- rev(seq_len(n))
    from <- rev_idx[fill_from(missing[rev_idx], c(first[-1L], TRUE)[rev_idx])]
    return(x[from[rev_idx]])
  }
  x[fill_from(missing, first)]
}

#' Find the position of the value each element is filled from
#'
#' @param missing `logical(n)`. Whether each element is missing.
#' @param first `logical(n)`. Whether each element is the first of its group.
#' @return `integer(n)`. The position of the last element up to each element, within its group, which is not missing,
#' or of the first element of the group if there is none.
#' @noRd
fill_from <- function(missing, first) {
  cummax(seq_along(missing) * (!missing | first))
}

#' Return rows with matching conditions
#'
#' Use `filter()` to choose rows/cases where conditions are `TRUE`.
#'
#' @param .data A `data.frame`.
#' @param ... Logical predicated defined in terms of the variables in `.data`. Multiple conditions are combined with
#' `&`. Arguments within `...` are automatically quoted and evaluated within the context of the `data.frame`.
#' @param .preserve `logical(1)`. Relevant when the .data input is grouped. If `.preserve = FALSE` (the default), the
#' grouping structure is recalculated based on the resulting data, otherwise the grouping is kept as is.
#'
#' @section Useful filter functions:
#'
#' * `==`, `>`, `>=`, etc.
#' * `&`, `|`, `!`, `xor()`
#' * `is.na()`
#'
#' @inheritSection mutate Variables made inside expressions
#'
#' @examples
#' filter(mtcars, am == 1)
#' mtcars %>% filter(cyl == 4)
#' mtcars %>% filter(cyl <= 5 & am > 0)
#' mtcars %>% filter(cyl == 4 | cyl == 8)
#' mtcars %>% filter(!(cyl %in% c(4, 6)), am != 0)
#'
#' @return
#' A `data.frame`.
#'
#' @export
filter <- function(.data, ..., .preserve = FALSE) {
  UseMethod("filter")
}

#' @export
filter.data.frame <- function(.data, ..., .preserve = FALSE) {
  conditions <- dotdotdot(...)
  if (length(conditions) == 0L) return(.data)
  check_filter(conditions, parent.frame())
  warned <- logical(length(conditions))
  keep_rows <- function(value, size, group, details) {
    keep <- TRUE
    for (i in seq_along(conditions)) {
      where <- list(expr = conditions[[i]], position = i, unnamed = TRUE, group = group, details = details)
      cond <- filter_rows(value[[i]], where, size, warn = !warned[[i]])
      warned[[i]] <<- warned[[i]] || is.data.frame(value[[i]])
      keep <- keep & cond
    }
    keep
  }
  res <- eval_groups(
    .data, list(conditions = list_call(conditions)), parent.frame(),
    group_size_rule, transform = keep_rows
  )
  keep <- combine_groups(res, 1L)
  keep[is.na(keep)] <- FALSE
  order <- ungroup_order(res$rows, .row_names_info(.data, 2L))
  if (!is.null(order)) keep <- keep[order]
  out <- subset_rows(.data, which(keep))
  if (!is.null(res$details)) attr(out, "groups") <- filter_groups(res$details, keep, .preserve)
  out
}

# -- Helpers -------------------------------------------------------------------

#' Find the groups that remain after `filter()`
#'
#' The keys of the groups do not change, as `filter()` keeps the rows in their order, so only the rows of each group
#' are found again, as positions in the result. Groups left empty are dropped unless `.preserve = TRUE` or the groups
#' were made with `.drop = FALSE`.
#'
#' @param details A `data.frame` of the groups of the input, as returned by `get_groups()`.
#' @param keep `logical(n)`. Whether each row of the input is kept, with no missing values.
#' @param .preserve `logical(1)`. Should empty groups be kept?
#' @return `details`, with the `.rows` of the result and without the groups that were dropped.
#' @noRd
filter_groups <- function(details, keep, .preserve) {
  rows <- details[[".rows"]]
  idx <- unlist(rows, use.names = FALSE)
  kept <- keep[idx]
  details[[".rows"]] <- split_rows(group_of_rows(rows)[kept], length(rows), cumsum(keep)[idx[kept]])
  if (.preserve) details else drop_empty_groups(details)
}

#' Check the result of a condition and find the rows to keep
#'
#' The result must have the size of its group or size one, which is checked before its type. The columns
#' of a data frame result, e.g. from `across()`, are each checked and then combined with `&`, and a matrix result must
#' have a single column.
#'
#' @param res The result of the condition for one group.
#' @param where A `list` which says where the result came from, for error messages: `expr`, the unevaluated
#' condition, `position`, its position in the `...` of `filter()`, `unnamed = TRUE`, as the condition is named by its
#' position, `group`, the position of the group in `details` (`NULL` if the data is not grouped), and `details`, a
#' `data.frame` of the groups, as returned by `get_groups()`, or `NULL`. It describes the condition as `dot` does in
#' `eval_expression()`, so that `computing_problem()` can name it.
#' @param size `integer(1)`. The size of the group.
#' @param warn `logical(1)`. Should a data frame result give the deprecation warning? It is given once for each
#' condition, rather than once for each group.
#' @return A `logical` vector of size `size` or one, which may contain missing values.
#' @noRd
filter_rows <- function(res, where, size, warn) {
  i <- where$position
  res_size <- NROW(res)
  if (res_size != size && res_size != 1L) {
    expected <- if (size == 1L) "size 1" else sprintf("size %s or 1", size)
    stop_filter(where, sprintf("x Input `..%s` must be of %s, not size %s.", i, expected, res_size))
  }
  if (!is.data.frame(res)) {
    check_filter_type(res, paste0("..", i), where)
    return(if (is.matrix(res)) res[, 1L] else res)
  }
  for (j in names(res)) check_filter_type(res[[j]], sprintf("..%s$%s", i, j), where)
  if (warn) {
    cond <- where$expr
    msg <- if (is.call(cond) && identical(cond[[1L]], as.name("across"))) {
      "Using `across()` in `filter()` is deprecated, use `if_any()` or `if_all()`."
    } else {
      "data frame results in `filter()` are deprecated, use `if_any()` or `if_all()`."
    }
    warning(msg, call. = FALSE)
  }
  Reduce("&", res, rep(TRUE, res_size))
}

#' Check that the result of a condition is logical
#'
#' @param x The result of a condition, or a column of a data frame result.
#' @param name `character(1)`. The name of `x` in the error message, e.g. `..1` or `..1$a`.
#' @inheritParams filter_rows
#' @return `NULL`, invisibly, if `x` is a logical vector or a one column logical matrix; otherwise an error naming
#' the type of `x`, e.g. `integer`, `factor` or `logical[,2]`.
#' @noRd
check_filter_type <- function(x, name, where) {
  if (is.logical(x) && (!is.matrix(x) || ncol(x) == 1L)) return(invisible())
  type <- if (is.matrix(x)) sprintf("%s[,%s]", typeof(x), ncol(x)) else if (is.object(x)) class(x)[1L] else typeof(x)
  stop_filter(where, sprintf("x Input `%s` must be a logical vector, not a %s.", name, type))
}

#' Give the error for an invalid condition
#'
#' The error names the condition by its position and expression and, on grouped data, the group where it occurred.
#'
#' @param msg `character(1)`. The line which describes the problem, e.g. "x Input `..1` must be of size 1, not size
#' 2.".
#' @inheritParams filter_rows
#' @return Does not return; gives an error.
#' @noRd
stop_filter <- function(where, msg) {
  stop(computing_problem(where), msg, error_group(where$group, where$details), call. = FALSE)
}

#' Check that no condition is named
#'
#' A named condition is taken to be a mistake for `==`, e.g. `filter(df, x = 1)`, unless it is a logical
#' constant such as `a = TRUE`. The error suggests `==` for the first named condition, labelled as `auto_label()`
#' labels an expression, so a long one is abbreviated, e.g. `x == c(...)`.
#'
#' @param conditions A `list` of unevaluated conditions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables for the label, e.g. the subscript of `.data[[var]]`.
#' @return `NULL`, invisibly, if no condition is named; otherwise an error.
#' @noRd
check_filter <- function(conditions, env) {
  named <- have_name(conditions) & !vapply(conditions, is.logical, NA)
  if (!any(named)) return(invisible())
  i <- which(named)[[1L]]
  stop(
    "We detected a named input.\n",
    "i This usually means that you've used `=` instead of `==`.\n",
    sprintf("i Did you mean `%s == %s`?", names(conditions)[[i]], auto_label(conditions[[i]], env = env)),
    call. = FALSE
  )
}

#' Get a glimpse of your data
#'
#' `glimpse()` is like a transposed version of print(): columns run down the page, and data runs across. This makes it
#' possible to see every column in a `data.frame`. It is no more than a wrapper around [utils::str()] only it returns
#' the input (invisibly) meaning it can be used within a data pipeline.
#'
#' @param x An object to glimpse at.
#' @param width `integer(1)`. Width of the output.
#' @param ... Additional parameters to pass to [utils::str()].
#'
#' @return
#' `x`, invisibly.
#'
#' @examples
#' glimpse(mtcars)
#'
#' @export
glimpse <- function(x, width = getOption("width"), ...) {
  UseMethod("glimpse")
}

#' @export
glimpse.default <- function(x, width = getOption("width"), max.level = 3, ...) {
  utils::str(x, width = width, max.level = max.level, ...)
  invisible(x)
}

#' @export
glimpse.data.frame <- function(x, width = getOption("width"), ...) {
  utils::str(x, width = width, ...)
  invisible(x)
}

### Taken from https://github.com/coolbutuseless/gluestick/blob/main/R/gluestick.R
### MIT License

#' String interpolation
#'
#' Expressions enclosed by specified delimiters will be evaluated as R code within the context of the `src`
#' data/environment. The results will then be inserted into the original string via `sprintf()` i.e. string
#' interpolation.
#'
#' @param fmt single character string containing the format specification.
#' @param src data source. An `environment`, `list`, `data.frame` or anything supported by [as.environment()]. Default:
#' [parent.frame()] i.e. the calling environment.
#' @param open,close the opening and closing character strings which delimit an expression. Default: `{}`. Note: the
#' delimiters can be more complex than just a single character.
#' @param eval `logical(1)`. Should the expressions be treated as R code to be evaluated? Default: `TRUE` means to treat
#' the expressions as R code and evaluate. If `FALSE`, then no code evaluation will ever be done and expressions will be
#' treated as only variable names in the given `src` data. This may be safer in some contexts e.g. for user supplied
#' `fmt` strings.
#'
#' @examples
#' gluestick("Hello {name}", list(name = '#RStats'))
#' gluestick("Hello ~!name!~", list(name = '#RStats'), open = "~!", close = "!~")
#' name <- '#RStats'; gluestick("Hello {name}")
#'
#' @noRd
gluestick <- function(fmt, src = parent.frame(), open = "{", close = "}", eval = TRUE) {

  nchar_open <- nchar(open)
  nchar_close <- nchar(close)

  stopifnot(exprs = {
    is.character(fmt)
    length(fmt) == 1L
    is.character(open)
    length(open) == 1L
    nchar_open > 0L
    is.character(close)
    length(close) == 1
    nchar_close > 0
  })

  open <- gsub("(.)", "\\\\\\1", open)
  close <- gsub("(.)", "\\\\\\1", close)
  re <- paste0(open, ".*?", close)

  matches <- gregexpr(re, fmt)
  exprs <- regmatches(fmt, matches)[[1]]

  exprs <- substr(exprs, nchar_open + 1L, nchar(exprs) - nchar_close)

  fmt_sprintf <- gsub(re, "%s", fmt)
  fmt_sprintf <- gsub("%(?!s)", "%%", fmt_sprintf, perl = TRUE)

  args <- if (eval) {
    lapply(exprs, function(expr) eval(parse(text = expr), envir = src))
  } else {
    unname(mget(exprs, envir = as.environment(src)))
  }

  do.call(sprintf, c(list(fmt_sprintf), args))
}

#' Group by one or more variables
#'
#' Determine the groups within a `data.frame` to perform operations on. [ungroup()] removes the grouping levels.
#'
#' @param .data `data.frame`. The data to group.
#' @param ... One or more unquoted column names to group/ungroup the data by.
#' @param .add `logical(1)`. When `FALSE` (the default) `group_by()` will override existing groups. To add to existing
#' groups, use `.add = TRUE`.
#' @param .drop `logical(1)`. Drop groups formed by factor levels that don't appear in the data? The default is `TRUE`
#' except when `.data` has been previously grouped with `.drop = FALSE`. See [group_by_drop_default()] for details.
#'
#' @section Extension classes:
#' On grouped data, `mutate()`, `transmute()`, `filter()`, `arrange()`, `slice()`, `select()`, `rename()`, `distinct()`
#' and the other verbs which modify their input keep its class, including a subclass of a grouped `data.frame` added by
#' another package. This differs from `dplyr` 1.0.10, which drops such a subclass. A method for an extension class
#' which calls `NextMethod()`, e.g. `mutate.myclass <- function(.data, ...) NextMethod()`, gets back its own class and
#' should not add it again. `summarise()` and `count()` build a new `data.frame`, so their result does not keep the
#' subclass.
#'
#' @examples
#' group_by(mtcars, am, cyl)
#' ungroup(mutate(group_by(mtcars, am, cyl), sumMpg = sum(mpg)))
#' mtcars %>%
#'   group_by(am, cyl) %>%
#'   mutate(sumMpg = sum(mpg)) %>%
#'   ungroup()
#' mtcars %>%
#'   group_by(carb) %>%
#'   filter(any(gear == 5))
#'
#' # You can group by expressions: this is just short-hand for
#' # a mutate() followed by a group_by()
#' mtcars %>% group_by(vsam = vs + am)
#'
#' @return
#' When using [group_by()], a `data.frame`, grouped by the grouping variables.
#'
#' @name group_by
#' @export
group_by <- function(.data, ..., .add = FALSE, .drop = group_by_drop_default(.data)) {
  UseMethod("group_by")
}

#' @export
group_by.data.frame <- function(.data, ..., .add = FALSE, .drop = group_by_drop_default(.data)) {
  env <- parent.frame()
  vars <- dotdotdot(..., .impute_names = TRUE, .env = env)
  if (all(vapply(vars, is.null, FALSE))) {
    res <- groups_set(.data, NULL)
    class(res) <- class(res)[!(class(res) %in% "grouped_df")]
    return(res)
  }
  new_cols <- add_group_columns(.data, vars, env)
  res <- new_cols$data
  groups <- new_cols$groups
  if (isTRUE(.add)) groups <- union(group_vars(.data), groups)
  unknown <- !(groups %in% colnames(res))
  if (any(unknown)) stop("Invalid groups: ", groups[unknown])
  if (length(groups) > 0L) {
    res <- groups_set(res, groups, .drop)
    class(res) <- union("grouped_df", class(res))
  }
  res
}

#' Default value for .drop argument of group_by
#'
#' @param .tbl A `data.frame`.
#'
#' @examples
#' group_by_drop_default(iris)
#'
#' iris %>%
#'   group_by(Species) %>%
#'   group_by_drop_default()
#'
#' iris %>%
#'   group_by(Species, .drop = FALSE) %>%
#'   group_by_drop_default()
#'
#' @return `TRUE` unless `.tbl` is a grouped `data.frame` that was previously obtained by `group_by(.drop = FALSE)`
#'
#' @export
group_by_drop_default <- function(.tbl) {
  UseMethod("group_by_drop_default")
}

#' @export
group_by_drop_default.default <- function(.tbl) {
  TRUE
}

#' @export
group_by_drop_default.grouped_df <- function(.tbl) {
  tryCatch({
    !identical(attr(group_data(.tbl), ".drop"), FALSE)
  }, error = function(e) {
    TRUE
  })
}

# -- Helpers -------------------------------------------------------------------

#' Compute the columns to group by
#'
#' A group given as a bare column under its own name, e.g. `g`, is used as it is. Any other group, e.g. `h = x %/% 2`,
#' `tot = g` or `5`, is computed as by `mutate()` on the ungrouped data.
#'
#' @param .data A `data.frame`.
#' @param vars A named `list` of unevaluated expressions, as returned by `dotdotdot(.impute_names = TRUE)`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @return A `list` with `data`, `.data` with the computed columns, and `groups`, the names of the group columns.
#' @noRd
add_group_columns <- function(.data, vars, env) {
  vars <- vars[!vapply(vars, is.null, FALSE)]
  is_column <- vapply(seq_along(vars), function(i) identical(vars[[i]], as.name(names(vars)[i])), NA)
  if (!all(is_column)) {
    .data <- mutate_df(ungroup(.data), vars[!is_column], env)$data
  }
  list(data = .data, groups = names(vars))
}

#' Group by expressions given to another verb
#'
#' `group_by()` looks up variables in the frame which calls it. A verb which groups its own `...`, e.g. `count()`,
#' calls this rather than `group_by()`, so that the variables are looked up in the frame of the user, which calls the
#' verb. `group_by()` is still called through its generic, so that a method for another class is used.
#'
#' The verb passes its own `parent.frame()` as `.env`, rather than this function finding the frame by counting frames
#' up the stack, so that a wrapper added between the verb and this function cannot change where variables are found.
#' The argument is named with a dot so that it cannot take a group of the user named `env`.
#'
#' @param .data A `data.frame`.
#' @param ... The `...` of the verb.
#' @param .add As `group_by()`.
#' @param .env The `environment` of the caller of the verb, in which `group_by()` is called.
#' @return The result of `group_by()`.
#' @noRd
group_by_caller <- function(.data, ..., .add = FALSE, .env) {
  do.call(group_by, c(list(.data), eval(substitute(alist(...))), .add = .add), envir = .env)
}

#' Select Grouping Variables
#'
#' This selection helper matches grouping variables. It can be used within [select()] and [relocate()] selections.
#'
#' @seealso
#' [groups()] and [group_vars()] for retrieving the grouping variables outside selection contexts.
#'
#' @examples
#' mtcars %>% group_by(am, cyl) %>% select(group_cols())
#'
#' @export
group_cols <- function() {
  match(group_vars(select_env$.data), select_env$get_colnames())
}

#' @title Grouping metadata
#'
#' @param .data,x A `data.frame`.
#'
#' @examples
#' df <- data.frame(x = c(1,1,2,2))
#' group_vars(df)
#' group_rows(df)
#' group_data(df)
#'
#' gf <- group_by(df, x)
#' group_vars(gf)
#' group_rows(gf)
#' group_data(gf)
#'
#' @seealso See [context] for equivalent functions that return values for the current group.
#'
#' @name group_metadata
NULL

#' @description
#' * `group_data()` returns a data frame that defines the grouping structure. The columns give the values of the
#'   grouping variables. The last column, always called `.rows`, is a list of integer vectors that gives the location of
#'   the rows in each group.
#' @rdname group_metadata
#' @export
group_data <- function(.data) {
  UseMethod("group_data")
}

#' @export
group_data.data.frame <- function(.data) {
  new_data_frame(list(.rows = list(seq_len(nrow(.data)))), 1L)
}

#' @export
group_data.grouped_df <- function(.data) {
  attr(.data, "groups")
}

#' @description
#' * `group_rows()` returns the rows which each group contains.
#' @rdname group_metadata
#' @export
group_rows <- function(.data) {
  group_data(.data)[[".rows"]]
}

#' @description
#' * `group_indices()` returns an integer vector the same length as `.data` that gives the group that each row belongs
#'   to.
#' @rdname group_metadata
#' @export
group_indices <- function(.data) {
  if (!has_groups(.data)) return(rep(1L, nrow(.data)))
  rows <- get_groups(.data)[[".rows"]]
  res <- integer(nrow(.data))
  res[unlist(rows)] <- rep(seq_along(rows), lengths(rows))
  res
}

#' @description
#' * `group_vars()` gives names of grouping variables as character vector.
#' @rdname group_metadata
#' @export
group_vars <- function(x) {
  groups <- attr(x, "groups", exact = TRUE)
  if (is.null(groups)) character(0) else colnames(groups)[!colnames(groups) %in% c(".group_id", ".rows")]
}

#' @description
#' * `groups()` gives the names as a list of symbols.
#' @rdname group_metadata
#' @export
groups <- function(x) {
  as_symbols(group_vars(x))
}

#' @description
#' * `group_size()` gives the size of each group.
#' @rdname group_metadata
#' @export
group_size <- function(x) {
  lengths(group_rows(x))
}

#' @description
#' * `n_groups()` gives the total number of groups.
#' @rdname group_metadata
#' @export
n_groups <- function(x) {
  nrow(group_data(x))
}

#' Split data.frame by groups
#'
#' @description
#' `group_split()` works like [base::split()] but
#'
#' * it uses the grouping structure from [group_by()] and is therefore subject to the data mask
#' * it does not name the elements of the list based on the grouping as this typically loses information and is
#'   confusing
#'
#' @details
#' **Grouped `data.frame`s:**
#'
#' The primary use case for `group_split()` is with already grouped `data.frame`s, typically a result of [group_by()].
#' In this case, `group_split()` only uses the first argument, the grouped `data.frame`, and warns when `...` is used.
#'
#' Because some of these groups may be empty, it is best paired with `group_keys()` which identifies the representatives
#' of each grouping variable for the group.
#'
#' **Ungrouped `data.frame`s:**
#'
#' When used on ungrouped `data.frame`s, `group_split()` forwards the `...` to `group_by()` before the split, therefore
#' the `...` are subject to the data mask.
#'
#' @param .data A `data.frame`.
#' @param ... Grouping specification, forwarded to [group_by()].
#' @param .keep `logical(1)`. Should the grouping columns be kept (default: TRUE)?
#'
#' @return
#' * `group_split()` returns a list of `data.frame`s. Each `data.frame` contains the rows of `.data` with the associated
#'   group and all the columns, including the grouping variables.
#' * `group_keys()` returns a `data.frame` with one row per group, and one column per grouping variable
#'
#' @seealso [group_by()]
#'
#' @examples
#' # Grouped data.frames:
#' mtcars %>% group_by(cyl, am) %>% group_split()
#' mtcars %>% group_by(cyl, am) %>% group_split(.keep = FALSE)
#' mtcars %>% group_by(cyl, am) %>% group_keys()
#'
#' # Ungrouped data.frames:
#' mtcars %>% group_split(am, cyl)
#'
#' @export
group_split <- function(.data, ..., .keep = TRUE) {
  dots_len <- length(dotdotdot(...)) > 0L
  if (has_groups(.data) && isTRUE(dots_len)) {
    warning("... is ignored in group_split(<grouped_df>), please use group_by(..., .add = TRUE) %>% group_split()")
  }
  if (!has_groups(.data) && isTRUE(dots_len)) {
    .data <- group_by_caller(.data, ..., .env = parent.frame())
  }
  if (!has_groups(.data) && !isTRUE(dots_len)) {
    return(list(.data))
  }
  groups <- group_vars(.data)
  rows <- get_groups(.data, groups)[[".rows"]]
  .data <- ungroup(.data)
  if (!isTRUE(.keep)) .data <- .data[, !colnames(.data) %in% groups, drop = FALSE]
  lapply(rows, function(i) subset_rows(.data, i))
}

#' @rdname group_split
#' @export
group_keys <- function(.data) {
  groups <- group_vars(.data)
  if (length(groups) == 0L) {
    return(new_data_frame(list(), 1L))
  }
  res <- get_groups(.data, groups)
  res[[".rows"]] <- NULL
  attr(res, ".drop") <- NULL
  res
}

#' Determine the grouping structure of the data
#' @param x A `data.frame`
#' @param groups `character(n)`. The names of the grouping columns.
#' @return If `groups` is `NULL` or of length 0, then `x`; otherwise `x` with the attribute `"groups"`.
#' @noRd
groups_set <- function(x, groups, drop = group_by_drop_default(x)) {
  attr(x, "groups") <- if (is.null(groups) || length(groups) == 0L) {
    NULL
  } else {
    calculate_groups(x, groups, drop)
  }
  x
}

#' Get group details
#' @param x A `data.frame`.
#' @return A `data.frame` containing the grouping columns where each row represents a single combination of groups and
#' a column called `.rows` which contains the row numbers each group combination appears on.
#' @noRd
get_group_details <- function(x) {
  groups <- attr(x, "groups", exact = TRUE)
  if (is.null(groups)) character(0) else groups
}

#' Check if an R object has groups
#' @return `logical(1)`
#' @noRd
has_groups <- function(x) {
  groups <- group_vars(x)
  if (length(groups) == 0L) FALSE else TRUE
}

#' Calculate the groups
#' @param data A `data.frame`.
#' @param groups `character(n)`. The names of the groups.
#' @return
#' The columns give the values of the grouping variables. The last column, always called `.rows`, is a list of integer
#' vectors that gives the location of the rows in each group.
#' @noRd
calculate_groups <- function(data, groups, drop = group_by_drop_default(data)) {
  force(drop)
  data <- ungroup(data)

  unknown <- setdiff(groups, colnames(data))
  if (length(unknown) > 0L) {
    stop(sprintf("`groups` missing from `data`: %s.", paste0(groups, collapse = ", ")))
  }

  ids <- group_ids(.subset(data, groups))
  first <- which(!duplicated(ids))
  unique_groups <- data[first, groups, drop = FALSE]
  rows <- split_rows(ids, length(first))

  if (!isTRUE(drop) && any(vapply(unique_groups, is.factor, NA))) {
    empty <- expand_empty_groups(unique_groups)
    unique_groups <- rbind(unique_groups, empty)
    rows <- c(rows, rep(list(integer()), nrow(empty)))
  }

  unique_groups[[".rows"]] <- rows
  unique_groups <- unique_groups[do.call(order, unname(.subset(unique_groups, groups))), , drop = FALSE]
  rownames(unique_groups) <- NULL
  structure(unique_groups, .drop = drop)
}

#' Get the grouping structure of the data
#'
#' Uses the `"groups"` attribute of `.data` if it still describes the data, otherwise the groups are recalculated. The
#' attribute can be out of date if, for example, the rows were reordered with `[`.
#'
#' @param .data A `data.frame`.
#' @param groups `character(n)`. The names of the groups.
#' @noRd
get_groups <- function(.data, groups = group_vars(.data)) {
  details <- attr(.data, "groups", exact = TRUE)
  if (is_valid_groups(.data, details, groups)) details else calculate_groups(.data, groups)
}

#' Check that a grouping structure still describes the data
#'
#' @param .data A `data.frame`.
#' @param details A `data.frame` of the groups, as returned by `calculate_groups()`, or `NULL`.
#' @param groups `character(n)`. The names of the grouping columns.
#' @return `logical(1)`. `TRUE` if `details` has the grouping columns `groups`, each row of `.data` is in exactly one
#' group and the key columns of `.data`, read through `.rows`, match the keys of `details`.
#' @noRd
is_valid_groups <- function(.data, details, groups) {
  if (!is.data.frame(details) || !identical(setdiff(names(details), ".rows"), groups)) return(FALSE)
  rows <- details[[".rows"]]
  idx <- unlist(rows, use.names = FALSE)
  n <- nrow(.data)
  # Every row must appear exactly once; tabulate() ignores missing and out of range values so they fail this too
  if (!is.numeric(idx) || length(idx) != n || any(tabulate(idx, n) != 1L)) return(FALSE)
  group <- group_of_rows(rows)
  for (col in groups) {
    if (!identical(unname(.subset2(.data, col)[idx]), unname(.subset2(details, col)[group]))) return(FALSE)
  }
  TRUE
}

#' Find the rows of each group
#'
#' @param .data A `data.frame`.
#' @return A `list` with:
#' * `groups`, the grouping columns, and `details`, the grouping structure of `.data` (`NULL` if it is not grouped);
#' * `grouped`, whether `.data` is grouped;
#' * `rows`, the rows of each group, or all of the rows as one group if `.data` is not grouped;
#' * `empty`, whether `.data` is grouped but has no groups;
#' * `numbered`, whether `.data` has groups, so that a group can be named by its position in `details`.
#' @noRd
group_layout <- function(.data) {
  groups <- group_vars(.data)
  grouped <- length(groups) > 0L
  details <- if (grouped) get_groups(.data, groups)
  rows <- if (grouped) details[[".rows"]] else list(seq_len(.row_names_info(.data, 2L)))
  empty <- length(rows) == 0L
  list(groups = groups, details = details, grouped = grouped, rows = rows, empty = empty, numbered = grouped && !empty)
}

#' Drop the groups left empty by a verb
#'
#' Empty groups are kept if the groups were made with `.drop = FALSE`.
#'
#' @param details A `data.frame` of the groups, as returned by `get_groups()`, with the `.rows` of the result.
#' @return `details`, without its empty groups unless its `".drop"` attribute is `FALSE`.
#' @noRd
drop_empty_groups <- function(details) {
  drop <- attr(details, ".drop")
  empty <- lengths(details[[".rows"]]) == 0L
  if (!isTRUE(drop) || !any(empty)) return(details)
  details <- details[!empty, , drop = FALSE]
  rownames(details) <- NULL
  attr(details, ".drop") <- drop
  details
}

#' Find the order that puts results in group order back into the order of the rows
#'
#' @param rows A `list` of the rows of each group.
#' @param n `integer(1)`. The number of rows.
#' @return `NULL` if the groups are already in the order of the rows, otherwise the position of each row in
#' `unlist(rows)`.
#' @noRd
ungroup_order <- function(rows, n) {
  # The rows of a single group are all the rows, in order
  if (length(rows) <= 1L) return(NULL)
  idx <- unlist(rows, use.names = FALSE)
  if (identical(idx, seq_len(n))) return(NULL)
  res <- integer(n)
  res[idx] <- seq_len(n)
  res
}

#' Split each column of a `data.frame` by group
#'
#' With few groups, indexing each group is fastest; with many, the per-call overhead of indexing dominates and
#' `split()` is faster, so `split()` is used when there are fewer than 32 rows per group on average.
#'
#' @param .data A `data.frame`.
#' @param rows A `list` of the rows of each group.
#' @return A `list` with an element for each column of `.data`, itself a `list` with the rows of that column for each
#' group.
#' @noRd
split_columns <- function(.data, rows) {
  f <- NULL
  idx <- NULL
  if (length(rows) * 32L > .row_names_info(.data, 2L)) {
    idx <- unlist(rows, use.names = FALSE)
    f <- group_factor(group_of_rows(rows), length(rows))
  }
  lapply(.data, split_column, rows = rows, idx = idx, f = f)
}

#' Split a column by group
#'
#' @param col A vector, `matrix` or `data.frame` column.
#' @param rows A `list` of the rows of each group.
#' @param idx `integer(n)`. The rows in group order, `unlist(rows)`, or `NULL` to index each group instead.
#' @param f A `factor` of the group of each element of `idx`, or `NULL` to index each group instead.
#' @return A `list` with the rows of `col` for each group.
#' @noRd
split_column <- function(col, rows, idx, f) {
  if (!is.null(dim(col))) return(lapply(rows, function(i) vec_slice(col, i)))
  cls <- oldClass(col)
  if (is.null(f)) {
    return(if (is.null(cls)) lapply(rows, function(i) .subset(col, i)) else lapply(rows, function(i) col[i]))
  }
  if (is.null(cls)) return(unname(split.default(col[idx], f)))
  attrs <- attributes(col)
  # For these classes `[` only subsets the data, so the attributes can be put back on each group
  if (inherits(col, c("factor", "Date", "POSIXct", "difftime")) &&
      all(names(attrs) %in% c("class", "levels", "tzone", "units"))) {
    return(lapply(unname(split.default(unclass(col)[idx], f)), function(x) {
      attributes(x) <- attrs
      x
    }))
  }
  lapply(rows, function(i) col[i])
}

#' Identify the group that each row belongs to
#'
#' Groups are numbered in the order in which they first appear. Missing values are treated as a value in their own
#' right.
#'
#' @param cols A `list` of equal length vectors.
#' @param n `integer(1)`. The number of rows, used when `cols` is empty.
#' @return An `integer` vector.
#' @noRd
group_ids <- function(cols, n = if (length(cols) == 0L) 0L else length(cols[[1L]])) {
  if (length(cols) == 0L) return(rep(1L, n))
  ids <- NULL
  for (col in cols) {
    if (inherits(col, "POSIXlt")) col <- as.POSIXct(col)
    if (is.factor(col) || inherits(col, c("Date", "POSIXct"))) col <- unclass(col)
    key <- first_appearance_id(col)
    ids <- if (is.null(ids)) key else first_appearance_id((ids - 1) * max(key, 0L) + key)
  }
  ids
}

#' Split row numbers by group id
#' @param ids `integer(n)`. The group ids, as returned by `group_ids()`.
#' @param n_groups `integer(1)`. The number of groups.
#' @param values `integer(n)`. The value to give for each element of `ids`; by default its position.
#' @return A `list` of `integer` vectors, one for each group, empty for a group with no `ids`.
#' @noRd
split_rows <- function(ids, n_groups, values = seq_along(ids)) {
  unname(split.default(values, group_factor(ids, n_groups)))
}

#' Find the group of each row, in group order
#' @param rows A `list` of the rows of each group.
#' @return `integer(n)`. The position in `rows` of the group of each element of `unlist(rows)`.
#' @noRd
group_of_rows <- function(rows) {
  rep.int(seq_along(rows), lengths(rows))
}

#' Make a factor of group ids, so that `split()` gives every group, even an empty one, in order
#' @param ids `integer(n)`. The group ids, each between 1 and `n_groups`.
#' @param n_groups `integer(1)`. The number of groups.
#' @return A `factor` whose codes are `ids`.
#' @noRd
group_factor <- function(ids, n_groups) {
  structure(ids, levels = as.character(seq_len(n_groups)), class = "factor")
}

# The position of each value amongst the unique values in order of first appearance, i.e. `match(x, unique(x))`.
# Whole numbers within a narrow range are indexed directly rather than hashed, which is several times faster. Below
# a few thousand values the hash table is small enough that match() is faster.
first_appearance_id <- function(x) {
  n <- length(x)
  if (n > 0L && (is.integer(x) || is.logical(x) || is.double(x)) && is.null(dim(x)) && !anyNA(x)) {
    rng <- range(x)
    span <- rng[2L] - rng[1L]
    if (span >= 4096 && span < 4 * n + 1024 && (!is.double(x) || all(x == trunc(x)))) {
      off <- as.integer(x - rng[1L]) + 1L
      first <- integer(max(off))
      first[off[n:1]] <- n:1
      present <- which(first > 0L)
      code <- integer(length(first))
      code[present[order(first[present])]] <- seq_along(present)
      return(code[off])
    }
  }
  match(x, unique(x))
}

# The position of the first appearance of each id, where `id` is as returned by `group_ids()`
first_positions <- function(id) {
  n <- length(id)
  first <- integer(max(id, 0L))
  if (n > 0L) first[id[n:1]] <- n:1
  first
}

#' Find the empty groups formed by unused factor levels
#'
#' Each factor column contributes all of its levels within each combination of the preceding
#' grouping columns. Once a group is empty, each subsequent factor is expanded to all of its levels and each subsequent
#' non-factor is set to `NA`.
#'
#' @param keys A `data.frame` of the unique observed groups.
#' @return A `data.frame` with the same columns as `keys` containing only the empty groups.
#' @noRd
expand_empty_groups <- function(keys) {
  empty <- keys[0L, , drop = FALSE]
  for (j in seq_along(keys)) {
    col <- keys[[j]]
    n_empty <- nrow(empty)
    if (!is.factor(col)) {
      empty[[j]] <- col[rep(NA_integer_, n_empty)]
      next
    }
    n_lvls <- length(levels(col))
    empty <- empty[rep(seq_len(n_empty), each = n_lvls), , drop = FALSE]
    empty[[j]] <- with_factor_codes(rep(seq_len(n_lvls), times = n_empty), col)
    prefix <- if (j == 1L) rep(1L, nrow(keys)) else group_ids(.subset(keys, seq_len(j - 1L)))
    n_prefix <- if (j == 1L) 1L else max(prefix, 0L)
    missing <- setdiff(seq_len(n_prefix * n_lvls), (prefix - 1L) * n_lvls + as.integer(col))
    if (length(missing) > 0L) {
      new <- keys[match((missing - 1L) %/% n_lvls + 1L, prefix), , drop = FALSE]
      new[[j]] <- with_factor_codes((missing - 1L) %% n_lvls + 1L, col)
      empty <- rbind(empty, new)
    }
  }
  rownames(empty) <- NULL
  empty
}

#' Check whether an object is a grouped `data.frame`
#'
#' @param x An R object.
#' @return `logical(1)`.
#' @noRd
is.grouped_df <- function(x) {
  inherits(x, "grouped_df")
}

#' Vectorised if
#'
#' This is a wrapper around `ifelse()` which checks that `true` and `false` are of the same type, making the output more
#' predictable.
#'
#' @param condition A `logical(n)` vector.
#' @param true,false Values to use for `TRUE` and `FALSE` in `condition`. They must either be the same length as
#' `condition` or be length 1. They must also be the same type.
#' @param missing If not `NULL` (the default), this will replace any missing values.
#'
#' @return A vector the same length as `condition` with values for `TRUE` and `FALSE` replaced by those specified in
#' `true` and `false`, respectively.
#'
#' @examples
#' x <- c(-5:5, NA)
#' if_else(x < 0, NA_integer_, x)
#' if_else(x < 0, "negative", "positive", "missing")
#'
#' # Unlike ifelse, if_else preserves types
#' x <- factor(sample(letters[1:5], 10, replace = TRUE))
#' ifelse(x %in% c("a", "b", "c"), x, factor(NA))
#' # Attributes are taken from the `true` vector
#' if_else(x %in% c("a", "b", "c"), x, factor(NA))
#'
#' @export
if_else <- function(condition, true, false, missing = NULL) {
  if (!is.logical(condition)) stop("`condition` must be a logical vector.")
  cls_true <- class(true)
  cls_false <- class(false)
  cls_missing <- class(missing)
  if (!identical(cls_true, cls_false)) {
    stop("The class of `true` <", class(true), "> is not the same as the class of `false` <", class(false), ">")
  }
  if (!is.null(missing) && !identical(cls_true, cls_missing)) {
    stop("`missing` must be a ", cls_true, " vector, not a ", cls_missing, " vector.")
  }
  res <- ifelse(condition, true, false)
  if (!is.null(missing)) res[is.na(res)] <- missing
  attributes(res) <- attributes(true)
  res
}

.onAttach <- function(libname, pkgname) {
  quote <- "\n  I'd seen my father. He was a poor man, and I watched him do astonishing things.\n    - Sidney Poitier"
  packageStartupMessage(quote)
}

#' Mutating Joins
#'
#' @description
#' The mutating joins add columns from `y` to `x`, matching rows based on the keys:
#'
#' * `inner_join()`: includes all rows in `x` and `y`.
#' * `left_join()`: includes all rows in `x`.
#' * `right_join()`: includes all rows in `y`.
#' * `full_join()`: includes all rows in `x` or `y`.
#'
#' If a row in `x` matches multiple rows in `y`, all the rows in `y` will be returned once for each matching row in `x`.
#'
#' @param x,y The `data.frame`s to join.
#' @param by A character vector of variables to join by. If `NULL`, the default, `*_join()` will do a natural join,
#' using all variables with common names across the two tables. A message lists the variables so that you can check
#' they're right (to suppress the message, simply explicitly list the variables that you want to join).
#'
#' To join by different variables on x and y use a named vector. For example, `by = c("a" = "b")` will match `x.a` to
#' `y.b`.
#'
#' To join by multiple variables, use a vector with length > 1. For example, `by = c("a", "b")` will match `x$a` to
#' `y$a` and `x$b` to `y$b`. Use a named vector to match different variables in `x` and `y`. For example,
#' `by = c("a" = "b", "c" = "d")` will match `x$a` to `y$b` and `x$c` to `y$d`.
#'
#' To perform a cross-join, generating all combinations of `x` and `y`, use `by = character()`.
#' @param copy Ignored. Included for compatibility with `dplyr`, where it allows `y` to come from a different data
#' source.
#' @param suffix `character(2)`. If there are non-joined duplicate variables in `x` and `y`, these suffixes will be
#' added to the output to disambiguate them.
#' @param ... Ignored. Included for compatibility with `dplyr`.
#' @param keep `logical(1)`. Should the join keys from both `x` and `y` be preserved in the output?
#' @param na_matches Should `NA` and `NaN` values match one another?
#'
#' The default, `"na"`, treats two `NA` or two `NaN` values as equal, like `%in%` and [match()].
#'
#' Use `"never"` to always treat two `NA` or `NaN` values as different, like joins for database sources.
#'
#' @return
#' A `data.frame`. The order of the rows and columns of `x` is preserved as much as possible. The output has the
#' following properties:
#'
#' * For `inner_join()`, a subset of `x` rows.
#'   For `left_join()`, all `x` rows.
#'   For `right_join()`, a subset of `x` rows, followed by unmatched `y` rows.
#'   For `full_join()`, all `x` rows, followed by unmatched `y` rows.
#' * For all joins, rows will be duplicated if one or more rows in `x` matches multiple rows in `y`.
#' * Output columns include all `x` columns and all `y` columns. If columns in `x` and `y` have the same name (and
#'   aren't included in `by`), `suffix`es are added to disambiguate.
#' * Output columns included in `by` are coerced to common type across `x` and `y`.
#' * Groups are taken from `x`.
#'
#' @examples
#' # If a row in `x` matches multiple rows in `y`, all the rows in `y` will be
#' # returned once for each matching row in `x`
#' df1 <- data.frame(x = 1:3)
#' df2 <- data.frame(x = c(1, 1, 2), y = c("first", "second", "third"))
#' df1 %>% left_join(df2)
#'
#' # By default, NAs match other NAs so that there are two
#' # rows in the output of this join:
#' df1 <- data.frame(x = c(1, NA), y = 2)
#' df2 <- data.frame(x = c(1, NA), z = 3)
#' left_join(df1, df2)
#'
#' # You can optionally request that NAs don't match, giving a
#' # a result that more closely resembles SQL joins
#' left_join(df1, df2, na_matches = "never")
#'
#' @name mutate_joins
NULL

#' @rdname mutate_joins
#' @export
inner_join <- function(
  x, y, by = NULL, copy = FALSE, suffix = c(".x", ".y"), ..., keep = FALSE, na_matches = c("na", "never")
) {
  join_worker(x = x, y = y, by = by, suffix = suffix, keep = keep, na_matches = na_matches, type = "inner")
}

#' @rdname mutate_joins
#' @export
left_join <- function(
  x, y, by = NULL, copy = FALSE, suffix = c(".x", ".y"), ..., keep = FALSE, na_matches = c("na", "never")
) {
  join_worker(x = x, y = y, by = by, suffix = suffix, keep = keep, na_matches = na_matches, type = "left")
}

#' @rdname mutate_joins
#' @export
right_join <- function(
  x, y, by = NULL, copy = FALSE, suffix = c(".x", ".y"), ..., keep = FALSE, na_matches = c("na", "never")
) {
  join_worker(x = x, y = y, by = by, suffix = suffix, keep = keep, na_matches = na_matches, type = "right")
}

#' @rdname mutate_joins
#' @export
full_join <- function(
  x, y, by = NULL, copy = FALSE, suffix = c(".x", ".y"), ..., keep = FALSE, na_matches = c("na", "never")
) {
  join_worker(x = x, y = y, by = by, suffix = suffix, keep = keep, na_matches = na_matches, type = "full")
}

join_worker <- function(x, y, by, suffix, keep, na_matches, type) {
  na_matches <- match.arg(arg = na_matches, choices = c("na", "never"), several.ok = FALSE)
  keep <- isTRUE(keep)
  by <- join_key_names(by, names(x), names(y))
  keys <- join_keys(x, y, by, mutating = TRUE, never_na = na_matches == "never")
  rows <- join_rows(keys, type)

  x_names <- names(x)
  y_names <- names(y)
  x_data <- as.list(.subset(x))
  x_data[match(by$x, x_names)] <- keys$x
  y_data <- as.list(.subset(y))
  y_data[match(by$y, y_names)] <- keys$y
  out_x <- lapply(x_data, vec_slice, i = rows$x)
  if (keep) {
    out_names <- c(suffix_clashes(x_names, y_names, suffix[1L]), suffix_clashes(y_names, x_names, suffix[2L]))
  } else {
    # Rows found only in `y` take their key values from `y`, and the keys of `y` are dropped
    y_only <- which(is.na(rows$x))
    for (i in seq_along(by$x)) {
      pos <- match(by$x[i], x_names)
      out_x[[pos]][y_only] <- vec_slice(keys$y[[i]], rows$y[y_only])
    }
    is_x_key <- x_names %in% by$x
    x_out <- x_names
    x_out[!is_x_key] <- suffix_clashes(x_names[!is_x_key], c(by$x, setdiff(y_names, c(by$x, by$y))), suffix[1L])
    is_y_key <- y_names %in% by$y
    out_names <- c(x_out, suffix_clashes(y_names, x_names, suffix[2L])[!is_y_key])
    y_data <- y_data[!is_y_key]
  }
  out <- c(out_x, lapply(y_data, vec_slice, i = rows$y))
  names(out) <- out_names
  reconstruct_attrs(new_data_frame(out, length(rows$x)), x)
}

#' Find the matching rows of a join
#'
#' @param keys The keys of the join, as returned by `join_keys()`.
#' @param type `character(1)`. One of `"inner"`, `"left"`, `"right"` or `"full"`.
#' @return A `list` with `x` and `y`, the row of `x` and of `y` for each row of the result, which are `NA` where the
#' row has no match. The rows follow `x`, with the matches of each row in the order of `y`; rows of `y` without a
#' match come last.
#' @noRd
join_rows <- function(keys, type) {
  x_ids <- keys$x_ids
  y_ids <- keys$y_ids
  n_x <- length(x_ids)
  n_groups <- keys$n

  # Rather than matching row by row, sort `y` by key once: the matches of a key are then a run of `y_sorted`
  y_counts <- tabulate(y_ids, n_groups)
  y_sorted <- order(y_ids)
  y_starts <- cumsum(c(1L, y_counts))[seq_len(n_groups)]
  n_matches <- y_counts[x_ids]
  n_matches[is.na(n_matches)] <- 0L
  n_rows <- if (type %in% c("left", "full")) pmax(n_matches, 1L) else n_matches

  x_rows <- rep.int(seq_len(n_x), n_rows)
  y_rows <- y_sorted[rep.int(y_starts[x_ids], n_rows) + sequence(n_rows) - 1L]
  y_rows[rep.int(n_matches == 0L, n_rows)] <- NA_integer_
  if (type %in% c("right", "full")) {
    matched <- logical(n_groups)
    matched[x_ids] <- TRUE
    unmatched <- which(is.na(y_ids) | !matched[y_ids])
    x_rows <- c(x_rows, rep(NA_integer_, length(unmatched)))
    y_rows <- c(y_rows, unmatched)
  }
  list(x = x_rows, y = y_rows)
}

#' Add a suffix to clashing names
#'
#' A name clashes when it is one of `avoid` or repeats an earlier name. Clashing names are suffixed, and the check is
#' repeated, until no name clashes.
#'
#' @param names `character(n)`. The names to make unique.
#' @param avoid `character(n)`. The names which `names` must not use.
#' @param suffix `character(1)`. The suffix.
#' @noRd
suffix_clashes <- function(names, avoid, suffix) {
  if (!nzchar(suffix)) return(names)
  repeat {
    clash <- names %in% avoid | duplicated(names)
    if (!any(clash)) return(names)
    names[clash] <- paste0(names[clash], suffix)
  }
}

#' Filtering joins filter rows from `x` based on the presence or absence of
#' matches in `y`:
#'
#' * `semi_join()` return all rows from `x` with a match in `y`.
#' * `anti_join()` return all rows from `x` with*out* a match in `y`.
#'
#' @param x,y The `data.frame`s to join.
#' @param by A character vector of variables to join by. If `NULL`, the default,
#' `*_join()` will do a natural join, using all variables with common names
#' across the two tables. A message lists the variables so that you can check
#' they're right (to suppress the message, simply explicitly list the variables
#' that you want to join).
#'
#' To join by different variables on x and y use a named vector. For example, `by = c("a" = "b")` will match `x.a` to
#' `y.b`.
#' @param copy Ignored. Included for compatibility with `dplyr`, where it allows `y` to come from a different data
#' source.
#' @param ... Ignored. Included for compatibility with `dplyr`.
#' @param na_matches Should `NA` and `NaN` values match one another?
#'
#' The default, `"na"`, treats two `NA` or two `NaN` values as equal, like `%in%` and [match()].
#'
#' Use `"never"` to always treat two `NA` or `NaN` values as different, so that a row of `x` with a missing value in
#' any of its keys never has a match in `y`.
#'
#' @examples
#' table1 <- data.frame(
#'   pupil = rep(1:3, each = 2),
#'   test = rep(c("A", "B"), 3),
#'   score = c(60, 70, 65, 80, 85, 70),
#'   stringsAsFactors = FALSE
#' )
#' table2 <- table1[c(1, 3, 4), ]
#'
#' table1 %>% anti_join(table2, by = c("pupil", "test"))
#' table1 %>% semi_join(table2, by = c("pupil", "test"))
#'
#' sensors <- data.frame(site = c("north", NA, "south"), reading = c(4.2, 3.9, 5.1))
#' sites <- data.frame(site = c("north", NA))
#' semi_join(sensors, sites, by = "site")
#' semi_join(sensors, sites, by = "site", na_matches = "never")
#'
#' @name filter_joins
NULL

#' @rdname filter_joins
#' @export
anti_join <- function(x, y, by = NULL, copy = FALSE, ..., na_matches = c("na", "never")) {
  filter_join_worker(x, y, by, na_matches, type = "anti")
}

#' @rdname filter_joins
#' @export
semi_join <- function(x, y, by = NULL, copy = FALSE, ..., na_matches = c("na", "never")) {
  filter_join_worker(x, y, by, na_matches, type = "semi")
}

filter_join_worker <- function(x, y, by = NULL, na_matches = c("na", "never"), type = c("anti", "semi")) {
  type <- match.arg(type, choices = c("anti", "semi"), several.ok = FALSE)
  na_matches <- match.arg(arg = na_matches, choices = c("na", "never"), several.ok = FALSE)
  by <- join_key_names(by, names(x), names(y))
  keys <- join_keys(x, y, by, never_na = na_matches == "never")
  rows <- !is.na(keys$x_ids) & keys$x_ids %in% keys$y_ids
  if (type == "anti") rows <- !rows
  res <- x[rows, , drop = FALSE]
  rownames(res) <- NULL
  reconstruct_attrs(res, x)
}

#' Nest Join
#'
#' `nest_join()` keeps every row and column of `x` and adds one list column. Each element of that column is a
#' `data.frame` holding the rows of `y` whose keys match the row of `x`. A row of `x` without a match in `y` gets a
#' `data.frame` with zero rows.
#'
#' As rows of `x` are never dropped or repeated, the result always has as many rows as `x`. The other joins can be
#' built on top of it. Counting the rows of each nested `data.frame` tells you which rows `semi_join()` and
#' `anti_join()` would keep, and expanding the nested rows back out gives the result of `inner_join()` or, if the empty
#' matches become missing values, `left_join()`.
#'
#' @param x,y The `data.frame`s to join.
#' @param by A character vector naming the key columns. With `NULL`, the default, the keys are every column name that
#' `x` and `y` share, and a message reports them; pass `by` yourself to silence the message.
#'
#' Name the elements of `by` when the keys have different names in the two tables: `by = c("a" = "b")` pairs column
#' `a` of `x` with column `b` of `y`.
#'
#' `by = character()` uses no keys, so every row of `x` is paired with the whole of `y`.
#' @param copy Ignored. Included for compatibility with `dplyr`, where it allows `y` to come from a different data
#' source.
#' @param keep `logical(1)`. Should the key columns of `y` also appear in the nested `data.frame`s?
#' @param name `character(1)`. The name of the new list column. With `NULL`, the default, the column is named after
#' the expression passed as `y`, abbreviated as the automatic names of [summarise()].
#' @param ... Ignored. Included for compatibility with `dplyr`.
#'
#' @return
#' A `data.frame` with the rows and columns of `x` and a list column, `name`, of `data.frame`s. The join keys of `x`
#' are coerced to the common type of the keys in `x` and `y`. Groups are taken from `x`.
#'
#' @examples
#' customers <- data.frame(id = 1:3, customer = c("Ana", "Ben", "Chloe"))
#' orders <- data.frame(id = c(1L, 1L, 3L, 4L), item = c("tea", "jam", "bread", "milk"))
#'
#' # Ben (id 2) has no orders, so gets a zero row data.frame
#' res <- nest_join(customers, orders, by = "id")
#' res$orders
#'
#' # Keep the key column in the nested data and choose the column name
#' nest_join(customers, orders, by = "id", keep = TRUE, name = "purchases")$purchases
#'
#' # Counting the orders of each customer gives semi_join() and anti_join()
#' n_orders <- vapply(res$orders, nrow, integer(1L))
#' res[n_orders > 0L, c("id", "customer")]  # semi_join(customers, orders, by = "id")
#' res[n_orders == 0L, c("id", "customer")] # anti_join(customers, orders, by = "id")
#'
#' # Expanding the orders back out gives inner_join()
#' expand_matches <- function(x, nested) {
#'   n <- vapply(nested, nrow, integer(1L))
#'   cbind(x[rep(seq_len(nrow(x)), n), , drop = FALSE], do.call(rbind, nested), row.names = NULL)
#' }
#' expand_matches(res[c("id", "customer")], res$orders) # inner_join(customers, orders, by = "id")
#'
#' # and left_join() once each empty match becomes a row of missing values
#' filled <- lapply(
#'   res$orders,
#'   function(o) if (nrow(o) == 0L) o[NA_integer_, , drop = FALSE] else o
#' )
#' expand_matches(res[c("id", "customer")], filled) # left_join(customers, orders, by = "id")
#'
#' @export
nest_join <- function(x, y, by = NULL, copy = FALSE, keep = FALSE, name = NULL, ...) {
  UseMethod("nest_join")
}

#' @export
nest_join.data.frame <- function(x, y, by = NULL, copy = FALSE, keep = FALSE, name = NULL, ...) {
  nest_col <- if (is.null(name)) auto_label(substitute(y)) else name
  by <- join_key_names(by, names(x), names(y))

  n_x <- nrow(x)
  n_y <- nrow(y)
  keys <- join_keys(x, y, by)
  out <- as.list(.subset(x))
  out[by$x] <- keys$x
  x_ids <- keys$x_ids
  y_rows <- split_rows(keys$y_ids, keys$n)

  y_cols <- if (isTRUE(keep)) names(y) else setdiff(names(y), by$y)
  y_data <- new_data_frame(as.list(.subset(y, y_cols)), n_y)
  # Slice `y` once per matched key rather than once per row of `x`; keys missing from `y` give a 0-row data.frame
  used <- unique(x_ids)
  nested <- vector("list", length(y_rows))
  nested[used] <- lapply(y_rows[used], function(rows) {
    res <- y_data[rows, , drop = FALSE]
    rownames(res) <- NULL
    res
  })
  out[[nest_col]] <- nested[x_ids]

  out <- new_data_frame(out, n_x)
  reconstruct_attrs(out, x)
}

#' Find the key columns of a join
#'
#' @param by The `by` argument of a join: `NULL` for a natural join, otherwise a character vector whose names, where
#' given, are the keys in `x`.
#' @param x_names,y_names `character(n)`. The column names of `x` and `y`.
#' @return A `list` with `x` and `y`, the names of the key columns in `x` and `y`.
#' @noRd
join_key_names <- function(by, x_names, y_names) {
  if (is.null(by)) {
    by <- intersect(x_names, y_names)
    if (length(by) == 0L) {
      stop(
        "`by` must be supplied when `x` and `y` have no common variables.\n",
        "i use `by = character()` to perform a cross-join."
      )
    }
    join_message(by)
  }
  by_x <- names(by)
  if (is.null(by_x)) by_x <- by
  by_x[by_x == ""] <- by[by_x == ""]
  by_y <- unname(by)
  check_join_columns(by_x, x_names)
  check_join_columns(by_y, y_names)
  list(x = unname(by_x), y = by_y)
}

join_message <- function(by) {
  if (length(by) > 1L) {
    message("Joining, by = c(\"", paste0(by, collapse = "\", \""), "\")\n", sep = "")
  } else {
    message("Joining, by = \"", by, "\"\n", sep = "")
  }
}

check_join_columns <- function(vars, names) {
  missing <- setdiff(vars, names)
  if (length(missing) > 0L) {
    stop("Join columns must be present in data.\nx Problem with ", paste0("`", missing, "`", collapse = ", "), ".")
  }
}

#' Cast the keys of a join and identify their values
#'
#' @param x,y The `data.frame`s to join.
#' @param by A `list` with `x` and `y`, the names of the key columns, as returned by `join_key_names()`.
#' @param mutating `logical(1)`. Is the join a mutating join? These report incompatible types differently.
#' @param never_na `logical(1)`. Should keys containing `NA` or `NaN` never match?
#' @return A `list` with
#' * `x` and `y`: `list`s of the key columns of `x` and `y`, cast to their common types;
#' * `x_ids` and `y_ids`: an `integer` id for each row of `x` and of `y`, which is the same for rows with the same
#'   keys and `NA` for rows which can never match;
#' * `n`: the number of distinct ids.
#' @noRd
join_keys <- function(x, y, by, mutating = FALSE, never_na = FALSE) {
  n_x <- nrow(x)
  casts <- lapply(seq_along(by$x), function(i) {
    join_key_cast(.subset2(x, by$x[i]), .subset2(y, by$y[i]), by$x[i], mutating = mutating)
  })
  keys <- lapply(casts, `[[`, "key")
  ids <- group_ids(keys, n = n_x + nrow(y))
  if (never_na && length(keys) > 0L) ids[Reduce(`|`, lapply(keys, is.na))] <- NA_integer_
  list(
    x = lapply(casts, `[[`, "x"),
    y = lapply(casts, `[[`, "y"),
    x_ids = ids[seq_len(n_x)],
    y_ids = ids[n_x + seq_len(nrow(y))],
    n = max(ids, 0L, na.rm = TRUE)
  )
}

#' Cast a pair of join keys to their common type
#'
#' Factors with different levels combine to a factor of all levels, a
#' factor and a character vector combine to a character vector, numbers combine to the widest numeric type and a
#' `Date` combines with a `POSIXct` to a `POSIXct`. Any other combination of types is an error.
#'
#' @param x_col,y_col The key columns of `x` and `y`.
#' @param name `character(1)`. The name of the key in `x`, used in errors.
#' @param mutating `logical(1)`. Is the key for a mutating join? These report incompatible types differently.
#' @return A `list` with `x` and `y`, `x_col` and `y_col` cast to the common type, and `key`, the values of `x_col` and
#' then `y_col` in a form that `group_ids()` can compare.
#' @noRd
join_key_cast <- function(x_col, y_col, name, mutating = FALSE) {
  # An all `NA` logical vector has no type of its own and takes the type of the other key
  if (is_all_na_logical(x_col) && !is_all_na_logical(y_col)) x_col <- y_col[rep(NA_integer_, length(x_col))]
  if (is_all_na_logical(y_col)) y_col <- x_col[rep(NA_integer_, length(y_col))]

  x_class <- join_key_class(x_col)
  y_class <- join_key_class(y_col)
  if (x_class[["kind"]] != y_class[["kind"]]) {
    x_type <- x_class[["type"]]
    y_type <- y_class[["type"]]
    if (mutating) {
      stop(
        "Can't join on `x$", name, "` x `y$", name, "` because of incompatible types.\n",
        "i `x$", name, "` is of type <", x_type, ">.\n",
        "i `y$", name, "` is of type <", y_type, ">."
      )
    }
    stop("Can't combine `", name, "` <", x_type, "> and `", name, "` <", y_type, ">.")
  }
  switch(
    x_class[["kind"]],
    character = join_key_cast_character(x_col, y_col),
    numeric = {
      type <- typeof(c(x_col[0L], y_col[0L]))
      if (typeof(x_col) != type) storage.mode(x_col) <- type
      if (typeof(y_col) != type) storage.mode(y_col) <- type
      list(x = x_col, y = y_col, key = c(unclass(x_col), unclass(y_col)))
    },
    datetime = join_key_cast_datetime(x_col, y_col),
    list(x = x_col, y = y_col, key = c(x_col, y_col))
  )
}

join_key_cast_character <- function(x_col, y_col) {
  if (is.factor(x_col) && is.factor(y_col)) {
    lvls <- union(levels(x_col), levels(y_col))
    if (!identical(lvls, levels(x_col))) {
      x_col <- factor(as.character(x_col), levels = lvls, ordered = is.ordered(x_col))
    }
    if (!identical(lvls, levels(y_col))) {
      y_col <- factor(as.character(y_col), levels = lvls, ordered = is.ordered(y_col))
    }
  } else {
    x_col <- as.character(x_col)
    y_col <- as.character(y_col)
  }
  list(x = x_col, y = y_col, key = c(as.character(x_col), as.character(y_col)))
}

join_key_cast_datetime <- function(x_col, y_col) {
  if (inherits(x_col, "POSIXlt")) x_col <- as.POSIXct(x_col)
  if (inherits(y_col, "POSIXlt")) y_col <- as.POSIXct(y_col)
  # A Date is cast to a POSIXct at midnight in the time zone of the other key
  if (inherits(x_col, "Date") && inherits(y_col, "POSIXct")) {
    x_col <- as.POSIXct(as.character(x_col), tz = join_key_tz(y_col))
  } else if (inherits(x_col, "POSIXct") && inherits(y_col, "Date")) {
    y_col <- as.POSIXct(as.character(y_col), tz = join_key_tz(x_col))
  }
  # Dates are days and date-times are seconds, so only compare the underlying numbers once both have the same class
  list(x = x_col, y = y_col, key = c(unclass(x_col), unclass(y_col)))
}

join_key_tz <- function(x) {
  tz <- attr(x, "tzone", exact = TRUE)
  if (is.null(tz)) "" else tz[1L]
}

#' Classify a join key
#'
#' @param x A key column.
#' @return A `character(2)` with `kind`, which keys of the same kind can be cast to a common type, and `type`, the
#' name of the type of the key in errors.
#' @noRd
join_key_class <- function(x) {
  type <- if (is.ordered(x)) {
    "ordered"
  } else if (is.factor(x)) {
    "factor"
  } else if (inherits(x, "Date")) {
    "date"
  } else if (inherits(x, c("POSIXct", "POSIXlt"))) {
    "datetime"
  } else if (is.null(attr(x, "class"))) {
    typeof(x)
  } else {
    class(x)[1L]
  }
  kind <- if (is.character(x) || is.factor(x)) {
    "character"
  } else if (type %in% c("date", "datetime")) {
    "datetime"
  } else if (type %in% c("logical", "integer", "double") && is.null(attr(x, "class"))) {
    "numeric"
  } else {
    paste(class(x), collapse = "/")
  }
  c(kind = kind, type = type)
}

#' Name an unnamed expression
#'
#' The automatic name of an unnamed expression, as used by `summarise()` and for the default `name` of `nest_join()`.
#' Short expressions are named by their one-line deparse. Long ones are abbreviated with `...` so that the name stays
#' readable:
#'
#' * A symbol is named after itself, and `.data$x` and `.data[["x"]]` after the column `x`.
#' * A binary operator call longer than 60 characters keeps its operator and as many of its operands as fit, the left
#'   one first, e.g. `... %>% select(a, b)`. An operand which R deparses over several lines, such as a `{` block, is
#'   always replaced by `...`.
#' * Any other call is abbreviated when R itself deparses it over several lines. It keeps the head of the call, e.g.
#'   `mean(...)`, `{ ... }` or `function(x) ...`.
#'
#' When `env` is given, the subscript of each `.data[[...]]` is first replaced by its value in `env`, so that with
#' `var <- "x"`, `.data[[var]]` is named `x` and `mean(.data[[var]])` is named `mean(.data[["x"]])`.
#'
#' The names match those of `dplyr`, except that the limit of 60 characters is fixed and counts characters rather than
#' bytes, and that `?` and `:=` are treated as prefix calls, as R prints them.
#'
#' @param expr An unevaluated expression.
#' @param env An `environment` in which to evaluate the subscripts of `.data[[...]]`, or `NULL` to leave them as they
#' are.
#' @return `character(1)`. The name.
#' @noRd
auto_label <- function(expr, env = NULL) {
  if (!is.null(env)) expr <- inline_data_subscripts(expr, env)
  if (is.symbol(expr)) return(as.character(expr))
  if (!is.call(expr)) return(one_line(expr))
  col <- data_pronoun_name(expr)
  if (!is.null(col)) return(col)

  line <- one_line(expr)
  # Operators are found by asking R's parser rather than by listing them, so that anything R prints in prefix form
  # (`?`, `:=`, subsetting, unary operators) is not mistaken for a binary operator
  parts <- split_binary_call(line)
  if (!is.null(parts)) {
    # An operand that R wraps (a `{` block, say) is never shown, however short its one-line text is
    wraps <- vapply(as.list(expr)[2:3], function(x) length(deparse(x, width.cutoff = 60L)) > 1L, NA)
    return(if (nchar(line) > 60L || any(wraps)) abbreviate_binary(parts, wraps) else line)
  }
  # Any other call is abbreviated exactly when R itself would wrap it over several lines
  if (length(deparse(expr, width.cutoff = 60L)) > 1L) abbreviate_call(expr) else line
}

#' Deparse an expression to a single line
#'
#' @param expr An R object.
#' @return `character(1)`. The deparsed expression, with any lines R still breaks joined by a space.
#' @noRd
one_line <- function(expr) paste(deparse(expr, width.cutoff = 500L), collapse = " ")

#' Name a column taken from the `.data` pronoun
#'
#' `.data$x` and `.data[["x"]]` are named after the column, but only when they are the whole expression.
#'
#' @param expr A call.
#' @return `character(1)`. The name of the column, or `NULL` when `expr` does not take a column from `.data`.
#' @noRd
data_pronoun_name <- function(expr) {
  if (length(expr) != 3L || !identical(expr[[2L]], as.name(".data"))) return(NULL)
  col <- expr[[3L]]
  if (identical(expr[[1L]], as.name("$")) && is.symbol(col)) return(as.character(col))
  if (identical(expr[[1L]], as.name("[[")) && is.character(col) && length(col) == 1L) col else NULL
}

#' Replace the subscripts of `.data[[...]]` by their values
#'
#' A subscript which is not a literal, e.g. `var` in `.data[[var]]`, is evaluated in `env`. It is replaced when its
#' value is a single atomic value, and left as it is otherwise, including when it can't be evaluated.
#'
#' @param expr An unevaluated expression.
#' @param env An `environment` in which to evaluate the subscripts.
#' @return `expr`, with the subscripts replaced.
#' @noRd
inline_data_subscripts <- function(expr, env) {
  if (!is.call(expr)) return(expr)
  if (is_computed_data_subscript(expr)) {
    value <- tryCatch(eval(expr[[3L]], env), error = function(e) NULL)
    if (is.atomic(value) && length(value) == 1L) expr[[3L]] <- value
    return(expr)
  }
  for (i in seq_along(expr)[-1L]) {
    if (is.call(expr[[i]])) expr[[i]] <- inline_data_subscripts(expr[[i]], env)
  }
  expr
}

#' Test whether a call takes a column from `.data` by a computed subscript
#'
#' @param expr A call.
#' @return `logical(1)`. `TRUE` for `.data[[i]]` where `i` is a symbol or a call rather than a literal.
#' @noRd
is_computed_data_subscript <- function(expr) {
  length(expr) == 3L && identical(expr[[1L]], as.name("[[")) && identical(expr[[2L]], as.name(".data")) &&
    (is.call(expr[[3L]]) || is.symbol(expr[[3L]]))
}

#' Split a binary operator call into its parts
#'
#' The one-line deparse of a call is parsed again to find out whether R reads it as a binary operator call. Operand
#' text is cut from the line so that it keeps any brackets R put in. Only the columns of terminal tokens are used,
#' because the columns of expression nodes can count bytes rather than characters.
#'
#' @param line `character(1)`. The one-line deparse of a call, as given by `one_line()`.
#' @return A `list` with the text of the left operand `lhs`, the operator `op` and the right operand `rhs`, or `NULL`
#' when `line` is not a binary operator call.
#' @noRd
split_binary_call <- function(line) {
  # The parser counts bytes rather than characters in text it does not know to be UTF-8
  if (l10n_info()[["UTF-8"]]) Encoding(line) <- "UTF-8"
  data <- tryCatch(utils::getParseData(parse(text = line, keep.source = TRUE)), error = function(e) NULL)
  if (is.null(data)) return(NULL)
  top <- data$id[data$parent == 0L]
  if (length(top) != 1L) return(NULL)
  kids <- data[data$parent == top, ]
  kids <- kids[order(kids$col1), ]
  if (!has_binary_shape(kids$token)) return(NULL)
  terminals <- data[data$terminal, ]
  op_start <- kids$col1[2L]
  op_end <- kids$col2[2L]
  list(
    lhs = operand_text(line, terminals, 1L, op_start - 1L),
    op = kids$text[2L],
    rhs = operand_text(line, terminals, op_end + 1L, nchar(line))
  )
}

#' Test whether parse data has the shape of a binary operator call
#'
#' A binary operator call has an operand on each side of an operator. `$` and `@` have a name rather than an
#' expression on the right.
#'
#' @param tokens `character(n)`. The tokens of the children of the top-level node, in the order of the line.
#' @return `logical(1)`.
#' @noRd
has_binary_shape <- function(tokens) {
  length(tokens) == 3L && tokens[1L] == "expr" && tokens[2L] != "expr" &&
    tokens[3L] %in% c("expr", "SYMBOL", "SLOT", "STR_CONST")
}

#' Cut the text of an operand from a line
#'
#' R prints `/`, `%%` and `%/%` without spaces, but an abbreviated label shows them with spaces, so they are spaced
#' wherever they occur in the operand.
#'
#' @param line `character(1)`. The one-line deparse of the whole call.
#' @param terminals A `data.frame`. The terminal tokens of the parse data of `line`.
#' @param from,to `integer(1)`. The first and last characters of the operand in `line`.
#' @return `character(1)`. The text of the operand, without surrounding spaces.
#' @noRd
operand_text <- function(line, terminals, from, to) {
  text <- substr(line, from, to)
  ops <- terminals[terminals$col1 >= from & terminals$col2 <= to & terminals$text %in% c("/", "%%", "%/%"), ]
  for (i in rev(order(ops$col1))) {
    start <- ops$col1[i] - from + 1L
    end <- ops$col2[i] - from + 1L
    text <- paste0(substr(text, 1L, start - 1L), " ", ops$text[i], " ", substr(text, end + 1L, nchar(text)))
  }
  gsub("^ +| +$", "", text)
}

#' Abbreviate a binary operator call
#'
#' The left operand has priority: the label is the first of `lhs op ...`, `... op rhs` and `... op ...` which fits in
#' 60 characters. Each `...` costs three characters.
#'
#' @param parts A `list` as returned by `split_binary_call()`.
#' @param wraps `logical(2)`. Whether R deparses each operand over several lines, in which case it is never shown.
#' @return `character(1)`. The label.
#' @noRd
abbreviate_binary <- function(parts, wraps) {
  op <- if (parts$op %in% c("^", ":", "$", "@")) parts$op else paste0(" ", parts$op, " ")
  if (!wraps[1L] && nchar(parts$lhs) + nchar(op) + 3L <= 60L) return(paste0(parts$lhs, op, "..."))
  if (!wraps[2L] && 3L + nchar(op) + nchar(parts$rhs) <= 60L) return(paste0("...", op, parts$rhs))
  paste0("...", op, "...")
}

#' Abbreviate a call other than a binary operator call
#'
#' The head of the call is kept and the rest is replaced by `...`.
#'
#' @param expr A call which R deparses over several lines.
#' @return `character(1)`. The label.
#' @noRd
abbreviate_call <- function(expr) {
  head <- expr[[1L]]
  name <- if (is.symbol(head)) as.character(head) else ""
  if (length(expr) == 2L && name %in% c("-", "+", "!", "~")) return(paste0(name, "..."))
  if (!nzchar(name)) return(paste0(one_line(head), "(...)"))
  switch(
    name,
    "(" = "(...)",
    "[" = "...[]",
    "[[" = "...[[]]",
    "{" = "{ ... }",
    "if" = "if (...) NULL",
    "for" = "for (... in NULL) NULL",
    "while" = "while (...) NULL",
    "repeat" = "repeat ...",
    "function" = abbreviate_function(expr),
    paste0(paste(deparse(head, backtick = TRUE), collapse = " "), "(...)")
  )
}

#' Abbreviate a function definition
#'
#' The header is deparsed with an empty body, which gives the same wrapping as the whole function. When the formals
#' wrap, only the first line is kept.
#'
#' @param expr A call to `function`.
#' @return `character(1)`. The label, e.g. `function(x) ...`.
#' @noRd
abbreviate_function <- function(expr) {
  header <- deparse(as.call(list(as.name("function"), expr[[2L]], NULL, NULL)), width.cutoff = 60L)
  if (length(header) == 1L) sub("NULL$", "...", header) else paste0(header[1L], "...")
}

as_function <- function(x, env = parent.frame()) {
  if (is.function(x)) return(x)
  if (is_formula(x)) {
    if (length(x) > 2) stop("Can't convert a two-sided formula to a function")
    env <- attr(x, ".Environment", exact = TRUE)
    rhs <- as.list(x)[[2]]
    return(as.function(list(... = substitute(), .x = quote(..1), .y = quote(..2), . = quote(..1), rhs), envir = env))
  }
  if (is_string(x)) return(get(x, envir = env, mode = "function"))
  stop("Can't convert an object of class ", class(x), " to a function.")
}

is_formula <- function(x) {
  inherits(x, "formula")
}

#' Check whether two objects are the same lambda, whatever their environments
#'
#' A lambda written in an expression is a new formula each time the expression is evaluated, so two formulas made by
#' the same code differ in their environment alone. `as_function()` gives such formulas the same function but for its
#' environment.
#'
#' @param x,y Objects to compare.
#' @return `logical(1)`. `TRUE` if `x` and `y` are both one-sided formulas with the same right-hand side.
#' @noRd
is_same_lambda <- function(x, y) {
  is_formula(x) && length(x) == 2L && is_formula(y) && identical(x[[2L]], y[[2L]])
}

is_string <- function(x) {
  is.character(x) && length(x) == 1L
}

is_wholenumber <- function(x) {
  x %% 1L == 0L
}

names_are_invalid <- function(x) {
  x == "" | is.na(x)
}

have_name <- function(x) {
  nms <- names(x)
  if (is.null(nms)) rep(FALSE, length(x)) else !names_are_invalid(nms)
}

#' Turn an am atomic vector into a list of symbols
#'
#' @return
#' A `list` of symbols.
#'
#' @example
#' as_symbols(c("am", "cyl"))
#'
#' @noRd
as_symbols <- function(x) {
  lapply(x, as.symbol)
}

#' Build one call which evaluates several expressions together
#'
#' `filter()` and `slice()` give each group all of their expressions before the next group, so they evaluate them as
#' one expression, a call to `list()`, through `eval_groups()`.
#'
#' @param exprs A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @return A call to `base::list()` with `exprs` as its unnamed arguments.
#' @noRd
list_call <- function(exprs) {
  as.call(c(list(base::list), unname(exprs)))
}

#' Compute lagged or leading values
#'
#' Find the "previous" (`lag()`) or "next" (`lead()`) values in a vector. Useful for comparing values behind of or ahead
#' of the current values.
#'
#' @param x A `vector` of values
#' @param n A positive `integer(1)`, giving the number of positions to lead or lag by.
#' @param default The value used for non-existent rows (default: `NA`).
#'
#' @examples
#' lag(1:5)
#' lead(1:5)
#'
#' x <- 1:5
#' data.frame(behind = lag(x), x, ahead = lead(x))
#'
#' # If you want to look more rows behind or ahead, use `n`
#' lag(1:5, n = 1)
#' lag(1:5, n = 2)
#'
#' lead(1:5, n = 1)
#' lead(1:5, n = 2)
#'
#' # If you want to define a value for non-existing rows, use `default`
#' lag(1:5)
#' lag(1:5, default = 0)
#'
#' lead(1:5)
#' lead(1:5, default = 6)
#'
#' @export
lag <- function(x, n = 1L, default = NA) {
  if (inherits(x, "ts")) stop("`x` must be a vector, not a `ts` object, do you want `stats::lag()`?")
  if (length(n) != 1L || !is.numeric(n) || n < 0L) stop("`n` must be a nonnegative integer scalar")
  if (n == 0L) return(x)
  tryCatch(
    storage.mode(default) <- typeof(x),
    warning = function(w) {
      stop("Cannot convert `default` <", typeof(default), "> to `x` <", typeof(x), ">")
    }
  )
  xlen <- length(x)
  n <- pmin(n, xlen)
  res <- c(rep(default, n), x[seq_len(xlen - n)])
  attributes(res) <- attributes(x)
  res
}

#' @rdname lag
#' @export
lead <- function(x, n = 1L, default = NA) {
  if (length(n) != 1L || !is.numeric(n) || n < 0L) stop("n must be a nonnegative integer scalar")
  if (n == 0L) return(x)
  tryCatch(
    storage.mode(default) <- typeof(x),
    warning = function(w) {
      stop("Cannot convert `default` <", typeof(default), "> to `x` <", typeof(x), ">")
    }
  )
  xlen <- length(x)
  n <- pmin(n, xlen)
  res <- c(x[-seq_len(n)], rep(default, n))
  attributes(res) <- attributes(x)
  res
}

#' Build a list
#'
#' @description
#' `lst()` constructs a list, similar to [base::list()], but where components
#' are built sequentially. When defining a component, you can refer to components
#' created earlier in the call. `lst()` also generates missing names
#' automatically.
#'
#' @param ... Named or unnamed elements of a list. If the element is unnamed, its
#' expression will be used as its name.
#'
#' @return A named list.
#' @export
#' @examples
#' # the value of n can be used immediately in the definition of x
#' lst(n = 5, x = runif(n))
#'
#' # missing names are constructed from user's input
#' lst(1:3, z = letters[4:6], runif(3))
#'
#' a <- 1:3
#' b <- letters[4:6]
#' lst(a, b)

lst <- function(...) {
  env <- parent.frame()
  fn_call <- match.call()
  list_to_eval <- as.list(fn_call)[-1]

  out <- vector(mode = "list", length = length(list_to_eval))
  names(out) <- names(list_to_eval)
  exprs <- lapply(substitute(list(...)), deparse)[-1]
  for (element in seq_along(list_to_eval)) {
    value <- list_to_eval[[element]]
    if (is.language(value)) {
      # need to update the environment in which the values are obtained
      # ex: lst(a = 1, a = a + 1, b = a), 'b' needs the updated value of 'a',
      # not its initial value.
      # restrict the environment to the previous elements of the list (and
      # to the last value for each name if there are duplicated names). Other
      # variables are looked up in the caller's environment, not in lst() itself.
      value <- eval(
        value,
        envir = drop_dup_list(out[seq_len(element - 1L)]),
        enclos = env
      )
    }
    if (is.null(value)) {
      out[element] <- list(NULL)
    } else {
      out[[element]] <- value
    }

    # this naming part needs to happen at the end of the loop to avoid error
    # with lst(NULL)
    invalid_name <- is.null(names(out)[element]) ||
      is.na(names(out)[element]) ||
      names(out)[element] == ""

    if (invalid_name) {
      if (exprs[[element]] != "NULL" || (exprs[[element]] == "NULL" && is.null(out[[element]]))) {
        names(out)[element] <- exprs[[element]]
      }
    }
  }
  out
}

#' Drop List Duplicated
#' If several elements of a list have the same name, only keep the last one with this name.
#' @examples
#' list(a = 1, a = 2, b = 1)
#' # list(a = 2, b = 1)
#' @noRd
drop_dup_list <- function(x) {

  list_names <- names(x)
  if (identical(list_names, unique(list_names))) return(x)

  count <- table(list_names)
  dupes <- names(count[count > 1])
  uniques <- names(count[count == 1])

  to_drop <- do.call(c, lapply(
    dupes,
    function(x) {
      matches <- which(list_names == x)
      matches[-length(matches)]
    }
  ))
  x[uniques] <- Filter(Negate(is.null), x[uniques])

  return(x[-to_drop])

}

#' Create or transform variables
#'
#' `mutate()` adds new variables and preserves existing ones; `transmute()` adds new variables and drops existing ones.
#' Both functions preserve the number of rows of the input. New variables overwrite existing variables of the same name.
#' Variables can be removed by setting their value to `NULL`.
#'
#' @section Useful mutate functions:
#'
#' * [`+`], [`-`], [log()], etc., for their usual mathematical meanings
#'
#' * [lead()], [lag()]
#'
#' * [dense_rank()], [min_rank()], [percent_rank()], [row_number()], [cume_dist()], [ntile()]
#'
#' * [cumsum()], [cummin()], [cummax()]
#'
#' * [na_if()], [coalesce()]
#'
#' * [if_else()], [recode()], [case_when()]
#'
#' @section Variables made inside expressions:
#' A variable assigned inside an expression, e.g. `{ tmp <- x * 2; tmp + 1 }`, can be used by the later expressions of
#' the same call. On grouped data, each group has its own variables, so a variable assigned while evaluating one group
#' is never seen by the next group. This differs from `dplyr` 1.0.10, where such a variable can leak into the groups
#' evaluated after it.
#'
#' @section Results of incompatible types across groups:
#' On grouped data, the results of an expression for each group are combined into one column. When two results have
#' incompatible types, e.g. a character in one group and a double in another, there is an error which names the type
#' of the results before the incompatible one and the type of the incompatible one, as in `dplyr` 1.0.10, with these
#' differences:
#' * A factor is named `<factor>` and a data frame `<data.frame>`. `dplyr` adds a hash of the levels of a factor and the
#'   types of the columns of a data frame, e.g. `<data.frame< a: double b: character >>`.
#' * When factors and character vectors come before the incompatible result, the group named for the results before it
#'   can differ. For example, with a factor, `"b"` and `1` as the results of groups 1 to 3, `dplyr` names group 1 as
#'   `<character>` and `poorman` names group 2.
#'
#' @param .data A `data.frame`.
#' @param ... Name-value pairs of expressions, each with length `1L`. The name of each argument will be the name of a
#' new column and the value will be its corresponding value. Use a `NULL` value in `mutate` to drop a variable. New
#' variables overwrite existing variables of the same name.
#'
#' A name can also be given with `:=`, e.g. `total := sum(x)`. A string on the left of `:=` is a `gluestick` template
#' which is filled in from the calling environment, so that a name can be built from a variable, e.g.
#' `"{var}_mean" := mean(x)`.
#'
#' @examples
#' mutate(mtcars, mpg2 = mpg * 2)
#' mtcars %>% mutate(mpg2 = mpg * 2)
#' mtcars %>% mutate(mpg2 = mpg * 2, cyl2 = cyl * 2)
#'
#' # Newly created variables are available immediately
#' mtcars %>% mutate(mpg2 = mpg * 2, mpg4 = mpg2 * 2)
#'
#' # You can also use mutate() to remove variables and modify existing variables
#' mtcars %>% mutate(
#'   mpg = NULL,
#'   disp = disp * 0.0163871 # convert to litres
#' )
#'
#' # By default, new columns are placed on the far right.
#' # You can override this with `.before` or `.after`.
#' df <- data.frame(x = 1, y = 2)
#' df %>% mutate(z = x + y)
#' df %>% mutate(z = x + y, .before = 1)
#' df %>% mutate(z = x + y, .after = x)
#'
#' # By default, mutate() keeps all columns from the input data.
#' # You can override with `.keep`
#' df <- data.frame(
#'   x = 1, y = 2, a = "a", b = "b",
#'   stringsAsFactors = FALSE
#' )
#' df %>% mutate(z = x + y, .keep = "all") # the default
#' df %>% mutate(z = x + y, .keep = "used")
#' df %>% mutate(z = x + y, .keep = "unused")
#' df %>% mutate(z = x + y, .keep = "none") # same as transmute()
#'
#' # mutate() vs transmute --------------------------
#' # mutate() keeps all existing variables
#' mtcars %>%
#'   mutate(displ_l = disp / 61.0237)
#'
#' # transmute keeps only the variables you create
#' mtcars %>%
#'   transmute(displ_l = disp / 61.0237)
#'
#' @name mutate
#' @export
mutate <- function(.data, ...) {
  UseMethod("mutate")
}

#' @rdname mutate
#' @param .keep  This argument allows you to control which columns from `.data` are retained in the output:
#'
#' * `"all"`, the default, retains all variables.
#' * `"used"` keeps any variables used to make new variables; it's useful for checking your work as it displays inputs
#'   and outputs side-by-side.
#' * `"unused"` keeps only existing variables **not** used to make new variables.
#' * `"none"`, only keeps grouping keys (like [transmute()]).
#'
#' Grouping variables are always kept, unconditional to `.keep`.
#' @param .before,.after <[`poor-select`][select_helpers]> Optionally, control where new columns should appear (the
#' default is to add to the right hand side). See [relocate()] for more details.
#' @export
mutate.data.frame <- function(
  .data,
  ...,
  .keep = c("all", "used", "unused", "none"),
  .before = NULL,
  .after = NULL
) {
  keep <- match.arg(arg = .keep, choices = c("all", "used", "unused", "none"), several.ok = FALSE)
  env <- parent.frame()
  mutate_cols(
    .data = .data,
    dots = dotdotdot(..., .env = env),
    env = env,
    keep = keep,
    before = substitute(.before),
    after = substitute(.after)
  )
}

## -- Helpers ----------------------------------------------------------------------------------------------------------

#' Add new columns and keep the requested columns
#'
#' The body of `mutate()`, which takes its expressions and environment explicitly so that verbs built on it, e.g.
#' `transmute()`, can evaluate in the frame of their own caller.
#'
#' @param .data A `data.frame`.
#' @param dots A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @param keep `character(1)`. One of `"all"`, `"used"`, `"unused"` or `"none"`, as `mutate(.keep)`.
#' @param before,after Unevaluated `.before` and `.after` arguments of `mutate()`.
#' @return A `data.frame`.
#' @noRd
mutate_cols <- function(.data, dots, env, keep = "all", before = NULL, after = NULL) {
  res <- mutate_df(.data = .data, dots = dots, env = env)
  data <- res$data
  new_cols <- res$new_cols

  if (!is.null(before) || !is.null(after)) {
    new <- setdiff(new_cols, names(.data))
    data <- do.call(relocate, c(list(.data = data), new, .before = before, .after = after))
  }

  if (keep == "all") {
    data
  } else if (keep == "unused") {
    unused <- setdiff(colnames(.data), res$used_cols)
    keep <- intersect(colnames(data), c(group_vars(.data), unused, new_cols))
    select(.data = data, keep)
  } else if (keep == "used") {
    keep <- intersect(colnames(data), c(group_vars(.data), res$used_cols, new_cols))
    select(.data = data, keep)
  } else if (keep == "none") {
    keep <- c(setdiff(group_vars(.data), new_cols), intersect(new_cols, colnames(data)))
    select(.data = data, keep)
  }
}

#' Compute new columns
#'
#' The expressions are evaluated for each group by `eval_groups()`. The results of each are combined across the groups
#' by `combine_groups()` and put back into the order of the rows.
#'
#' @param .data A `data.frame`.
#' @param dots A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @return A `list` with `data`, `.data` with the new columns, `used_cols`, the columns of `.data` used by the
#' expressions, and `new_cols`, the names of the new columns.
#' @noRd
mutate_df <- function(.data, dots, env) {
  if (length(dots) == 0L) return(list(data = .data, used_cols = NULL, new_cols = NULL))
  used <- unname(do.call(c, lapply(dots, find_used)))
  used <- used[used %in% colnames(.data)]
  res <- eval_groups(.data, dots, env, group_size_rule, drop_null = TRUE)
  order <- ungroup_order(res$rows, .row_names_info(.data, 2L))
  new_cols <- character()
  for (i in seq_along(dots)) {
    col <- combine_groups(res, i)
    if (res$unnamed[[i]] && is.data.frame(col)) {
      # The columns are spread, so they are put in order one by one, which is faster than slicing the data frame
      for (j in names(col)) {
        .data[[j]] <- if (is.null(order)) .subset2(col, j) else slice_column(.subset2(col, j), order)
      }
      new_cols <- c(new_cols, names(col))
    } else {
      if (!is.null(order)) col <- vec_slice(col, order)
      .data[[res$labels[[i]]]] <- col
      new_cols <- c(new_cols, res$labels[[i]])
    }
  }
  groups <- group_vars(.data)
  if (any(groups %in% new_cols)) .data <- groups_set(.data, groups)
  list(data = .data, used_cols = used, new_cols = new_cols)
}

#' Recursively find used variables in an expression
#'
#' @param expr An expression.
#'
#' @return `character(n)`.
#'
#' @examples
#' \dontrun{
#' expr <- quote(x * var + ifelse(x < y, 1, 0) + n())
#' find_used(expr)
#' }
#'
#' @author Mark T Fairbanks, \email{mark.t.fairbanks@@gmail.com}
#'
#' @noRd
find_used <- function(expr) {
  if (is.symbol(expr)) {
    as.character(expr)
  } else {
    unique(unlist(lapply(expr[-1], find_used)))
  }
}

#' Take rows of a column of a data frame
#'
#' @param x A column of a `data.frame`.
#' @param i `integer()`. The rows to take.
#' @return The rows `i` of `x`, as `[.data.frame` takes them.
#' @noRd
slice_column <- function(x, i) {
  if (is.null(dim(x))) x[i] else x[i, , drop = FALSE]
}

#' Count the number of unique values in a set of vectors
#'
#' This is the equivalent of `length(unique(x))` for multiple vectors.
#'
#' @param ... Vectors of values.
#' @param na.rm `logical(1)`. If `TRUE` missing values don't count.
#'
#' @examples
#' x <- sample(1:10, 1e5, rep = TRUE)
#' length(unique(x))
#' n_distinct(x)
#'
#' @export
n_distinct <- function(..., na.rm = FALSE) {
  res <- do.call(cbind, list(...))
  if (isTRUE(na.rm)) res <- res[!is.na(res), , drop = FALSE]
  nrow(unique(res))
}

#' Convert values to NA
#'
#' This is a translation of the SQL command `NULLIF`. It is useful if you want to convert an annoying value to `NA`.
#'
#' @param x The vector to modify.
#' @param y The value to replace with `NA`.
#'
#' @seealso
#' [coalesce()] to replace missing values within subsequent `vector`(s) of value(s). [replace_na()] to replace `NA` with
#' a value.
#'
#' [replace_na()] to replace `NA` with a value.
#'
#' [recode()] to more generally replace values.
#'
#' @return
#' A modified version of `x` that replaces any values that are equal to `y` with `NA`.
#'
#' @examples
#' na_if(1:5, 5:1)
#'
#' x <- c(1, -1, 0, 10)
#' 100 / x
#' 100 / na_if(x, 0)
#'
#' y <- c("abc", "def", "", "ghi")
#' na_if(y, "")
#'
#' # na_if() is particularly useful inside mutate(),
#' # and is meant for use with vectors rather than entire data.frames
#' mtcars %>%
#'   mutate(cyl = na_if(cyl, 6))
#'
#' @export
na_if <- function(x, y) {
  y_len <- length(y)
  x_len <- length(x)
  if (!(y_len %in% c(1L, x_len))) stop("`y` must be length ", x_len, " (same as `x`) or 1, not ", y_len)
  x[x == y] <- NA
  x
}

#' Compare two numeric vectors
#'
#' This is a safe way of comparing if two vectors of floating point numbers are (pairwise) equal.  This is safer than
#' using `==`, because it has a built in tolerance.
#'
#' @param x,y Numeric vectors to compare
#' @param tol Tolerance of comparison.
#'
#' @examples
#' sqrt(2) ^ 2 == 2
#' near(sqrt(2) ^ 2, 2)
#'
#' @export
near <- function(x, y, tol = .Machine$double.eps^0.5) {
  abs(x - y) < tol
}

#' Nest By
#'
#' `nest_by()` is similar to [group_by()] however instead of storing the group structure in the metadata, it is made
#' explicit in the data. Each group key is given a single row within the `data.frame` and the group's data is stored
#' within a list-column of the `data.frame`.
#'
#' Currently there is no pretty-printing provided for the results of `nest_by()` and they are not useable with other
#' functions such as [mutate()].
#'
#' @inheritParams group_split
#' @param .key `character(1)`. The name of the column in which to nest the data (default: "data").
#'
#' @examples
#' mtcars %>% nest_by(am, cyl)
#' # Or equivalently
#' mtcars %>% group_by(am, cyl) %>% nest_by()
#'
#' @export
nest_by <- function(.data, ..., .key = "data", .keep = FALSE) {
  if (length(.key) != 1L || !is.character(.key)) stop("`.key` should be `character(1)`")
  if (length(.keep) != 1L || !is.logical(.keep)) stop("`.keep` should be `logical(1)`")
  UseMethod("nest_by")
}

#' @export
nest_by.data.frame <- function(.data, ..., .key = "data", .keep = FALSE) {
  .data <- group_by_caller(.data, ..., .env = parent.frame())
  nest_by(.data, .key = .key, .keep = .keep)
}

#' @export
nest_by.grouped_df <- function(.data, ..., .key = "data", .keep = FALSE) {
  if (!missing(...)) {
    stop("Can't re-group while nesting. Either `ungroup()` first or don't supply arguments to `nest_by()`")
  }
  nests <- group_split(.data, ..., .keep = TRUE)
  groups <- group_vars(.data)
  res <- lapply(
    nests,
    function(x) {
      df <- x[1, groups, drop = FALSE]
      df[[.key]] <- list(x[, !colnames(x) %in% groups, drop = FALSE])
      df
    }
  )
  res <- do.call(rbind, res)
  rownames(res) <- NULL
  res <- do.call(arrange, list(res, as.symbol(groups)))
  do.call(group_by, list(res, as.symbol(groups)))
}

#' Extract the first, last or nth value from a vector
#'
#' These are straightforward wrappers around \code{\link{[[}}. The main advantage is that you can provide an optional
#' secondary vector that defines the ordering, and provide a default value to use when the input is shorter than
#' expected.
#'
#' @param x A vector
#' @param n For `nth()`, a single integer specifying the position. Negative integers index from the end (i.e. `-1L`
#' will return the last value in the vector).
#'
#' If a double is supplied, it will be silently truncated.
#' @param order_by An optional vector used to determine the order
#' @param default A default value to use if the position does not exist in the input. This is guessed by default for
#' base vectors, where a missing value of the appropriate type is returned, and for lists, where a `NULL` is return.
#'
#' For more complicated objects, you'll need to supply this value. Make sure it is the same type as `x`.
#'
#' @return A single value. `[[` is used to do the subsetting.
#'
#' @examples
#' x <- 1:10
#' y <- 10:1
#'
#' first(x)
#' last(y)
#'
#' nth(x, 1)
#' nth(x, 5)
#' nth(x, -2)
#' nth(x, 11)
#'
#' last(x)
#' # Second argument provides optional ordering
#' last(x, y)
#'
#' # These functions always return a single value
#' first(integer())
#'
#' @export
nth <- function(x, n, order_by = NULL, default = default_missing(x)) {
  if (length(n) != 1 || !is.numeric(n)) stop("`n` must be a single integer.")
  n <- trunc(n)
  if (n == 0 || n > length(x) || n < -length(x)) return(default)
  if (n < 0) n <- length(x) + n + 1
  if (is.null(order_by)) x[[n]] else x[[order(order_by)[[n]]]]
}

#' @export
#' @rdname nth
first <- function(x, order_by = NULL, default = default_missing(x)) {
  nth(x, 1L, order_by = order_by, default = default)
}

#' @export
#' @rdname nth
last <- function(x, order_by = NULL, default = default_missing(x)) {
  nth(x, -1L, order_by = order_by, default = default)
}

default_missing <- function(x) {
  UseMethod("default_missing")
}

#' @export
default_missing.default <- function(x) {
  if (!is.object(x) && is.list(x)) NULL else x[NA_real_]
}

#' @export
default_missing.data.frame <- function(x) {
  rep(NA, nrow(x))
}

#' Forward-pipe operator
#'
#' Pipe an object forward into a function or call expression.
#'
#' @param lhs The result you are piping.
#' @param rhs Where you are piping the result to.
#'
#' @examples
#' # Basic use:
#' iris %>% head
#'
#' # Use with lhs as first argument
#' iris %>% head(10)
#'
#' # Using the dot place-holder
#' "Ceci n'est pas une pipe" %>% gsub("une", "un", .)
#'
#' # When dot is nested, lhs is still placed first:
#' sample(1:10) %>% paste0(LETTERS[.])
#'
#' # This can be avoided:
#' rnorm(100) %>% {c(min(.), mean(.), max(.))} %>% floor
#'
#' # Lambda expressions:
#' iris %>%
#'   {
#'     size <- sample(1:10, size = 1)
#'     rbind(head(., size), tail(., size))
#'   }
#'
#' # renaming in lambdas:
#' iris %>%
#'   {
#'     my_data <- .
#'     size <- sample(1:10, size = 1)
#'     rbind(head(my_data, size), tail(my_data, size))
#'   }
#'
#' @name pipe
#'
#' @author
#' Nathan Eastwood and Antoine Fabri \email{antoine.fabri@@gmail.com}.
#'
#' @export
`%>%` <- function(lhs, rhs) {
  rhs_call <- insert_dot(substitute(rhs))
  eval(rhs_call, envir = list(`.` = lhs), enclos = parent.frame())
}

#' @author Antoine Fabri
#' @noRd
insert_dot <- function(expr) {
  if (is.symbol(expr) || expr[[1]] == quote(`(`)) {
    # if a symbol or an expression inside parentheses, make it a call with dot
    # arg
    expr <- as.call(c(expr, quote(`.`)))
  } else if (length(expr) == 1) {
    # if a call without an arg, give it a dot arg
    expr <- as.call(c(expr[[1]], quote(`.`)))
  } else if (
    expr[[1]] != quote(`{`) &&
    !any(vapply(expr[-1], identical, quote(`.`), FUN.VALUE = logical(1))) &&
    !any(vapply(expr[-1], identical, quote(`!!!.`), FUN.VALUE = logical(1)))
  ) {
    # if a call with args but no dot in arg, insert one first
    expr <- as.call(c(expr[[1]], quote(`.`), as.list(expr[-1])))
  }
  expr
}

#' Pivot data from wide to long
#'
#' `pivot_longer()` "lengthens" data, increasing the number of rows and decreasing the number of columns. The inverse
#' transformation is [pivot_wider()].
#'
#' @param data `data.frame`. The data to pivot.
#' @param cols <[`poor-select`][select_helpers]>. Columns to pivot into longer format.
#' @param names_to `character(n)`. The name of the new column(s) that will contain the column names. If of length > 1,
#' one of `names_sep` or `names_pattern` must be supplied. Two values have special meaning: `NA` discards the
#' corresponding piece of the column name and `".value"` indicates that the corresponding piece of the column name
#' defines the name of the output column containing the values, overriding `values_to`.
#' @param names_prefix `character(1)`. A regular expression used to remove matching text from the start of each variable
#' name.
#' @param names_sep,names_pattern `character(1)`. If `names_to` contains multiple values, this argument controls how the
#' column name is broken up. `names_sep` is a fixed string on which to split the column names. `names_pattern` takes a
#' regular expression containing matching groups (`()`); with a single value of `names_to`, the first matching group
#' is used.
#' @param values_to `character(1)`. The name of the new column that will contain the values of the pivoted variables.
#' The pivoted columns are combined by these rules: logical, integer and double columns are combined into
#' the richest of those types, factors are combined into a factor with the union of their levels, factors and
#' characters are combined into a character and columns of the same class keep that class. Other combinations are an
#' error.
#' @param names_ptypes,values_ptypes `list()`. Optionally, a named list of column name-prototype pairs, e.g.
#' `list(week = factor())`, used to cast the newly created columns. Casts that lose information are an error.
#' @param names_transform,values_transform `list()`. Optionally, a named list of column name-function pairs, e.g.
#' `list(week = as.integer)`, applied to the newly created columns. Functions may be given as formulas, e.g.
#' `~ as.integer(.x)`.
#' @param names_repair `character(1)` or `function`. What happens if the output has invalid column names. The default,
#' `"check_unique"`, is to error if the columns are duplicated. Use `"minimal"` to allow duplicates in the output,
#' `"unique"` to de-duplicate by adding numeric suffixes or `"universal"` to also make the names syntactic. A function
#' is applied to the names.
#' @param values_drop_na `logical(1)`. If `TRUE`, will drop rows that contain only `NA` in the `values_to` column. This
#' effectively converts explicit missing values to implicit missing values, and should generally be used only when
#' missing values in data were created by its structure.
#' @param ... Additional arguments passed on to methods.
#'
#' @return A `data.frame`.
#'
#' @examples
#' wide_data <- data.frame(replicate(5, rnorm(10)))
#' # Customizing the names
#' pivot_longer(
#'   data = wide_data,
#'   cols = c(1, 2),
#'   names_to = "Column",
#'   values_to = "Numbers"
#' )
#'
#' @export
pivot_longer <- function(
  data,
  cols,
  names_to = "name",
  names_prefix = NULL,
  names_sep = NULL,
  names_pattern = NULL,
  names_ptypes = list(),
  names_transform = list(),
  names_repair = "check_unique",
  values_to = "value",
  values_drop_na = FALSE,
  values_ptypes = list(),
  values_transform = list(),
  ...
) {

  if (missing(cols)) {
    stop("`cols` must select at least one column.")
  }

  col_pos <- unname(eval_select_pos(data, substitute(cols)))
  # Columns sharing a name are all pivoted
  if (anyDuplicated(names(data))) col_pos <- which(names(data) %in% names(data)[col_pos])

  if (length(col_pos) == 0L) {
    stop("No columns found for reshaping data.", call. = FALSE)
  }
  if (!(".value" %in% names_to) && (!is.character(values_to) || length(values_to) != 1L)) {
    stop("`values_to` must be a single string.", call. = FALSE)
  }

  cols <- names(data)[col_pos]
  id_pos <- setdiff(seq_along(data), col_pos)
  id_cols <- names(data)[id_pos]

  if (identical(names_repair, "check_unique") && any(names_to %in% id_cols)) {
    stop(
      paste0(
        "Some values of the columns specified in 'names_to' are already present
        as column names. Either use another value in `names_to` or rename the
        following columns: ",
        paste(names_to[which(names_to %in% id_cols)], sep = ", ")
      ),
      call. = FALSE)
  }

  spec <- build_longer_spec(
    cols, names_to, names_prefix, names_sep, names_pattern, values_to, names_ptypes, names_transform
  )
  n_row <- nrow(data)

  # Each unique combination of the `names_to` columns becomes one row of output per input row. Columns which share
  # their `.value` and `names_to` values are told apart by a sequence number.
  key_names <- setdiff(names(spec), c(".name", ".value"))
  keys <- as.list(spec)[key_names]
  dup_id <- group_ids(c(list(spec$.value), keys), n = nrow(spec))
  if (anyDuplicated(dup_id)) keys$.seq <- seq_by_group(dup_id)
  key_id <- group_ids(keys, n = nrow(spec))
  key_rows <- first_positions(key_id)
  n_key <- length(key_rows)

  values <- unique(spec$.value)
  vals <- lapply(values, function(value) {
    in_value <- which(spec$.value == value)
    val_cols <- rep(list(rep(NA, n_row)), n_key)
    val_cols[key_id[in_value]] <- lapply(col_pos[in_value], function(i) data[[i]])
    val_names <- rep("", n_key)
    val_names[key_id[in_value]] <- spec$.name[in_value]
    if (is.list(values_transform) && !is.null(values_transform[[value]])) {
      val_cols <- lapply(val_cols, as_function(values_transform[[value]]))
    }
    if (!is.null(values_ptypes[[value]])) {
      val_cols <- mapply(
        cast_ptype, val_cols, list(values_ptypes[[value]]), val_names, SIMPLIFY = FALSE, USE.NAMES = FALSE
      )
    }
    names(val_cols) <- val_names
    interleave(combine_columns(val_cols), n_row)
  })
  names(vals) <- values

  out <- c(
    lapply(as.list(data)[id_pos], function(x) {
      if (is.null(attributes(x))) rep(x, each = n_key) else vec_slice(x, rep(seq_len(n_row), each = n_key))
    }),
    lapply(spec[key_rows, key_names, drop = FALSE], function(x) {
      if (is.null(attributes(x))) rep(x, times = n_row) else vec_slice(x, rep(seq_len(n_key), times = n_row))
    }),
    vals
  )
  names(out) <- repair_names(names(out), names_repair)

  if (values_drop_na) {
    missing <- Reduce(`&`, lapply(vals, is.na))
    if (any(missing)) out <- lapply(out, vec_slice, which(!missing))
  }

  out <- new_data_frame(out, length(out[[length(out)]]))
  reconstruct_attrs(out, data)
}

# The position of each element within its group, e.g. c(1, 1, 2, 1) gives c(1, 2, 1, 3)
seq_by_group <- function(group) {
  res <- integer(length(group))
  res[order(group)] <- sequence(tabulate(group))
  res
}

# Build a data.frame describing how each pivoted column maps to the output: its name (`.name`), the column of values it
# belongs to (`.value`) and the values of the new `names_to` columns
build_longer_spec <- function(
  cols, names_to, names_prefix, names_sep, names_pattern, values_to, names_ptypes = list(), names_transform = list()
) {
  names <- cols
  if (!is.null(names_prefix)) names <- sub(paste0("^", names_prefix), "", names)

  if (length(names_to) > 1L) {
    if (!xor(is.null(names_sep), is.null(names_pattern))) {
      stop(
        "If you supply multiple names in `names_to` you must also supply one of `names_sep` or `names_pattern`.",
        call. = FALSE
      )
    }
    pieces <- if (!is.null(names_sep)) {
      split_names(names, names_sep, length(names_to))
    } else {
      extract_names(names, names_pattern, length(names_to))
    }
  } else if (length(names_to) == 0L) {
    pieces <- list()
  } else {
    if (!is.null(names_sep)) {
      stop("`names_sep` can not be used with length-1 `names_to`.", call. = FALSE)
    }
    pieces <- list(if (is.null(names_pattern)) names else extract_names(names, names_pattern, 1L)[[1L]])
  }
  names(pieces) <- names_to
  pieces <- pieces[!is.na(names_to)]
  if (anyDuplicated(names(pieces))) {
    dups <- unique(names(pieces)[duplicated(names(pieces))])
    stop("Column name ", paste0("`", dups, "`", collapse = ", "), " must not be duplicated.", call. = FALSE)
  }
  for (piece in intersect(names(pieces), names(names_ptypes))) {
    pieces[[piece]] <- cast_ptype(pieces[[piece]], names_ptypes[[piece]], piece)
  }
  for (piece in intersect(names(pieces), names(names_transform))) {
    pieces[[piece]] <- as_function(names_transform[[piece]])(pieces[[piece]])
  }

  spec <- new_data_frame(list(.name = cols), length(cols))
  if (".value" %in% names(pieces)) {
    spec$.value <- pieces$.value
    pieces$.value <- NULL
  } else {
    spec$.value <- rep(values_to, length(cols))
  }
  if (any(names(pieces) %in% c(".name", ".value"))) {
    stop("`names_to` must not contain `.name` or more than one `.value`.", call. = FALSE)
  }
  for (piece in names(pieces)) spec[[piece]] <- pieces[[piece]]
  spec
}

# Split strings on a fixed separator into `n` pieces, padding with `NA`
split_names <- function(x, sep, n) {
  split <- strsplit(x, sep, fixed = TRUE)
  lens <- lengths(split)
  if (any(lens > n)) {
    warning(
      "Expected ", n, " pieces. Additional pieces discarded in ", sum(lens > n), " rows [",
      paste(which(lens > n), collapse = ", "), "].",
      call. = FALSE
    )
  }
  if (any(lens < n)) {
    warning(
      "Expected ", n, " pieces. Missing pieces filled with `NA` in ", sum(lens < n), " rows [",
      paste(which(lens < n), collapse = ", "), "].",
      call. = FALSE
    )
  }
  lapply(seq_len(n), function(i) vapply(split, `[`, NA_character_, i))
}

# Extract the matching groups of a regular expression into `n` pieces, using `NA` where there is no match
extract_names <- function(x, pattern, n) {
  matches <- regmatches(x, regexec(pattern, x))
  n_groups <- max(lengths(matches)) - 1L
  if (n_groups < 0L) n_groups <- length(regmatches(pattern, gregexpr("\\((?!\\?)", pattern, perl = TRUE))[[1L]])
  if (n_groups != n) {
    stop("`regex` should define ", n, " groups; ", n_groups, " found.", call. = FALSE)
  }
  matches[lengths(matches) == 0L] <- list(rep(NA_character_, n + 1L))
  lapply(seq_len(n) + 1L, function(i) vapply(matches, `[`, NA_character_, i))
}

# Reorder a vector made up of `length(x) / n` blocks of length `n` so that the first element of each block comes
# first, then the second element of each block and so on
interleave <- function(x, n) {
  if (n == 0L || length(x) == n) return(x)
  k <- length(x) %/% n
  if (is.atomic(x)) {
    attrs <- attributes(x)
    attributes(x) <- NULL
    res <- as.vector(t(matrix(x, nrow = n, ncol = k)))
    attributes(res) <- attrs
    res
  } else {
    x[as.vector(t(matrix(seq_along(x), nrow = n, ncol = k)))]
  }
}

#' Pivot data from long to wide
#'
#' `pivot_wider()` "widens" data, increasing the number of columns and decreasing the number of rows. The inverse
#' transformation is [pivot_longer()].
#'
#' @param data `data.frame`. The data to pivot.
#' @param id_cols <[`poor-select`][select_helpers]>. The columns that uniquely identify each observation. Defaults to
#' all columns in `data` except for the columns specified in `names_from` and `values_from`.
#' @param names_from <[`poor-select`][select_helpers]>. The column(s) that contain the levels to be used as future
#' column names.
#' @param names_prefix `character(1)`. String added to the start of every variable name. This is particularly useful if
#' `names_from` is a numeric vector and you want to create syntactic variable names.
#' @param names_sep `character(1)`. If `names_from` or `values_from` contains multiple variables, this will be used to
#' join their values together into a single string to use as a column name.
#' @param names_glue `character(1)`. Instead of `names_sep` and `names_prefix`, you can supply a
#' gluestick specification that uses the `names_from` columns to create custom column names. Note that the only
#' delimiters supported by `names_glue` are curly brackets, `{` and `}`.
#' @param values_from <[`poor-select`][select_helpers]>. The column(s) that contain the values to be used as future
#' variable values. If the values are not uniquely identified by the `id_cols` and `names_from` columns, the output
#' will contain list-columns and a warning is given.
#' @param names_sort `logical(1)`. Should the column names be sorted? If `FALSE`, the default, column names are ordered
#' by first appearance. Factors are sorted by their levels and characters in the C locale, with `NA` last.
#' @param names_repair `character(1)` or `function`. What happens if the output has invalid column names. The default,
#' `"check_unique"`, is to error if the columns are duplicated. Use `"minimal"` to allow duplicates in the output,
#' `"unique"` to de-duplicate by adding numeric suffixes or `"universal"` to also make the names syntactic. A function
#' is applied to the names.
#' @param values_fn `function` or named `list()`. Optionally, a function applied to the value in each cell in the
#' output, typically to summarise values which are not uniquely identified, e.g. `values_fn = mean`. A named list
#' gives a function for each `values_from` column, where functions may also be given as formulas, e.g.
#' `list(value = ~ max(.x))`. Use `values_fn = list` to create list-columns without a warning.
#' @param values_fill Optionally, a scalar value that will be used to fill in missing values, i.e. combinations of
#' `id_cols` and `names_from` which are not present in `data`. Explicit `NA`s in `values_from` are not replaced. This
#' can also be a named list, specifying a fill value for each of the `values_from` columns.
#' @param ... Not used for now.
#'
#' @return If a tibble was provided as input, `pivot_wider()` also returns a
#' tibble. Otherwise, it returns a data frame.
#'
#' @examples
#' data_long <- read.table(header = TRUE, text = "
#'  subject sex condition measurement
#'        1   M   control         7.9
#'        1   M     cond1        12.3
#'        1   M     cond2        10.7
#'        2   F   control         6.3
#'        2   F     cond1        10.6
#'        2   F     cond2        11.1
#'        3   F   control         9.5
#'        3   F     cond1        13.1
#'        3   F     cond2        13.8
#'        4   M   control        11.5
#'        4   M     cond1        13.4
#'        4   M     cond2        12.9")
#'
#'
#' pivot_wider(
#'   data_long,
#'   id_cols = "subject",
#'   names_from = "condition",
#'   values_from = "measurement"
#' )
#'
#' pivot_wider(
#'   data_long,
#'   id_cols = "subject",
#'   names_from = "condition",
#'   values_from = "measurement",
#'   names_prefix = "Var.",
#'   names_sep = "."
#' )
#'
#' production <- expand.grid(
#'   product = c("A", "B"),
#'   country = c("AI", "EI"),
#'   year = 2000:2014
#' ) %>%
#'   filter((product == "A" & country == "AI") | product == "B") %>%
#'   mutate(production = rnorm(nrow(.)))
#'
#' pivot_wider(
#'   production,
#'   names_from = c("product", "country"),
#'   values_from = "production",
#'   names_glue = "prod_{product}_{country}"
#' )
#'
#' @export
pivot_wider <- function(
  data,
  id_cols = NULL,
  names_from = "Name",
  names_prefix = "",
  names_sep = "_",
  names_glue = NULL,
  names_sort = FALSE,
  names_repair = "check_unique",
  values_from = "Value",
  values_fill = NULL,
  values_fn = NULL,
  ...
) {

  names_from <- names(eval_select_pos(data, substitute(names_from)))
  values_from <- names(eval_select_pos(data, substitute(values_from)))
  spec_cols <- c(names_from, values_from)
  id_cols <- substitute(id_cols)
  id_cols <- if (is.null(id_cols)) names(data) else names(eval_select_pos(data, id_cols))
  id_cols <- setdiff(id_cols, spec_cols)

  if (is.function(values_fn)) values_fn <- structure(rep(list(values_fn), length(values_from)), names = values_from)
  if (!is.null(values_fn) && !is.list(values_fn)) {
    stop("`values_fn` must be a NULL, a function, or a named list", call. = FALSE)
  }
  if (!is.null(values_fill)) {
    is_scalar <- if (is.list(values_fill)) length(values_fill) == 1L && is.null(names(values_fill)) else TRUE
    if (is_scalar) values_fill <- structure(rep(list(values_fill), length(values_from)), names = values_from)
    if (any(lengths(values_fill) != 1L)) stop("`values_fill` must be of length 1.", call. = FALSE)
  }

  # Output rows: the unique combinations of the id columns, in order of appearance
  n_data <- nrow(data)
  row_id <- group_ids(as.list(data)[id_cols], n = n_data)
  row_first <- first_positions(row_id)
  n_row <- length(row_first)
  if (length(id_cols) == 0L) n_row <- 1L

  # Output columns: the unique combinations of the `names_from` columns, in order of appearance
  name_id <- group_ids(as.list(data)[names_from], n = n_data)
  name_first <- first_positions(name_id)
  n_name <- length(name_first)
  if (isTRUE(names_sort) && n_name > 1L) {
    sort_keys <- lapply(as.list(data)[names_from], function(x) {
      x <- vec_slice(x, name_first)
      if (is.factor(x)) as.integer(x) else unclass(x)
    })
    name_order <- do.call(order, c(unname(sort_keys), method = "radix"))
    name_first <- name_first[name_order]
    name_id <- match(name_id, name_order)
  }
  name_keys <- lapply(as.list(data)[names_from], function(x) {
    x <- vec_slice(x, name_first)
    if (is.factor(x)) as.character(x) else x
  })

  new_names <- unlist(lapply(values_from, function(value) {
    if (!is.null(names_glue)) {
      rep_len(gluestick(names_glue, src = c(name_keys, list(.value = rep(value, n_name)))), n_name)
    } else if (length(values_from) == 1L) {
      paste0(names_prefix, do.call(paste, c(unname(name_keys), sep = names_sep)))
    } else {
      paste0(value, names_sep, names_prefix, do.call(paste, c(unname(name_keys), sep = names_sep)))
    }
  }), use.names = FALSE)
  if (n_name == 0L) new_names <- character(0)

  # stop if some column names would be duplicated; the new names must always be unique
  clashes <- c(intersect(new_names, id_cols), new_names[duplicated(new_names)])
  if (anyDuplicated(new_names)) names_repair <- "check_unique"
  out_names <- repair_names(
    c(id_cols, new_names),
    names_repair,
    error_msg = paste0(
      "Some values of the columns specified in 'names_from' are already present
        as column names. Either use `name_prefix` or rename the following columns: ",
      paste(unique(clashes), collapse = ", ")
    )
  )

  # Position of each input row within the output, cell by cell, column by column
  cell <- (name_id - 1) * n_row + row_id
  n_cell <- n_row * n_name
  duplicates <- if (n_cell < .Machine$integer.max) {
    any(tabulate(as.integer(cell), n_cell) > 1L)
  } else {
    anyDuplicated(cell) > 0L
  }

  value_out <- lapply(values_from, function(value) {
    val <- data[[value]]
    fn <- values_fn[[value]]
    val_cell <- cell
    if (duplicates || !is.null(fn)) {
      if (is.null(fn)) {
        warning(
          "Values are not uniquely identified; output will contain list-cols.\n",
          "* Use `values_fn = list` to suppress this warning.\n",
          "* Use `values_fn = length` to identify where the duplicates arise\n",
          "* Use `values_fn = {summary_fun}` to summarise duplicates",
          call. = FALSE
        )
      }
      cells <- split(seq_len(n_data), cell)
      val_cell <- as.numeric(names(cells))
      val <- lapply(cells, function(i) vec_slice(val, i))
      if (!is.null(fn) && !identical(fn, list)) {
        fn <- as_function(fn)
        val <- lapply(val, fn)
        if (any(lengths(val) != 1L)) stop("`values_fn` must summarise each value to a single value.", call. = FALSE)
        val <- combine_columns(val)
      } else {
        names(val) <- NULL
      }
    }
    pos <- rep(NA_integer_, n_row * n_name)
    pos[val_cell] <- seq_along(val_cell)
    fill <- if (is.null(values_fill)) NULL else cast_fill(values_fill[[value]], val)
    lapply(seq_len(n_name), function(j) {
      idx <- pos[(j - 1) * n_row + seq_len(n_row)]
      col <- vec_slice(val, idx)
      if (!is.null(fill)) col[is.na(idx)] <- fill
      col
    })
  })

  out <- c(
    lapply(as.list(data)[id_cols], vec_slice, row_first),
    unlist(value_out, recursive = FALSE)
  )
  names(out) <- out_names
  out <- new_data_frame(out, n_row)
  reconstruct_attrs(out, data)
}

# Check that `values_fill` is compatible with the column of values it fills
cast_fill <- function(fill, val) {
  if (is.null(fill)) return(NULL)
  if (is.logical(fill) && !is.object(fill) && is.na(fill)) return(vec_slice(val, NA_integer_))
  if (is.factor(val)) {
    if (!(is.factor(fill) || is.character(fill)) || !(as.character(fill) %in% levels(val))) {
      stop("`values_fill` must be of type factor.", call. = FALSE)
    }
    return(as.character(fill))
  }
  if (is.object(val)) {
    if (!inherits(fill, class(val)[1L])) stop("`values_fill` must be of class ", class(val)[1L], ".", call. = FALSE)
    return(fill)
  }
  if (is.numeric(val)) {
    if (!is.numeric(fill) || is.object(fill)) stop("`values_fill` must be of type numeric.", call. = FALSE)
    if (is.integer(val) && is.double(fill)) {
      if (!is.na(fill) && fill != round(fill)) {
        stop("Can't convert `values_fill` <double> to <integer> due to loss of precision.", call. = FALSE)
      }
      fill <- as.integer(fill)
    }
    return(fill)
  }
  if (is.character(val) && !is.character(fill)) stop("`values_fill` must be of type character.", call. = FALSE)
  if (is.logical(val)) {
    if (is.numeric(fill) && !is.object(fill) && fill %in% c(0, 1, NA)) fill <- as.logical(fill)
    if (!is.logical(fill)) stop("`values_fill` must be of type logical.", call. = FALSE)
  }
  fill
}

#' @name poorman
#' @docType package
#' @keywords internal
"_PACKAGE"

#' Print a grouped `data.frame`
#'
#' A print method for grouped `data.frame`s. Uses the standard `print.data.frame()` method but also reports the groups.
#'
#' @param x An object of class `grouped_df`.
#' @param ... Additional arguments to [print()].
#' @inheritParams base::print.data.frame
#'
#' @examples
#' mtcars %>% group_by(cyl, am) %>% print()
#'
#' @noRd
print.grouped_df <- function(x, ..., digits = NULL, quote = FALSE, right = TRUE, row.names = TRUE, max = NULL) {
  class(x) <- "data.frame"
  print(x, ..., digits = digits, quote = quote, right = right, row.names = row.names, max = max)
  cat("\nGroups: ", paste(group_vars(x), collapse = ", "), "\n\n")
}

#' Pull out a single variable
#'
#' This is a direct replacement for `[[.data.frame`.
#'
#' @param .data A `data.frame`.
#' @param var A variable specified as:
#' * a literal variable name
#' * a positive integer, giving the position counting from the left
#' * a negative integer, giving the position counting from the right
#'
#' The default returns the last column (on the assumption that's the column you've created most recently).
#'
#' @examples
#' mtcars %>% pull(-1)
#' mtcars %>% pull(1)
#' mtcars %>% pull(cyl)
#' mtcars %>% pull("cyl")
#'
#' @export
pull <- function(.data, var = -1) {
  var_list <- as.list(seq_along(.data))
  names(var_list) <- names(.data)
  .var <- eval(substitute(var), var_list)
  if (.var < 0L) .var <- length(var_list) + .var + 1L
  .data[[.var]]
}

#' Recode values
#'
#' @description
#' This is a vectorised version of [switch()]: you can replace `numeric` values based on their position or their name,
#' and `character` or `factor` values only by their name. This is an S3 generic: `{poorman}` provides methods for
#' `numeric`,  `character`, and `factor`s. For `logical` vectors, use [if_else()]. For more complicated criteria, use
#' [case_when()].
#'
#' You can use `recode()` directly with `factor`s; it will preserve the existing order of levels while changing the
#' values. Alternatively, you can use `recode_factor()`, which will change the order of levels to match the order of
#' replacements.
#'
#' @param .x A vector to modify
#' @param ... Replacements. For `character` and `factor` `.x`, these should be named and replacement is based only on
#' their name. For `numeric` `.x`, these can be named or not. If not named, the replacement is done based on position
#' i.e. `.x` represents positions to look for in replacements. See examples.
#'
#' When named, the argument names should be the current values to be replaced, and the argument values should be the new
#' (replacement) values.
#'
#' All replacements must be the same type, and must have either length one or the same length as `.x`.
#' @param .default If supplied, all values not otherwise matched will be given this value. If not supplied and if the
#' replacements are the same type as the original values in `.x`, unmatched values are not changed. If not supplied and
#' if the replacements are not compatible, unmatched values are replaced with `NA`.
#'
#' `.default` must be either length 1 or the same length as `.x`.
#' @param .missing If supplied, any missing values in `.x` will be replaced by this value. Must be either length 1 or
#' the same length as `.x`.
#' @param .ordered `logical(1)`. If `TRUE`, `recode_factor()` creates an ordered `factor`.
#'
#' @return A vector the same length as `.x`, and the same type as
#'   the first of `...`, `.default`, or `.missing`.
#'   `recode_factor()` returns a factor whose levels are in the same order as
#'   in `...`. The levels in `.default` and `.missing` come last.
#'
#' @seealso
#' [na_if()] to replace specified values with a `NA`.
#'
#' [coalesce()] to replace missing values with a specified value.
#'
#' [replace_na()] to replace `NA` with a value.
#'
#' @examples
#' # For character values, recode values with named arguments only. Unmatched
#' # values are unchanged.
#' char_vec <- sample(c("a", "b", "c"), 10, replace = TRUE)
#' recode(char_vec, a = "Apple")
#' recode(char_vec, a = "Apple", b = "Banana")
#'
#' # Use .default as replacement for unmatched values. Note that NA and
#' # replacement values need to be of the same type.
#' recode(char_vec, a = "Apple", b = "Banana", .default = NA_character_)
#'
#' # Throws an error as NA is logical, not character.
#' \dontrun{
#' recode(char_vec, a = "Apple", b = "Banana", .default = NA)
#' }
#'
#' # For numeric values, named arguments can also be used
#' num_vec <- c(1:4, NA)
#' recode(num_vec, `2` = 20L, `4` = 40L)
#'
#' # Or if you don't name the arguments, recode() matches by position.
#' # (Only works for numeric vector)
#' recode(num_vec, "a", "b", "c", "d")
#' # .x (position given) looks in (...), then grabs (... value at position)
#' # so if nothing at position (here 5), it uses .default or NA.
#' recode(c(1, 5, 3), "a", "b", "c", "d", .default = "nothing")
#'
#' # Note that if the replacements are not compatible with .x,
#' # unmatched values are replaced by NA and a warning is issued.
#' recode(num_vec, `2` = "b", `4` = "d")
#' # use .default to change the replacement value
#' recode(num_vec, "a", "b", "c", .default = "other")
#' # use .missing to replace missing values in .x
#' recode(num_vec, "a", "b", "c", .default = "other", .missing = "missing")
#'
#' # For factor values, use only named replacements
#' # and supply default with levels()
#' factor_vec <- factor(c("a", "b", "c"))
#' recode(factor_vec, a = "Apple", .default = levels(factor_vec))
#'
#' # Use recode_factor() to create factors with levels ordered as they
#' # appear in the recode call. The levels in .default and .missing
#' # come last.
#' recode_factor(num_vec, `1` = "z", `2` = "y", `3` = "x")
#' recode_factor(num_vec, `1` = "z", `2` = "y", `3` = "x", .default = "D")
#' recode_factor(num_vec, `1` = "z", `2` = "y", `3` = "x", .default = "D", .missing = "M")
#'
#' # When the input vector is a compatible vector (character vector or
#' # factor), it is reused as default.
#' recode_factor(letters[1:3], b = "z", c = "y")
#' recode_factor(factor(letters[1:3]), b = "z", c = "y")
#'
#' @export
recode <- function(.x, ..., .default = NULL, .missing = NULL) {
  UseMethod("recode")
}

#' @export
recode.numeric <- function(.x, ..., .default = NULL, .missing = NULL) {
  values <- dotdotdot(...)

  nms <- have_name(values)
  if (all(nms)) {
    vals <- as.double(names(values))
  } else if (all(!nms)) {
    vals <- seq_along(values)
  } else {
    stop("Either all values must be named, or none must be named.")
  }

  n <- length(.x)
  template <- find_template(values, .default, .missing)
  res <- template[rep(NA_integer_, n)]
  replaced <- rep(FALSE, n)

  for (i in seq_along(values)) {
    res <- replace_with(res, .x == vals[i], values[[i]], paste0("Vector ", i))
    replaced[.x == vals[i]] <- TRUE
  }

  .default <- validate_recode_default(.default, .x, res, replaced)
  res <- replace_with(res, !replaced & !is.na(.x), .default, "`.default`")
  res <- replace_with(res, is.na(.x), .missing, "`.missing`")
  res
}

#' @export
recode.character <- function(.x, ..., .default = NULL, .missing = NULL) {
  .x <- as.character(.x)
  values <- dotdotdot(...)
  val_names <- names(values)
  have_names <- have_name(values)
  if (!all(have_names)) {
    bad <- which(!have_names) + 1L
    stop("Argument", if (length(bad) > 1L) "s", " ", paste(bad, sep = ", "), " must be named, not unnamed.")
  }

  n <- length(.x)
  template <- find_template(values, .default, .missing)
  res <- template[rep(NA_integer_, n)]
  replaced <- rep(FALSE, n)

  for (nm in val_names) {
    res <- replace_with(res, .x == nm, values[[nm]], paste0("`", nm, "`"))
    replaced[.x == nm] <- TRUE
  }

  .default <- validate_recode_default(.default, .x, res, replaced)
  res <- replace_with(res, !replaced & !is.na(.x), .default, "`.default`")
  res <- replace_with(res, is.na(.x), .missing, "`.missing`")
  res
}

#' @export
recode.factor <- function(.x, ..., .default = NULL, .missing = NULL) {
  values <- dotdotdot(...)
  if (length(values) == 0) stop("No replacements provided.")

  have_names <- have_name(values)
  if (!all(have_names)) {
    bad <- which(!have_names) + 1
    stop(bad, " must be named, not unnamed.")
  }
  if (!is.null(.missing)) {
    stop("`.missing` is not supported for factors.")
  }

  n <- length(levels(.x))
  template <- find_template(values, .default, .missing)
  res <- template[rep(NA_integer_, n)]
  replaced <- rep(FALSE, n)

  for (nm in names(values)) {
    res <- replace_with(res, levels(.x) == nm, values[[nm]], paste0("`", nm, "`"))
    replaced[levels(.x) == nm] <- TRUE
  }
  .default <- validate_recode_default(.default, .x, res, replaced)
  res <- replace_with(res, !replaced, .default, "`.default`")

  if (is.character(res)) {
    levels(.x) <- res
    .x
  } else {
    res[as.integer(.x)]
  }
}

compact <- function(.x) Filter(length, .x)

find_template <- function(values, .default = NULL, .missing = NULL) {
  x <- compact(c(values, .default, .missing))
  if (length(x) == 0L) {
    stop("No replacements provided.")
  }
  x[[1]]
}

validate_recode_default <- function(default, x, res, replaced) {
  default <- recode_default(x, default, res)
  if (is.null(default) && sum(replaced & !is.na(x)) < length(res[!is.na(x)])) {
    warning(
      "Unreplaced values treated as NA as .x is not compatible. ",
      "Please specify replacements exhaustively or supply .default",
      call. = FALSE
    )
  }
  default
}

recode_default <- function(x, default, res) {
  UseMethod("recode_default")
}

recode_default.default <- function(x, default, res) {
  same_type <- identical(typeof(x), typeof(res))
  if (is.null(default) && same_type) x else default
}

recode_default.factor <- function(x, default, res) {
  if (is.null(default)) {
    if ((is.character(res) || is.factor(res)) && is.factor(x)) {
      levels(x)
    } else {
      res[NA_integer_]
    }
  } else {
    default
  }
}

#' @rdname recode
#' @export
recode_factor <- function(.x, ..., .default = NULL, .missing = NULL, .ordered = FALSE) {
  recoded <- recode(.x, ..., .default = .default, .missing = .missing)

  values <- dotdotdot(...)
  all_levels <- unique(c(values, recode_default(.x, .default, recoded), .missing))
  recoded_levels <- if (is.factor(recoded)) levels(recoded) else unique(recoded)
  levels <- intersect(all_levels, recoded_levels)

  factor(recoded, levels, ordered = .ordered)
}

reconstruct_attrs <- function(data, template) {
  data <- remove_attributes(data)
  return(reconstruct_attrs_dispatch(data, template))
  UseMethod(generic = "reconstruct_attrs", object = template)
}

reconstruct_attrs_dispatch <- function(data, template) {
  UseMethod("reconstruct_attrs", template)
}

reconstruct_attrs.data.frame <- function(data, template) {
  attrs <- attributes(template)
  attrs$names <- names(data)
  attrs$row.names <- .row_names_info(data, type = 0L)
  attributes(data) <- attrs
  data
}

reconstruct_attrs.grouped_df <- function(data, template) {
  group_vars <- intersect(group_vars(template), colnames(data))
  if (length(group_vars) == 0L) return(structure(data, class = "data.frame"))
  structure(
    groups_set(data, group_vars, drop = group_by_drop_default(template)),
    class = c("grouped_df", "data.frame")
  )
}

remove_attributes <- function(data) {
  attrs <- attributes(data)
  foreign <- which(!names(attrs) %in% c("names", "row.names", "class"))
  if (length(foreign) > 0L) {
    for (i in foreign) {
      attr(data, names(attrs)[i]) <- NULL
    }
  }
  as.data.frame(data)
}

#' Change column order
#'
#' Use `relocate()` to change column positions, using the same syntax as [select()] to make it easy to move blocks of
#' columns at once.
#'
#' @inheritParams select
#' @param ... <[`poor-select`][select_helpers]> Columns to move.
#' @param .before,.after <[`poor-select`][select_helpers]> Destination of columns selected by `...`. Supplying neither
#' will move columns to the left-hand side; specifying both will result in an error.
#'
#' @return
#' An object of the same type as `.data`. The output has the following properties:
#'
#' * Rows are not affected.
#' * The same columns appear in the output, but (usually) in a different place.
#' * Data frame attributes are preserved.
#' * Groups are not affected.
#'
#' @examples
#' df <- data.frame(
#'   a = 1, b = 1, c = 1, d = "a", e = "a", f = "a",
#'   stringsAsFactors = FALSE
#' )
#' df %>% relocate(f)
#' df %>% relocate(a, .after = c)
#' df %>% relocate(f, .before = b)
#' df %>% relocate(a, .after = last_col())
#'
#' # Can also select variables based on their type
#' df %>% relocate(where(is.character))
#' df %>% relocate(where(is.numeric), .after = last_col())
#' # Or with any other select helper
#' df %>% relocate(any_of(c("a", "e", "i", "o", "u")))
#'
#' # When .before or .after refers to multiple variables they will be
#' # moved to be immediately before/after the selected variables.
#' df2 <- data.frame(
#'   a = 1, b = "a", c = 1, d = "a",
#'   stringsAsFactors = FALSE
#' )
#' df2 %>% relocate(where(is.numeric), .after = where(is.character))
#' df2 %>% relocate(where(is.numeric), .before = where(is.character))
#'
#' @export
relocate <- function(.data, ..., .before = NULL, .after = NULL) {
  UseMethod("relocate")
}

#' @export
relocate.data.frame <- function(.data, ..., .before = NULL, .after = NULL) {
  data_names <- colnames(.data)
  col_pos <- select_positions(.data, ...)

  if (!missing(.before)) .before <- colnames(.data)[eval_select_pos(.data, substitute(.before))]
  if (!missing(.after)) .after <- colnames(.data)[eval_select_pos(.data, substitute(.after))]

  has_before <- !is.null(.before)
  has_after <- !is.null(.after)

  if (has_before && has_after) {
    stop("You must supply only one of `.before` and `.after`")
  } else if (has_before) {
    where <- min(match(.before, data_names))
    col_pos <- c(setdiff(col_pos, where), where)
  } else if (has_after) {
    where <- max(match(.after, data_names))
    col_pos <- c(where, setdiff(col_pos, where))
  } else {
    where <- 1L
    col_pos <- union(col_pos, where)
  }
  lhs <- setdiff(seq(1L, where - 1L), col_pos)
  rhs <- setdiff(seq(where + 1L, ncol(.data)), col_pos)
  col_pos <- unique(c(lhs, col_pos, rhs))
  col_pos <- col_pos[col_pos <= length(data_names)]

  res <- .data[col_pos]
  if (has_groups(.data)) res <- groups_set(res, group_vars(.data))
  res
}

#' Rename columns
#'
#' `rename()` changes the names of individual variables using `new_name = old_name` syntax.
#' `rename_with()` renames columns using a function.
#'
#' @param .data A `data.frame`
#' @param ...
#'   For `rename()`: comma separated key-value pairs in the form of `new_name = old_name` to rename selected variables.
#'
#'   For `rename_with()`: additional arguments passed onto `.fn`.
#'
#' @return
#' A `data.frame` with the following properties:
#'
#' * Rows are not affected.
#' * Column names are changed; column order is preserved.
#' * `data.frame` attributes are preserved.
#' * Groups are updated to reflect new names.
#'
#' @examples
#' rename(mtcars, MilesPerGallon = mpg)
#' rename(mtcars, Cylinders = cyl, Gears = gear)
#' mtcars %>% rename(MilesPerGallon = mpg)
#'
#' @export
rename <- function(.data, ...) {
  UseMethod("rename")
}

#' @export
rename.data.frame <- function(.data, ...) {
  new_names <- names(dotdotdot(...))
  if (length(new_names) == 0L) {
    warning("You didn't give any new names")
    return(.data)
  }
  col_pos <- select_positions(.data, ...)
  old_names <- colnames(.data)[col_pos]
  new_names_zero <- nchar(new_names) == 0L
  if (any(new_names_zero)) {
    warning("You didn't provide new names for: ", paste0("`", old_names[new_names_zero], collapse = ", "), "`")
    new_names[new_names_zero] <- old_names[new_names_zero]
  }
  colnames(.data)[col_pos] <- new_names
  .data
}

#' @param .fn A `function()` used to transform the selected `.cols`. Should return a character vector the same length as
#' the input.
#' @param .cols Columns to rename; defaults to all columns.
#'
#' @examples
#' rename_with(mtcars, toupper)
#' rename_with(mtcars, toupper, starts_with("c"))
#'
#' @rdname rename
#' @export
rename_with <- function(.data, .fn, .cols = everything(), ...) {
  UseMethod("rename_with")
}

#' @export
rename_with.data.frame <- function(.data, .fn, .cols = everything(), ...) {
  if (!is.function(.fn)) stop("`", .fn, "` is not a valid function")
  grouped <- is.grouped_df(.data)
  if (grouped) grp_pos <- which(colnames(.data) %in% group_vars(.data))
  col_pos <- eval_select_pos(.data = .data, .cols = substitute(.cols))
  cols <- colnames(.data)[col_pos]
  new_cols <- .fn(cols, ...)
  if (any(duplicated(new_cols))) {
    stop("New names must be unique however `", deparse(substitute(.fn)), "` returns duplicate column names")
  }
  colnames(.data)[col_pos] <- new_cols
  if (grouped) .data <- groups_set(.data, colnames(.data)[grp_pos])
  .data
}

#' Replace missing values
#'
#' Replace missing values in a `data.frame` or `vector`.
#'
#' @param data A `data.frame` or `vector`.
#' @param replace If `data` is a `data.frame`, a named `list` giving the value to replace `NA` with for each column. If
#' `data` is a `vector`, a single value used for replacement.
#' @param ... Additional arguments passed onto methods; not currently used.
#'
#' @seealso
#' [na_if()] to replace specified values with a `NA`.
#'
#' [coalesce()] to replace missing values within subsequent `vector`(s) of value(s).
#'
#' @return
#' If `data` is a `data.frame`, `replace_na()` returns a `data.frame`. If `data` is a `vector`, `replace_na()` returns a
#' `vector` of class determined by the union of `data` and `replace`.
#'
#' @examples
#' df <- data.frame(x = c(1, 2, NA), y = c("a", NA, "b"), stringsAsFactors = FALSE)
#' df %>% replace_na(list(x = 0, y = "unknown"))
#' df %>% mutate(x = replace_na(x, 0))
#'
#' df$x %>% replace_na(0)
#' df$y %>% replace_na("unknown")
#'
#' @export
replace_na <- function(data, replace, ...) {
  UseMethod("replace_na")
}

#' @export
replace_na.default <- function(data, replace = NA, ...) {
  check_replacement(replace, deparse(substitute(data)))
  data[is.na(data)] <- replace
  data
}

#' @export
replace_na.data.frame <- function(data, replace = list(), ...) {
  stopifnot(is.list(replace))
  replace_vars <- intersect(names(replace), names(data))
  for (var in replace_vars) {
    check_replacement(replace[[var]], var)
    data[[var]][is.na(data[[var]])] <- replace[[var]]
  }
  data
}

check_replacement <- function(x, var) {
  n <- length(x)
  if (n == 1L) return()
  stop("Replacement for `", var, "` is length ", n, ", not length 1")
}

replace_with <- function(x, i, val, arg_name) {
  if (is.null(val)) return(x)
  check_length(val, x, arg_name)
  check_type(val, x, arg_name)
  check_class(val, x, arg_name)
  i[is.na(i)] <- FALSE
  if (length(val) == 1L) {
    x[i] <- val
  } else {
    x[i] <- val[i]
  }
  x
}

check_length <- function(x, y, arg_name) {
  length_x <- length(x)
  length_y <- length(y)
  if (all(length_x %in% c(1L, length_y))) return()
  if (length_y == 1) {
    stop(arg_name, " must be length 1, not ", paste(length_x, sep = ", "))
  } else {
    stop(arg_name, " must be length ", length_y, " or 1, not ", length_x)
  }
}

check_type <- function(x, y, arg_name) {
  x_type <- typeof(x)
  y_type <- typeof(y)
  if (identical(x_type, y_type)) return()
  stop(arg_name, " must be `", y_type, "`, not `", x_type, "`")
}

check_class <- function(x, y, arg_name) {
  if (!is.object(x)) return()
  exp_classes <- class(y)
  out_classes <- class(x)
  if (identical(out_classes, exp_classes)) return()
  stop(arg_name, " must have class `", exp_classes, "`, not class `", out_classes, "`")
}

#' Tools for working with row names
#'
#' In some quarters, it is considered best to avoid row names, because they are effectively a character column with
#' different semantics than every other column.
#' These functions allow to you detect if a `data.frame` has row names (`has_rownames()`), remove them
#' (`remove_rownames()`), or convert them back-and-forth between an explicit column (`rownames_to_column()` and
#' `column_to_rownames()`). Also included is `rowid_to_column()`, which adds a column at the start of the dataframe of
#' ascending sequential row ids starting at 1. Note that this will remove any existing row names.
#'
#' @param .data A `data.frame`.
#' @param var `character(1)`. The name of the column to use for row names.
#'
#' @returns
#' * `column_to_rownames()` always returns a `data.frame`.
#' * `has_rownames()` returns a `logical(1)`.
#' * All other functions return an object of the same class as the input.
#'
#' @examples
#' # Detect row names
#' has_rownames(mtcars)
#' has_rownames(iris)
#'
#' # Remove row names
#' remove_rownames(mtcars) %>% has_rownames()
#'
#' # Convert between row names and column
#' mtcars <- rownames_to_column(mtcars, var = "car")
#' column_to_rownames(mtcars, var = "car") %>% head()
#'
#' # Adding rowid as a column
#' rowid_to_column(iris) %>% head()
#'
#' @name rownames
#' @export
rownames_to_column <- function(.data, var = "rowname") {
  check_is_dataframe(.data)
  col_names <- colnames(.data)
  if (var %in% col_names) stop("Column `", var, "` already exists in `.data`.")
  .data[, var] <- rownames(.data)
  rownames(.data) <- NULL
  .data[, c(var, setdiff(col_names, var))]
}

#' @rdname rownames
#' @export
rowid_to_column <- function(.data, var = "rowid") {
  check_is_dataframe(.data)
  if (var %in% colnames(.data)) stop("Column `", var, "` already exists in `.data`.")
  args <- list(.data = .data, quote(row_number()), .before = 1L)
  names(args)[2L] <- var
  remove_rownames(do.call(mutate, args))
}

#' @rdname rownames
#' @export
column_to_rownames <- function(.data, var = "rowname") {
  check_is_dataframe(.data)
  if (has_rownames(.data)) stop("`.data` already has rownames")
  if (!(var %in% colnames(.data))) stop("Column `", var, "` could not be found in `.data`.")
  rownames(.data) <- .data[[var]]
  .data[[var]] <- NULL
  .data
}

#' @rdname rownames
#' @export
remove_rownames <- function(.data) {
  check_is_dataframe(.data)
  rownames(.data) <- NULL
  .data
}

#' @rdname rownames
#' @export
has_rownames <- function(.data) {
  .row_names_info(.data) > 0L
}

#' Subset columns using their names and types
#'
#' Select (and optionally rename) variables in a `data.frame`, using a concise mini-language that makes it easy to refer
#' to variables based on their name (e.g. `a:f` selects all columns from `a` on the left to `f` on the right). You can
#' also use predicate functions like [is.numeric()] to select variables based on their properties.
#'
#' ## Overview of selection features
#'
#' {poorman} selections implement a dialect of R where operators make it easy to select variables:
#'
#' - `:` for selecting a range of consecutive variables.
#' - `!` for taking the complement of a set of variables.
#' - `&` and `|` for selecting the intersection or the union of two sets of variables.
#' - `c()` for combining selections.
#'
#' In addition, you can use __selection helpers__. Some helpers select specific columns:
#' * [`everything()`]: Matches all variables.
#' * [`last_col()`]: Select last variable, possibly with an offset.
#'
#' These helpers select variables by matching patterns in their names:
#' * [`starts_with()`]: Starts with a prefix.
#' * [`ends_with()`]: Ends with a suffix.
#' * [`contains()`]: Contains a literal string.
#' * [`matches()`]: Matches a regular expression.
#' * [`num_range()`]: Matches a numerical range like `x01`, `x02`, `x03`.
#'
#' These helpers select variables from a character vector:
#' * [`all_of()`]: Matches variable names in a character vector. All names must be present, otherwise an out-of-bounds
#' error is thrown.
#' * [`any_of()`]: Same as `all_of()`, except that no error is thrown for names that don't exist.
#'
#' This helper selects variables with a function:
#' * [`where()`]: Applies a function to all variables and selects those for which the function returns `TRUE`.
#'
#' @param .data A `data.frame`.
#' @param ... <[`poor-select`][select_helpers]> One or more unquoted expressions separated by commas. Variable names can
#' be used as if they were positions in the data frame, so expressions like `x:y` can be used to select a range of
#' variables.
#'
#' @return
#' An object of the same type as `.data`. The output has the following properties:
#'
#' * Rows are not affected.
#' * Output columns are a subset of input columns, potentially with a different order. Columns will be renamed if
#' `new_name = old_name` form is used.
#' * Data frame attributes are preserved.
#' * Groups are maintained; you can't select off grouping variables.
#'
#' @examples
#' # Here we show the usage for the basic selection operators. See the
#' # specific help pages to learn about helpers like [starts_with()].
#'
#' # Select variables by name:
#' mtcars %>% select(mpg)
#'
#' # Select multiple variables by separating them with commas. Note
#' # how the order of columns is determined by the order of inputs:
#' mtcars %>% select(disp, gear, am)
#'
#' # Rename variables:
#' mtcars %>% select(MilesPerGallon = mpg, everything())
#'
#' # The `:` operator selects a range of consecutive variables:
#' select(mtcars, mpg:cyl)
#'
#' # The `!` operator negates a selection:
#' mtcars %>% select(!(mpg:qsec))
#' mtcars %>% select(!ends_with("p"))
#'
#' # `&` and `|` take the intersection or the union of two selections:
#' iris %>% select(starts_with("Petal") & ends_with("Width"))
#' iris %>% select(starts_with("Petal") | ends_with("Width"))
#'
#' # To take the difference between two selections, combine the `&` and
#' # `!` operators:
#' iris %>% select(starts_with("Petal") & !ends_with("Width"))
#'
#' @export
select <- function(.data, ...) {
  col_pos <- select_positions(.data, ..., .group_pos = TRUE)
  res <- .data[, col_pos, drop = FALSE]
  if (length(names(res)) != 0) colnames(res) <- names(col_pos)
  if (has_groups(.data)) res <- groups_set(res, group_vars(.data))
  res
}

#' Select Helpers
#'
#' These functions allow you to select variables based on their names.
#' * `starts_with()`: Starts with a prefix.
#' * `ends_with()`: Ends with a prefix.
#' * `contains()`: Contains a literal string.
#' * `matches()`: Matches a regular expression.
#' * `all_of()`: Matches variable names in a character vector. All names must be present, otherwise an error is thrown.
#' * `any_of()`: The same as `all_of()` except it doesn't throw an error.
#' * `everything()`: Matches all variables.
#' * `last_col()`: Select the last variable, possibly with an offset.
#'
#' @param match `character(n)`. If length > 1, the union of the matches is taken.
#' @param ignore.case `logical(1)`. If `TRUE`, the default, ignores case when matching names.
#' @param vars `character(n)`. A character vector of variable names. When called from inside selecting functions such as
#' `select()`, these are automatically set to the names of the table.
#'
#' @seealso
#' [select()], [relocate()], [where()], [group_cols()]
#'
#' @return
#' An integer vector giving the position of the matched variables.
#'
#' @examples
#' mtcars %>% select(starts_with("c"))
#' mtcars %>% select(starts_with(c("c", "h")))
#' mtcars %>% select(ends_with("b"))
#' mtcars %>% relocate(contains("a"), .before = mpg)
#' iris %>% select(matches(".t."))
#' mtcars %>% select(last_col())
#'
#' # `all_of()` selects the variables in a character vector:
#' iris %>% select(all_of(c("Petal.Length", "Petal.Width")))
#' # `all_of()` is strict and will throw an error if the column name isn't found
#' try({iris %>% select(all_of(c("Species", "Genres")))})
#' # However `any_of()` allows missing variables
#' iris %>% select(any_of(c("Species", "Genres")))
#'
#' @name select_helpers
#'
#' @export
starts_with <- function(match, ignore.case = TRUE, vars = peek_vars()) {
  grep(pattern = paste0("^", paste0(match, collapse = "|^")), x = vars, ignore.case = ignore.case)
}

#' @name select_helpers
#' @export
ends_with <- function(match, ignore.case = TRUE, vars = peek_vars()) {
  grep(pattern = paste0(paste0(match, collapse = "$|"), "$"), x = vars, ignore.case = ignore.case)
}

#' @name select_helpers
#' @export
contains <- function(match, ignore.case = TRUE, vars = peek_vars()) {
  matches <- lapply(
    match,
    function(x) {
      if (isTRUE(ignore.case)) {
        match_u <- toupper(x)
        match_l <- tolower(x)
        pos_u <- grep(pattern = match_u, x = toupper(vars), fixed = TRUE)
        pos_l <- grep(pattern = match_l, x = tolower(vars), fixed = TRUE)
        unique(c(pos_l, pos_u))
      } else {
        grep(pattern = x, x = vars, fixed = TRUE)
      }
    }
  )
  unique(unlist(matches))
}

#' @param perl `logical(1)`. Should Perl-compatible regexps be used?
#'
#' @name select_helpers
#' @export
matches <- function(match, ignore.case = TRUE, perl = FALSE, vars = peek_vars()) {
  grep(pattern = match, x = vars, ignore.case = ignore.case, perl = perl)
}

#' @param prefix A prefix which starts the numeric range.
#' @param range `integer(n)`. A sequence of integers, e.g. `1:5`.
#' @param width `numeric(1)`. Optionally, the "width" of the numeric range. For example, a range of 2 gives "01", a
#' range of three "001", etc.
#'
#' @name select_helpers
#' @export
num_range <- function(prefix, range, width = NULL, vars = peek_vars()) {
  if (!is.null(width)) {
    range <- sprintf(paste0("%0", width, "d"), range)
  }
  find <- paste0(prefix, range)
  if (any(duplicated(vars))) {
    stop("Column names must be unique")
  } else {
    x <- match(find, vars)
    x[!is.na(x)]
  }
}

#' @param x `character(n)`. A vector of column names.
#' @name select_helpers
#' @export
all_of <- function(x, vars = peek_vars()) {
  x_ <- !x %in% vars
  if (any(x_)) {
    which_x_ <- which(x_)
    if (length(which_x_) == 1L) {
      stop("The column ", x[which_x_], " does not exist.")
    } else {
      stop("The columns ", paste(x[which_x_], collapse = ", "), " do not exist.")
    }
  } else {
    which(vars %in% x)
  }
}

#' @name select_helpers
#' @export
any_of <- function(x, vars = peek_vars()) {
  which(vars %in% x)
}

#' @name select_helpers
#' @export
everything <- function(vars = peek_vars()) {
  seq_along(vars)
}

#' @param offset `integer(1)`. Select the `n`th variable from the end of the `data.frame`.
#'
#' @name select_helpers
#' @export
last_col <- function(offset = 0L, vars = peek_vars()) {
  if (!is_wholenumber(offset)) stop("`offset` must be an integer")
  n <- length(vars)
  if (offset && n <= offset) {
    stop("`offset` must be smaller than the number of `vars`")
  } else if (n == 0) {
    stop("Can't select last column when `vars` is empty")
  } else {
    n - offset
  }
}

#' Peek at variables in the selection context
#'
#' Return the vector of column names of the data currently available for selection.
#'
#' @return
#' A vector of column names.
#'
#' @export
peek_vars <- function() {
  select_env$get_colnames()
}

#' Get integer column positions
#'
#' Within the context of a selection function (`select`, `relocate`, `rename`), return the integer position of the
#' columns selected.
#'
#' @details
#' This function accepts
#'
#' * `integer()`s
#' * `numeric()`s
#' * `character()`s
#' * `symbol()`s
#' * `call()`s
#'
#' Each type is handled separately.
#'
#' @inheritParams select
#' @param group_pos `logical(1)`. Should grouping variable positions be returned (default: `FALSE`)?
#' @param .env `environment`. The environment in which non-column symbols and calls are evaluated, i.e. the
#' environment of the user calling the verb.
#'
#' @return
#' A vector of named positive `integer`s.
#'
#' @examples
#' select_positions(mtcars, mpg)
#' select_positions(mtcars, "mpg")
#' select_positions(mtcars, starts_with("m"))
#' select_positions(mtcars, -mpg)
#' select_positions(mtcars, mpg:drat)
#'
#' @noRd
select_positions <- function(.data, ..., .group_pos = FALSE, .env = parent.frame(2L), .values = NULL) {
  cols <- dotdotdot(..., .env = .env)
  cols <- cols[!vapply(cols, is.null, FALSE)]
  if (length(cols) == 0L) return(integer(0))
  select_env$setup(.data = .data, calling_frame = .env, values = .values)
  on.exit(select_env$clean(), add = TRUE)
  data_names <- select_env$get_colnames()
  pos <- select_signed(unlist(lapply(cols, eval_expr)), cols[[1L]])
  col_len <- select_env$get_ncol()
  if (any(pos > col_len)) {
    oor <- pos[which(pos > col_len)]
    oor_len <- length(oor)
    stop(
      "Location", if (oor_len > 1) "s " else " ", collapse_to_sentence(oor),
      if (oor_len > 1) " don't " else " doesn't ", "exist. There are only ", col_len, " columns."
    )
  }
  if (isTRUE(.group_pos)) pos <- select_add_groups(pos, .data, cols)
  if (length(data_names[pos]) != 0L) {
    nm_pos <- names(pos)
    if (any(nm_pos == "")) {
      names(pos)[which(nm_pos == "")] <- data_names[pos[which(nm_pos == "")]]
    }
    if (is.null(nm_pos)) {
      names(pos) <- data_names[abs(pos)]
    }
  }
  uniques <- pos[!duplicated(pos)]
  res_nms <- data_names[uniques]
  res <- match(res_nms, data_names)
  if (length(res) != 0L) {
    res <- if (length(setdiff(names(uniques), data_names)) > 0L) {
      if (all(uniques > 0L)) structure(res, names = names(uniques)) else structure(res, names = res_nms)
    } else {
      structure(res, names = res_nms)
    }
  }
  res
}

#' Keep either the selected or the deselected positions
#'
#' @param pos `integer`. The positions of every expression, positive where selected and negative where deselected.
#' @param first The first selection expression.
#' @return `integer`. The positions of the same sign as the first, which are all positive or all negative.
#' @noRd
select_signed <- function(pos, first) {
  if (is_negation(first)) {
    pos <- pos[pos < 0L]
    if (length(pos) == 0L) pos <- seq_len(select_env$get_ncol())
    return(pos)
  }
  if (length(pos) == 0L) return(pos)
  if (pos[1L] >= 0L) pos[pos >= 0L] else pos[pos < 0L]
}

#' Add back the grouping variables which a selection leaves out
#'
#' The grouping variables go in front of the selection, in the order of the groups.
#'
#' @param pos `integer`. The positions selected, either all positive or all negative.
#' @param cols `list`. The selection expressions.
#'
#' @noRd
select_add_groups <- function(pos, .data, cols) {
  data_names <- colnames(.data)
  # A negative selection keeps every other column. Turn it into those positions so that missing grouping variables
  # can be added back without mixing positive and negative subscripts.
  if (length(pos) > 0L && pos[1L] < 0L) pos <- setdiff(seq_along(data_names), -pos)
  groups <- group_vars(.data)
  readd <- match(groups[!(groups %in% cols)], data_names)
  readd <- readd[!(readd %in% pos)]
  if (length(readd) == 0L) return(pos)
  message("Adding missing grouping variables: `", paste(data_names[readd], collapse = "`, `"), "`")
  if (length(names(cols)) > 0L) names(readd) <- data_names[readd]
  c(readd, pos)
}

eval_expr <- function(x) {
  type <- typeof(x)
  switch(
    type,
    "integer" = x,
    "double" = as.integer(x),
    "character" = select_char(x),
    "symbol" = select_symbol(x),
    "language" = eval_call(x),
    stop("Expressions of type <", typeof(x), "> cannot be evaluated for use when subsetting.")
  )
}

select_char <- function(expr) {
  pos <- match(expr, select_env$get_colnames())
  if (any(is.na(pos))) stop("The following columns do not exist:\n    ", paste(expr, collapse = "\n    "))
  pos
}

select_symbol <- function(expr) {
  expr_name <- as.character(expr)
  if (grepl("^is\\.", expr_name) && is.function(expr)) {
    stop(
      "Predicate functions must be wrapped in `where()`.\n\n",
      sprintf("  data %%>%% select(where(%s))", expr_name)
    )
  }
  res <- try(select_char(as.character(expr)), silent = TRUE)
  if (inherits(res, "try-error")) {
    res <- tryCatch(
      unlist(lapply(eval(expr, envir = select_env$calling_frame), eval_expr)),
      error = function(e) stop("Column ", expr, " does not exist.")
    )
  }
  res
}

eval_call <- function(x) {
  type <- as.character(x[[1]])
  if (length(type) > 1L) {
    # This helps when pkg::fn is used in a select helper
    type <- "context"
  }
  switch(
    type,
    `:` = select_seq(x),
    `!` = select_negate(x),
    `-` = select_negate(x),
    `c` = select_c(x),
    `(` = select_bracket(x),
    `&` = select_and(x),
    select_context(x)
  )
}

select_and <- function(expr) {
  exprs <- as.list(expr)[-1]
  res <- do.call(c, lapply(exprs, eval_expr))
  if (all(res > 0) || all(res < 0)) return(unique(res))
  res <- res[!(duplicated(abs(res)) | duplicated(abs(res), fromLast = TRUE))]
  res[res > 0]
}

#' Select a range of columns, `from:to`
#'
#' Each end of the range is a selection of its own, so a negated end such as `-mpg` or `!mpg` stands for every other
#' column, and `:` uses the first of them, with its warning when there are several. As R reads `-mpg:cyl` as
#' `(-mpg):cyl`, this selects `cyl:cyl`. When both ends are negated with `-`, as in `-mpg:-cyl`, the range itself is
#' negated, so the columns from `mpg` to `cyl` are dropped.
#'
#' @param expr A call to `:`.
#' @return `integer`. The positions of the range, negative if it is dropped.
#' @noRd
select_seq <- function(expr) {
  from <- expr[[2L]]
  to <- expr[[3L]]
  negated <- is_unary(from, "-") && is_unary(to, "-")
  if (negated) {
    from <- from[[2L]]
    to <- to[[2L]]
  }
  # The ends are named `x` and `y` so that a warning from `:` reads as it does in a range of numbers
  x <- select_range_end(from)
  y <- select_range_end(to)
  if (negated) -(x:y) else x:y
}

#' Find the positions an end of a range stands for
#'
#' @param expr The unevaluated end of the range.
#' @return `integer`. The positions it selects; a negated end gives the positions of every other column.
#' @noRd
select_range_end <- function(expr) {
  if (is_unary(expr, "(")) return(select_range_end(expr[[2L]]))
  if (!is_negation(expr)) return(eval_expr(expr))
  setdiff(seq_len(select_env$get_ncol()), select_range_end(expr[[2L]]))
}

select_negate <- function(expr) {
  eval_expr(expr[[2L]]) * -1L
}

is_negation <- function(expr) {
  is_unary(expr, "-") || is_unary(expr, "!")
}

#' Check whether an expression is a call to the unary operator `op`, e.g. `-x`
#' @param expr An unevaluated expression.
#' @param op `character(1)`. The name of the operator.
#' @return `logical(1)`.
#' @noRd
is_unary <- function(expr, op) {
  is.call(expr) && length(expr) == 2L && identical(expr[[1L]], as.name(op))
}

select_c <- function(expr) {
  lst_expr <- as.list(expr)
  lst_expr[[1]] <- NULL
  unlist(lapply(lst_expr, eval_expr))
}

select_bracket <- function(expr) {
  eval_expr(expr[[2]])
}

select_context <- function(expr) {
  res <- eval(expr, envir = select_env$.data, enclos = select_env$helper_frame())
  if (is.character(res)) select_char(res) else res
}

# -- Environment ---------------------------------------------------------------

select_env <- new.env()
# `values`, if given, is a `function(names)` which gives the columns called `names` for `where()` to test, in place of
# those of `.data`. `across()` uses it to test the full columns while it selects from the data of one group.
select_env$setup <- function(.data, calling_frame, values = NULL) {
  select_env$.data <- .data
  select_env$calling_frame <- calling_frame
  select_env$values <- values
}
select_env$clean <- function() {
  rm(list = c(".data", "calling_frame", "values"), envir = select_env)
}
# Calls are evaluated in the user's environment with the selection helpers masked in on top so that they are found
# even when poorman is not attached
select_env$helpers <- c(
  "starts_with", "ends_with", "contains", "matches", "num_range", "all_of", "any_of", "everything", "last_col",
  "where", "group_cols"
)
select_env$helper_frame <- function() {
  ns <- environment(select_env$setup)
  env <- new.env(parent = select_env$calling_frame)
  for (helper in select_env$helpers) assign(helper, get(helper, envir = ns), envir = env)
  env
}
select_env$get_colnames <- function() colnames(select_env$.data)
select_env$get_nrow <- function() nrow(select_env$.data)
select_env$get_ncol <- function() ncol(select_env$.data)

# -- Helpers -------------------------------------------------------------------

#' A cleaner interface to evaluating select_positions when column names are not passed via ...
#' @noRd
eval_select_pos <- function(.data, .cols, .group_pos = FALSE, .env = parent.frame(2L), .values = NULL) {
  do.call(select_positions, list(.data = .data, .cols, .group_pos = .group_pos, .env = .env, .values = .values))
}

#' Subset rows by position
#'
#' Subset rows by their original position in the `data.frame`. Grouped `data.frame`s use the position within each group.
#'
#' @param .data A `data.frame`.
#' @param ... For `slice()`: integer row values.
#'
#' Provide either positive values to keep, or negative values to drop. The values provided must be either all positive
#' or negative. Indices beyond the number of rows in the input are silently ignored.
#' @param n,prop Provide either `n`, the number of rows, or `prop`, the proportion of rows to select. If neither are
#' supplied, `n = 1` will be used.
#'
#' If `n` is greater than the number of rows in the group (or `prop > 1`), the result will be silently truncated to the
#' group size. If the `prop`ortion of a group size is not an integer, it is rounded down.
#'
#' A negative value of `n` or `prop` gives the number or proportion of rows to drop from each group, e.g. `n = -2`
#' keeps all rows but the last two in `slice_head()`. Any fractional part of a negative `n` is ignored, and the number
#' of rows a negative `prop` drops is rounded down. `slice_sample()` does not accept a negative `n` or `prop`.
#'
#' `n = 0` or `prop = 0` selects no rows, as does a negative `n` or `prop` which drops at least as many rows as a group
#' has. This differs from `dplyr` 1.0.10, where `n = 0` and `prop = 0` return every row in `slice_head()`,
#' `slice_tail()`, `slice_min()` and `slice_max()` and are an error in `slice_sample()`, and where `slice_min()` and
#' `slice_max()` with `with_ties = FALSE` can return rows when a negative `n` or `prop` is larger than the group. Later
#' versions of `dplyr` select no rows, as `poorman` does.
#'
#' @return
#' An object of the same type as `.data`. The output has the following properties:
#'
#' * Each row may appear 0, 1, or many times in the output.
#' * Columns are not modified.
#' * Groups are not modified.
#' * Data frame attributes are preserved.
#'
#' @examples
#' slice(mtcars, c(1, 2, 3))
#' mtcars %>% slice(1:3)
#'
#' # Similar to head(mtcars, 1)
#' mtcars %>% slice(1L)
#'
#' # Similar to tail(mtcars, 1):
#' mtcars %>% slice(n())
#' mtcars %>% slice(5:n())
#' # Rows can be dropped with negative indices:
#' slice(mtcars, -(1:4))
#'
#' # First and last rows based on existing order
#' mtcars %>% slice_head(n = 5)
#' mtcars %>% slice_tail(n = 5)
#'
#' # Grouped operations:
#' mtcars %>% group_by(am, cyl, gear) %>% slice_head(n = 2)
#'
#' @importFrom utils head
#'
#' @name slice
NULL

#' @rdname slice
#' @export
slice <- function(.data, ...) {
  UseMethod("slice")
}

#' @export
slice.data.frame <- function(.data, ...) {
  dots <- dotdotdot(...)
  if (length(dots) == 0L) return(.data)
  # As in `filter()`, the indices are evaluated as one call, so each group is given all of them before the next group
  slice_rows(.data, slice_positions, list(indices = list_call(dots)), parent.frame())
}

#' @rdname slice
#' @export
slice_head <- function(.data, ..., n, prop) {
  UseMethod("slice_head")
}

#' @export
slice_head.data.frame <- function(.data, ..., n, prop) {
  size <- check_slice_size(n, prop)
  slice_rows(.data, function(value, n_rows) seq_len(slice_count(size, n_rows)))
}

#' @rdname slice
#' @export
slice_tail <- function(.data, ..., n, prop) {
  UseMethod("slice_tail")
}

#' @export
slice_tail.data.frame <- function(.data, ..., n, prop) {
  size <- check_slice_size(n, prop)
  slice_rows(.data, function(value, n_rows) seq2(n_rows - slice_count(size, n_rows) + 1L, n_rows))
}

#' @param order_by A variable, or an expression of the variables, to order by, e.g. `x * y`. It must have a value for
#' each row of the group.
#' @param with_ties `logical(1)`. Should ties be kept together? The default, `TRUE`, may return more rows than you
#' request. Use `FALSE` to ignore ties, and return the first `n` rows.
#'
#' @rdname slice
#' @export
slice_min <- function(.data, order_by, ..., n, prop, with_ties = TRUE) {
  UseMethod("slice_min")
}

#' @export
slice_min.data.frame <- function(.data, order_by, ..., n, prop, with_ties = TRUE) {
  if (missing(order_by)) stop("argument `order_by` is missing, with no default.")
  positions <- slice_order_positions(check_slice_size(n, prop), with_ties, decreasing = FALSE)
  slice_rows(.data, positions, list(order_by = substitute(order_by)), parent.frame())
}

#' @rdname slice
#' @export
slice_max <- function(.data, order_by, ..., n, prop, with_ties = TRUE) {
  UseMethod("slice_max")
}

#' @export
slice_max.data.frame <- function(.data, order_by, ..., n, prop, with_ties = TRUE) {
  if (missing(order_by)) stop("argument `order_by` is missing, with no default.")
  positions <- slice_order_positions(check_slice_size(n, prop), with_ties, decreasing = TRUE)
  slice_rows(.data, positions, list(order_by = substitute(order_by)), parent.frame())
}

#' @param replace `logical(1)`. Should sampling be performed with (`TRUE`) or without (`FALSE`, the default)
#' replacement.
#' @param weight_by Sampling weights. This must evaluate to a vector of non-negative numbers the same length as the
#' input, or the group on grouped data. Weights are automatically standardised to sum to 1.
#'
#' @rdname slice
#' @export
slice_sample <- function(.data, ..., n, prop, weight_by = NULL, replace = FALSE) {
  UseMethod("slice_sample")
}

#' @export
slice_sample.data.frame <- function(.data, ..., n, prop, weight_by = NULL, replace = FALSE) {
  size <- check_slice_size(n, prop, allow_negative = FALSE)
  positions <- function(wt, n_rows) {
    if (!is.null(wt)) check_slice_input_size(wt, "weight_by", n_rows)
    sample.int(n_rows, slice_count(size, n_rows, replace), replace = isTRUE(replace), prob = wt)
  }
  weight_by <- substitute(weight_by)
  slice_rows(.data, positions, if (!is.null(weight_by)) list(weight_by = weight_by), parent.frame())
}

# helpers ----------------------------------------------------------------------

#' Select rows by their position within each group
#'
#' The positions of the rows to keep are found within each group, then turned into positions in `.data` so that the
#' rows are selected once. The rows of grouped data are returned in group order, and groups left empty are
#' dropped unless the groups were made with `.drop = FALSE`.
#'
#' @param .data A `data.frame`.
#' @param positions A `function(value, n_rows)` which returns the positions of the rows to keep within a group of
#' `n_rows` rows, given `value`, the result of `dots` for the group, or `NULL` if there are no `dots`.
#' @param dots A named `list` of one unevaluated expression to evaluate for each group, or `NULL` if `positions` only
#' needs the size of each group.
#' @param env An `environment` in which to look up variables that are not columns.
#' @return `.data` with the selected rows.
#' @noRd
slice_rows <- function(.data, positions, dots = NULL, env = NULL) {
  if (.row_names_info(.data, 2L) == 0L) return(.data)
  if (is.null(dots)) {
    layout <- group_layout(.data)
    details <- layout$details
    rows <- layout$rows
    local <- lapply(lengths(rows), function(n_rows) positions(NULL, n_rows))
  } else {
    # The positions of a group can have any size, so only the results of one group are checked against each other
    transform <- function(value, size, group, details) positions(value, size)
    res <- eval_groups(.data, dots, env, common_size_rule, transform = transform)
    details <- res$details
    rows <- res$rows
    local <- res$values[[1L]]
  }
  counts <- lengths(local)
  starts <- cumsum(c(0L, lengths(rows)))[seq_along(rows)]
  idx <- unlist(rows, use.names = FALSE)[rep.int(starts, counts) + as.integer(unlist(local, use.names = FALSE))]
  out <- subset_rows(.data, idx)
  if (anyDuplicated(idx)) attr(out, "row.names") <- make.unique(as.character(attr(.data, "row.names")[idx]))
  if (!is.null(details)) {
    if (nrow(details) > 0L) {
      details[[".rows"]] <- split_rows(rep.int(seq_along(counts), counts), length(counts))
      details <- drop_empty_groups(details)
    }
    attr(out, "groups") <- details
  }
  out
}

#' Find the rows to keep from the indices given to `slice()`
#'
#' @param value A `list` of the results of the indices for a group.
#' @param n_rows `integer(1)`. The number of rows in the group.
#' @return `integer(n)`. Positive indices are kept, ignoring those beyond `n_rows`; negative indices are dropped.
#' Indices which are all missing select no rows.
#' @noRd
slice_positions <- function(value, n_rows) {
  rows <- lapply(value, function(res) {
    if (is.logical(res) && all(is.na(res))) return(integer())
    if (!is.numeric(res)) {
      stop("`slice()` expressions should return indices (positive or negative integers).", call. = FALSE)
    }
    as.integer(res)
  })
  rows <- unlist(rows, use.names = FALSE)
  if (length(rows) == 0L) return(integer())
  if (all(rows >= 0L, na.rm = TRUE)) return(rows[!is.na(rows) & rows <= n_rows & rows > 0L])
  if (all(rows <= 0L, na.rm = TRUE)) return(setdiff(seq_len(n_rows), -rows))
  stop("`slice()` expressions should return either all positive or all negative.", call. = FALSE)
}

#' Build the function which finds the smallest or largest rows of a group
#'
#' @param size The size of the slice, as returned by `check_slice_size()`.
#' @param with_ties `logical(1)`. Should rows which tie with the last row be kept?
#' @param decreasing `logical(1)`. Find the largest rows, as `slice_max()`, rather than the smallest?
#' @return A `function(x, n_rows)`, for `slice_rows()`, of the values `x` to order the `n_rows` rows of a group by.
#' Missing values are ordered last and are never tied.
#' @noRd
slice_order_positions <- function(size, with_ties, decreasing) {
  function(x, n_rows) {
    check_slice_input_size(x, "order_by", n_rows)
    if (decreasing) x <- desc(x)
    k <- slice_count(size, n_rows)
    if (isTRUE(with_ties)) k <- smaller_ranks(x, k)
    head(order(x), k)
  }
}

#' Find the number of rows that `n` or `prop` selects from a group
#'
#' @param size The size of the slice, as returned by `check_slice_size()`.
#' @param n_rows `integer(1)`. The number of rows in the group.
#' @param replace `logical(1)`. Are rows sampled with replacement, so that more than `n_rows` can be selected?
#' @return `integer(1)`, rounded down and, unless `replace = TRUE`, no more than `n_rows`. A negative size gives the
#' rows which remain once that many are dropped, as many as `n_rows` less the size rounded towards zero, or none.
#' @noRd
slice_count <- function(size, n_rows, replace = FALSE) {
  k <- if (size$type == "n") size$n else size$prop * n_rows
  if (k < 0) return(as.integer(max(n_rows - floor(-k), 0)))
  k <- floor(k)
  as.integer(if (isTRUE(replace)) k else min(k, n_rows))
}

#' Check that an argument of a slice helper has a value for each row of the group
#'
#' @param x The value of the argument for a group.
#' @param arg `character(1)`. The name of the argument, e.g. `"order_by"`.
#' @param n_rows `integer(1)`. The number of rows in the group.
#' @return `NULL`, invisibly, or an error.
#' @noRd
check_slice_input_size <- function(x, arg, n_rows) {
  if (length(x) == n_rows) return(invisible())
  stop(sprintf("`%s` must have size %d, not size %d.", arg, n_rows, length(x)), call. = FALSE)
}

#' Check the size given to a slice helper
#'
#' Giving both `n` and `prop` is checked first, then that the one given is a single number. A negative
#' size drops rows, except in `slice_sample()`.
#'
#' @param n,prop The `n` and `prop` arguments of the slice helper, either of which may be missing.
#' @param allow_negative `logical(1)`. May the size be negative?
#' @return A `list` with `type`, `"n"` or `"prop"`, and the size, named by `type`. `n = 1` if neither is given.
#' @noRd
check_slice_size <- function(n, prop, allow_negative = TRUE) {
  if (missing(prop)) {
    size <- list(type = "n", n = if (missing(n)) 1L else check_slice_number(n, "n"))
  } else {
    if (!missing(n)) stop("Must supply `n` or `prop`, but not both.", call. = FALSE)
    size <- list(type = "prop", prop = check_slice_number(prop, "prop"))
  }
  if (!allow_negative && size[[2L]] < 0) stop(sprintf("`%s` must be positive.", size$type), call. = FALSE)
  size
}

#' Check that the `n` or `prop` of a slice helper is a single number
#'
#' @param x The value of the argument.
#' @param arg `character(1)`. The name of the argument, for the error message.
#' @return `x`, or an error if it is not a single, non-missing number.
#' @noRd
check_slice_number <- function(x, arg) {
  if (is.numeric(x) && length(x) == 1L && !is.na(x)) return(x)
  stop(sprintf("`%s` must be a single number.", arg), call. = FALSE)
}

smaller_ranks <- function(x, y) {
  sum(min_rank(x) <= y, na.rm = TRUE)
}

#' Reduce multiple values down to a single value
#'
#' Create one or more scalar variables summarising the variables of an existing `data.frame`. Grouped `data.frame`s will
#' result in one row in the output for each group.
#'
#' `summarise()` and `summarize()` are synonyms.
#'
#' @param .data A `data.frame`.
#' @param ... Name-value pairs of summary functions. The name will be the name of the variable in the result.
#'
#' A name can also be given with `:=`, e.g. `total := sum(x)`. A string on the left of `:=` is a `gluestick` template
#' which is filled in from the calling environment, so that a name can be built from a variable, e.g.
#' `"{var}_mean" := mean(x)`.
#' @param .groups `character(1)`. Grouping structure of the result.
#'
#' * `"drop_last"`: drops the last level of grouping.
#' * `"drop"`: all levels of grouping are dropped.
#' * `"keep"`: keeps the same grouping structure as `.data`.
#'
#' When `.groups` is not specified, it is chosen based on the number of rows of the results:
#' * If all the results have 1 row, you get `"drop_last"`.
#' * If the number of rows varies, you get `"keep"`.
#'
#' In addition, a message informs you of that choice, unless the result is ungrouped, the option
#' `"poorman.summarise.inform"` is set to `FALSE`.
#'
#' The value can be:
#' * A vector of length `1`, e.g. `min(x)`, `n()`, or `sum(is.na(y))`.
#' * A vector of length `n`, e.g. `quantile()`.
#'
#' @section Automatic names:
#' An unnamed expression is named after its code, e.g. `mean(disp)`, and `.data$disp` is named `disp`. When the code
#' is too long to read as a name, it is abbreviated with `...`. A call keeps its function, e.g. `mean(...)`, and an
#' operator keeps as many of its two sides as fit in 60 characters, e.g. `... %>% select(a, b)`.
#'
#' The names are those of `dplyr`, with these differences:
#' * The limit of 60 characters is fixed. `dplyr` keeps some names of up to 63 characters whose right side is a call,
#'   such as a long name followed by `+ g()`.
#' * Characters are counted rather than bytes, so names with accented or other multibyte characters are not
#'   abbreviated sooner.
#' * `?` and `:=` are treated as calls rather than operators, e.g. `` `?`(...) ``, as R prints them.
#'
#' @inheritSection mutate Variables made inside expressions
#' @inheritSection mutate Results of incompatible types across groups
#'
#' @examples
#' # A summary applied to ungrouped tbl returns a single row
#' mtcars %>%
#'   summarise(mean = mean(disp), n = n())
#'
#' # Usually, you'll want to group first
#' mtcars %>%
#'   group_by(cyl) %>%
#'   summarise(mean = mean(disp), n = n())
#'
#' # You can summarise to more than one value:
#' mtcars %>%
#'    group_by(cyl) %>%
#'    summarise(qs = quantile(disp, c(0.25, 0.75)), prob = c(0.25, 0.75))
#'
#' # You use a data frame to create multiple columns so you can wrap
#' # this up into a function:
#' my_quantile <- function(x, probs) {
#'   data.frame(x = quantile(x, probs), probs = probs)
#' }
#' mtcars %>%
#'   group_by(cyl) %>%
#'   summarise(my_quantile(disp, c(0.25, 0.75)))
#'
#' # Each summary call removes one grouping level (since that group
#' # is now just a single row)
#' mtcars %>%
#'   group_by(cyl, vs) %>%
#'   summarise(cyl_n = n()) %>%
#'   group_vars()
#'
#' @name summarise
#' @export
summarise <- function(.data, ..., .groups = NULL) {
  UseMethod("summarise")
}

#' @export
summarise.data.frame <- function(.data, ..., .groups = NULL) {
  summarise_groups(.data, dotdotdot(...), parent.frame())$data
}

#' @export
summarise.grouped_df <- function(.data, ..., .groups = NULL) {
  if (!is.null(.groups)) {
    .groups <- match.arg(arg = .groups, choices = c("drop", "drop_last", "keep"), several.ok = FALSE)
  }

  groups <- group_vars(.data)
  res <- summarise_groups(.data, dotdotdot(...), parent.frame())

  verbose <- summarise_verbose(.groups)

  if (is.null(.groups)) .groups <- if (res$all_one) "drop_last" else "keep"
  res <- res$data

  if (.groups == "drop_last") {
    n <- length(groups)
    if (n > 1) {
      if (verbose) summarise_inform(groups[-n])
      res <- summarise_regroup(res, groups[-n], group_by_drop_default(.data))
    }
  } else if (.groups == "keep") {
    if (verbose) summarise_inform(groups)
    res <- summarise_regroup(res, groups, group_by_drop_default(.data))
  }

  res
}

#' @rdname summarise
#' @export
summarize <- summarise
#' @export
summarize.data.frame <- summarise.data.frame
#' @export
summarize.grouped_df <- summarise.grouped_df

# -- Helpers -------------------------------------------------------------------

#' Evaluate summary expressions for each group
#'
#' The expressions are evaluated by `eval_groups()` and the results of each are combined across the groups by
#' `combine_groups()`.
#'
#' @param .data A `data.frame`.
#' @param dots A `list` of unevaluated expressions, as returned by `dotdotdot()`.
#' @param env An `environment` in which to look up variables that are not columns.
#' @return A `list` with `data`, the result as a `data.frame` (the grouping columns followed by the summaries), and
#' `all_one`, whether every group gave exactly one row.
#' @noRd
summarise_groups <- function(.data, dots, env) {
  res <- eval_groups(.data, dots, env, common_size_rule)
  grouped <- length(res$groups) > 0L
  keys <- if (grouped) as.list(res$details)[res$groups]
  sizes <- res$sizes
  all_one <- res$empty || all(sizes == 1L)
  if (res$empty) sizes <- 0L

  out <- list()
  for (i in seq_along(dots)) {
    col <- combine_groups(res, i, sizes)
    if (is.null(col)) next
    if (is.data.frame(col)) attr(col, "row.names") <- .set_row_names(nrow(col))
    if (res$unnamed[[i]] && is.data.frame(col)) {
      for (j in names(col)) out[[j]] <- .subset2(col, j)
    } else {
      out[[res$labels[[i]]]] <- col
    }
  }

  res <- summarise_result(keys, out, sizes, grouped)
  res$all_one <- all_one
  res
}

# Join the grouping columns, repeated for each row of their group, to the summaries. A summary with the name of a
# grouping column replaces it.
summarise_result <- function(keys, cols, sizes, grouped) {
  if (!grouped && length(cols) == 0L) return(list(data = empty_summary(), all_one = TRUE))
  all_one <- all(sizes == 1L)
  if (!all_one) {
    idx <- rep.int(seq_along(sizes), sizes)
    keys <- lapply(keys, function(key) key[idx])
  }
  for (nm in names(cols)) keys[[nm]] <- cols[[nm]]
  if (is.null(keys)) keys <- list()
  n <- if (grouped) sum(sizes) else sizes[[1L]]
  attributes(keys) <- list(names = as.character(names(keys)), class = "data.frame", row.names = .set_row_names(n))
  list(data = keys, all_one = all_one)
}

summarise_regroup <- function(x, groups, drop) {
  class(x) <- c("grouped_df", "data.frame")
  groups_set(x, groups, drop)
}

empty_summary <- function() {
  new_data_frame(list(), 1L)
}

summarise_inform <- function(new_groups) {
  message(sprintf(
    "`summarise()` has grouped output by %s. You can override using the `.groups` argument.",
    paste0("'", new_groups, "'", collapse = ", ")
  ))
}

summarise_verbose <- function(.groups) {
  is.null(.groups) &&
    !identical(getOption("poorman.summarise.inform"), FALSE)
}

#' @rdname mutate
#' @export
transmute <- function(.data, ...) {
  UseMethod("transmute")
}

#' @export
transmute.data.frame <- function(.data, ...) {
  env <- parent.frame()
  mutate_cols(.data, dotdotdot(..., .env = env), env, keep = "none")
}

#' @param x A `data.frame`.
#' @return
#' When using [ungroup()], a `data.frame`.
#' @rdname group_by
#' @export
ungroup <- function(x, ...) {
  UseMethod("ungroup")
}

#' @export
ungroup.data.frame <- function(x, ...) {
  rm_groups <- deparse_dots(...)
  groups <- group_vars(x)
  if (length(rm_groups) == 0L) rm_groups <- groups
  x <- groups_set(x, groups[!(groups %in% rm_groups)])
  if (length(attr(x, "groups")) == 0L) {
    attr(x, "groups") <- NULL
    class(x) <- class(x)[!(class(x) %in% "grouped_df")]
  }
  x
}

#' @export
ungroup.grouped_df <- function(x, ...) {
  NextMethod("ungroup")
}

#' Union All
#'
#' Union all elements of R objects together.
#'
#' @param x,y objects to union all elements of (ignoring order)
#' @param ... other arguments passed on to methods
#'
#' @examples
#' first <- mtcars[1:20, ]
#' second <- mtcars[10:32, ]
#' union_all(first, second)
#'
#' # union_all does not remove duplicates
#' a <- data.frame(column = c(1:10, 10))
#' b <- data.frame(column = c(1:5, 5))
#' union_all(a, b)
#'
#' @export
union_all <- function(x, y, ...) {
  UseMethod("union_all")
}

#' @export
union_all.default <- function(x, y, ...) {
  c(x, y)
}

#' @export
union_all.data.frame <- function(x, y, ...) {
  out <- bind_rows(x, y)
  reconstruct_attrs(out, x)
}

#' Unite Multiple Columns Into One
#'
#' Convenience function to paste together multiple columns.
#'
#' @param data A `data.frame`.
#' @param col `character(1)` or `symbol(1)`. The name of the new column.
#' @param ... The columns to unite.
#' @param sep `character(1)`. Separator to use between the values.
#' @param remove `logical(1)`. If `TRUE`, remove the input columns from the output `data.frame`.
#' @param na.rm `logical(1)`. If `TRUE`, missing values will be remove prior to uniting each value.
#'
#' @return
#' A `data.frame` with the columns passed via `...` pasted together in a new column.
#'
#' @examples
#' df <- data.frame(x = c("a", "a", NA, NA), y = c("b", NA, "b", NA))
#' df
#'
#' df %>% unite("z", x:y, remove = FALSE)
#' # To remove missing values:
#' df %>% unite("z", x:y, na.rm = TRUE, remove = FALSE)
#'
#' @importFrom stats na.omit
#'
#' @export
unite <- function(data, col, ..., sep = "_", remove = TRUE, na.rm = FALSE) {
  col <- deparse_var(col)
  cols_pos <- if (missing(...)) seq_along(data) else select_positions(data, ...)
  to_unite <- data[, cols_pos, drop = FALSE]
  data[[col]] <- if (isTRUE(na.rm)) {
    apply(to_unite, 1L, function(x) paste(stats::na.omit(x), collapse = sep))
  } else {
    apply(to_unite, 1L, paste, collapse = sep)
  }
  if (isTRUE(remove)) {
    to_rm <- setdiff(colnames(to_unite), col)
    if (is.grouped_df(data) && length(to_rm) > 0L) {
      rm_groups <- as_symbols(intersect(group_vars(data), to_rm))
      data <- do.call(ungroup, squash(list(x = data, rm_groups)))
    }
    data[, to_rm] <- NULL
  } else {
    data <- eval(bquote(relocate(data, col, .before = .(cols_pos[1]))))
  }
  data
}

check_is_dataframe <- function(.data) {
  parent_fn <- all.names(sys.call(-1L), max.names = 1L)
  if (!is.data.frame(.data)) stop(parent_fn, " must be given a data.frame")
  invisible()
}

seq2 <- function(from, to) {
  if (length(from) != 1) stop("`from` must be length one")
  if (length(to) != 1) stop("`to` must be length one")
  if (from > to) integer() else seq.int(from, to)
}

collapse_to_sentence <- function(x) {
  len_x <- length(x)
  if (len_x == 0L) {
    stop("Length of `x` is 0")
  } else if (len_x == 1L) {
    as.character(x)
  } else if (len_x == 2L) {
    paste(x, collapse = " and ")
  } else {
    paste(paste(x[1:(len_x - 1)], collapse = ", "), x[len_x], sep = " and ")
  }
}

#' Check whether any elements of a list are nested
#' @param lst A `list()`
#' @examples
#' is_nested(list(a = 1, b = 2, c = 3))
#' is_nested(list(a = 1, b = list(c = 2, d = 3)))
#' @noRd
is_nested <- function(lst) vapply(lst, function(x) inherits(x[1L], "list"), FALSE)

#' Remove all levels of a list
#' @noRd
squash <- function(lst) {
  do.call(c, lapply(lst, function(x) if (is.list(x) && !is.data.frame(x)) squash(x) else list(x)))
}

#' Subset a vector, keeping its attributes
#'
#' Unlike `[`, this keeps all of the attributes of `x` (e.g. custom classes and attributes), except names.
#'
#' @param x A vector, `matrix` or `data.frame`.
#' @param i `integer()`. The positions to keep. `NA` positions return missing values.
#'
#' @noRd
vec_slice <- function(x, i) {
  if (!is.null(dim(x))) return(x[i, , drop = FALSE])
  res <- x[i]
  attrs <- attributes(x)
  if (!is.null(attrs) && is.atomic(x)) {
    attrs$names <- NULL
    attributes(res) <- attrs
  }
  res
}

#' Repair column names
#'
#' @param names `character()`. The names to repair.
#' @param repair Either a `character(1)`, one of `"check_unique"`, `"unique"`, `"universal"` or `"minimal"`, or a
#' function which is applied to `names`.
#' @param error_msg `character(1)`. The error message to use when `repair = "check_unique"` and the names are not
#' unique.
#'
#' @noRd
repair_names <- function(names, repair = "check_unique", error_msg = NULL) {
  names[is.na(names)] <- ""
  if (is.function(repair) || is_formula(repair)) return(as_function(repair)(names))
  repair <- match.arg(repair, c("check_unique", "unique", "universal", "minimal"))
  switch(
    repair,
    minimal = names,
    check_unique = {
      bad <- unique(c(names[names == ""], names[duplicated(names)]))
      if (length(bad) > 0L) {
        if (is.null(error_msg)) {
          error_msg <- paste0(
            "Column names ", paste0("`", bad, "`", collapse = ", "), " must not be duplicated."
          )
        }
        stop(error_msg, "\nUse `names_repair` to choose another strategy.", call. = FALSE)
      }
      names
    },
    unique = report_repair(names, unique_names(names)),
    universal = report_repair(names, unique_names(names, syntactic = TRUE))
  )
}

unique_names <- function(names, syntactic = FALSE) {
  new <- sub("(\\.\\.\\.\\d*|^\\.\\.\\d+)$", "", names)
  if (syntactic) new[new != ""] <- syntactic_names(new[new != ""])
  dups <- new %in% new[duplicated(new)] & new != ""
  new[dups] <- paste0(new[dups], "...", which(dups))
  empty <- new == ""
  new[empty] <- paste0("...", which(empty))
  new
}

syntactic_names <- function(names) {
  names[names == ""] <- "."
  names[names == "..."] <- "...."
  names <- sub("^_", "._", names)
  new <- make.names(names)
  x_prefix <- grepl("^X", new) & !grepl("^X", names)
  new[x_prefix] <- sub("^X", "", new[x_prefix])
  dot_suffix <- which(new == paste0(names, "."))
  new[dot_suffix] <- sub("^(.*)[.]$", ".\\1", new[dot_suffix])
  dots <- sub("^([.]{0,2}).*$", "\\1", new)
  rest <- substr(new, nchar(dots) + 1L, nchar(new))
  numbers <- sub("^([0-9]*).*$", "\\1", rest)
  leftovers <- substr(rest, nchar(numbers) + 1L, nchar(rest))
  needs_dots <- numbers != ""
  dots[needs_dots] <- ifelse(leftovers[needs_dots] == "", "...", "..")
  paste0(dots, numbers, leftovers)
}

report_repair <- function(old, new) {
  changed <- old != new
  if (any(changed)) {
    message("New names:\n", paste0("* `", old[changed], "` -> `", new[changed], "`", collapse = "\n"))
  }
  new
}

#' Make a factor from its codes
#'
#' @param codes `integer(n)`. The codes, i.e. positions in the levels of `template`.
#' @param template A `factor` whose levels and class are used.
#' @return A `factor` with the levels and class of `template`.
#' @noRd
with_factor_codes <- function(codes, template) {
  structure(as.integer(codes), levels = levels(template), class = class(template))
}

#' Select rows of a `data.frame`
#'
#' A faster equivalent of `x[i, , drop = FALSE]` for a `data.frame` whose columns are all vectors. Other attributes of
#' `x` are kept.
#'
#' @param x A `data.frame`.
#' @param i `integer(n)`. The rows to select.
#' @noRd
subset_rows <- function(x, i) {
  if (!all(vapply(x, function(col) is.null(dim(col)), NA))) return(x[i, , drop = FALSE])
  attrs <- attributes(x)
  res <- lapply(x, `[`, i)
  # The stored row names can be the compact form c(NA, n), so the expanded ones from `attr()` are indexed
  attrs[["row.names"]] <- if (is.integer(.row_names_info(x, type = 0L)) && .row_names_info(x) < 0L) {
    as.integer(i)
  } else {
    attr(x, "row.names")[i]
  }
  attributes(res) <- attrs
  res
}

#' Build a data.frame from a list of columns without copying or checking them
#' @param x A named `list` of columns, each of length `n`. A list with no names is given empty ones, so that a
#' data.frame with no columns still has `names`.
#' @param n `integer(1)`. The number of rows.
#' @noRd
new_data_frame <- function(x, n) {
  if (is.null(names(x))) names(x) <- character(length(x))
  structure(x, class = "data.frame", row.names = .set_row_names(n))
}

#' Select variables with a function
#'
#' This selection helper selects the variables for which a function returns `TRUE`.
#'
#' @param fn A function that returns `TRUE` or `FALSE`, or a lambda, e.g. `~ is.numeric(.x)`.
#'
#' @examples
#' iris %>% select(where(is.numeric))
#' iris %>% select(where(function(x) is.numeric(x)))
#' iris %>% select(where(function(x) is.numeric(x) && mean(x) > 3.5))
#' iris %>% select(where(~ is.numeric(.x) && mean(.x) > 3.5))
#'
#' @return A vector of `integer` column positions which are the result of the `fn` evaluation.
#'
#' @seealso [select_helpers]
#'
#' @export
where <- function(fn) {
  if (is_formula(fn)) fn <- as_function(fn)
  if (!is.function(fn)) {
    stop(deparse_var(fn), " is not a valid predicate function.")
  }
  data_cols <- select_env$get_colnames()
  data <- if (is.null(select_env$values)) select_env$.data else select_env$values(data_cols)
  preds <- unlist(lapply(
    data,
    function(x, fn) {
      do.call("fn", list(x))
    },
    fn
  ))
  if (!is.logical(preds)) stop("`where()` must be used with functions that return `TRUE` or `FALSE`.")
  cols <- data_cols[preds]
  which(data_cols %in% cols)
}

#' Windowed Rank Functions
#'
#' Six variations on ranking functions, mimicking the ranking functions described in SQL2003. They are currently
#' implemented using the built in [rank()] function. All ranking functions map smallest inputs to smallest outputs. Use
#' `desc()` to reverse the direction.
#'
#' @details
#' * `cume_dist()`: a cumulative distribution function. Proportion of all values less than or equal to the current rank.
#' * `dense_rank()`: like `min_rank()`, but with no gaps between ranks
#' * `min_rank()`: equivalent to `rank(ties.method = "min")`
#' * `ntile()`: a rough rank, which breaks the input vector into `n` buckets. The size of the buckets may differ by up
#'    to one, larger buckets have lower rank.
#' * `percent_rank()`: a number between `0` and `1` computed by rescaling `min_rank` to `[0, 1]`
#' * `row_number()`: equivalent to `rank(ties.method = "first")`
#'
#' @param x A vector of values to rank. Missing values are left as is. If you want to treat them as the smallest or
#' largest values, replace with `Inf` or `-Inf` before ranking.
#' @param n `integer(1)`. The number of groups to split up into.
#'
#' @examples
#' x <- c(5, 1, 3, 2, 2, NA)
#' row_number(x)
#' min_rank(x)
#' dense_rank(x)
#' percent_rank(x)
#' cume_dist(x)
#'
#' ntile(x, 2)
#' ntile(1:8, 3)
#'
#' # row_number can be used with single table verbs without specifying x
#' # (for data frames and databases that support windowing)
#' mutate(mtcars, row_number() == 1L)
#' mtcars %>% filter(between(row_number(), 1, 10))
#'
#' @name window_rank
NULL

#' @rdname window_rank
#' @export
cume_dist <- function(x) {
  rank(x, ties.method = "max", na.last = "keep") / sum(!is.na(x))
}

#' @rdname window_rank
#' @export
dense_rank <- function(x) {
  match(x, sort(unique(x)))
}

#' @rdname window_rank
#' @export
min_rank <- function(x) {
  rank(x, ties.method = "min", na.last = "keep")
}

#' @rdname window_rank
#' @export
ntile <- function(x = row_number(), n) {
  if (!missing(x)) x <- row_number(x)
  len <- length(x) - sum(is.na(x))
  n <- as.integer(floor(n))
  if (len == 0L) {
    rep(NA_integer_, length(x))
  } else {
    n_larger <- as.integer(len %% n)
    size <- len / n
    larger_size <- as.integer(ceiling(size))
    smaller_size <- as.integer(floor(size))
    larger_threshold <- larger_size * n_larger
    bins <- if_else(
      x <= larger_threshold,
      (x + (larger_size - 1L)) / larger_size,
      (x + (-larger_threshold + smaller_size - 1L)) / smaller_size + n_larger
    )
    as.integer(floor(bins))
  }
}

#' @rdname window_rank
#' @export
percent_rank <- function(x) {
  (min_rank(x) - 1) / (sum(!is.na(x)) - 1)
}

#' @rdname window_rank
#' @export
row_number <- function(x) {
  if (missing(x)) seq_len(n()) else rank(x, ties.method = "first", na.last = "keep")
}

#' Perform an operation with temporary groups
#'
#' This function allows you to modify the grouping variables for a single operation.
#'
#' @param .data A `data.frame`.
#' @param .groups <[`poor-select`][select_helpers]> One or more variables to group by. Unlike [group_by()], you can
#' only group by existing variables, and you can use `poor-select` syntax like `c(x, y, z)` to select multiple
#' variables.
#'
#' Use `NULL` to temporarily **un**group.
#' @param .f A `function` to apply to regrouped data. Supports lambda-style `~` syntax.
#' @param ... Additional arguments passed on to `.f`.
#'
#' @examples
#' df <- data.frame(g = c(1, 1, 2, 2, 3), x = runif(5))
#' df %>% with_groups(g, mutate, x_mean = mean(x))
#' df %>% with_groups(g, ~ mutate(.x, x_mean = mean(x)))
#'
#' df %>%
#'   group_by(g) %>%
#'   with_groups(NULL, mutate, x_mean = mean(x))
#'
#' # NB: grouping can't be restored if you remove the grouping variables
#' df %>%
#'   group_by(g) %>%
#'   with_groups(NULL, mutate, g = NULL)
#'
#' @export
with_groups <- function(.data, .groups, .f, ...) {
  .groups <- eval_select_pos(.data = .data, .cols = substitute(.groups))
  val <- as_symbols(names(.data)[.groups])
  out <- do.call(group_by, c(list(.data = .data), val))
  .f <- as_function(.f)
  out <- .f(out, ...)
  reconstruct_attrs(out, .data)
}
