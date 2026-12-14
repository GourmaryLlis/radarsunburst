# Resolve by column name, independently of display order.
axis_statistic <- function(stat) {
  if (is.function(stat)) return(list(name = "custom", fun = stat))
  functions <- list(
    mean = mean, median = stats::median, min = min, max = max,
    first = function(x) x[1L], last = function(x) x[length(x)],
    mode = function(x) {
      values <- unique(x)
      values[which.max(tabulate(match(x, values)))]
    },
    manual = NULL
  )
  if (!is.character(stat) || length(stat) != 1L || !stat %in% names(functions)) {
    stop("`stat` must be a function or one of: ",
         paste(names(functions), collapse = ", "), ".", call. = FALSE)
  }
  list(name = stat, fun = functions[[stat]])
}

check_metrics <- function(data, metrics, source = "data") {
  missing <- setdiff(metrics, names(data))
  if (length(missing)) {
    stop("`", source, "` is missing columns: ", paste(missing, collapse = ", "), ".",
         call. = FALSE)
  }
  for (metric in metrics) {
    values <- data[[metric]]
    if (!is.numeric(values) || is.complex(values) || !is.null(dim(values))) {
      stop("Metric `", metric, "` in `", source, "` must be a numeric vector.", call. = FALSE)
    }
    bad <- which(!is.finite(values))
    if (length(bad)) {
      stop("Metric `", metric, "` in `", source,
           "` has missing or non-finite values at rows: ",
           paste(utils::head(bad, 8L), collapse = ", "), ".", call. = FALSE)
    }
  }
}

axis_values <- function(data, series, roots, field, keys, method, manual) {
  if (method$name == "manual") {
    if (!is.data.frame(manual) || anyDuplicated(names(manual)) ||
        anyNA(names(manual)) || any(!nzchar(names(manual))) || !field %in% names(manual)) {
      stop("`manual` must be a data frame with unique column names and root column `",
           field, "`.", call. = FALSE)
    }
    ids <- identifiers(manual[[field]], field)
    check_order(ids, roots, "manual root column")
    check_metrics(manual, series, "manual")
    values <- t(as.matrix(manual[match(roots, ids), series, drop = FALSE]))
  } else {
    if (!is.null(manual)) stop("Supply `manual` only with stat = 'manual'.", call. = FALSE)
    values <- matrix(NA_real_, nrow = length(series), ncol = length(roots))
    for (j in seq_along(roots)) {
      rows <- which(keys == roots[j])
      for (i in seq_along(series)) {
        x <- data[[series[i]]][rows]
        value <- method$fun(x)
        if (!is.numeric(value) || length(value) != 1L || !is.null(dim(value)) ||
            !is.finite(value)) {
          stop("`stat` must return one finite number for root `", roots[j],
               "`, metric `", series[i], "`.", call. = FALSE)
        }
        values[i, j] <- value
      }
    }
  }
  dimnames(values) <- list(series, roots)
  values
}
