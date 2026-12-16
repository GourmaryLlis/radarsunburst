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

radar_stats <- list(
  mean = mean, median = stats::median, min = min, max = max, sum = sum,
  first = function(x) x[1L], last = function(x) x[length(x)],
  mode = function(x) {
    u <- unique(x)
    u[which.max(tabulate(match(x, u)))]
  },
  n = length, n_distinct = function(x) length(unique(x)),
  var = stats::var, sd = stats::sd, se = function(x) stats::sd(x) / sqrt(length(x)),
  cv = function(x) stats::sd(x) / abs(mean(x)),
  mad = stats::mad, iqr = stats::IQR, range = function(x) diff(range(x)),
  rms = function(x) sqrt(mean(x^2)), trimmed_mean = function(x) mean(x, trim = 0.1),
  geometric_mean = function(x) if (any(x < 0)) NA_real_ else exp(mean(log(x))),
  harmonic_mean = function(x) if (any(x <= 0)) NA_real_ else 1 / mean(1 / x),
  q1 = function(x) stats::quantile(x, 0.25), q3 = function(x) stats::quantile(x, 0.75)
)

axis_statistic <- function(stat) {
  if (is.function(stat)) return(list(name = "custom", fun = stat, empty = FALSE))
  if (!is.null(dim(stat)) || (is.numeric(stat) && any(is.nan(stat)))) {
    stop("`stat` must be a name, NA or function.", call. = FALSE)
  }
  if (is.atomic(stat) && length(stat) == 1L && is.na(stat)) stat <- "NA"
  if (!rlang::is_string(stat)) stop("`stat` must be a name, NA or function.", call. = FALSE)
  key <- tolower(stat)
  if (key %in% c("na", "echofalse")) return(list(name = key, empty = TRUE))
  if (key == "manual") stop("Use + scale_radar_manual(values = ...) instead of stat = 'manual'.",
                             call. = FALSE)
  aliases <- c(variance = "var", std = "sd", stdev = "sd", count = "n", sem = "se")
  if (key %in% names(aliases)) key <- aliases[[key]]
  fun <- radar_stats[[key]]
  if (grepl("^p([0-9]{1,2}|100)$", key)) {
    probability <- as.numeric(substring(key, 2)) / 100
    fun <- function(x) stats::quantile(x, probability)
  }
  if (is.null(fun)) stop("Unknown `stat`. Use a function, NA, echofalse, p0 to p100 or ",
                         paste(names(radar_stats), collapse = ", "), ".", call. = FALSE)
  list(name = key, fun = fun, empty = FALSE)
}

axis_values <- function(data, series, rows, method) {
  roots <- names(rows)
  context <- if (method$name == "algorithm") names(formals(method$fun))[-1L]
  values <- matrix(NA_real_, length(series), length(roots), dimnames = list(series, roots))
  for (j in seq_along(roots)) {
    idx <- rows[[j]]
    for (i in seq_along(series)) {
      x <- data[[series[i]]][idx]
      value <- tryCatch(if (method$name == "algorithm") {
        extra <- list(root = roots[j], metric = series[i])
        if ("data" %in% context) extra$data <- data[idx, , drop = FALSE]
        args <- intersect(names(extra), context)
        do.call(method$fun, c(list(x), extra[args]))
      } else {
        method$fun(x)
      }, error = function(e) {
        stop("Statistic failed for root `", roots[j], "`, metric `", series[i],
             "`: ", conditionMessage(e), call. = FALSE)
      })
      if (!is_number(value)) {
        stop("`stat` must return one finite number for root `", roots[j],
             "`, metric `", series[i], "`. Check sample size and statistic domain.", call. = FALSE)
      }
      values[i, j] <- value
    }
  }
  values
}

manual_matrix <- function(values, roots, series, field) {
  if (is.numeric(values) && is.null(dim(values))) {
    if (length(series) > 1L) stop("For multiple series supply a named list or data frame.", call. = FALSE)
    if (!length(series)) series <- "value"
    values <- stats::setNames(list(values), series)
  }
  if (is.data.frame(values)) {
    if (!field %in% names(values) || anyDuplicated(names(values))) {
      stop("`values` needs the root field and unique series names.", call. = FALSE)
    }
    ids <- identifiers(values[[field]], field)
    check_order(ids, roots, "manual root column")
    if (!length(series)) series <- setdiff(names(values), field)
    check_metrics(values, series, "values")
    values <- lapply(values[series], function(x) stats::setNames(x, ids))
  }
  if (!is.list(values) || !length(values) || is.null(names(values))) {
    stop("Supply a root-named vector, series-named list or keyed data frame.", call. = FALSE)
  }
  if (!length(series)) series <- names(values)
  check_columns(series, "series", 1L)
  check_order(names(values), series, "manual series")
  result <- t(vapply(values[series], function(v) {
    if (!is.numeric(v) || any(!is.finite(v)) || is.null(names(v)) || !is.null(dim(v))) {
      stop("Manual scores must be finite numbers named by root.", call. = FALSE)
    }
    check_order(names(v), roots, "manual root column")
    unname(v[roots])
  }, numeric(length(roots))))
  dimnames(result) <- list(series, roots)
  result
}
