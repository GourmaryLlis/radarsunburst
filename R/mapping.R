# Resolve names without evaluating bare columns to full-length data vectors.
mapped_columns <- function(value, fields) {
  expr <- rlang::get_expr(value)
  if (is.character(expr)) return(expr)
  if (rlang::is_symbol(expr) && rlang::as_string(expr) %in% fields) {
    return(rlang::as_string(expr))
  }
  if (rlang::is_call(expr, "c")) {
    parts <- rlang::call_args(expr)
    columns <- vapply(parts, function(x) {
      if (rlang::is_symbol(x)) return(rlang::as_string(x))
      if (rlang::is_string(x)) return(x)
      stop("Use bare column names or strings inside c() in aes().", call. = FALSE)
    }, character(1L))
    return(unname(columns))
  }
  if (rlang::is_symbol(expr) && !rlang::env_has(rlang::get_env(value),
                                                rlang::as_string(expr), inherit = TRUE)) {
    return(rlang::as_string(expr))
  }
  rlang::eval_tidy(value)
}

resolve_radsun_mapping <- function(params, parent) {
  keys <- c("stat", "hierarchy", "metrics")
  local <- params$mapping
  params$mapping <- NULL
  unknown <- setdiff(names(local), keys)
  if (length(unknown)) {
    stop("Unsupported geom_radsun aesthetic: ", paste(unknown, collapse = ", "),
         ". Use metrics, hierarchy or stat.", call. = FALSE)
  }
  for (key in keys) {
    if (!is.null(params[[key]])) {
      if (!is.null(local[[key]])) {
        stop("Supply `", key, "` either in aes() or as an argument, not both.", call. = FALSE)
      }
      next
    }
    mapped <- local[[key]]
    if (is.null(mapped)) mapped <- parent[[key]]
    if (is.null(mapped)) {
      if (key == "stat") {
        params$stat <- "mean"
        next
      }
      if (key == "metrics" && axis_statistic(params$stat)$empty) next
      stop("Supply `", key, "` in aes() or as a column-name argument.", call. = FALSE)
    }
    if (key == "stat") {
      expr <- rlang::get_expr(mapped)
      methods <- c(names(radar_stats), "echofalse")
      params$stat <- if (rlang::is_symbol(expr) && rlang::as_string(expr) %in% methods) {
        rlang::as_string(expr)
      } else {
        rlang::eval_tidy(mapped)
      }
    } else {
      params[[key]] <- mapped_columns(mapped, names(params$data))
    }
  }
  params
}
