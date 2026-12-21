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
  special <- c(keys, unlist(channel_keys), polar_keys)
  unknown <- setdiff(grep("^(sunburst|polar)_", names(parent), value = TRUE), special)
  if (length(unknown)) stop("Unsupported component mapping: ", paste(unknown, collapse = ", "),
                            ". See ?geom_radsun.", call. = FALSE)
  params$polar_mapping <- list()
  for (key in polar_keys) {
    params$polar_mapping[[key]] <- if (key %in% names(local)) local[[key]] else parent[[key]]
  }
  for (key in names(channel_keys)) {
    aliases <- channel_keys[[key]]
    values <- local[names(local) %in% aliases]
    if (!length(values)) values <- parent[names(parent) %in% aliases]
    if (!length(values)) next
    if (length(values) > 1L) stop("Duplicate aliases for ", key, ".", call. = FALSE)
    mapping <- values[[1L]]
    expr <- rlang::get_expr(mapping)
    value <- if (rlang::is_string(expr) && expr %in% names(params$data)) {
      params$data[[expr]]
    } else tryCatch(rlang::eval_tidy(mapping, data = params$data), error = function(e) {
      stop("Cannot evaluate ", key, " (", rlang::as_label(expr), "): ", conditionMessage(e),
           call. = FALSE)
    })
    if (!is.null(dim(value)) || !length(value) || !length(value) %in% c(1L, nrow(params$data)) ||
        !(is.numeric(value) || is.character(value) || is.factor(value) || is.logical(value))) {
      stop(key, " needs one value per row or a scalar.", call. = FALSE)
    }
    if (key == "sunburst_alpha" && !is.numeric(value)) {
      stop("sunburst_alpha must be numeric.", call. = FALSE)
    }
    if (is.numeric(value) && any(is.infinite(value))) stop(key, " contains infinite values at rows: ", invalid_rows(is.infinite(value)), call. = FALSE)
    if (!is.numeric(value)) value <- as.character(value)
    params$channels[[key]] <- rep_len(value, nrow(params$data))
    params$channel_names[[key]] <- rlang::as_label(expr)
  }
  params$mapping <- NULL
  unknown <- setdiff(names(local), special)
  if (length(unknown)) {
    stop("Unsupported geom_radsun aesthetic: ", paste(unknown, collapse = ", "),
         ". See ?geom_radsun for supported mappings.", call. = FALSE)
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
      methods <- c(names(radar_stats), "echofalse", "variance", "std", "stdev", "count", "sem", paste0("p", 0:100))
      params$stat <- if (rlang::is_symbol(expr) && rlang::as_string(expr) %in% methods) {
        rlang::as_string(expr)
      } else {
        tryCatch(rlang::eval_tidy(mapped), error = function(e) {
          stop("Cannot evaluate stat. Use a valid name such as 'mean' or a function. ",
               conditionMessage(e), call. = FALSE)
        })
      }
    } else {
      params[[key]] <- mapped_columns(mapped, names(params$data))
    }
  }
  params
}

polar_keys <- c("polar_value", "polar_stack")

channel_keys <- list(sunburst_fill = c("sunburst_fill", "sunburst_fil"),
                     sunburst_colour = c("sunburst_color", "sunburst_colour", "sunburst_col"),
                     sunburst_alpha = "sunburst_alpha")

node_value <- function(x, index, n) {
  groups <- split(x, factor(index, levels = seq_len(n)))
  if (is.numeric(x)) {
    return(unname(vapply(groups, function(v) {
      if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
    }, numeric(1L))))
  }
  unname(vapply(groups, function(v) {
    if (all(is.na(v))) NA_character_ else radar_stats$mode(v[!is.na(v)])
  }, character(1L)))
}
