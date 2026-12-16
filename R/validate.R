# Small scalars are accepted deliberately. A 1 x 1 matrix can otherwise
# survive length checks and change the shape of a generated data frame.
is_number <- function(x) is.numeric(x) && is.null(dim(x)) && length(x) == 1L && is.finite(x)

choice <- function(x, choices, arg) {
  if (!rlang::is_string(x) || !is.null(dim(x)) || !x %in% choices) {
    stop("Invalid argument `", arg, "`. Choose one of ", paste(choices, collapse = ", "),
         ".", call. = FALSE)
  }
  x
}

invalid_rows <- function(bad) paste(utils::head(which(bad), 8L), collapse = ", ")

check_data <- function(data) {
  if (!is.data.frame(data) || !nrow(data) || !ncol(data)) {
    stop("`data` must be a non-empty data frame with at least one column.", call. = FALSE)
  }
  if (anyNA(names(data)) || anyDuplicated(names(data)) || any(!nzchar(trimws(names(data))))) {
    stop("`data` must have unique, non-empty column names.", call. = FALSE)
  }
}

check_face <- function(x, arg) {
  faces <- c("plain", "bold", "italic", "bold.italic", "symbol")
  if (is_number(x) && x %in% 1:5) return(faces[x])
  choice(x, faces, arg)
}

check_just <- function(x, arg) {
  if (!is_number(x)) {
    choice(x, c("left", "right", "top", "bottom", "centre", "center",
                "middle", "inward", "outward"), arg)
  }
}

check_line <- function(x) {
  types <- c("blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
  if (is_number(x) && x %in% 0:6) return(types[x + 1L])
  if (rlang::is_string(x) && grepl("^([1-9A-Fa-f]{2}){1,4}$", x)) return(x)
  choice(x, types, "linetype")
}
