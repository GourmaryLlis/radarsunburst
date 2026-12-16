# Group one level at a time. Parent indices disambiguate equal labels in
# separate branches. Compute each row's contribution once per occupied depth.
layout_nodes <- function(categories, roots, branch_order, radius, style, arc, rules, channels) {
  n <- length(categories[[1L]])
  rows <- seq_len(n)
  index <- rep.int(1L, n)
  levels <- vector("list", length(categories))
  parents <- list(id = "ROOT", count = n, start = 0, end = arc)
  for (depth in seq_along(categories)) {
    x <- categories[[depth]][rows]
    keep <- nzchar(x)
    if (!any(keep)) break
    rows <- rows[keep]
    x <- x[keep]
    parent <- index[keep]
    first <- depth == 1L
    key <- if (first) x else paste(parent, x, sep = ":")
    ids <- if (first) roots else unique(key)
    index <- match(key, ids)
    at <- match(ids, key)
    label <- x[at]
    pid <- parent[at]
    count <- tabulate(index, length(ids))
    parent_count <- parents$count[pid]
    parent_id <- parents$id[pid]
    labels <- unique(label)
    # Hex-encode a level in one pass. Each byte consumes exactly two digits.
    bytes <- enc2utf8(labels)
    ends <- 2 * cumsum(nchar(bytes, type = "bytes"))
    code <- hex_label(paste0(bytes, collapse = ""))
    id <- substring(code, c(1, ends[-length(ends)] + 1), ends)[match(label, labels)]
    if (first) {
      path <- as.list(label)
      root_id <- id
      root <- label
      root_count <- count
      weights <- stats::setNames(if (radius == "uniform") rep(1, length(roots)) else count, roots)
      widths <- unname(arc_widths(weights, arc, rules$width[["ROOT"]]))
      edges <- c(0, cumsum(widths)) - (if (style == "circle") widths[1L] else arc) / 2
      start <- edges[seq_along(roots)]
      end <- edges[-1L]
      parent_id[] <- NA_character_
    } else {
      id <- paste(parent_id, id, sep = ".")
      path <- Map(c, parents$path[pid], label, USE.NAMES = FALSE)
      root_id <- parents$root_id[pid]
      root <- parents$root[pid]
      root_count <- parents$root_count[pid]
      # Measure backwards from each parent's endpoint. Terminating rows
      # occupy the unpainted interval before its first child.
      ord <- order(pid, method = "radix")
      cum <- cumsum(count[ord])
      last <- !duplicated(pid[ord], fromLast = TRUE)
      remaining <- numeric(length(ord))
      remaining[ord] <- cum[last][match(pid[ord], pid[ord][last])] - cum
      span <- parents$end[pid] - parents$start[pid]
      end <- parents$end[pid] - span * (remaining / parent_count)
      start <- parents$end[pid] - span * ((remaining + count) / parent_count)
      full <- remaining + count == parent_count
      start[full] <- parents$start[pid[full]]
      custom <- c(names(branch_order), names(rules$order), names(rules$width))
      for (key in intersect(custom, parent_id)) {
        j <- which(parent_id == key)
        preferred <- check_order(branch_order[[key]], label[j], "branch_order")
        labels <- sibling_order(preferred, rules$order[[key]])
        j <- j[match(labels, label[j])]
        a <- min(start[j])
        b <- max(end[j])
        w <- arc_widths(stats::setNames(count[j], labels), b - a, rules$width[[key]])
        ends <- a + cumsum(w)
        end[j] <- ends
        end[j[length(j)]] <- b
        start[j] <- c(a, ends[-length(j)])
      }
    }
    if (any(end <= start)) stop("Sector too narrow for floating-point precision.", call. = FALSE)
    node <- data.frame(id, parent_id, root_id, level = depth, label, root, count, parent_count,
      root_count, total_count = n, parent_proportion = count / parent_count,
      root_proportion = count / root_count, global_proportion = count / n, start, end,
      row.names = NULL)
    node$path <- path
    for (field in names(channels)) {
      node[[field]] <- node_value(channels[[field]][rows], index, length(id))
    }
    levels[[depth]] <- parents <- node
  }
  nodes <- do.call(rbind, levels)
  if (length(setdiff(names(branch_order), nodes$parent_id))) {
    stop("branch_order refers to unknown or terminal parent IDs.", call. = FALSE)
  }
  if (length(setdiff(c(names(rules$order), names(rules$width)), c("ROOT", nodes$parent_id)))) {
    stop("Unknown or terminal parent path for order or width.", call. = FALSE)
  }
  nodes <- nodes[order(nodes$start, nodes$level), , drop = FALSE]
  rownames(nodes) <- NULL
  nodes
}
