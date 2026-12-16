test_that("ragged hierarchies obey independent prefix counts and arc conservation", {
  # Deterministic generated cases. Avoid writes to the caller's RNG state.
  labels <- c("a", "a/b", "b.c", "1:2", "\u660e", "x")
  for (case in 1:48) {
    n <- 7 + case
    k <- 3 + case %% 4
    depth <- 1 + (case %/% 3) %% 7
    i <- seq_len(n)
    d <- data.frame(x = (17 * i + case) %% 13, y = i / n)
    cols <- paste0("L", seq_len(depth))
    for (j in seq_len(depth)) {
      d[[cols[j]]] <- if (j == 1) rep_len(labels[seq_len(k)], n) else
        ifelse((i^2 + case * i + 5) %% depth >= j - 1L,
               labels[1L + (i * j + i^2) %% 6], NA_character_)
    }
    style <- c("circle","semicircle","fan")[1 + case %% 3]
    radius <- c("uniform","count")[1 + case %% 2]
    s <- radar_sunburst_data(d, c("y","x"), hierarchy = cols, radius = radius,
                             style = style, fan_angle = 20 + case, root_order = rev(unique(d$L1)))
    z <- s$nodes
    roots <- which(z$level == 1)
    w <- z$end - z$start
    expected <- switch(style, circle = 360, semicircle = 180, fan = 20 + case)
    expect_equal(sum(w[roots]) * 180/pi, expected)
    expect_equal(w[roots] / s$span, if (radius == "count") z$count[roots] / n else rep(1/k,k))
    expect_equal(unname(s$angles), (z$start[roots] + z$end[roots])/2)
    expect_equal(unname(s$radar["x", ]), vapply(z$label[roots], function(g)
      mean(d$x[d$L1 == g]), 0, USE.NAMES = FALSE))
    expect_true(all(w > 0) && !anyDuplicated(z$id))
    expect_equal(sum(z$count), sum(!is.na(d[cols])))
    for (r in seq_len(nrow(z))) {
      path <- z$path[[r]]
      hits <- rep(TRUE, n)
      for (j in seq_along(path)) hits <- hits & !is.na(d[[cols[j]]]) & d[[cols[j]]] == path[j]
      child <- which(z$parent_id == z$id[r])
      stopifnot(sum(hits) == z$count[r], z$id[r] == path_id(path))
      if (length(child)) {
        stopifnot(all(z$start[child] >= z$start[r] - 1e-12),
                  abs(z$end[tail(child, 1)] - z$end[r]) < 1e-12,
                  all(abs(z$start[child[-1]] - z$end[head(child, -1)]) < 1e-12),
                  all(abs(w[child]/w[r] - z$count[child]/z$count[r]) < 1e-9))
      }
    }
  }
})

test_that("every percentile and named statistic follows its mathematical definition", {
  x <- c(1, 2, 2, 5, 6, 8, 9, 12, 14, 17)
  d <- data.frame(k = rep(LETTERS[1:3], each = 10), x = rep(x, 3))
  v <- sum((x - mean(x))^2) / 9
  target <- c(mean = mean(x), median = 7, min = 1, max = 17, sum = sum(x), first = 1,
    last = 17, mode = 2, n = 10, n_distinct = 9, var = v, sd = sqrt(v), se = sqrt(v/10),
    cv = sqrt(v) / mean(x), mad = median(abs(x - 7)) * 1.4826, iqr = IQR(x), range = 16,
    rms = sqrt(sum(x*x)/10), trimmed_mean = mean(x[2:9]), geometric_mean = prod(x)^.1,
    harmonic_mean = 10/sum(1/x), q1 = 2.75, q3 = 11.25)
  expect_setequal(names(target), names(radar_stats))
  target <- c(target, stats::setNames(unname(quantile(x, (0:100)/100)), paste0("p", 0:100)))
  actual <- vapply(names(target), function(key) {
    radar_sunburst_data(d, "x", hierarchy = "k", stat = key)$radar[1, 1]
  }, 0)
  expect_equal(actual, target)
})

test_that("tiny sectors cannot silently collapse and full width is checked relatively", {
  d <- data.frame(k = LETTERS[1:3], x = 1:3)
  p <- radar_sunburst(d, "x", hierarchy = "k")
  expect_error(p + radius_root_manual(c(B = 1e-300), "radius"), "precision")
  q <- radar_sunburst(d, "x", hierarchy = "k", style = "fan", fan_angle = 1e-9)
  expect_error(q + radius_root_manual(c(A = 1e-9, B = 1e-9, C = 1e-9)), "available")
})
