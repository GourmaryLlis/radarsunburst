# Run in a new R process with the candidate installed first in .libPaths().
library(radarsunburst)
library(ggplot2)
cat("R", as.character(getRversion()), "ggplot2", as.character(packageVersion("ggplot2")),
    "radarsunburst", as.character(packageVersion("radarsunburst")), "\n")
trial <- function(n) {
  d <- data.frame(root = rep_len(LETTERS[1:8], n), branch = rep_len(letters[1:5], n),
                  leaf = paste0("item", seq_len(n)), A = seq_len(n) %% 100, B = seq_len(n) %% 91)
  cols <- c("root","branch","leaf")
  calc <- function() radar_sunburst_data(d, c("A","B"), hierarchy = cols)
  make <- function() radar_sunburst(d, c("A","B"), hierarchy = cols, radar_limits = c(0,100))
  total <- function() ggplot_build(make())
  measure <- function(f, batch) {
    invisible(f())
    median(replicate(5, {
      invisible(gc())
      start <- Sys.time()
      for (i in seq_len(batch)) invisible(f())
      as.numeric(difftime(Sys.time(), start, units = "secs")) / batch
    }))
  }
  cat(n, "rows,", nrow(calc()$nodes), "nodes\n")
  for (what in c("calc","make","total")) {
    if (what != "calc" && n > 1000) next
    batch <- if (what == "calc" && n < 100) 10 else 1
    cat(what, measure(get(what), batch), "seconds\n")
  }
}
for (n in c(40,1000,5000)) trial(n)
