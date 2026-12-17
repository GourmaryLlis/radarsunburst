# Academic access only. Check https://www.kegg.jp/kegg/rest/ before running.
# Count unique measured genes per set and adjust each direction and level separately.
folder <- "output/analysis"
cache <- "tmp/analysis"
f <- file.path(cache, "hsa00001.json")
if (!file.exists(f)) download.file("https://rest.kegg.jp/get/br:hsa00001/json", f, mode = "wb")
tree <- jsonlite::fromJSON(f, simplifyVector = FALSE)
tt <- read.csv(file.path(folder, "GSE19804-limma.csv"), colClasses = c(id = "character"))
cat_ids <- c("09100", "09120", "09130", "09140", "09150")
desc <- function(n) sub("^[0-9]+ ", "", n$name)
rows <- list()
for (a in tree$children) {
  if (!substr(a$name, 1, 5) %in% cat_ids) next
  for (b in a$children) {
    if (grepl("Global and overview maps", b$name, fixed = TRUE)) next
    for (c in b$children) {
      if (!length(c$children) || !grepl("PATH:hsa", c$name, fixed = TRUE)) next
      ids <- sub(" .*", "", vapply(c$children, "[[", "", "name"))
      rows[[length(rows) + 1L]] <- data.frame(category = desc(a), subcategory = desc(b),
        pathway = sub(" \\[PATH:.*", "", desc(c)), map = paste0("hsa", substr(c$name, 1, 5)), id = ids)
    }
  }
}
paths <- unique(do.call(rbind, rows))
paths <- paths[paths$id %in% tt$id, ]
universe <- unique(paths$id)
N <- length(universe)
stopifnot(N > 3000, length(unique(paths$category)) == 5L)
ora <- function(level, selected) {
  hits <- intersect(selected, universe)
  sets <- lapply(split(paths$id, paths[[level]]), unique)
  K <- lengths(sets)
  k <- vapply(sets, function(x) sum(x %in% hits), integer(1L))
  logp <- phyper(k - 1L, K, N - K, length(hits), lower.tail = FALSE, log.p = TRUE)
  p <- exp(logp)
  data.frame(term = names(sets), k, K, n = length(hits), N, p, q = p.adjust(p, "BH"),
             score = -logp / log(10), rich = k/K, row.names = NULL)
}
de <- tt[tt$deg, ]
analyses <- list(all = de$id, up = de$id[de$logFC > 0], down = de$id[de$logFC < 0])
all_tests <- do.call(rbind, lapply(names(analyses), function(direction) {
  do.call(rbind, lapply(c("category","subcategory","map"), function(level) {
    out <- ora(level, analyses[[direction]])
    out$level <- level
    out$direction <- direction
    out
  }))
}))
print(subset(all_tests, level == "category")[, c("direction", "term", "k","K","n","N","score","rich","q")], digits = 3)
print(with(all_tests, table(direction, level, q < .05)))
write.csv(all_tests, file.path(folder, "ORA-results.csv"), row.names = FALSE)
write.csv(data.frame(input = c("GSE19804.gz","hsa00001.json"),
                     md5 = unname(tools::md5sum(file.path(cache,c("GSE19804.gz","hsa00001.json"))))),
          file.path(folder, "input-hashes.csv"), row.names = FALSE)
saveRDS(paths, file.path(cache, "membership.rds"))
