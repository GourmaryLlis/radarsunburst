# Processed GEO data. Check patient and chip IDs before fitting a paired model.
dir.create("output/analysis", recursive = TRUE, showWarnings = FALSE)
suppressPackageStartupMessages({
  library(limma)
  library(hgu133plus2.db)
})
folder <- "output/analysis"
cache <- "tmp/analysis"
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
f <- file.path(cache, "GSE19804.gz")
url <- "https://ftp.ncbi.nlm.nih.gov/geo/series/GSE19nnn/GSE19804/matrix/GSE19804_series_matrix.txt.gz"
if (!file.exists(f)) download.file(url, f, mode = "wb", method = "libcurl")
con <- gzfile(f, "rt")
header <- character()
repeat {
  line <- readLines(con, n = 1L)
  stopifnot(length(line) == 1L)
  if (startsWith(line, "!series_matrix_table_begin")) break
  header <- c(header, line)
}
meta <- function(tag) {
  line <- header[startsWith(header, tag)][1L]
  gsub('"', "", strsplit(line, "\t")[[1L]][-1L], fixed = TRUE)
}
id <- meta("!Sample_geo_accession")
title <- meta("!Sample_title")
patient <- factor(sub("^Lung (Cancer|Normal) ([0-9]+)[TN]$", "\\2", title))
group <- factor(ifelse(endsWith(title, "T"), "tumour", "normal"), levels = c("normal", "tumour"))
tissue <- meta("!Sample_characteristics_ch1")
stopifnot(length(id) == 120L, nlevels(patient) == 60L, all(table(patient, group) == 1L),
          all((group == "tumour") == (tissue == "tissue: lung cancer")),
          all(meta("!Sample_platform_id") == "GPL570"))
x <- as.matrix(read.delim(con, row.names = 1, check.names = FALSE,
                          comment.char = "!", colClasses = c("character", rep("numeric", length(id)))))
close(con)
stopifnot(identical(colnames(x), id), all(is.finite(x)), max(x) < 30)
print(quantile(x))
map <- AnnotationDbi::mapIds(hgu133plus2.db, keys = rownames(x), keytype = "PROBEID",
                             column = "ENTREZID", multiVals = "asNA")
keep <- !is.na(map)
expr <- avereps(x[keep, , drop = FALSE], ID = map[keep])
design <- model.matrix(~patient + group)
stopifnot(qr(design)$rank == ncol(design))
fit <- eBayes(lmFit(expr, design), trend = TRUE)
tt <- topTable(fit, coef = "grouptumour", number = Inf, adjust.method = "BH", sort.by = "none")
tt$id <- rownames(tt)
tt$symbol <- unname(AnnotationDbi::mapIds(org.Hs.eg.db::org.Hs.eg.db,
                      keys = tt$id, column = "SYMBOL", keytype = "ENTREZID", multiVals = "asNA"))
tt$deg <- tt$adj.P.Val < .05 & abs(tt$logFC) >= 1
stopifnot(all(is.finite(tt$adj.P.Val)), !anyDuplicated(tt$id))
print(table(tt$deg, tt$logFC > 0))
write.csv(tt, file.path(folder, "GSE19804-limma.csv"), row.names = FALSE)
write.csv(data.frame(id, title, group, patient, tissue, median = apply(x, 2, median)),
          file.path(folder, "GSE19804-pairs.csv"), row.names = FALSE)
capture.output(sessionInfo(), file = file.path(folder, "R-session.txt"))
