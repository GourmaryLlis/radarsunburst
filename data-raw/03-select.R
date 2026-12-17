# Choose two lowest-P pathways per significant subcategory. Keep all strong
# hits. A missing gene marks an intentionally unexpanded pathway.
out <- "output/analysis"
paths <- readRDS("tmp/analysis/membership.rds")
de <- read.csv(file.path(out, "GSE19804-limma.csv"), colClasses = c(id = "character"))
de <- de[de$deg, ]
tab <- read.csv(file.path(out, "ORA-results.csv"))
sub <- subset(tab, direction == "all" & level == "subcategory" & q < .05)
sub <- sub[order(sub$q, sub$p), ]
maps <- subset(tab, direction == "all" & level == "map")
pick <- do.call(rbind, lapply(sub$term, function(term) {
  m <- unique(paths[paths$subcategory == term, c("map","pathway")])
  m <- merge(m, maps, by.x = "map", by.y = "term")
  m <- head(m[order(m$p, m$map), ], 2)
  do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
    genes <- de[de$id %in% paths$id[paths$map == m$map[i]], ]
    genes <- genes[abs(genes$logFC) >= 2, ]
    genes <- genes[order(-abs(genes$logFC), genes$adj.P.Val, genes$id), ]
    if (!nrow(genes)) genes <- de[NA_integer_, ]
    data.frame(subcategory = term, map = m$map[i], pathway = m$pathway[i],
               pathway_RF = 100 * m$rich[i], pathway_BH = m$q[i], gene = genes$symbol, gene_id = genes$id,
               gene_log2FC = genes$logFC, gene_BH = genes$adj.P.Val)
  }))
}))
write.csv(pick, file.path(out, "displayed-genes.csv"), row.names = FALSE)
write.csv(sub, file.path(out, "five-subcategories.csv"), row.names = FALSE)
# Only original compact labels and computed statistics go into the example.
root <- c("Immune", "Signalling", "Development", "Digestion", "Cell junctions")
map <- c(hsa04657 = "IL-17", hsa04610 = "Complement", hsa04061 = "Viral binding",
         hsa04060 = "Cytokines", hsa04382 = "Envelope", hsa04360 = "Axon guidance",
         hsa04974 = "Protein uptake", hsa04970 = "Saliva", hsa04510 = "Focal adhesion",
         hsa04520 = "Adherens")
j <- match(pick$subcategory, sub$term)
stopifnot(length(unique(j)) == 5L, all(pick$map %in% names(map)))
radar_enrichment <- data.frame(system = root[j],
  pathway = paste0(unname(map[pick$map]), ifelse(pick$pathway_BH < .05, " *", "")),
  gene = pick$gene, logFC = pick$gene_log2FC, pathway_RF = pick$pathway_RF,
  score = sub$score[j], rich = 100 * sub$rich[j])
write.csv(radar_enrichment, "data-raw/enrichment.csv", row.names = FALSE)
print(table(radar_enrichment$pathway, !is.na(radar_enrichment$gene)))
