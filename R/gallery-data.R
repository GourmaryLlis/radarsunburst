#' Simulated customer support tickets
#'
#' A thousand tickets in five mutually exclusive primary categories.
#' Each ticket contributes once. The two target flags are coded as 0 or 100
#' so a column mean is the percentage meeting the target. Times, shares
#' and outcomes are illustrative and cannot support operational inference.
#' @format A data frame with 1,000 rows and six columns:
#' \describe{
#'   \item{category, issue, detail}{Primary category and two optional subdivisions.
#'     Missing values terminate a path.}
#'   \item{id}{Unique ticket identifier.}
#'   \item{reply}{First response within one hour (100 for yes and 0 for no).}
#'   \item{solved}{Resolved within 24 hours (100 for yes and 0 for no).}
#' }
#' @source Deterministic fictional teaching data. See data-raw/tickets.R.
#' @concept radarsunburst
#' @examples
#' radar_sunburst(radar_tickets, "reply", hierarchy = "category")
"radar_tickets"

#' Assessment tasks shared by two fictional classes
#'
#' Eighteen fictional tasks with different levels of detail. Every row is
#' one assessment item. Service stops at the first ring.
#' @format A data frame of 18 rows and five columns:
#' \describe{
#'   \item{subject, topic, item}{Nested task labels. NA ends a branch.}
#'   \item{A, B}{Class scores on a scale from zero to 100.}
#' }
#' @source Original fictional teaching example created with OpenAI Codex.
#' @concept radarsunburst
#' @examples
#' radar_sunburst(radar_school, "A", hierarchy = "subject")
"radar_school"

#' Selected results from a paired lung expression analysis
#'
#' A teaching table of calculated statistics with abbreviated display labels.
#' Sixty matched tumour and adjacent tissue pairs from GEO GSE19804 were
#' analysed with limma, adjusting for patient. The 822 differential genes
#' had BH-adjusted P below 0.05 and absolute log2 fold change at least one.
#' Among 7,506 measured genes annotated in the five selected functional
#' branches, 374 passed this filter. One-sided hypergeometric tests with BH
#' adjustment within each level returned five significant subcategories out
#' of 34. Pathways were tested separately (268 tests). The two lowest-P
#' pathways within each subcategory are shown. Five of these ten have q
#' below 0.05, marked by an asterisk. The outer ring keeps all hits with
#' absolute log2 fold change at least two. The 27 hits represent 21 distinct
#' genes. A pathway without such hits retains a single row with missing gene.
#' The display filter never changes the enrichment statistics.
#' @format A data frame of 28 rows and seven columns:
#' \describe{
#'   \item{system, pathway}{Short English labels for subcategory and pathway.}
#'   \item{gene, logFC}{Gene symbol and tumour minus adjacent log2 fold change.}
#'   \item{pathway_RF}{Pathway hits as a percentage of eligible pathway genes.}
#'   \item{score, rich}{Subcategory negative log10 of raw P and percentage
#'     of eligible subcategory genes hit, repeated for each displayed row.}
#' }
#' @source Independent analysis of [GEO GSE19804](https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE19804)
#' from Lu et al. (2010), \doi{10.1158/1055-9965.EPI-10-0332}.
#' Classification from [KEGG PATHWAY](https://www.kegg.jp/kegg/pathway.html),
#' human hsa00001. See [KEGG terms](https://www.kegg.jp/kegg/legal.html).
#' The source repository contains the analysis scripts under data-raw.
#' @concept radarsunburst
#' @examples
#' unique(radar_enrichment[c("system", "score", "rich")])
"radar_enrichment"
