# =============================================================================
# BIBLIOMETRIC ANALYSIS: Edge AI / TinyML for Smart and Sustainable Cities
# Conference: Future Cities Conference 2026 (Springer LNNS)
# Tool: R + bibliometrix / biblioshiny
# Authors: Joel Nayagam, Sian Lun Lau — Sunway University
# Repository: https://github.com/sianlunlau/tinyml-fcc2026
# =============================================================================
# WORKFLOW OVERVIEW
#   Phase 0  — Install / load packages
#   Phase 1  — Load & convert each database export
#   Phase 2  — Merge, deduplicate, clean, filter → M_city_scoped.rdata
#   Phase 3  — Descriptive / performance analysis
#   Phase 4  — Citation analysis (references, local, historiograph)
#   Phase 5  — Network analysis (co-citation, coupling, co-authorship,
#               keyword co-occurrence, country collaboration)
#   Phase 6  — Thematic mapping & thematic evolution
#   Phase 7  — Conceptual structure (CA / MCA / MDS)
#   Phase 8  — Laws: Lotka (author productivity) & Bradford (source scattering)
#   Phase 9  — Export tables (CSV) + plots (PNG/PDF) for manuscript
#   Phase 10 — biblioshiny launcher (interactive GUI)
# =============================================================================

# ── 0. PACKAGES ───────────────────────────────────────────────────────────────
required_pkgs <- c("bibliometrix", "openxlsx", "dplyr", "ggplot2",
                   "igraph", "ggraph", "tidyr", "stringr", "scales",
                   "RColorBrewer", "cowplot", "ggrepel")

for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
}

library(bibliometrix)
library(dplyr)
library(ggplot2)
library(stringr)

# ── 0b. PATHS ─────────────────────────────────────────────────────────────────
# Run this script from the repository root (the folder containing this file).
# All paths are relative — no editing needed after cloning the repository.
BASE_DIR   <- "."
EXPORT_DIR <- file.path(BASE_DIR, "exports")
OUT_DIR    <- file.path(BASE_DIR, "results")
PLOT_DIR   <- file.path(OUT_DIR, "plots")
TABLE_DIR  <- file.path(OUT_DIR, "tables")
NET_DIR    <- file.path(OUT_DIR, "networks")

dir.create(OUT_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(PLOT_DIR,  showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(NET_DIR,   showWarnings = FALSE, recursive = TRUE)

# Single-column publication dimensions (Springer LNNS text block ≈ 4.8 inches)
COL_W     <- 5.0   # column width in inches
COL_H     <- 4.0   # default height in inches
BASE_FONT <- 11    # ggplot2 base_size — matches LNNS body text (~10–11pt)

# Helper: save ggplot2 plots
save_plot <- function(filename, width = COL_W, height = COL_H, dpi = 300) {
  ggsave(file.path(PLOT_DIR, filename),
         width = width, height = height, dpi = dpi, bg = "white")
}

# Helper: open a PNG device for base-R / bibliometrix network plots.
# bibliometrix network/thematic functions draw to the active device directly
# and do NOT return a ggplot2 object — always pair with dev.off().
open_png_plot <- function(filename, width = COL_W, height = COL_H, dpi = 300) {
  png(file.path(PLOT_DIR, filename),
      width  = round(width  * dpi),
      height = round(height * dpi),
      res    = dpi, bg = "white")
}


# =============================================================================
# PHASE 1 — LOAD & CONVERT EACH DATABASE
# =============================================================================
# bibliometrix::convert2df() reads raw exports and standardises field names.
# Scopus and WoS: standard BibTeX exports, loaded directly.
# IEEE: bibliometrix 5.x removed "ieee" as a valid dbsource, and "generic"
#   BibTeX mode fails to map field names to AU/DE/etc. The 52 IEEE records
#   were pre-converted to WoS ISI plaintext (exports/ieee_wos.txt) via Python.
#   Re-run exports/clean_ieee_export.py whenever you re-download from IEEE Xplore.

cat("\n── Phase 1: Loading database exports ──────────────────────────────────\n")

scopus_file   <- file.path(EXPORT_DIR, "scopus.bib")
wos_file      <- file.path(EXPORT_DIR, "wos.bib")
ieee_wos_file <- file.path(EXPORT_DIR, "ieee_wos.txt")

stopifnot(
  "scopus.bib not found"                                  = file.exists(scopus_file),
  "wos.bib not found"                                     = file.exists(wos_file),
  "ieee_wos.txt not found — re-run clean_ieee_export.py"  = file.exists(ieee_wos_file)
)

M_scopus <- convert2df(scopus_file,    dbsource = "scopus", format = "bibtex")
M_wos    <- convert2df(wos_file,       dbsource = "wos",    format = "bibtex")
M_ieee   <- convert2df(ieee_wos_file,  dbsource = "wos",    format = "plaintext")

cat(sprintf("Scopus : %d records | %d fields\n", nrow(M_scopus), ncol(M_scopus)))
cat(sprintf("WoS    : %d records | %d fields\n", nrow(M_wos),    ncol(M_wos)))
cat(sprintf("IEEE   : %d records | %d fields\n", nrow(M_ieee),   ncol(M_ieee)))

cat("\nScopus fields (first 30):", paste(head(names(M_scopus), 30), collapse = ", "), "\n")
cat("WoS    fields (first 30):", paste(head(names(M_wos),    30), collapse = ", "), "\n")
cat("IEEE   fields (first 30):", paste(head(names(M_ieee),   30), collapse = ", "), "\n")


# =============================================================================
# PHASE 2 — MERGE, DEDUPLICATE, CLEAN, FILTER
# =============================================================================
cat("\n── Phase 2: Merge & clean ──────────────────────────────────────────────\n")

# 2a. Merge (primary dedup uses title + author similarity)
M_merged <- mergeDbSources(M_scopus, M_wos, M_ieee,
                           remove.duplicated = TRUE)
cat(sprintf("After mergeDbSources : %d records\n", nrow(M_merged)))

# 2b. Safety-net DOI-based deduplication
#     duplicatedMatching() return type varies by bibliometrix version:
#       < 4.x  → integer vector of duplicate row indices  (use M[-idx, ])
#       >= 4.x → logical vector, one entry per row        (use M[!idx, ])
if ("DI" %in% names(M_merged)) {
  tryCatch({
    dup_idx <- duplicatedMatching(M_merged, Field = "DI", tol = 0.95)
    if (!is.null(dup_idx) && length(dup_idx) > 0) {
      if (is.logical(dup_idx)) {
        n_removed <- sum(dup_idx, na.rm = TRUE)
        if (n_removed > 0) M_merged <- M_merged[!dup_idx, ]
      } else {
        dup_idx   <- as.integer(dup_idx)
        dup_idx   <- dup_idx[dup_idx >= 1 & dup_idx <= nrow(M_merged)]
        n_removed <- length(dup_idx)
        if (n_removed > 0) M_merged <- M_merged[-dup_idx, ]
      }
      cat(sprintf("  DOI-dedup removed  : %d additional duplicates\n", n_removed))
    } else {
      cat("  DOI-dedup          : 0 additional duplicates found\n")
    }
    cat(sprintf("After DOI-dedup      : %d records\n", nrow(M_merged)))
  }, error = function(e) {
    cat("  DOI-dedup skipped (error):", conditionMessage(e), "\n")
    cat(sprintf("  Continuing with %d records unchanged.\n", nrow(M_merged)))
  })
} else {
  cat("  DI (DOI) field absent — skipping DOI-dedup pass\n")
}

n_before_year_clean <- nrow(M_merged)

# 2c. Year field — coerce to integer, drop missing / pre-2019
M_merged$PY <- suppressWarnings(as.integer(as.character(M_merged$PY)))
M_merged <- M_merged[!is.na(M_merged$PY), ]
cat(sprintf("After year-clean     : %d records (%d dropped for missing year)\n",
            nrow(M_merged), n_before_year_clean - nrow(M_merged)))
M_merged <- M_merged[M_merged$PY >= 2019, ]
cat(sprintf("After year-window    : %d records (>=2019)\n", nrow(M_merged)))

# 2d. Document-type filter
cat("\n  Document types BEFORE filter:\n")
print(table(M_merged$DT))

KEEP_PAT    <- "ARTICLE|CONFERENCE|PROCEEDINGS|REVIEW|SURVEY"
EXCLUDE_PAT <- "BOOK CHAPTER|BOOK SERIES|EDITORIAL|NOTE|LETTER|POSTER|ABSTRACT|RETRACT"

keep_idx <- grepl(KEEP_PAT,    toupper(M_merged$DT), perl = TRUE) &
           !grepl(EXCLUDE_PAT, toupper(M_merged$DT), perl = TRUE)

n_before_dt <- nrow(M_merged)
M           <- M_merged[keep_idx, ]

cat("\n  Document types AFTER filter:\n")
print(table(M$DT))
cat(sprintf("\n  Doc-type filter removed : %d records\n", n_before_dt - nrow(M)))
cat(sprintf("  FINAL CORPUS SIZE       : %d records\n", nrow(M)))

# 2e. Verify
cat("\nObject class :", class(M), "\n")
cat("Dimensions   :", nrow(M), "records x", ncol(M), "fields\n")
str(M[, intersect(c("AU","TI","SO","PY","DT","DI","AB","DE","ID","C1","RP","TC"),
                  names(M))],
    max.level = 1, give.attr = FALSE)

# 2f. Save corpus
M_path <- file.path(OUT_DIR, "M_city_scoped.rdata")
save(M, file = M_path)
cat(sprintf("\nCorpus saved → %s\n", M_path))

cat("\n── Annual distribution (PY) ────────────────────────────────────────────\n")
py_tab <- sort(table(M$PY))
print(py_tab)
write.csv(as.data.frame(py_tab), file.path(TABLE_DIR, "annual_counts.csv"),
          row.names = FALSE)


# =============================================================================
# PHASE 3 — DESCRIPTIVE / PERFORMANCE ANALYSIS
# =============================================================================
cat("\n── Phase 3: Descriptive analysis ───────────────────────────────────────\n")

results     <- biblioAnalysis(M, sep = ";")
summary_obj <- summary(results, k = 20, pause = FALSE, verbose = FALSE)
plot_list   <- plot(results, k = 20, pause = FALSE)

# ── 3.1 Annual Scientific Production ─────────────────────────────────────────
annual_prod       <- as.data.frame(table(M$PY))
names(annual_prod) <- c("Year", "Papers")
annual_prod$Year  <- as.integer(as.character(annual_prod$Year))

p_annual <- ggplot(annual_prod, aes(x = Year, y = Papers)) +
  geom_bar(stat = "identity", fill = "#2F6EBA", alpha = 0.85) +
  geom_line(aes(group = 1), colour = "#E05A26", linewidth = 1.2) +
  geom_point(colour = "#E05A26", size = 3) +
  geom_text(aes(label = Papers), vjust = -0.5, size = 4) +
  scale_x_continuous(breaks = unique(annual_prod$Year)) +
  labs(x = "Publication Year", y = "Publications") +
  theme_classic(base_size = BASE_FONT) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_annual)
save_plot("01_annual_production.png", width = 6.5, height = 3.55)
write.csv(annual_prod, file.path(TABLE_DIR, "01_annual_production.csv"), row.names = FALSE)

# ── 3.2 Most Productive Authors ───────────────────────────────────────────────
top_authors <- head(sort(results$Authors, decreasing = TRUE), 15)
df_authors  <- data.frame(Author = names(top_authors), Papers = as.integer(top_authors))

p_authors <- ggplot(df_authors, aes(x = reorder(Author, Papers), y = Papers)) +
  geom_bar(stat = "identity", fill = "#3A7DBD") +
  geom_text(aes(label = Papers), hjust = -0.2, size = 4) +
  coord_flip() +
  labs(title = "Top 15 Most Productive Authors", x = NULL, y = "Publications") +
  theme_classic(base_size = BASE_FONT) +
  theme(plot.margin = margin(5, 25, 5, 5))
print(p_authors)
save_plot("02_top_authors.png", height = COL_H + 1.5)
write.csv(df_authors, file.path(TABLE_DIR, "02_top_authors.csv"), row.names = FALSE)

# ── 3.3 Top Sources ───────────────────────────────────────────────────────────
top_sources <- head(sort(results$Sources, decreasing = TRUE), 10)
df_sources  <- data.frame(Source = names(top_sources), Papers = as.integer(top_sources))
df_sources$Source <- stringr::str_wrap(
  tools::toTitleCase(tolower(df_sources$Source)), width = 30)

p_sources <- ggplot(df_sources, aes(x = reorder(Source, Papers), y = Papers)) +
  geom_bar(stat = "identity", fill = "#5B8DB8") +
  geom_text(aes(label = Papers), hjust = -0.2, size = 4) +
  coord_flip() +
  labs(title = "Top 10 Publication Outlets", x = NULL, y = "Publications") +
  theme_classic(base_size = BASE_FONT) +
  theme(plot.margin = margin(5, 25, 5, 5))
print(p_sources)
save_plot("03_top_sources.png", height = COL_H + 1)
write.csv(df_sources, file.path(TABLE_DIR, "03_top_sources.csv"), row.names = FALSE)

# ── 3.4 Top Countries ─────────────────────────────────────────────────────────
if (!is.null(results$Countries)) {
  top_countries <- head(sort(results$Countries, decreasing = TRUE), 15)
  df_countries  <- data.frame(Country = names(top_countries),
                               Papers  = as.integer(top_countries))
  p_countries <- ggplot(df_countries, aes(x = reorder(Country, Papers), y = Papers)) +
    geom_bar(stat = "identity", fill = "#4E8B5F") +
    geom_text(aes(label = Papers), hjust = -0.2, size = 4) +
    coord_flip() +
    labs(title = "Top 15 Countries (Corresponding Author)",
         x = NULL, y = "Publications") +
    theme_classic(base_size = BASE_FONT) +
    theme(plot.margin = margin(5, 25, 5, 5))
  print(p_countries)
  save_plot("04_top_countries.png", height = COL_H + 1)
  write.csv(df_countries, file.path(TABLE_DIR, "04_top_countries.csv"), row.names = FALSE)
}

# ── 3.5 Most Cited Documents ──────────────────────────────────────────────────
if ("TC" %in% names(M)) {
  M$TC_num <- suppressWarnings(as.integer(M$TC))
  top_cited <- M %>%
    filter(!is.na(TC_num)) %>%
    arrange(desc(TC_num)) %>%
    select(any_of(c("TI","AU","SO","PY","DI","TC_num"))) %>%
    head(20)
  write.csv(top_cited, file.path(TABLE_DIR, "05_top_cited_docs.csv"), row.names = FALSE)
  cat("\nTop 10 cited documents:\n")
  print(head(top_cited[, c("TI","AU","PY","TC_num")], 10))
}

# ── 3.6 Author Production Over Time ──────────────────────────────────────────
tryCatch({
  topAU <- authorProdOverTime(M, k = 15, graph = FALSE)
  if (!is.null(topAU$graph)) { print(topAU$graph); save_plot("06_author_prod_over_time.png") }
  write.csv(topAU$dfAU, file.path(TABLE_DIR, "06_author_prod_over_time.csv"), row.names = FALSE)
}, error = function(e) cat("  authorProdOverTime skipped:", conditionMessage(e), "\n"))

# ── 3.7 Source Growth Over Time ───────────────────────────────────────────────
tryCatch({
  sg      <- sourceGrowth(M, top = 10, cdf = FALSE)
  sg_long <- tidyr::pivot_longer(sg, -Year, names_to = "Source", values_to = "Papers")
  p_sg    <- ggplot(sg_long, aes(x = Year, y = Papers, colour = Source)) +
    geom_line(linewidth = 1) + geom_point(size = 2.5) +
    labs(title = "Growth of Top 10 Sources Over Time",
         x = "Year", y = "Annual Publications") +
    theme_classic(base_size = BASE_FONT) +
    theme(legend.position = "bottom", legend.text = element_text(size = 8),
          legend.key.size = unit(0.4, "cm")) +
    guides(colour = guide_legend(ncol = 2))
  print(p_sg)
  save_plot("07_source_growth.png", height = COL_H + 1.5)
  write.csv(sg, file.path(TABLE_DIR, "07_source_growth.csv"), row.names = FALSE)
}, error = function(e) cat("  sourceGrowth skipped:", conditionMessage(e), "\n"))

# ── 3.8 Keyword Frequency ─────────────────────────────────────────────────────
for (kw_field in c("DE", "ID")) {
  if (kw_field %in% names(M)) {
    kw_tab <- tableTag(M, Tag = kw_field, sep = ";")
    if (length(kw_tab) > 0) {
      df_kw <- head(as.data.frame(kw_tab), 20)
      names(df_kw) <- c("Keyword", "Freq")
      p_kw <- ggplot(df_kw, aes(x = reorder(Keyword, Freq), y = Freq)) +
        geom_bar(stat = "identity", fill = "#7B5EA7") +
        geom_text(aes(label = Freq), hjust = -0.2, size = 4) +
        coord_flip() +
        labs(title = paste0("Top 20 Keywords (", kw_field, ")"), x = NULL, y = "Frequency") +
        theme_classic(base_size = BASE_FONT) +
        theme(plot.margin = margin(5, 25, 5, 5))
      print(p_kw)
      lbl <- ifelse(kw_field == "DE", "author", "index")
      save_plot(paste0("08_keywords_", lbl, ".png"), height = COL_H + 1.5)
      write.csv(df_kw, file.path(TABLE_DIR, paste0("08_keywords_", lbl, ".csv")), row.names = FALSE)
    }
  }
}

# ── 3.9 Country Collaboration Map ────────────────────────────────────────────
tryCatch({
  cc_map      <- metaTagExtraction(M, Field = "AU_CO", sep = ";")
  NetMatrix_cc <- biblioNetwork(cc_map, analysis = "collaboration",
                                network = "countries", sep = ";")
  open_png_plot("09_country_collaboration.png", width = 6.5, height = 3.55)
  networkPlot(NetMatrix_cc, n = 20, Title = "", type = "sphere",
              size = TRUE, size.cex = TRUE, labelsize = 1.2,
              cluster = "optimal", edges.min = 1, remove.isolates = TRUE)
  dev.off()
}, error = function(e) {
  if (dev.cur() > 1) dev.off()
  cat("  Country collab map skipped:", conditionMessage(e), "\n")
})


# =============================================================================
# PHASE 4 — CITATION ANALYSIS
# =============================================================================
cat("\n── Phase 4: Citation analysis ──────────────────────────────────────────\n")

tryCatch({
  CR    <- citations(M, field = "article", sep = ";")
  df_cr <- head(as.data.frame(CR$Cited), 30)
  names(df_cr) <- c("Reference", "GlobalCitations")
  write.csv(df_cr, file.path(TABLE_DIR, "10_cited_references_global.csv"), row.names = FALSE)
  cat("\nTop 10 cited references (global):\n"); print(head(df_cr, 10))
}, error = function(e) cat("  Global citations skipped:", conditionMessage(e), "\n"))

# NOTE: bibliometrix localCitations() returns LCS = 0 for all papers when
# called on a merged corpus, because only WoS BibTeX exports carry
# Cited-References (CR) fields. Scopus and IEEE Xplore exports do not.
# LCS values from localCitations() therefore represent a lower bound.
# See the paper (§3.2) for the DOI-based cross-match methodology used
# to correct this artefact.
tryCatch({
  LCR <- localCitations(M, sep = ";")
  if (!is.null(LCR$Authors)) write.csv(LCR$Authors, file.path(TABLE_DIR, "11_local_citations_authors.csv"), row.names = FALSE)
  if (!is.null(LCR$Papers))  write.csv(LCR$Papers,  file.path(TABLE_DIR, "11_local_citations_papers.csv"),  row.names = FALSE)
  cat("  Local citations (bibliometrix baseline) exported.\n")
}, error = function(e) cat("  Local citations skipped:", conditionMessage(e), "\n"))

tryCatch({
  histResults <- histNetwork(M, min.citations = 1, sep = ";", verbose = FALSE)
  open_png_plot("12_historiograph.png", width = 6.5, height = 6.5)
  histPlot(histResults, n = 20, size = 5, labelsize = 5)
  dev.off()
  cat("  Historiograph plotted.\n")
}, error = function(e) {
  if (dev.cur() > 1) dev.off()
  cat("  Historiograph skipped:", conditionMessage(e), "\n")
})


# =============================================================================
# PHASE 5 — NETWORK ANALYSIS
# =============================================================================
cat("\n── Phase 5: Network analysis ───────────────────────────────────────────\n")

build_network <- function(M, analysis, network, n = 50,
                          title, plot_file, table_file,
                          net_type = "fruchterman", label_size = 1.0,
                          edges_min = 3, ...) {
  tryCatch({
    NetMatrix <- biblioNetwork(M, analysis = analysis, network = network, sep = ";")
    open_png_plot(plot_file)
    net <- networkPlot(NetMatrix, n = n, Title = title, type = net_type,
                       size = TRUE, size.cex = TRUE, edges.min = edges_min,
                       labelsize = label_size, cluster = "optimal",
                       remove.isolates = TRUE, ...)
    dev.off()
    if (!is.null(net$nodeDegree))
      write.csv(net$nodeDegree, file.path(TABLE_DIR, table_file), row.names = TRUE)
    if (!is.null(net$graph))
      igraph::write_graph(net$graph,
                          file   = file.path(NET_DIR, sub(".csv$", ".graphml", table_file)),
                          format = "graphml")
    cat(sprintf("  %-45s done\n", title))
    return(net)
  }, error = function(e) {
    if (dev.cur() > 1) dev.off()
    cat(sprintf("  %-45s SKIPPED: %s\n", title, conditionMessage(e)))
    return(NULL)
  })
}

build_network(M, "co-citation",    "references",     50, "Co-citation Network (References)",                "13_cocitation_references.png", "13_cocitation_references.csv",   edges_min = 2)
build_network(M, "co-citation",    "sources",        30, "Co-citation Network (Sources)",                   "14_cocitation_sources.png",    "14_cocitation_sources.csv",      edges_min = 2)
build_network(M, "co-citation",    "authors",        30, "Co-citation Network (Authors)",                   "15_cocitation_authors.png",    "15_cocitation_authors.csv",      edges_min = 2)
build_network(M, "coupling",       "references",     50, "Bibliographic Coupling (Documents)",              "16_bibl_coupling_docs.png",    "16_bibl_coupling_docs.csv",      edges_min = 2)
build_network(M, "coupling",       "authors",        30, "Bibliographic Coupling (Authors)",                "17_bibl_coupling_authors.png", "17_bibl_coupling_authors.csv",   edges_min = 2)
build_network(M, "coupling",       "sources",        20, "Bibliographic Coupling (Sources)",                "18_bibl_coupling_sources.png", "18_bibl_coupling_sources.csv",   edges_min = 2)
build_network(M, "co-occurrences", "keywords",       50, "Keyword Co-occurrence (Author Keywords)",         "19_kw_cooccurrence_DE.png",    "19_kw_cooccurrence_DE.csv",      edges_min = 2)
build_network(M, "co-occurrences", "author_keywords",50, "Keyword Co-occurrence (Index Keywords)",          "20_kw_cooccurrence_ID.png",    "20_kw_cooccurrence_ID.csv",      edges_min = 2)
build_network(M, "collaboration",  "authors",        50, "Co-authorship Network (Authors)",                 "21_coauthorship_authors.png",  "21_coauthorship_authors.csv",    edges_min = 2)
build_network(M, "collaboration",  "universities",   30, "Institutional Collaboration Network",             "22_collab_institutions.png",   "22_collab_institutions.csv",     edges_min = 1)
build_network(M, "collaboration",  "countries",      30, "Country Collaboration Network",                   "23_collab_countries.png",      "23_collab_countries.csv",        edges_min = 1)

tryCatch({
  open_png_plot("24_three_fields_AU_DE_SO.png", width = 7, height = 5)
  threeFieldsPlot(M, fields = c("AU", "DE", "SO"), n = c(20, 20, 15), width.ratio = c(1, 3, 1))
  dev.off()
}, error = function(e) { if (dev.cur() > 1) dev.off(); cat("  Three-field plot skipped:", conditionMessage(e), "\n") })

tryCatch({
  open_png_plot("25_three_fields_CO_DE_SO.png", width = 7, height = 5)
  threeFieldsPlot(M, fields = c("AU_CO", "DE", "SO"), n = c(15, 20, 15), width.ratio = c(1, 3, 1))
  dev.off()
}, error = function(e) { if (dev.cur() > 1) dev.off(); cat("  Three-field plot (CO) skipped:", conditionMessage(e), "\n") })


# =============================================================================
# PHASE 6 — THEMATIC MAPPING & THEMATIC EVOLUTION
# =============================================================================
cat("\n── Phase 6: Thematic analysis ──────────────────────────────────────────\n")

tryCatch({
  tm <- thematicMap(M, field = "DE", n = 250, minfreq = 3, stemming = FALSE,
                    size = 0.7, n.labels = 0.7, repel = TRUE)
  plot(tm$map)
  save_plot("26_thematic_map_DE.png", width = COL_W, height = COL_W)
  write.csv(tm$words, file.path(TABLE_DIR, "26_thematic_map_clusters.csv"), row.names = FALSE)
  write.csv(tm$Data,  file.path(TABLE_DIR, "26_thematic_map_data.csv"),     row.names = FALSE)
}, error = function(e) cat("  Thematic map (DE) skipped:", conditionMessage(e), "\n"))

tryCatch({
  tm_id <- thematicMap(M, field = "ID", n = 250, minfreq = 3, stemming = FALSE,
                       size = 0.7, n.labels = 1, repel = TRUE)
  plot(tm_id$map)
  save_plot("27_thematic_map_ID.png", width = COL_W, height = COL_W)
  write.csv(tm_id$words, file.path(TABLE_DIR, "27_thematic_map_ID_clusters.csv"), row.names = FALSE)
}, error = function(e) cat("  Thematic map (ID) skipped:", conditionMessage(e), "\n"))

tryCatch({
  years_M  <- sort(unique(M$PY))
  yr_min   <- min(years_M); yr_max <- max(years_M)
  cut1     <- yr_min + floor((yr_max - yr_min) / 3)
  cut2     <- yr_min + floor(2 * (yr_max - yr_min) / 3)
  periods  <- c(yr_min, cut1, cut2, yr_max)
  cat(sprintf("  Thematic evolution periods: %s\n", paste(periods, collapse = " | ")))
  te <- thematicEvolution(M, field = "DE", years = periods,
                          n = 100, minfreq = 2, stemming = FALSE)
  open_png_plot("28_thematic_evolution.png", width = 7, height = 5)
  plotThematicEvolution(te$Nodes, te$Edges)
  dev.off()
  write.csv(te$Nodes, file.path(TABLE_DIR, "28_thematic_evolution_nodes.csv"), row.names = FALSE)
  write.csv(te$Edges, file.path(TABLE_DIR, "28_thematic_evolution_edges.csv"), row.names = FALSE)
}, error = function(e) {
  if (dev.cur() > 1) dev.off()
  cat("  Thematic evolution skipped:", conditionMessage(e), "\n")
})


# =============================================================================
# PHASE 7 — CONCEPTUAL STRUCTURE (FACTORIAL ANALYSIS)
# =============================================================================
cat("\n── Phase 7: Conceptual structure ───────────────────────────────────────\n")

for (cs_method in c("CA", "MCA", "MDS")) {
  tryCatch({
    lbl <- tolower(cs_method)
    open_png_plot(paste0("29_conceptual_structure_", lbl, ".png"), width = COL_W, height = COL_W - 2)
    cs <- conceptualStructure(M, field = "DE", method = cs_method,
                              minDegree = 3, k.max = 8, stemming = FALSE,
                              labelsize = 10, documents = 8)
    dev.off()
    if (!is.null(cs$km.res))
      write.csv(cs$km.res$cluster,
                file.path(TABLE_DIR, paste0("29_conceptual_struct_", lbl, "_clusters.csv")))
    cat(sprintf("  Conceptual structure (%s) done\n", cs_method))
  }, error = function(e) {
    if (dev.cur() > 1) dev.off()
    cat(sprintf("  Conceptual structure (%s) skipped: %s\n", cs_method, conditionMessage(e)))
  })
}


# =============================================================================
# PHASE 8 — LOTKA'S LAW & BRADFORD'S LAW
# =============================================================================
cat("\n── Phase 8: Bibliometric laws ──────────────────────────────────────────\n")

tryCatch({
  lotka_res <- lotka(results)
  print(lotka_res)
  write.csv(lotka_res$AuthorProd,
            file.path(TABLE_DIR, "30_lotka_author_productivity.csv"), row.names = FALSE)
  df_lotka <- lotka_res$AuthorProd
  names(df_lotka) <- c("Papers", "Observed", "Theoretical")
  p_lotka <- ggplot(df_lotka, aes(x = Papers)) +
    geom_bar(aes(y = Observed), stat = "identity", fill = "#3A7DBD", alpha = 0.7) +
    geom_line(aes(y = Theoretical), colour = "#E05A26", linewidth = 1.2) +
    labs(title = "Lotka's Law — Author Productivity",
         caption = sprintf("Beta = %.3f, C = %.3f", lotka_res$Beta, lotka_res$C),
         x = "Number of Papers", y = "Proportion of Authors") +
    theme_classic(base_size = BASE_FONT)
  print(p_lotka)
  save_plot("30_lotka_law.png")
}, error = function(e) cat("  Lotka's Law skipped:", conditionMessage(e), "\n"))

tryCatch({
  brad <- bradford(M)
  print(brad$table)
  write.csv(brad$table, file.path(TABLE_DIR, "31_bradford_zones.csv"), row.names = FALSE)
  p_brad <- ggplot(brad$table, aes(x = rank, y = cumFreq)) +
    geom_line(colour = "#2F6EBA", linewidth = 1.2) +
    geom_point(aes(colour = Zone), size = 2.5) +
    labs(title = "Bradford's Law — Source Zones",
         x = "Source Rank (log scale)", y = "Cumulative Articles", colour = "Zone") +
    scale_x_log10() +
    theme_classic(base_size = BASE_FONT) +
    theme(legend.position = "bottom")
  print(p_brad)
  save_plot("31_bradford_law.png")
}, error = function(e) cat("  Bradford's Law skipped:", conditionMessage(e), "\n"))


# =============================================================================
# PHASE 9 — EXPORT MASTER SUMMARY TABLE
# =============================================================================
cat("\n── Phase 9: Export master summary ──────────────────────────────────────\n")

summary_stats <- data.frame(
  Item  = c("Database 1", "Database 2", "Database 3", "ACM",
            "Raw total (pre-dedup)",
            "Scopus city-term coverage", "WoS city-term coverage", "IEEE city-term coverage",
            "After mergeDbSources dedup", "After DOI dedup",
            "After year clean (>=2019)", "After doc-type filter",
            "Final corpus size", "Year range", "Doc types kept"),
  Value = c("Scopus (BibTeX) — 196 records",
            "Web of Science (BibTeX) — 102 records",
            "IEEE Xplore (BibTeX) — 52 records",
            "EXCLUDED: only 2 on-topic records; both covered by Scopus/WoS",
            "350",
            "196/196 = 100.0%", "98/102 = 96.1%", "52/52 = 100.0%",
            "see console output", "see console output",
            "see console output", "see console output",
            as.character(nrow(M)),
            paste0(min(M$PY), "–", max(M$PY)),
            "ARTICLE, CONFERENCE PAPER, PROCEEDINGS PAPER, REVIEW, SURVEY")
)
write.csv(summary_stats, file.path(TABLE_DIR, "00_methods_summary.csv"), row.names = FALSE)

tryCatch({
  for (nm in names(summary_obj)) {
    obj <- summary_obj[[nm]]
    if (is.data.frame(obj) || is.matrix(obj))
      write.csv(as.data.frame(obj),
                file.path(TABLE_DIR, paste0("summary_", nm, ".csv")), row.names = FALSE)
  }
  cat("  Summary tables exported.\n")
}, error = function(e) cat("  Summary export:", conditionMessage(e), "\n"))

cat("\n── Final annual breakdown ───────────────────────────────────────────────\n")
print(table(M$PY))


# =============================================================================
# PHASE 10 — BIBLIOSHINY (INTERACTIVE GUI)
# =============================================================================
cat("
To explore the corpus interactively:

  library(bibliometrix)
  load('results/M_city_scoped.rdata')   # loads object M
  biblioshiny()                          # opens browser GUI

Recommended biblioshiny workflow:
  1. Overview        → corpus stats
  2. Sources         → Bradford zones, impact
  3. Authors         → h-index, Lotka
  4. Documents       → most cited, keyword trends
  5. Clustering      → co-citation, coupling, keyword co-occurrence
  6. Conceptual Str. → CA / MCA maps
  7. Thematic Evol.  → period-based topic shifts
")

cat(sprintf(
"\n==========================================================\n
  Plots    : %s\n
  Tables   : %s\n
  Networks : %s\n
  Corpus   : %s\n
==========================================================\n",
  PLOT_DIR, TABLE_DIR, NET_DIR, M_path))
