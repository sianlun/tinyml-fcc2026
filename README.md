# tinyml-fcc2026

Replication data and analysis scripts for:

> **Edge AI / TinyML for Smart and Sustainable Cities: A Bibliometric Review**  
> Joel Nayagam, Sian Lun Lau  
> *Future Cities Conference 2026*, Springer Lecture Notes in Networks and Systems  

---

## Repository Contents

```
tinyml-fcc2026/
├── bibliometric_analysis.R      # Main R analysis script (Phases 0–10)
├── corpus_manifest.xlsx         # Deduplicated corpus record list (194 documents)
├── exports/
│   ├── clean_ieee_export.py     # Python pre-processor for IEEE Xplore BibTeX
│   ├── scopus.bib               # Scopus export (196 raw records)
│   ├── wos.bib                  # Web of Science export (102 records, includes CR fields)
│   ├── ieee.bib                 # IEEE Xplore raw BibTeX export (52 records)
│   ├── ieee_clean.bib           # IEEE BibTeX after Unicode/line-break cleaning
│   └── ieee_wos.txt             # IEEE records converted to WoS ISI plaintext for bibliometrix
└── results/
    ├── tables/                  # CSV outputs (one file per analysis phase)
    └── networks/                # GraphML files for VOSviewer / Gephi
```

---

## Requirements

| Tool | Version tested |
|------|---------------|
| R | ≥ 4.3 |
| bibliometrix | ≥ 4.3 |
| ggplot2, dplyr, tidyr, stringr | current CRAN |
| Python | ≥ 3.9 (for `clean_ieee_export.py` only) |

Install R packages in one step:

```r
install.packages(c("bibliometrix", "openxlsx", "dplyr", "ggplot2",
                   "igraph", "ggraph", "tidyr", "stringr", "scales",
                   "RColorBrewer", "cowplot", "ggrepel"))
```

---

## Reproducing the Analysis

1. **Clone the repository and open R in the project root.**

2. **Run the main script:**

   ```r
   source("bibliometric_analysis.R")
   ```

   All paths are relative — no editing required. Outputs are written to `results/plots/`, `results/tables/`, and `results/networks/`.

3. **IEEE pre-processing** (only needed if you re-download from IEEE Xplore):

   ```bash
   python3 exports/clean_ieee_export.py
   ```

   This reads `exports/ieee.bib` and writes `exports/ieee_clean.bib` and `exports/ieee_wos.txt`.

4. **Interactive exploration via biblioshiny:**

   ```r
   library(bibliometrix)
   load("results/M_city_scoped.rdata")
   biblioshiny()
   ```

---

## Search Strategy

The corpus was assembled using a four-block Boolean search string across Scopus, Web of Science Core Collection, and IEEE Xplore, restricted to 2019–mid-2026:

```
( "TinyML" OR "Tiny Machine Learning" OR "edge AI" OR "edge intelligence"
  OR "embedded machine learning" OR "on-device learning" OR "on-device training" )
AND
( "resource-constrained" OR "microcontroller" OR "embedded system" OR "IoT"
  OR "Internet of Things" OR "FPGA" OR "edge device" )
AND
( "machine learning" OR "deep learning" OR "neural network" OR "federated learning"
  OR "model compression" OR "quantization" OR "knowledge distillation" OR "pruning" )
AND
( ( "smart" OR "sustainable" ) AND ( "city" OR "cities" ) )
```

**Inclusion criteria:** peer-reviewed articles, conference papers, proceedings, reviews, and surveys; English language; 2019 or later.  
**Exclusion criteria:** editorials, letters, book chapters; non-English records; duplicates by title similarity or DOI.

ACM Digital Library was excluded: an abstract-scoped search returned only 2 on-topic records, both already indexed in Scopus and WoS.

---

## Local Citation Score Note

`bibliometrix::localCitations()` returns LCS = 0 for all papers when called on the merged corpus because only Web of Science BibTeX exports carry `Cited-References` fields — Scopus and IEEE Xplore exports do not. The LCS figures reported in the paper are derived from a secondary DOI-based cross-match of WoS cited-reference records (see §3.2 of the paper). The `results/tables/11_local_citations_*.csv` files reflect the bibliometrix baseline (all zeros); they are retained for reproducibility.

---

## Citation

If you use these data or scripts, please cite the paper:

```
Nayagam, J., Lau, S.L. (2026). Edge AI / TinyML for Smart and Sustainable Cities:
A Bibliometric Review. In: Future Cities Conference 2026. Lecture Notes in Networks
and Systems. Springer. https://doi.org/[DOI to be assigned]
```

---

## Licence

Data and scripts are released under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). You are free to share and adapt the material with appropriate attribution.
