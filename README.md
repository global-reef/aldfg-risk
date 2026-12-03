# 🪸 ALDFG Risk & Ecological Integration

Assessing ecological integration of abandoned, lost or discarded fishing gear (ALDFG) and developing an evidence-based removal prioritisation framework for tropical marine habitats around Koh Tao, Thailand.

This repository contains the reproducible analytical workflow for Global Reef project **S03 ALDFG**.

---

## 🌊 Overview

Although ALDFG can pose persistent entanglement and mechanical risks, gear that becomes structurally integrated into the seabed may also provide habitat for benthic communities. This project investigates how physical gear characteristics relate to biological colonisation, coral recruitment and cryptobenthic fauna abundance, and translates these relationships into a practical management framework.

The final analytical dataset comprises:

- 106 ALDFG items across 21 survey sites.
- Surveys conducted between 5 March and 28 May 2026, at depths of 4.2–25.7 m.
- An estimated cumulative gear surface area of 70.6 m².
- 815 photoquadrats and 20,375 benthic annotation points, integrated with in situ biological observations.

---

## 🎯 Objectives

- **Objective 1:** Evaluate relationships between physical gear characteristics, total biotic cover, benthic community composition and benthic category richness.
- **Objective 2:** Quantify relationships between gear characteristics, coral abundance, coral recruitment, coral genus richness and motile cryptobenthic fauna abundance.
- **Objective 3:** Develop a removal prioritisation framework integrating potential entanglement risk and ecological value, and evaluate the relationship between these indices.

---

## 📊 Final analyses

### Benthic integration

Total biotic cover is analysed using a beta-binomial GLMM at the photoquadrat level, excluding unknown annotation points:

```r
cbind(n_biotic, n_sediment) ~ stability + degradation + (1 | dfg_id) + (1 | site)
```

Benthic community composition is analysed using partial distance-based redundancy analysis (dbRDA):

```r
biotic_dist ~ stability + degradation + cover_sediment + Condition(site)
```

Bray–Curtis dissimilarities are calculated from square-root-transformed relative biological cover. Marginal predictor tests use 999 permutations restricted within sites. Multivariate dispersion is assessed using PERMDISP, and community patterns are visualised using NMDS.

Benthic category richness is analysed using a Conway–Maxwell–Poisson GLMM, accounting for underdispersion and photographic sampling effort:

```r
benthic_richness ~ stability + degradation + cover_sediment + log_effort + (1 | site)
```

### Coral and cryptobenthic fauna associations

Total coral abundance and cryptobenthic fauna abundance are modelled jointly using a multivariate negative-binomial GLM (`mvabund`):

```r
cbind(coral_abundance, fauna_abundance) ~ stability + degradation + cover_sediment + log_area
```

Marginal predictor tests use 999 PIT-trap bootstrap resamples, with adjusted response-specific tests.

Coral recruit abundance and coral genus richness are modelled separately using negative-binomial GLMs (`nbinom2`):

```r
coral_recruits ~ stability + degradation + cover_sediment + log_area
genus_richness ~ stability + degradation + cover_sediment + log_area
```

Gear surface area is included as a log-transformed covariate rather than an offset, allowing non-proportional scaling of abundance and richness with area. Site-level mixed models and coral growth-form richness are evaluated in sensitivity analyses.

### Removal prioritisation framework

Potential entanglement risk (1–5) is derived from structural stability and degree of degradation. Ecological value (0–8) is calculated from four equally weighted biological metrics: coral recruit abundance, hard coral cover, combined benthic richness and cryptobenthic fauna abundance.

![ALDFG removal prioritisation framework](docs/figures/Fig2_removal_framework.png)

*Figure 2. Potential entanglement risk scoring, ecological value scoring and the management decision matrix.*

The two indices are integrated to assign each ALDFG item to one of three management outcomes:

- **Prioritise removal:** 66 items (62.3%).
- **Monitor:** 29 items (27.4%).
- **Low removal priority:** 11 items (10.4%).

The relationship between risk and ecological value is assessed using Spearman's rank correlation and fractional logistic regression:

```r
I(ecological_value / 8) ~ risk_scale
```

The regression uses a quasibinomial distribution with a logit link and HC3 robust standard errors. Site-clustered standard errors and an earlier coral-only ecological index are retained as sensitivity analyses.

---

## 📁 Repository structure

```text
aldfg-risk/
├── README.md
├── R/
│   ├── 00_SETUP.R          # packages, paths, palettes and citations
│   ├── 01_CLEAN.R          # field and photoquadrat data cleaning
│   ├── 02_EXPLORE.R        # exploratory analyses and data checks
│   ├── 03_MODEL.R          # statistical models, diagnostics and sensitivity analyses
│   ├── 04_FRAMEWORK.R      # risk scoring, ecological scoring and management outcomes
│   ├── 05_RESULTS.R        # manuscript statistics, contrasts and result tables
│   ├── 06_PLOT.R           # final manuscript figures
│   └── 99-scratch.R        # temporary exploration and development
├── data/
│   ├── raw/                # source datasets and example photographs
│   └── clean/              # cleaned analysis datasets
├── docs/                   # project documentation
│   └── figures/            # figures displayed in the README
└── outputs/
    └── Analysis_YYYY.MM.DD/
        ├── fits/           # retained model and framework objects
        ├── plots/
        │   ├── exploratory/
        │   ├── diagnostics/
        │   └── manuscript/
        ├── tables/
        │   └── manuscript/
        └── stats/          # session information and software citations
```

---

## ⚙️ Running the analysis

1. Clone the repository:

   ```bash
   git clone https://github.com/global-reef/aldfg-risk.git
   ```

   Alternatively, use **File → New Project → Version Control → Git** in RStudio, or download the repository as a ZIP file from GitHub.

2. Open the `.Rproj` file in RStudio. Ensure the working directory is the repository root.

3. Install the required packages if necessary:

   ```r
   install.packages(c("janitor", "lubridate", "readxl", "glmmTMB", "DHARMa",
                      "performance", "emmeans", "vegan", "patchwork", "tidyverse",
                      "mvabund", "beepr", "magick", "sandwich", "lmtest", "dplyr"))
   ```

4. Run the scripts sequentially in the same R session:

   ```r
   source("R/00_SETUP.R")
   source("R/01_CLEAN.R")
   source("R/02_EXPLORE.R")
   source("R/03_MODEL.R")
   source("R/04_FRAMEWORK.R")
   source("R/05_RESULTS.R")
   source("R/06_PLOT.R")
   ```

5. Outputs are written to the date-stamped directory defined by `analysis_date` in `00_SETUP.R`.

Downstream scripts depend on objects created earlier in the workflow. If a script fails, resolve the error before continuing. The study area map (Figure 1) is prepared separately in QGIS.

---

## 📦 Main dependencies

- Data handling: `tidyverse`, `dplyr`, `janitor`, `lubridate`, `readxl`
- Statistical modelling: `glmmTMB`, `mvabund`, `vegan`
- Inference and diagnostics: `emmeans`, `performance`, `DHARMa`, `sandwich`, `lmtest`
- Figures: `ggplot2` (via `tidyverse`), `patchwork`, `magick`
- Workflow utilities: `beepr`

Session information and R package citations are exported to the `stats/` directory for reproducibility.

---

## 📈 Main outputs

- Survey characteristics and cleaned, integrated ALDFG-level datasets.
- Benthic occurrence, cover and richness summaries.
- Statistical model results, estimated marginal means and pairwise contrasts.
- Model diagnostics and sensitivity analyses.
- ALDFG-level risk and ecological value scores and management recommendations.
- Publication-ready manuscript figures and CSV result tables.

### Manuscript figures

| Figure | Content |
|---|---|
| 1 | Study area and survey locations (QGIS) |
| 2 | Removal prioritisation framework |
| 3 | Benthic community composition, cover and richness |
| 4 | Coral and cryptobenthic fauna abundance |
| 5 | Six illustrative management cases |
| S1 | Individual ALDFG benthic composition |
| S2 | Benthic category cover heatmap |
| S3 | NMDS ordination |

To explore alternative examples for Figure 5, inspect the `framework` object and modify the `case_data` table in the Figure 5 section of `06_PLOT.R`. Retain two items per management outcome in the specified row order and ensure photograph filenames match the corresponding ALDFG IDs in `data/raw/example nets/`. Rerun `06_PLOT.R` in the existing analysis session; update `example_ids` in `05_RESULTS.R` once the final selection is agreed.

---

## 📝 Notes

- Surveys were conducted around Koh Tao, Thailand, as part of Global Reef's research programme.
- Cryptobenthic fauna refers to the motile organisms recorded on or actively interacting with ALDFG, excluding sessile substrate-forming organisms. The internal variable name `fauna_abundance` is retained for reproducibility.
- Combined benthic richness integrates coral genus richness with non-hard-coral benthic category richness; it is not species richness.
- The surveys are cross-sectional and evaluate associations rather than directly measuring temporal succession or gear age.
- The potential entanglement risk index is a proxy based on physical gear characteristics, not a validated measure of entanglement probability. The framework is a proof of concept requiring further validation before broader application.

---

## License

This repository and its data are private and are not licensed for redistribution. For collaboration inquiries, contact [scarlett@global-reef.com](mailto:scarlett@global-reef.com).

**Affiliation:** [Global Reef](https://global-reef.com), Koh Tao, Thailand
