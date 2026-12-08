# The DMA: lessons for Australia

What the EU's Digital Markets Act (DMA) changed after its obligations began to apply on 7 March 2024, and what Australia's Treasury can expect from its own Digital Competition Regime. Final project for PPOL 5202 Data Visualization for Data Science, Georgetown University, Fall 2026, by Zhiyang (Chris) Cheng.

- **Dashboard:** https://zycheng114514.github.io/dma-lessons-for-australia/
- **Slides:** https://zycheng114514.github.io/dma-lessons-for-australia/slides.html

**The argument.** The DMA changed EU law at once and market conditions about halfway, but people's choice of browser and search engine moved little more inside the EU than outside it, and formal enforcement took more than a year. Australia should legislate, but promise process, not market shares. The dashboard is one page that walks through that argument from top to bottom as five questions: did the law change, did the market follow, did people switch, how fast was enforcement, and what can Treasury promise.

## Reproduce

From this folder, with R and Quarto installed:

```bash
Rscript R/01_prepare_data.R
quarto render
```

The first command reads `data/raw/` and writes the tidy tables in `data/processed/`. The second renders `index.qmd` (the dashboard) and `slides.qmd` (the slides) into `docs/`; both are self-contained HTML files. Each script installs any missing R packages first. Nothing is downloaded at render time: the map boundaries come with the rnaturalearthdata package.

Tested with R 4.6.1, Quarto 1.9.38, tidyverse 2.0.0, readxl 1.5.0.1, sf 1.1.3, rnaturalearth 1.2.0, rnaturalearthdata 1.0.0, plotly 4.12.1, crosstalk 1.2.2, htmltools 0.5.9, jsonlite 2.0.0, ggiraph 0.9.8, geofacet 0.2.4, ragg 1.5.2 and systemfonts 1.3.2.

## Files

| Path | What it is |
|---|---|
| `index.qmd` | The dashboard: one page read from top to bottom, with the summary and story line first, then one section per step of the argument, then data and methods |
| `slides.qmd` | The slides that open and close the presentation |
| `R/01_prepare_data.R` | Reads the raw files and writes the tables in `data/processed/` |
| `R/02_figures.R` | Builds the ten ggplot figures; the dashboard makes them interactive with ggiraph |
| `R/theme_project.R` | The project's colours, type and chart conventions (version 2 of the design brief's theme) |
| `data/raw/` | The inputs, unchanged. `MANIFEST.csv` gives the download link, date and MD5 of each Statcounter and Eurostat file; `contestability_index/` and `dma_cases/` have their own README |
| `data/processed/` | Tidy tables made by `R/01_prepare_data.R` |
| `docs/` | The rendered dashboard (`index.html`) and slides (`slides.html`), served by GitHub Pages |

## Data

| Source | Used for | Licence |
|---|---|---|
| Contestability Index, legal and market layers (Cheng, Xu and Yakout), database of 24 September 2026, [published here](https://zycheng114514.github.io/contestability-index/) | Legal protection in 9 jurisdictions; market conditions in 3 EU markets | CC BY 4.0 |
| [Statcounter Global Stats](https://gs.statcounter.com/), Jan 2022 to Aug 2026 | Safari, iOS and Google shares of page views in 60 countries | CC BY-SA 3.0 |
| Eurostat, `demo_pjan` and `isoc_ci_ifp_iu` | Weights for the EU-27 average | CC BY 4.0 |
| European Commission, [DMA case register](https://digital-markets-act-cases.ec.europa.eu/search), exported 29 May 2026 | Decisions and the obligations at issue | Commission reuse policy |
| Natural Earth 1:50m, through rnaturalearthdata | Country boundaries | Public domain |

The charts and tables derived from Statcounter data are shared under CC BY-SA 3.0.

## AI use

See the last slide.
