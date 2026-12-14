# The DMA: lessons for Australia

[Open the dashboard](https://zycheng114514.github.io/dma-lessons-for-australia/) · [View the Quarto source](index.qmd)

Zhiyang (Chris) Cheng · PPOL 5202 Data Visualization for Data Science · Georgetown University · Fall 2026

What can the Australian Treasury promise under its proposed Digital Competition Regime? The dashboard examines legal coverage, practical market access, browser and search use, enforcement and priorities for Australia. The case timeline highlights Apple’s iOS proceedings. The final scorecard compares Australian proposals with EU market changes and case counts.

By mid-2026, legal scores reached 1.00 across three EU markets while market scores ranged from 0.48 to 0.53. The average Safari ratio fell by 9.5 points in the EU and 8.7 in Australia. The EU ratio was higher than Australia’s until October 2025, then stayed lower through August 2026. These descriptive comparisons cannot isolate the impact of browser choice screens.

## Run locally

Open `docs/index.html` in a browser to use the self-contained dashboard without installing R. To rebuild it, install R and Quarto, then run these commands from the project root.

```bash
Rscript R/01_prepare_data.R
quarto render
```

The first command builds eight CSV files from the bundled raw data. The second renders `index.qmd` to `docs/index.html`. Both steps install missing R packages from CRAN, which requires an internet connection on first use. The map uses boundaries from the rnaturalearthdata package.

Tested with R 4.6.1, Quarto 1.9.38, tidyverse 2.0.0, readxl 1.5.0.1, sf 1.1.3, rnaturalearth 1.2.0, rnaturalearthdata 1.0.0, plotly 4.12.1, crosstalk 1.2.2, htmltools 0.5.9, jsonlite 2.0.0, ggiraph 0.9.8, ragg 1.5.2 and systemfonts 1.3.2.

## Publish on GitHub Pages

The site uses the `/docs` folder of the `main` branch. In a new repository, choose **Settings → Pages → Deploy from a branch**, then select `main` and `/docs`. Keep `docs/.nojekyll` alongside the rendered `docs/index.html`. After editing the dashboard, render it again and commit the source and updated HTML together.

## Files

| Path | What it is |
|---|---|
| `index.qmd` | Quarto dashboard with a linked map and monthly line chart built in R with Plotly and Crosstalk |
| `_quarto.yml` | Sets the render target and the GitHub Pages output directory |
| `R/01_prepare_data.R` | Reads the raw files and writes the tables in `data/processed/` |
| `R/02_figures.R` | Builds nine ggplot2 figures with ggiraph interactions, from the legal matrix to the Australian scorecard |
| `R/theme_project.R` | The project's colours, type and chart conventions (version 2 of the design brief's theme) |
| `data/raw/` | The original data, with English font names in the Excel theme. `MANIFEST.csv` gives the download link, date and MD5 of each Statcounter and Eurostat file; `contestability_index/` and `dma_cases/` have their own README |
| `data/processed/` | Tidy tables made by `R/01_prepare_data.R` |
| `docs/` | The rendered dashboard (`index.html`), served by GitHub Pages |

## Data

| Source | Used for | Licence |
|---|---|---|
| Contestability Index, legal and market layers (Cheng, Xu and Yakout), database of 24 September 2026, [published here](https://zycheng114514.github.io/contestability-index/) | Legal protection in 9 jurisdictions; market conditions in 3 EU markets | CC BY 4.0 |
| [Statcounter Global Stats](https://gs.statcounter.com/), Jan 2022 to Aug 2026 | Safari, iOS and Google shares of page views in 60 countries | CC BY-SA 3.0 |
| Eurostat, `demo_pjan` and `isoc_ci_ifp_iu` | Weights for the EU-27 average | CC BY 4.0 |
| European Commission, [DMA case register](https://digital-markets-act-cases.ec.europa.eu/search), exported 29 May 2026 | Compliance timeline and case counts by protection | Commission reuse policy |
| Natural Earth 1:50m, through rnaturalearthdata | Country boundaries | Public domain |

The charts and tables derived from Statcounter data are shared under CC BY-SA 3.0.

## AI use

See the AI use card at the end of the dashboard.
