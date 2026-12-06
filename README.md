# Did Safari's decline stop at the EU's border?

An interactive dashboard: a map of Europe shaded by the change in Safari's share of iPhone browsing after Apple's EU browser choice screen (March 2024), linked to every country's monthly line. Click a country, or pick it from the list, to see whether its fall lasted.

Live: https://zycheng114514.github.io/dma-safari-dashboard/

Part of a course project (PPOL 5202 Data Visualization for Data Science, Georgetown University, Fall 2026).

| File | What it is |
|---|---|
| `index.qmd` / `index.html` | The dashboard (Quarto dashboard, R plotly and crosstalk). The HTML is self-contained |
| `theme_project.R` | The project's colours and type |
| `data/raw/` | Statcounter mobile browser and mobile OS shares for 60 countries and territories, January 2022 to August 2026 (CC BY-SA 3.0), and Eurostat population and internet use; `MANIFEST.csv` gives download links, dates and MD5s |

Render with `quarto render index.qmd`. The first chunk installs any missing R packages.
