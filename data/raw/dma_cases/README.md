# DMA case register export

`export_search-digital-markets-act_2026-05-29_14-40.xlsx` was exported on 29 May 2026 from the European Commission's DMA case portal, https://digital-markets-act-cases.ec.europa.eu/search. The data are identical to the Exercise 2 export. Only the workbook theme was updated to use the English font names SimSun and PMingLiU. The SHA-256 of the original export is `4f4d99c3e852a2c9aa6ac92105bb0b4f55cc54f8f6e98c5af1799cac428a6c2b`.

- Contents: 55 cases × 11 columns. The "Decisions" column holds 65 dated decisions from 5 Sep 2023 to 27 Apr 2026.
- There is no key-free download API, so the file has to be re-exported by hand: open the portal search, list all Digital Markets Act cases, and use the Export button. Save the new file next to this one with its own date in the name, and update the file name in `R/01_prepare_data.R`.
- Not every company in the register is a gatekeeper. Samsung and X notified services that were not designated.
