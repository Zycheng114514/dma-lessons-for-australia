# Contestability Index extract

`contestability_index.csv` holds every score in the Contestability Index database (Cheng, Xu and Yakout), one row per score: the legal (de jure) layer for 9 jurisdictions in June 2026 and for three EU gatekeeper markets in December 2023 and June 2026, and the market (de facto) layer for the same three EU markets in December 2023 and July 2026. 320 rows.

Source: the published database, https://zycheng114514.github.io/contestability-index/data/contestability.db, built 24 September 2026 (SHA-256 begins `80d1714e`), licensed CC BY 4.0. It was exported on 6 December 2026 with:

```sql
SELECT a.layer, a.level, a.jurisdiction, a.unit_id, a.period, a.observed,
       m.dim_id AS dimension_id, d.name AS dimension, a.mechanism_id, m.name AS mechanism,
       a.status, a.score, a.existence, a.scope, a.enforceability, a.pipeline, a.instrument_basis, a.rationale
FROM assessments a
JOIN mechanisms m USING (mechanism_id)
JOIN dimensions d ON d.dim_id = m.dim_id
ORDER BY a.layer, a.level, a.jurisdiction, a.unit_id, a.period, a.mechanism_id;
```

- `score` is 0, 0.5 or 1. For the legal layer it is the lowest of `existence`, `scope` and `enforceability`. Market scores marked `missing` or `not_applicable` in `status` have no score.
- `pipeline` names a bill or proposal that would cover the mechanism but is not yet law (used for Australia).
- `rationale` is the coders' reason for each score, with the evidence for market scores; the dashboard shows it on hover.
- `instrument_basis` gives the legal provisions behind each EU score, such as `DMA Art. 6(3)`; the final project uses it to link DMA articles in the case register to mechanisms.
