# COVID-19 data catalogue (England and UK)

Status: draft, 6 December 2026. Two tiers:

- **Broad** (55 sources): a breadth-first sweep of the most used or most relied-on sources across the whole surveillance pyramid and infection pathway, from policy and contacts to deaths and wider impact. Enough to link one piece of analysis to the other dimensions of COVID-19 impact.
- **Detailed** (25 sources, with indicators and baselines): hospital, critical care and emergency department data, as a pilot for the depth to come.

Not yet checked by a second person. Many broad rows are from prior knowledge: see the `verified` column.

## Scope decisions

- Nations: England first (priority 1), then Wales (priority 2), then Scotland and Northern Ireland (priority 3). UK-wide sources are priority 1.
- Restricted data are included, with the access route; where no public release exists, `access` is `foi`.
- Modelled estimates (projections, forecasts, scenarios, R estimates) are included where they exist.
- Emergency department, NHS 111 and ambulance data are included.
- Baselines cover both denominators (capacity, population, all-cause activity) and expected levels (pre-pandemic activity, surveillance thresholds).
- Wales: the Welsh Government NHS activity series is the primary hospital series; the Public Health Wales series is kept alongside.

## Files

| File | One row per | Links |
|---|---|---|
| `sources.csv` | data source or publication (broad and detailed tiers) | |
| `indicators.csv` | metric (detailed tier only so far) | `source_id` (one or more, `;`-separated) and `baseline_ids` |
| `baselines.csv` | baseline: capacity, population, activity, expected level or lookup | |

Scripts:

- `R/check-catalogue.R`: checks ids, links, vocabularies and dates, and summarises coverage.
- `R/count-inquiry-mentions.R`: counts mentions of each source in the Inquiry module reports and writes them to `sources.csv`.

## Conventions

- Multiple values in one cell are separated by `;`.
- Dates are ISO (`YYYY-MM-DD`); blank means not yet known.
- `stage` (pathway order): `policy`, `behaviour_contact`, `infection`, `testing_cases`, `variants_genomics`, `community_care`, `emergency_care`, `hospital`, `death`, `excess_death`, `vaccination`, `transmission_estimates`, `modelled`, `impact_*` (education, economy, health services, long COVID, care sector, inequalities), `collation`.
- `tier`: `broad` or `detailed`.
- `access`: `open`, `restricted` (with route in `access_route`), `foi` (no public release found, FOI is the likely route), `unknown`.
- `status`: `live`, `stopped`, `changed`, `paused`, `unknown`.
- `verified`: `yes` (checked against the source page in this work), `partial` (some fields checked, others from prior knowledge), `no` (from prior knowledge only).
- `discovery_routes`: which search routes found the source (`official`, `inquiry`, `literature`, `collator`, `people`, `none`).
- `inquiry_terms`, `inquiry_term_type`, `inquiry_mentions`, `inquiry_modules`: see below.
- `baseline_type`: `capacity`, `population`, `activity`, `expected_level`, `lookup`.
- `priority`: 1 England and UK-wide, 2 Wales, 3 Scotland and Northern Ireland.

## Reliance signal: mentions in the Inquiry reports

`R/count-inquiry-mentions.R` counts matches of each source's `inquiry_terms` (regular expressions) in the full reports of Inquiry modules 1 to 7.
`inquiry_term_type` says what the count measures:

- `named_source`: the term names the data source or its producer (for example CoMix, Infection Survey, Capacity Tracker). Closest to "how much was this source relied on or discussed".
- `topic`: the term is a topic the source covers (for example "long COVID", "excess deaths", "ethnic"). Measures how prominent the topic was, not the source; several sources can share the same count.

Caveats: mentions are not use; the Inquiry's later modules (children and young people, economic response, impact on society) are not in this repo yet, so impact topics are undercounted; reports cite evidence by INQ number, so a source used heavily in exhibits may be named rarely in the report text.

## How sources were found

1. Official: NHS England, UKHSA, ONS, DfE, HMRC, Welsh Government and StatsWales pages and collections.
2. Inquiry: text search of the module reports in `data/covid19/inquiry/module-reports/txt`.
3. Literature: data sections of papers using England data.
4. Collators: earlier compilations (covidregionaldata, Our World in Data, tomwhite/covid-19-uk-data).
5. GitHub: code and repository search (December 2026) for SPI-M-O medium-term projection data; none found published.
6. People: not yet done.

The check script gives a rough Chapman estimate of the total number of sources from the overlap between official and Inquiry/literature routes.
The routes find different kinds of source, which breaks the equal-catchability assumption, so read the estimate only as a sign of incompleteness.

## Known gaps and issues

- UKHSA legacy archive zips could not be downloaded from the cloud workspace; healthcare metric names are from memory of the legacy API.
- SPI-M-O medium-term projections: only fan-chart PDFs are public; values are available on request from the UKHSA Epi-Ensemble authors (Manley et al. 2023) or by FOI.
- No regular public release of hospital-onset (healthcare-associated) COVID-19 counts by trust was found. Candidate for FOI.
- Monthly critical care capacity statistics were paused from early 2020, so the only pandemic-period critical care denominator is in the COVID-19 sitrep (removed 1 June 2023).
- UKHSA dashboard documentation for `COVID-19_healthcare_admissionByDay` describes admissions in its definition but beds occupied at 08:00 in its methodology.
- Geographies: NHS England uses 7 NHS regions; ONS uses 9 regions; UKHSA surveillance reports may use UKHSA regions. Trusts also merged during the period. A dated lookup is needed.
- Wales: three hospital series disagree by design (Welsh Government, Public Health Wales, UK dashboard).
- Modelled outputs (SPI-M-O, Welsh TAC) are mostly published as charts.
- Syndromic COVID-19 indicators (ED, NHS 111) have no historical expected level ("no baseline" in the bulletins).
- Policy: no source codes English local tiers as a ready time series; OxCGRT stops at nation level.
