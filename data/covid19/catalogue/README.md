# COVID-19 data catalogue (England and UK)

Status: pilot for hospital, critical care and emergency department data, drafted 6 December 2026.
Not yet checked by a second person.

## Scope decisions

- Nations: England first (priority 1), then Wales (priority 2), then Scotland and Northern Ireland (priority 3). UK-wide sources are priority 1.
- Restricted data are included, with the access route; where no public release exists, `access` is `foi`.
- Modelled estimates (projections, forecasts, scenarios) are included where they exist, as `source_type = modelled`.
- Emergency department data are included.
- Baselines cover both denominators (capacity, population, all-cause activity) and expected levels (pre-pandemic activity, surveillance thresholds).

## Files

| File | One row per | Links |
|---|---|---|
| `sources.csv` | data source or publication | |
| `indicators.csv` | metric | `source_id` (one or more, `;`-separated) and `baseline_ids` |
| `baselines.csv` | baseline: capacity, population, activity, expected level or lookup | |

Check the tables with `R/check-catalogue.R` (ids, links, vocabularies, dates, coverage summary).

## Conventions

- Multiple values in one cell are separated by `;`.
- Dates are ISO (`YYYY-MM-DD`); blank means not yet known.
- `access`: `open`, `restricted` (with route in `access_route`), `foi` (no public release found, FOI is the likely route), `unknown`.
- `status`: `live`, `stopped`, `changed`, `paused`, `unknown`.
- `verified`: `yes` (checked against the source page this session), `partial` (some fields from the source, others from prior knowledge or inferred), `no` (from prior knowledge only).
- `discovery_routes`: which search routes found the source (`official`, `inquiry`, `literature`, `collator`, `people`, `none` for added from prior knowledge).
- `baseline_type`: `capacity` (beds), `population`, `activity` (all-cause or pre-pandemic activity), `expected_level` (epidemiological thresholds), `lookup` (geography crosswalks).
- `priority`: 1 England and UK-wide, 2 Wales, 3 Scotland and Northern Ireland.

## How sources were found (pilot)

1. Official: NHS England statistics pages, UKHSA dashboard and archive, UKHSA weekly surveillance reports.
2. Inquiry: text search of the Inquiry module reports in `data/covid19/inquiry/module-reports/txt` for hospital data terms (CHESS, SARI, ICNARC, CO-CIN, sitrep, SUS, nosocomial, bed occupancy).
3. Literature: data sections of papers using England hospital data (EpiBeds, healthcare-associated infection studies, ISARIC CCP-UK, ICNARC).
4. Collators and people: not yet done.

The check script gives a rough Chapman estimate of the total number of sources from the overlap between official and Inquiry/literature routes.
In the pilot the overlap is small (2 of 15), because the routes find different kinds of source: official pages find open statistics, while the Inquiry and papers find restricted patient-level systems.
That breaks the equal-catchability assumption, so read the estimate (about 28) only as a sign that the list is incomplete.

## Known gaps and issues

- UKHSA legacy archive (`healthcare.zip`) could not be downloaded from the cloud workspace; metric names are from memory of the legacy API.
- No regular public release of hospital-onset (healthcare-associated) COVID-19 counts by trust was found. Candidate for FOI.
- Monthly critical care capacity statistics were paused from early 2020, so the only pandemic-period critical care denominator is in the COVID-19 sitrep (removed 1 June 2023).
- UKHSA dashboard documentation for `COVID-19_healthcare_admissionByDay` describes admissions in its definition but beds occupied at 08:00 in its methodology.
- Geographies: NHS England uses 7 NHS regions; ONS uses 9 regions; UKHSA surveillance reports may use UKHSA regions. Trusts also merged during the period. A dated lookup is needed.
- Wales: three hospital series disagree by design. The Welsh Government series counts suspected and confirmed patients from health board management information; the PHW dashboard uses a narrower ICNET definition; the UK dashboard used acute hospitals only.
- Modelled outputs (SPI-M-O, Welsh TAC) are mostly published as charts, so values need digitising or an FOI for the underlying tables.
- The ED syndromic COVID-19-like indicator has no historical expected level ("no baseline" in the bulletins).

## Still to decide

- NHS 111 and ambulance data (Wales publishes both alongside its COVID-19 hospital tables).
