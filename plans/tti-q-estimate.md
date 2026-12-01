# Plan: how much transmission did detection and isolation prevent?

Status: plan, not yet executed. Code is not yet written.
Written 2026-12-01.

Related: `notebook/drafts/cis-ascertainment.qmd`; the "Conceptual model" tab of the Luke Burton PhD planning doc.

## Goal

Estimate q(t), the share of transmission prevented by detecting and isolating symptomatic cases, for England from May 2020 to January 2021, using published values only.

Output: one estimate with an interval per period, for TTI as designed and TTI as achieved, and the term that accounts for most of the gap between them.

Use: to decide whether the conceptual model (detection appears in both the transmission and observation halves of a renewal model) is worth developing, and to give colleagues a number to react to.

## Why q should be large, and why it might not be

- q is the scientific rationale for test, trace and isolate. The models used to design TTI predicted substantial reductions in transmission under their assumed adherence ([Fraser et al. 2004](https://doi.org/10.1073/pnas.0307506101); Kucharski et al. 2020).
- q as achieved is a product of proportions, each well below 1 in practice. Among people with symptoms, 18.0% requested a test and 42.5% fully self-isolated ([Smith et al. 2021](https://doi.org/10.1136/bmj.n608)). A product of modest proportions can be small even when each design assumption was reasonable.
- So the useful result is the gap: q as designed against q as achieved, and which term closes most of it. That evaluates TTI as a mechanism, which the Inquiry's Module 7 report did not do.

## The calculation

q(t) ≈ s × p(t) × r(t) × f(t)

In plain English: the share of transmission prevented is the share of infections that are symptomatic, times the share of those detected, times how much detection cuts onward contacts, times how much infectiousness is left by the time isolation starts.

| Term | Meaning | Candidate sources | Notes |
|---|---|---|---|
| s | Share of infections that are symptomatic | Meta-analyses of asymptomatic proportion; CIS symptoms among PCR-positives as a check | Roughly constant before variants and vaccination |
| p(t) | Share of symptomatic infections detected (case ascertainment among symptomatic, e·k·d) | Three routes: [Russell et al. 2020](https://doi.org/10.1186/s12916-020-01790-9) time-varying UK estimates; Smith et al. 2021 test-requesting; reported cases / (CIS infections × s) | Compare the three routes; disagreement is itself informative |
| r(t) | Relative reduction in onward transmission once a case knows its status | Smith et al. 2021 adherence; share of contacts in the household from CoMix (isolation at home does little for household contacts) | r = adherence × share of transmission outside the household, as a first pass |
| f(t) | Share of an index case's infectiousness remaining after isolation starts | Published infectiousness profile relative to symptom onset; NHS Test and Trace turnaround times for the onset-to-result delay | Integral of the profile from onset + delay onwards |

Uncertainty: give each term a range from reported intervals, draw 10,000 times, and report the median and 90% interval of q per period.
No fitting.

Periods: 18 May 2020 (community testing opened to everyone with symptoms) to January 2021, split at the policy periods used in Luke's Chapter 1 (OxCGRT), with September 2020 (testing capacity crunch) separate.

## Design against achieved

| Scenario | s | p | r | f |
|---|---|---|---|---|
| Designed | Literature | Assumptions in the TTI design models (e.g. Kucharski et al. 2020) | Design-model adherence | Design-model delay |
| Achieved | Literature | Estimated routes above | Smith et al. 2021 and CoMix | Test and Trace turnaround |

Gap decomposition: replace one term at a time from achieved to designed, and record how much of the gap each closes.
This is the one-at-a-time version of the log decomposition in `cis-ascertainment.qmd`: log q = log s + log p + log r + log f.

## Checks

- Size against Chapter 1: if R(t) was about 1.2 in September 2020 and q was 0.2, R without detection would have been 1.2 / 0.8 = 1.5. Is that plausible against the R(t) series in `data/covid19/r-growth-values`?
- Capacity: does p(t), and so q(t), dip in September 2020 when testing capacity was exceeded? This is the balancing-to-reinforcing switch in the conceptual model ([Contreras et al. 2021](https://doi.org/10.1038/s41467-020-20699-8)).
- External magnitude: Fetzer and Graeber 2021 (to verify) used the October 2020 contact-tracing data error as a natural experiment. That measures tracing, not isolation of index cases, but gives an empirical order of magnitude to compare against.

## Steps

1. Extract inputs. For each term, record value, interval, population, period and citation in `data/covid19/other/tti-q-inputs.csv`. Kath checks each row against the source.
2. Build f(t). A short R function that takes an infectiousness profile relative to onset and a delay distribution and returns the share of infectiousness after isolation. Two profiles, as a sensitivity analysis.
3. Monte Carlo q per period and scenario in `R/tti-q.R`.
4. Gap decomposition.
5. Write-up as `notebook/drafts/tti-q.qmd`: one table (terms by period), one figure (q by period, designed against achieved, with decomposition bars). Render it directly and commit `_freeze/`, as in the README.

Expected effort: about a day, most of it in steps 1 and 2.

## Sources to verify before use

Verified (PubMed): Fraser et al. 2004; Smith et al. 2021; Russell et al. 2020; Contreras et al. 2021.

Not yet verified:

- Asymptomatic proportion meta-analysis (e.g. Buitrago-Garcia et al.)
- Infectiousness profile and presymptomatic share (e.g. He et al. 2020; Ferretti et al. 2020)
- Kucharski et al. 2020, Lancet Infectious Diseases (TTI effectiveness under assumed adherence)
- Hellewell et al. 2020, Lancet Global Health (contact tracing and isolation)
- Fetzer and Graeber 2021, PNAS (contact tracing natural experiment)
- NHS Test and Trace weekly statistics (turnaround times, test volumes)

## Risks

- The terms are not independent: people who seek a test are probably more likely to isolate. Multiplying marginal proportions may overstate or understate q. The PhD chapters measure them jointly; this calculation cannot.
- Inputs come from different populations and periods, so intervals should be wide and stated as such.
- f is sensitive to the infectiousness profile and the presymptomatic share; report both profiles.

## Out of scope, first pass

- Tracing and quarantine of contacts (a second term, q_trace). Extension once q is done.
- Asymptomatic and mass lateral flow testing (from 2021).
- Vaccination and variants.
- Fitting the joint model.
