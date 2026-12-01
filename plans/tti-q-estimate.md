# Plan: how much transmission did detection and isolation prevent?

Status: plan, not yet executed. Code is not yet written.
Written 2026-12-01.

Related: `notebook/drafts/cis-ascertainment.qmd`; the "Conceptual model" tab of the Luke Burton PhD planning doc.

## Goal

Estimate q(t), the share of transmission prevented by detecting and isolating cases (symptomatic cases through test-seeking, asymptomatic ones through screening), for England from May 2020 to January 2021, using published values only.

Output: one estimate with an interval per period, for TTI as designed and TTI as achieved, and the term that accounts for most of the gap between them.

Use: to decide whether the conceptual model (detection appears in both the transmission and observation halves of a renewal model) is worth developing, and to give colleagues a number to react to.

## Why q should be large, and why it might not be

- q is the scientific rationale for test, trace and isolate. The models used to design TTI predicted substantial reductions in transmission under their assumed adherence ([Fraser et al. 2004](https://doi.org/10.1073/pnas.0307506101); Kucharski et al. 2020).
- q as achieved is a product of proportions, each well below 1 in practice. Among people with symptoms, 18.0% requested a test and 42.5% fully self-isolated ([Smith et al. 2021](https://doi.org/10.1136/bmj.n608)). A product of modest proportions can be small even when each design assumption was reasonable.
- So the useful result is the gap: q as designed against q as achieved, and which term closes most of it. That evaluates TTI as a mechanism, which the Inquiry's Module 7 report did not do.

## The calculation

q(t) ≈ w_s × p_s(t) × r(t) × f_s(t) + w_a × p_a(t) × r(t) × f_a(t)

In plain English: transmission comes from symptomatic and asymptomatic infections. For each route, the share prevented is that route's share of all transmission, times the share of its infections detected, times how much detection cuts onward contacts, times how much infectiousness is left by the time isolation starts. The symptomatic route is detected by test-seeking; the asymptomatic route only by screening (healthcare and care home staff, hospital admissions, traced contacts).

| Term | Meaning | Candidate sources | Notes |
|---|---|---|---|
| w_s, w_a | Share of transmission from symptomatic and asymptomatic infections | Asymptomatic proportion (meta-analyses; CIS symptoms among PCR-positives as a check) and relative infectiousness of asymptomatic infection | w_s = s / (s + (1 − s) × ρ), with s the symptomatic share and ρ the relative infectiousness; w_a = 1 − w_s. Weighting by s alone would overstate the symptomatic route if asymptomatic infections transmit less |
| p_s(t) | Share of symptomatic infections detected (case ascertainment among symptomatic, e·k·d) | Three routes: [Russell et al. 2020](https://doi.org/10.1186/s12916-020-01790-9) time-varying UK estimates; Smith et al. 2021 test-requesting; reported cases / (CIS infections × s) | Compare the three routes; disagreement is itself informative |
| p_a(t) | Share of asymptomatic infections detected by screening | Pillar 1 and 2 asymptomatic testing volumes; screened groups' share of the population; CIS PCR-positives without symptoms who report a test outside the study | Small in 2020 but not zero. Grows with mass lateral flow testing in 2021 |
| r(t) | Relative reduction in onward transmission once a case knows its status | Smith et al. 2021 adherence; share of contacts in the household from CoMix (isolation at home does little for household contacts) | r = adherence × share of transmission outside the household, as a first pass. Assumed the same for both routes |
| f_s(t) | Share of a symptomatic case's infectiousness remaining after isolation starts | Published infectiousness profile relative to symptom onset; NHS Test and Trace turnaround times for the onset-to-result delay | Integral of the profile from onset + delay onwards |
| f_a(t) | The same for an asymptomatic case detected by screening | Infectiousness profile; screening frequency (e.g. weekly staff testing) | Detection falls at a random point in the infectious period, so roughly half the infectiousness remains on average, less the result delay |

Test accuracy:

- Sensitivity enters q: a false negative is a missed detection, so p_s and p_a are the products of being tested and testing positive when infected. Sensitivity of PCR by days since infection is available; fold it into p as a multiplier, or leave it in the interval on p.
- Specificity does not enter q: a false positive isolates someone who was not infectious, so it prevents no transmission. It enters the observation side instead, as a floor on reported cases at low prevalence (the "floor" note in `cis-ascertainment.qmd`). Out of scope here.
- Both can sit in an error term for the first pass. The asymptomatic route is worth keeping explicit, because it is the route that grows from 2021 and the comparison with the symptomatic route is informative in itself.

Uncertainty: give each term a range from reported intervals, draw 10,000 times, and report the median and 90% interval of q per period.
No fitting.

Periods: 18 May 2020 (community testing opened to everyone with symptoms) to January 2021, split at the policy periods used in Luke's Chapter 1 (OxCGRT), with September 2020 (testing capacity crunch) separate.

## Benchmark: Russell et al. 2020

[Russell et al. 2020](https://doi.org/10.1186/s12916-020-01790-9) estimated symptomatic case ascertainment by country and over time, as the ratio of a baseline case fatality ratio (CFR) to each country's delay-adjusted CFR. Its estimates were influential in early planning, including for contact tracing. The method infers ascertainment from deaths; the Infection Survey lets us measure it.

Assumptions the method relies on, each testable against the Infection Survey:

| Assumption | What breaks it | Check |
|---|---|---|
| The baseline CFR, estimated elsewhere, transfers to England | Different age structure, care home deaths, treatment | Compare the implied infection fatality ratio with one from CIS infections and deaths |
| Deaths are fully and consistently reported | Changes in death definitions and testing of the dead | Sensitivity to death series (28-day vs certificate-based) |
| The age mix of cases is stable | Autumn 2020 shift of infections towards younger ages (students), which lowers the CFR without any change in ascertainment | Compare Russell-style ascertainment with CIS-measured ascertainment through September to October 2020 |
| The onset-to-death delay is known and stable | Changing delays to death as treatment improved | Sensitivity to the delay distribution |

The age-mix assumption links to [Munday et al. 2023](https://www.medrxiv.org/content/10.1101/2023.01.30.23285013v1), who attributed reversed model rankings between cases and infections to age-related reporting variation.

The principled alternative is route three for p_s above: p_s = reported cases / (CIS infections × s), with no fatality ratio. Output: the two series side by side by period, where they diverge, and which assumption accounts for the divergence.

## Design against achieved

| Scenario | w_s, w_a | p_s, p_a | r | f_s, f_a |
|---|---|---|---|---|
| Designed | Literature | Assumptions in the TTI design models | Design-model adherence | Design-model delay |
| Achieved | Literature | Estimated routes above | Smith et al. 2021 and CoMix | Test and Trace turnaround; screening frequency |

The design models give the benchmark for q as designed:

- [Kucharski et al. 2020](https://doi.org/10.1016/S1473-3099(20)30457-6), using BBC Pandemic contacts "under optimistic but plausible assumptions": self-isolation of symptomatic cases alone reduced transmission by 29% (isolating within the household) to 35% (outside it); 37% with household quarantine; 64% with manual tracing of all contacts. The first two figures are the designed counterpart of q here; the tracing figures belong to the q_trace extension.
- [Hellewell et al. 2020](https://doi.org/10.1016/S2214-109X(20)30074-7) assumed isolation prevented all further transmission (r = 1 in our terms), and found the delay from onset to isolation mattered most when R0 was 1.5.

Extract each model's assumed values for p, r and f, so the designed scenario uses their inputs rather than only their headline result.

Gap decomposition: logarithmic mean Divisia index (LMDI). It keeps the log-scale decomposition of `cis-ascertainment.qmd` and stays exact when the two routes are added.

For q = Σ_routes Π_terms x, the change from achieved (A) to designed (D) splits as

Δq = Σ_routes Σ_terms L(q_route^D, q_route^A) × ln(x^D / x^A), with L(a, b) = (a − b) / (ln a − ln b)

In plain English: within each route, a term's contribution is its log-ratio between scenarios (as in the single-route log decomposition), scaled by a weight L that converts the route's change from the log scale back to the q scale. The contributions add up to the whole gap, with no residual and no dependence on the order in which terms are swapped. A term shared by both routes (r) gets one contribution per route, summed.

Epidemiological analogue: the same exact-decomposition problem as attributing a change in a crude rate to changes in stratum-specific rates and in population structure (the shift-share in the extensions of `cis-ascertainment.qmd`). LMDI is the standard exact solution when the total is a sum of products.

Practicalities:

- A term equal to zero in one scenario (e.g. p_a near zero) makes the log undefined. Replace zeros with a small value (e.g. 1e-10), which is the standard fix and changes the result negligibly.
- Check: a Shapley decomposition (the average one-at-a-time effect over every order of swapping terms) is also exact. With about eight terms it needs 256 evaluations, which is cheap, and the two should broadly agree.
- Reference to verify: Ang 2004, Energy Policy, on LMDI.

## Checks

- Size against Chapter 1: if R(t) was about 1.2 in September 2020 and q was 0.2, R without detection would have been 1.2 / 0.8 = 1.5. Is that plausible against the R(t) series in `data/covid19/r-growth-values`?
- Capacity: does p(t), and so q(t), dip in September 2020 when testing capacity was exceeded? This is the balancing-to-reinforcing switch in the conceptual model ([Contreras et al. 2021](https://doi.org/10.1038/s41467-020-20699-8)).
- External magnitude: Fetzer and Graeber 2021 (to verify) used the October 2020 contact-tracing data error as a natural experiment. That measures tracing, not isolation of index cases, but gives an empirical order of magnitude to compare against.

## Steps

1. Extract inputs. For each term, record value, interval, population, period and citation in `data/covid19/other/tti-q-inputs.csv`. Kath checks each row against the source.
2. Obtain the Russell et al. UK ascertainment time series (CMMID outputs or supplementary material; check whether it covers May 2020 to January 2021), and compute the CIS-based p_s for the same weeks.
3. Build f(t). A short R function that takes an infectiousness profile relative to onset and a delay distribution and returns the share of infectiousness after isolation. Two profiles, as a sensitivity analysis.
4. Monte Carlo q per period and scenario in `R/tti-q.R`.
5. Gap decomposition by LMDI, with Shapley as a check.
6. Write-up as `notebook/drafts/tti-q.qmd`: one table (terms by period), one figure (q by period, designed against achieved, with decomposition bars). Render it directly and commit `_freeze/`, as in the README.

Expected effort: one to two days, most of it in steps 1 to 3.

## Sources to verify before use

Verified (PubMed): Fraser et al. 2004; Smith et al. 2021; Russell et al. 2020; Contreras et al. 2021; Kucharski et al. 2020; Hellewell et al. 2020.

Not yet verified:

- Asymptomatic proportion meta-analysis (e.g. Buitrago-Garcia et al.)
- Infectiousness profile and presymptomatic share (e.g. He et al. 2020; Ferretti et al. 2020)
- Fetzer and Graeber 2021, PNAS (contact tracing natural experiment)
- Ang 2004, Energy Policy (LMDI decomposition)
- NHS Test and Trace weekly statistics (turnaround times, test volumes)

## Risks

- The terms are not independent: people who seek a test are probably more likely to isolate. Multiplying marginal proportions may overstate or understate q. The PhD chapters measure them jointly; this calculation cannot.
- Inputs come from different populations and periods, so intervals should be wide and stated as such.
- f is sensitive to the infectiousness profile and the presymptomatic share; report both profiles.

## Out of scope, first pass

- Tracing and quarantine of contacts (a second term, q_trace). Extension once q is done.
- Mass lateral flow testing (from 2021). Asymptomatic screening before then is in the p_a term.
- Test specificity (observation side only).
- Vaccination and variants.
- Fitting the joint model.
