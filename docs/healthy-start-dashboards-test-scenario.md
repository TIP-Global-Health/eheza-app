# HealthyStart dashboards: test scenario

`dashboard-generate-test-scenario.php` in `hedley_reports/scripts` creates a small set of
pregnancies whose dashboard figures are known, and prints what both dashboards must show.

Never run it on production: it clears the dashboard record of every other pregnancy.

## Commands

Run each with `ddev drush scr profiles/hedley/modules/custom/hedley_reports/scripts/dashboard-generate-test-scenario.php`.

| Option | What it does |
| --- | --- |
| none | Creates the scenario, sets the first cohort date and prints the sheet. |
| `--sheet=1` | Prints the sheet for today. Use it on any later day. |
| `--format=json` | Prints the sheet as JSON, for a test to read. Works with and without `--sheet=1`. |
| `--today=<YYYY-MM-DD>` | Counts from that day instead of the server's today: the scenario's dates, or the sheet's day. |
| `--output=<path>` | Also writes the sheet to a file, at a path inside the container. |
| `--cleanup=1` | Deletes the scenario's nodes and restores the first cohort date. |

After a cleanup, run `dashboard-generate-pregnancy-data.php` to give the real pregnancies their
records back.

With `--format=json`, the standard output holds the JSON alone; the script's messages go to the
error output.

## What it creates

- Three catchment areas and four health centers: HS Test Site A and B in HS Test Area 1, C in
  Area 2, D in Area 3.
- "HS Test Site D (no pregnancies)" has no pregnancy, so no dashboard filter lists it or its area.
- 50 pregnancies as real nodes: mothers, visits, measurements, outcomes, newborns, birth weights
  and child visits. Mothers carry the second name `HSTEST`.
- Their records, written by the same code that writes every pregnancy's record.
- One of them, A20, registered before the first cohort date. Its record is written anyway, as if
  written before the date was set; no dashboard may show it.

The first cohort date becomes 1 January of the year 450 days back, so weeks and two years of
trends have content.

## The cases

Each case tests one rule, and its name says which. The list is `hs_scenario_cases()`.

- Site A: booking at 12 weeks 6 days and at 13 weeks, a scan just before week 20 and on
  it, aspirin with and without its risk, and every outcome.
- Site A, calcium: three recipients. Only the one at 41 weeks 6 days counts; the one who gave
  birth and the one at 42 weeks are out of ANC care.
- Site A, no EDD: seen 3 days ago. Left out of every figure that needs gestational age, such as
  Early ANC Booking and Median GA; counted in the High-Risk denominator.
- Site B: one high-risk criterion per pregnancy, and two controls just inside the age limits.
- Site B, history forms: a C-section ticked in the past, one in the previous delivery, both with
  the tablet's count of -1, and HIV in the infectious diseases.
- B01 holds an older entry's C-section count alone. B24's mother has a negative HIV status.
- Site B, age on the exact days: first visit the day before the 18th birthday (at risk), on it
  (not), on the 41st (over 40), the day before it (not).
- Birth dates there follow the calendar, so leap days count. A 29 February birthday falls on the
  28th in other years.
- Site B, birth weights: newborns of today and yesterday not weighed yet, which are not missing,
  and one of 2 days ago, which is.
- Site B also has newborns of 6 days ago, weighed a day later and two days later, and one of 7
  days ago, outside the Facility alert's 7 days.
- Site C: five pregnancies, so its rates cross the Program thresholds. A preterm birth today fires
  its preterm alert; site B's birth today, at term, does not.

Dates count back from the day the scenario is generated. The sheet prints every case's dates.

## The sheet

The sheet is counted from the case list, not from the stored records or the dashboards' code.

A case states whether it is high-risk; the sheet does not work that out. A case registered before
the first cohort date states so, and the sheet leaves it out.

It gives, for Week, Month, Quarter and Year:

- Facility dashboard, per site: tiles, indicator blocks with their counts, coverage bars, the
  change from the previous period, the inter-site average, and the monthly values of the trend.
- Facility critical alerts, per site, with what each counted. They ignore the Time filter.
- Program dashboard, per Location: tiles, coverage bars, the share of sites per block, the change
  from the previous period, and the alerts.
- The filters: the Facility site options and default, the Program Location options, and the
  Program site options under each Location. Only sites with a case in the cohort are listed.

The dashboards round to whole percents; the sheet keeps one decimal and the counts behind it.

Figures not defined yet have no row: ANC Miss Rate, Graduated Pairs, Lost to Follow-Up, PPH,
SQLNS, Poor Child Growth.

Early in a period some cells are empty: on the first day of a month, Month holds that day only.

## The JSON

The JSON holds the same figures. Look one up as `facility[site][period][figure]` or
`program[location][period][figure]`; Location is `All` or a catchment area.

Each figure has `value`, `display` (the text the dashboard shows, like `63%` or `13.1 wk`), and a
rate's `numerator` and `denominator`.

A block also has `id`, as in `#kpi-block-<id>`, and `change`: its `direction` and `display`, or
null when the block shows none. A Facility block has `average`.

`facility_alerts[site].shown` and `program_alerts[location][period]` list the alerts' text.
`sites` maps each intervention site to its area; Site D is not in it.

`filters` holds option labels in order: `facility_site`, `facility_default`, `program_location`,
and `program_site[location]`.
`facility_monthly[site][figure][year]` holds twelve months of performance and average.

## The e2e test

`client/e2e/healthy-start-dashboards.spec.ts` generates the scenario, reads the JSON and compares
it with both dashboards for every site, Location and period. It cleans up afterwards.

It also checks the Program banner: "Program-Level", the selected area, or "HS Test Site A (HS Test
Area 1)" for a site in its area.

It compares the site and Location filters' options, and the Facility default, with `filters`.

It runs only where no other pregnancy has a dashboard record, as on CI. Elsewhere it skips, unless
`E2E_DASHBOARD_SCENARIO_FORCE=1` is set.

The dashboards take today as the UTC date, so the test passes `--today` with the UTC date. CI
runs it in the `e2e_reporting` job.
