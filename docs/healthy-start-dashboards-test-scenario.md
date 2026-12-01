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
| `--output=<path>` | Also writes the sheet to a file. |
| `--cleanup=1` | Deletes the scenario's nodes and restores the first cohort date. |

After a cleanup, run `dashboard-generate-pregnancy-data.php` to give the real pregnancies their
records back.

## What it creates

- Two catchment areas and three health centers: HS Test Site A and B in HS Test Area 1, HS Test
  Site C in HS Test Area 2.
- 29 pregnancies as real nodes: mothers, visits, measurements, outcomes, newborns, birth weights
  and child visits. Mothers carry the second name `HSTEST`.
- Their records, written by the same code that writes every pregnancy's record.

The first cohort date becomes 1 January of the year 450 days back, so weeks and two years of
trends have content.

## The cases

Each case tests one rule, and its name says which. The list is `hs_scenario_cases()`.

- Site A: booking at 12 weeks 6 days and at 13 weeks, a scan just before week 20 and on
  it, aspirin with and without its risk, and every outcome.
- Site B: one high-risk criterion per pregnancy, and two controls just inside the age limits.
- Site C: four pregnancies, so its rates cross the Program thresholds.

Dates count back from the day the scenario is generated. The sheet prints every case's dates.

## The sheet

The sheet is counted from the case list, not from the stored records or the dashboards' code.

A case states whether it is high-risk; the sheet does not work that out.

It gives, for Week, Month, Quarter and Year:

- Facility dashboard, per site: tiles, indicator blocks with their counts, coverage bars, the
  change from the previous period, the inter-site average, and the monthly values of the trend.
- Program dashboard, per Location: tiles, coverage bars, the share of sites per block, and
  the alerts.

The dashboards round to whole percents; the sheet keeps one decimal and the counts behind it.

Figures not defined yet have no row: ANC Miss Rate, Graduated Pairs, Lost to Follow-Up, PPH,
SQLNS, Poor Child Growth. The Facility alerts are placeholders and have none either.

Early in a period some cells are empty: on the first day of a month, Month holds that day only.
