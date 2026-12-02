import { test, expect } from '@playwright/test';
import { readFeatureFlag, setFeatureFlag } from './helpers/features';
import { drupalOneTimeLogin } from './helpers/reports';
import {
  BlockEntry,
  Entry,
  Expectations,
  Period,
  Shown,
  View,
  cleanupScenario,
  generateScenario,
  openDashboard,
  readDashboard,
  readDrillDown,
  readFilter,
  readScenarioState,
  setFilter,
} from './helpers/dashboards';

// The HealthyStart dashboards against the test scenario's sheet.
//
// dashboard-generate-test-scenario.php creates four health centers, three of
// them with pregnancies, and counts what both dashboards must show from its own
// case list, not from the dashboards' Elm code. This spec generates the scenario,
// reads that count as JSON, and compares it with every Facility site and
// every Program Location, for each Time filter period. See
// docs/healthy-start-dashboards-test-scenario.md.
//
// Guard: generating the scenario deletes the dashboard record of every other
// pregnancy and moves the first cohort date; the cleanup in afterAll restores
// the date, not the records. So the spec runs only when no pregnancy outside
// a stored scenario has a record, as on a fresh install (CI). On a database
// that has records, such as a copy of live data, it skips, unless
// E2E_DASHBOARD_SCENARIO_FORCE=1 is set; then rebuild the records afterwards
// with dashboard-generate-pregnancy-data.php.
//
// A scenario stored before the run is replaced, and the run ends with none.
//
// Dates: the dashboards take today as the UTC date of the browser's clock;
// the server's date can differ (its timezone is not UTC). The scenario is
// therefore generated and counted for the UTC date, passed as --today. A run
// that spans midnight UTC fails on the date check; run it again.
//
// The admin is logged in with a one-time link from drush, so no password is
// assumed.

const PERIODS: Period[] = ['Week', 'Month', 'Quarter', 'Year'];

// Where a tile or coverage bar of the sheet shows on the page.
const COVERAGE_LABELS: Record<string, string> = {
  'Aspirin coverage': 'Aspirin Prophylaxis Coverage',
  'Calcium coverage': 'Calcium Prophylaxis Coverage',
};

// Figures HealthyStart has not defined yet: the dashboards show a dash.
const NOT_DEFINED_TILES = [
  'ANC Miss Rate (≥1 Missed Visit)',
  'Graduated Mother–Child Pairs',
  'Lost to Follow-Up (ANC–PNC–Child)',
];
const NOT_DEFINED_COVERAGE = ['SQLNS Supplement Coverage'];

function isBlock(entry: Entry | BlockEntry): entry is BlockEntry {
  return 'id' in entry;
}

/**
 * Compare a dashboard with the sheet's view of it; one line per difference.
 */
function compareView(view: View, shown: Shown, alerts: string[], notDefinedBlock: string): string[] {
  const mismatches: string[] = [];
  const check = (figure: string, expected: string | null, actual: string | null | undefined) => {
    if (expected !== actual) {
      mismatches.push(`${figure}: expected ${JSON.stringify(expected)}, shown ${JSON.stringify(actual ?? null)}`);
    }
  };

  for (const [figure, entry] of Object.entries(view)) {
    if (isBlock(entry)) {
      const block = shown.blocks[entry.id];
      if (!block) {
        mismatches.push(`${figure}: no block #kpi-block-${entry.id}`);
        continue;
      }
      check(figure, entry.display, block.value);
      check(
        `${figure}, change from previous period`,
        entry.change ? `${entry.change.direction} ${entry.change.display}` : null,
        block.change ? `${block.change.direction} ${block.change.display}` : null,
      );
      check(`${figure}, inter-site average`, entry.average ? entry.average.display : null, block.average);
    }
    else if (COVERAGE_LABELS[figure]) {
      check(figure, entry.display, shown.coverage[COVERAGE_LABELS[figure]]);
    }
    else {
      check(figure, entry.display, shown.tiles[figure]);
    }
  }

  NOT_DEFINED_TILES.forEach(tile => check(tile, '—', shown.tiles[tile]));
  NOT_DEFINED_COVERAGE.forEach(bar => check(bar, '—', shown.coverage[bar]));
  check(`block ${notDefinedBlock}`, '—', shown.blocks[notDefinedBlock]?.value);
  check('Critical alerts', (alerts.length ? alerts : ['No active alerts.']).join(' | '), shown.alerts.join(' | '));

  return mismatches;
}

test.describe('Admin Reports: HealthyStart dashboards', () => {
  test.describe.configure({ timeout: 600000 });

  // Undefined until read, so a failed read restores nothing rather than
  // writing a made-up value.
  let healthyStartFeature: string | null | undefined;
  let generated = false;

  test.beforeAll(() => {
    healthyStartFeature = readFeatureFlag('healthy_start');
    setFeatureFlag('healthy_start', '1');
  });

  test.afterAll(() => {
    try {
      if (generated) {
        cleanupScenario();
      }
    }
    finally {
      if (healthyStartFeature !== undefined) {
        setFeatureFlag('healthy_start', healthyStartFeature);
      }
    }
  });

  // Scenario: the test scenario of dashboard-generate-test-scenario.php, on
  // the day of the run.
  // Filters: the Facility site options and default, the Program Location
  // options, and the Program site options under each Location. Site D, with
  // no pregnancy, and its area are listed nowhere.
  // Facility: each scenario site × Week, Month, Quarter, Year: tiles, block
  // values, changes from the previous period, inter-site averages, coverage
  // bars and critical alerts; each block's drill down against the monthly
  // values.
  // Program: Location All and each scenario catchment area × the four
  // periods: banner, tiles, coverage bars, blocks with their changes, and
  // alerts. Then each site, in its area and under Location All: the banner.
  // Every difference of a view is reported, with site or location, period
  // and figure.
  test('Facility and Program dashboards show the scenario sheet', async ({ page }) => {
    const state = readScenarioState();
    test.skip(
      state.otherRecords > 0 && process.env.E2E_DASHBOARD_SCENARIO_FORCE !== '1',
      `${state.otherRecords} pregnancies outside the test scenario have a dashboard record, and generating the scenario `
        + 'would delete them. Set E2E_DASHBOARD_SCENARIO_FORCE=1 to run anyway.',
    );

    // The dashboards' today: the UTC date.
    const today = new Date().toISOString().slice(0, 10);
    if (state.scenario) {
      cleanupScenario();
    }
    generated = true;
    const expected: Expectations = generateScenario(today);

    await drupalOneTimeLogin(page);

    await test.step('Facility dashboard', async () => {
      await openDashboard(page, 'facility');
      const browserToday = await page.evaluate(() => new Date().toISOString().slice(0, 10));
      expect(browserToday, 'the sheet is for the dashboards\' today').toBe(expected.today);

      // Only health centers with a pregnancy in the cohort are listed; the
      // first by name is selected.
      const siteFilter = await readFilter(page, 'filter-facility-site');
      expect.soft(siteFilter.options, 'Facility Intervention Site options').toEqual(expected.filters.facility_site);
      expect.soft(siteFilter.selected, 'Facility Intervention Site default').toBe(expected.filters.facility_default);

      for (const site of Object.keys(expected.facility)) {
        await setFilter(page, 'filter-facility-site', { label: site });
        for (const period of PERIODS) {
          await setFilter(page, 'filter-facility-time', { value: period.toLowerCase() });
          const shown = await readDashboard(page);
          const mismatches = compareView(expected.facility[site][period], shown, expected.facility_alerts[site].shown, 'pph');
          if (shown.banner !== site) {
            mismatches.unshift(`banner: expected ${JSON.stringify(site)}, shown ${JSON.stringify(shown.banner)}`);
          }
          expect.soft(mismatches, `Facility dashboard, ${site}, ${period}`).toEqual([]);
        }

        // The drill down counts calendar months, whatever the period.
        for (const [figure, years] of Object.entries(expected.facility_monthly[site])) {
          const block = expected.facility[site].Month[figure] as BlockEntry;
          const table = await readDrillDown(page, block.id);
          const mismatches: string[] = [];
          for (const [year, months] of Object.entries(years)) {
            months.forEach((month, index) => {
              const cells = table[year]?.[index] ?? [];
              const where = `${year}-${String(index + 1).padStart(2, '0')}`;
              if (cells[0] !== month.performance.display) {
                mismatches.push(`${where} performance: expected ${JSON.stringify(month.performance.display)}, shown ${JSON.stringify(cells[0])}`);
              }
              if (cells[2] !== month.average.display) {
                mismatches.push(`${where} average: expected ${JSON.stringify(month.average.display)}, shown ${JSON.stringify(cells[2])}`);
              }
            });
          }
          expect.soft(mismatches, `Facility drill down, ${site}, ${figure}`).toEqual([]);
        }
      }
    });

    await test.step('Program dashboard', async () => {
      await openDashboard(page, 'program');
      // Location lists only the areas holding an intervention site.
      expect.soft((await readFilter(page, 'filter-program-location')).options, 'Program Location options')
        .toEqual(expected.filters.program_location);

      for (const location of Object.keys(expected.program)) {
        await setFilter(page, 'filter-program-location', location === 'All' ? { value: 'all' } : { label: location });
        expect.soft((await readFilter(page, 'filter-program-site')).options, `Program Intervention Site options, Location ${location}`)
          .toEqual(expected.filters.program_site[location]);
        for (const period of PERIODS) {
          await setFilter(page, 'filter-program-time', { value: period.toLowerCase() });
          const shown = await readDashboard(page);
          const mismatches = compareView(
            expected.program[location][period],
            shown,
            expected.program_alerts[location][period],
            'poor-growth',
          );
          // The banner names the selected area, or the whole program.
          const banner = location === 'All' ? 'Program-Level' : location;
          if (shown.banner !== banner) {
            mismatches.unshift(`banner: expected ${JSON.stringify(banner)}, shown ${JSON.stringify(shown.banner)}`);
          }
          expect.soft(mismatches, `Program dashboard, Location ${location}, ${period}`).toEqual([]);
        }
      }

      // A site in its selected area is named with the area; under Location
      // All, alone.
      for (const [site, area] of Object.entries(expected.sites)) {
        await setFilter(page, 'filter-program-location', { label: area });
        await setFilter(page, 'filter-program-site', { label: site });
        expect.soft((await readDashboard(page)).banner, `Program banner, ${site} in ${area}`).toBe(`${site} (${area})`);
        await setFilter(page, 'filter-program-location', { value: 'all' });
        expect.soft((await readDashboard(page)).banner, `Program banner, ${site} under Location All`).toBe(site);
        await setFilter(page, 'filter-program-site', { value: 'all' });
      }
    });
  });
});
