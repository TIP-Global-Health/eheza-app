import { Page } from '@playwright/test';
import { execSync } from 'child_process';
import { drushEnv } from './device';
import { getDdevUrl } from './reports';

// ---------------------------------------------------------------------------
// The HealthyStart dashboards' test scenario
// ---------------------------------------------------------------------------

const SCENARIO_SCRIPT =
  'profiles/hedley/modules/custom/hedley_reports/scripts/dashboard-generate-test-scenario.php';

/**
 * One figure of the scenario's expectations, as
 * `hs_scenario_entry()` in the scenario script writes it.
 */
export interface Entry {
  value: number | null;
  numerator?: number;
  denominator?: number;
  unit: 'count' | '%' | 'wk';
  display: string;
}

/**
 * An indicator block: its id (`#kpi-block-<id>`), the change from the
 * previous period (null when the block shows none), and on the Facility
 * dashboard the inter-site average.
 */
export interface BlockEntry extends Entry {
  id: string;
  change: { value: number; direction: 'up' | 'down' | 'none'; display: string } | null;
  average?: Entry;
}

export type View = Record<string, Entry | BlockEntry>;

export type Period = 'Week' | 'Month' | 'Quarter' | 'Year';

/**
 * What the scenario script prints with `--format=json`.
 */
export interface Expectations {
  anchor: string;
  today: string;
  cohort: string;
  periods: Record<Period, { current: [string, string]; previous: [string, string] }>;
  // Intervention site name => catchment area name.
  sites: Record<string, string>;
  // The site and Location filters' option labels, and the Facility default.
  filters: {
    facility_site: string[];
    facility_default: string;
    program_location: string[];
    // Location label => the Program site options under it.
    program_site: Record<string, string[]>;
  };
  facility: Record<string, Record<Period, View>>;
  facility_alerts: Record<string, { shown: string[] }>;
  // Site => block name => year => twelve months.
  facility_monthly: Record<string, Record<string, Record<string, { performance: Entry; average: Entry }[]>>>;
  // Location ('All' or a catchment area) => period => figure.
  program: Record<string, Record<Period, View>>;
  program_alerts: Record<string, Record<Period, string[]>>;
}

function drush(args: string, timeout = 300000): string {
  const { drushCmd, cwd } = drushEnv();
  return execSync(`${drushCmd} ${args}`, {
    cwd,
    timeout,
    encoding: 'utf-8',
    stdio: 'pipe',
    maxBuffer: 64 * 1024 * 1024,
  });
}

/**
 * Whether a scenario is stored, and how many pregnancies outside it hold a
 * dashboard record. Generating the scenario deletes those records.
 *
 * Note: execSync with a fixed command.
 */
export function readScenarioState(): { scenario: boolean; otherRecords: number } {
  const php = [
    '$s = variable_get("hedley_reports_dashboard_test_scenario", []);',
    '$q = db_select("field_data_field_reports_data", "r")->condition("bundle", "individual_participant");',
    'if (!empty($s["nids"])) { $q->condition("entity_id", $s["nids"], "NOT IN"); }',
    'echo json_encode(["scenario" => !empty($s["nids"]), "otherRecords" => (int) $q->countQuery()->execute()->fetchField()]);',
  ].join(' ');
  return JSON.parse(drush(`eval '${php}'`, 30000).trim());
}

/**
 * Delete the scenario's nodes and restore the first cohort date.
 */
export function cleanupScenario() {
  console.log(drush(`scr ${SCENARIO_SCRIPT} --cleanup=1`).trim());
}

/**
 * Generate the scenario dated from `today` (YYYY-MM-DD) and return what the
 * dashboards must show that day.
 */
export function generateScenario(today: string): Expectations {
  if (!/^\d{4}-\d{2}-\d{2}$/.test(today)) {
    throw new Error(`Invalid date: ${today}`);
  }
  const output = drush(`scr ${SCENARIO_SCRIPT} --format=json --today=${today}`);
  try {
    return JSON.parse(output);
  } catch {
    throw new Error(`The scenario script printed no JSON:\n${output.slice(0, 2000)}`);
  }
}

// ---------------------------------------------------------------------------
// Reading a dashboard
// ---------------------------------------------------------------------------

/**
 * What a dashboard shows. Tiles by label; blocks by id; coverage bars by the
 * start of their aria-label, like "Calcium Prophylaxis Coverage".
 */
export interface Shown {
  banner: string;
  tiles: Record<string, string>;
  blocks: Record<string, {
    value: string;
    change: { direction: 'up' | 'down' | 'none'; display: string } | null;
    average: string | null;
  }>;
  coverage: Record<string, string>;
  alerts: string[];
}

/**
 * Open a dashboard and wait for its records to load. The filters show only
 * then, so their options are complete; without an intervention site the page
 * shows a message instead, and this fails.
 */
export async function openDashboard(page: Page, dashboard: 'facility' | 'program') {
  await page.goto(`${getDdevUrl()}/admin/reports/dashboards/${dashboard}?t=${Date.now()}`);
  await page.locator('.ehs-dashboard__filters, .ehs-dashboard__empty').first().waitFor({ timeout: 120000 });
  const empty = page.locator('.ehs-dashboard__empty');
  if (await empty.count()) {
    throw new Error(`The ${dashboard} dashboard shows no filters: "${(await empty.textContent())?.trim()}"`);
  }
}

/**
 * A filter's option labels, in order, and the label it selects.
 */
export async function readFilter(page: Page, selectId: string): Promise<{ options: string[]; selected: string }> {
  return page.locator(`#${selectId}`).evaluate((select: HTMLSelectElement) => ({
    options: Array.from(select.options).map(option => (option.textContent ?? '').trim()),
    selected: (select.selectedOptions[0]?.textContent ?? '').trim(),
  }));
}

/**
 * Pick a filter option, by value or label, and wait for Elm to redraw.
 */
export async function setFilter(page: Page, selectId: string, option: { value: string } | { label: string }) {
  await page.selectOption(`#${selectId}`, option);
  await settle(page);
}

/**
 * Elm redraws on the next animation frame; two frames later the DOM is
 * current.
 */
async function settle(page: Page) {
  await page.evaluate(() => new Promise(done => requestAnimationFrame(() => requestAnimationFrame(() => done(null)))));
}

/**
 * Read every figure the dashboard on screen shows. The structure follows
 * server/elm/src/Pages/Dashboard/View.elm.
 */
export async function readDashboard(page: Page): Promise<Shown> {
  return page.evaluate(() => {
    const text = (node: Node | null | undefined) => (node?.textContent ?? '').trim();
    const root = document.querySelector('.ehs-dashboard__page');
    if (!root) {
      throw new Error('No dashboard on the page');
    }

    // The tile row follows the filter row: a label, then the value.
    const tiles: Record<string, string> = {};
    const tileRow = root.querySelector('.ehs-dashboard__filters')?.nextElementSibling;
    Array.from(tileRow?.children ?? []).forEach(tile => {
      tiles[text(tile.children[0])] = text(tile.children[1]?.firstChild);
    });

    const blocks: Shown['blocks'] = {};
    root.querySelectorAll('button[id^="kpi-block-"]').forEach(block => {
      const value = block.querySelector('span.text-3xl');
      // The change shows under the value, only when there is one.
      const trend = value?.nextElementSibling ?? null;
      const glyph = text(trend?.querySelector('[aria-hidden="true"]'));
      const references = Array.from(block.querySelectorAll('div.justify-center > div'));
      const average = references.find(reference => text(reference.children[1]) === 'Int. Site Average');
      blocks[block.id.replace('kpi-block-', '')] = {
        value: text(value),
        change: trend
          ? {
            direction: glyph === '▲' ? 'up' : glyph === '▼' ? 'down' : 'none',
            display: text(trend.querySelector('span.italic')),
          }
          : null,
        average: average ? text(average.children[0]) : null,
      };
    });

    const coverage: Record<string, string> = {};
    root.querySelectorAll('[role="img"][aria-label*="Coverage: "]').forEach(bar => {
      const label = bar.getAttribute('aria-label') ?? '';
      const at = label.lastIndexOf(': ');
      if (at > 0) {
        coverage[label.slice(0, at)] = label.slice(at + 2);
      }
    });

    const alertsHeading = Array.from(root.querySelectorAll('h2')).find(heading => text(heading) === 'Critical Alerts');
    const alertsBody = alertsHeading?.nextElementSibling;
    const items = Array.from(alertsBody?.querySelectorAll('li') ?? []).map(item => text(item));
    const alerts = items.length ? items : [text(alertsBody)];

    return {
      banner: text(root.querySelector('h1')?.nextElementSibling),
      tiles,
      blocks,
      coverage,
      alerts,
    };
  });
}

/**
 * Open a block's drill down and read its table: year => month rows, each
 * with the year's three cells (performance, target, then average or delta).
 */
export async function readDrillDown(page: Page, blockId: string): Promise<Record<string, string[][]>> {
  await page.locator(`#kpi-block-${blockId}`).click();
  const dialog = page.locator('#dashboard-drill-down');
  await dialog.waitFor();
  const table = await dialog.evaluate(element => {
    const text = (node: Element) => (node.textContent ?? '').trim();
    const years = Array.from(element.querySelectorAll('thead tr:first-child th')).slice(1).map(text);
    const rows = Array.from(element.querySelectorAll('tbody tr')).map(row => Array.from(row.querySelectorAll('td')).map(text));
    const byYear: Record<string, string[][]> = {};
    years.forEach((year, index) => {
      byYear[year] = rows.map(cells => cells.slice(3 * index, 3 * index + 3));
    });
    return byYear;
  });
  await dialog.getByRole('button', { name: 'Return' }).click();
  await dialog.waitFor({ state: 'detached' });
  return table;
}
