import { expect, Page, test } from '@playwright/test';
import { setupDevice } from './helpers/auth';
import { clickSubTaskTab, fillMeasurement, reloadAndSignIn, saveSubTask, syncAndWait } from './helpers/common';
import { installCursorScript } from './helpers/cursor';
import { resetDevice } from './helpers/device';
import { readFeatureFlag, setFeatureFlag } from './helpers/features';
import { closeReport, openReport } from './helpers/progress-report';
import {
  addEarlierVisit,
  backdateStandardPediatricVisit,
  completeDangerSigns,
  completeECD,
  completeImmunisation,
  completeNextSteps,
  completeNutritionAssessment,
  createChildAndStartWellChildEncounter,
  earlierVisitCells,
  earlierVisitRows,
  earlierVisitsSection,
  earlierVisitsTask,
  EarlierVisit,
  endWellChildEncounter,
  fillEarlierVisitValue,
  leaveActivity,
  openEarlierVisitsTask,
  openListedEarlierVisitForm,
  openNewEarlierVisitForm,
  openNutritionAssessment,
  openStandardPediatricVisit,
  pickEarlierVisitDate,
  pressEarlierVisitButton,
  queryEarlierVisits,
  queryWellChildNodes,
  removeListedEarlierVisit,
} from './helpers/well-child';

const HEALTH_CENTER = 'Nyange Health Center';
const TEN_WEEKS = 70;

/**
 * Run the tests of a describe block with Healthy Start on or off, and put the
 * flag back after them. The device reads the flag when it pairs.
 */
function useHealthyStart(value: '0' | '1') {
  // Undefined until the flag has been read, so a failed read restores nothing.
  let saved: string | null | undefined;

  test.beforeAll(() => {
    saved = readFeatureFlag('healthy_start');
    setFeatureFlag('healthy_start', value);
  });

  test.afterAll(() => {
    if (saved !== undefined) {
      setFeatureFlag('healthy_start', saved);
    }
  });

  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', HEALTH_CENTER);
  });
}

/** The day a child of ten weeks reached the given age. */
function atAgeInDays(age: number): Date {
  const date = new Date();
  date.setDate(date.getDate() - TEN_WEEKS + age);
  return date;
}

/** The text the backend stores for a visit. */
function storedValue(visit: EarlierVisit): string {
  return [
    visit.date.toISOString().slice(0, 10),
    visit.weight ?? '',
    visit.height ?? '',
    visit.headCircumference ?? '',
  ].join('[&]');
}

async function expectListed(page: Page, visits: EarlierVisit[]) {
  const rows = earlierVisitRows(page);
  await expect(rows).toHaveCount(visits.length, { timeout: 15000 });
  await expect(earlierVisitsSection(page).locator('.earlier-visits-headers .cell')).toHaveText(
    visits.length ? ['Date', 'Weight', 'Length', 'Head Circumference'] : [],
  );
  for (const [index, visit] of visits.entries()) {
    await expect(rows.nth(index).locator('.cell')).toHaveText(earlierVisitCells(visit), {
      timeout: 15000,
    });
  }
}

/**
 * In the calendar of the open form, no day after the selected one can be picked.
 * The month of the selected day is shown with at least five days after it.
 */
async function expectNoLaterDateOffered(page: Page) {
  await earlierVisitsSection(page).locator('.form-input.date').click();
  const calendar = page.locator('.ui.active.modal.calendar-popup');
  await expect(calendar.locator('td.date-selector--selected')).toHaveCount(1);
  const classes = await calendar.locator('td').evaluateAll((days) => days.map((day) => day.className));
  const later = classes.slice(classes.indexOf('date-selector--selected') + 1);
  expect(later.length).toBeGreaterThanOrEqual(5);
  expect(new Set(later)).toEqual(new Set(['date-selector--disabled']));
  await calendar.locator('div.ui.button').click();
  await calendar.waitFor({ state: 'hidden', timeout: 5000 });
}

test.describe('Nurse: Well Child earlier visits, with Healthy Start', () => {
  test.describe.configure({ timeout: 900000 });

  useHealthyStart('1');

  // Scenario: a child of ten weeks, seen four times elsewhere, at the ages the
  // issue gives: within 72 hours, at 1 week, 2 weeks and 6 weeks.
  // Conditions: the visits are typed out of order; the second has a weight only.
  // Backend: one well_child_earlier_visits node, on this encounter.
  test('four earlier visits are listed, corrected, synced to a second device and shown on the progress report', async ({
    browser,
    page,
  }) => {
    const within72Hours = { date: atAgeInDays(2), weight: '3.1', height: '49', headCircumference: '34.5' };
    const oneWeek: EarlierVisit = { date: atAgeInDays(7), weight: '3.2' };
    const twoWeeks = { date: atAgeInDays(14), weight: '3.6', height: '51' };
    const sixWeeks = { date: atAgeInDays(42), weight: '4.6', height: '54.5', headCircumference: '37' };

    const { fullName } = await createChildAndStartWellChildEncounter(page, { ageDays: TEN_WEEKS });
    await openNutritionAssessment(page);
    const tasks = page.locator('#tasks-bar .link-section');
    await expect(tasks).toHaveText([
      'Length',
      'Head Circumference',
      'Nutrition',
      'Weight',
      'Earlier Visits',
    ]);
    await expect(tasks.first()).toHaveClass(/active/);

    const previousValue = page.locator('div.page-activity.well-child .previous-value');
    await expect(previousValue).toContainText('No previous measurement on record');
    await expect(earlierVisitsSection(page)).toHaveCount(0);

    await openEarlierVisitsTask(page);
    await expect(previousValue).toHaveCount(0);
    await addEarlierVisit(page, sixWeeks);
    await expectListed(page, [sixWeeks]);
    await addEarlierVisit(page, within72Hours);
    await expectListed(page, [within72Hours, sixWeeks]);
    await addEarlierVisit(page, twoWeeks);
    await expectListed(page, [within72Hours, twoWeeks, sixWeeks]);
    await addEarlierVisit(page, oneWeek);
    await expectListed(page, [within72Hours, oneWeek, twoWeeks, sixWeeks]);

    // The last length is the one of 6 weeks.
    await clickSubTaskTab(page, 'height');
    await expect(previousValue).toHaveText('Previous measurement: 54.5 cm');
    await expect(earlierVisitsTask(page)).toHaveClass(/completed/);
    await openEarlierVisitsTask(page);

    // A second visit on the date of another is refused, and the form stays.
    await openNewEarlierVisitForm(page);
    await pickEarlierVisitDate(page, twoWeeks.date);
    await fillEarlierVisitValue(page, 'weight', '3.9');
    await pressEarlierVisitButton(page, 'Save');
    await expect(earlierVisitsSection(page).locator('.error')).toHaveText([
      'Another earlier visit already has this date.',
    ]);
    await pressEarlierVisitButton(page, 'Cancel');
    await expectListed(page, [within72Hours, oneWeek, twoWeeks, sixWeeks]);

    // Correcting one visit leaves the others as they were.
    const corrected = { ...oneWeek, weight: '3.3' };
    const visits = [within72Hours, corrected, twoWeeks, sixWeeks];
    await openListedEarlierVisitForm(page, 1);
    await fillEarlierVisitValue(page, 'weight', corrected.weight);
    await pressEarlierVisitButton(page, 'Save');
    await expectListed(page, visits);

    // Today's length is recorded as its own measurement.
    await clickSubTaskTab(page, 'height');
    await fillMeasurement(page, 'height', '58');
    await saveSubTask(page);
    await leaveActivity(page);

    // Hollow points: 4 weights, 3 lengths, 2 head circumferences, and 3 visits
    // with both a weight and a length.
    const report = await openReport(page, 'well-child');
    await expect(report.locator('.growth-legend')).toHaveText('Recorded outside E-Heza');
    await expect(report.locator('svg.z-score circle.hollow-point')).toHaveCount(4 + 3 + 2 + 3);
    await closeReport(page, 'well-child');

    await syncAndWait(page);

    const expectedValues = visits.map(storedValue);
    const { encounters, records } = queryEarlierVisits(fullName, expectedValues);
    expect(encounters, 'the child should have one encounter').toHaveLength(1);
    expect(records, 'one record should hold all visits, on that encounter').toEqual([
      { encounter: encounters[0], dateMeasured: expect.any(String), values: expectedValues },
    ]);
    expect(
      queryWellChildNodes(fullName, ['well_child_height'])['well_child_height'],
      "today's length should exist",
    ).toBe(true);

    // A second device, with a pairing code of its own, shows the same list.
    const secondPairingCode = '88888888';
    resetDevice(secondPairingCode);
    const secondContext = await browser.newContext();
    try {
      const secondPage = await secondContext.newPage();
      await setupDevice(secondPage, '1234', HEALTH_CENTER, HEALTH_CENTER, secondPairingCode);
      await openStandardPediatricVisit(secondPage, fullName);
      await openNutritionAssessment(secondPage);
      await openEarlierVisitsTask(secondPage);
      await expectListed(secondPage, visits);
    } finally {
      await secondContext.close();
    }
  });

  // Scenario: two earlier visits entered at the first Standard Pediatric Visit,
  // which is then moved to a day between them. Another one follows it today.
  // Conditions: at the later visit both are listed. An earlier visit has to be
  // before the first Standard Pediatric Visit, so the second one is refused as
  // it is, and the calendar ends the day before.
  // Backend: the same record holds the changes, and it still belongs to the
  // first encounter and to the day of that encounter.
  test('at a later Standard Pediatric Visit, earlier visits are corrected and added with dates before the first one', async ({
    page,
  }) => {
    const twoWeeks = { date: atAgeInDays(14), weight: '3.6', height: '51' };
    const sixtyDays = { date: atAgeInDays(60), weight: '5.1' };

    const { fullName } = await createChildAndStartWellChildEncounter(page, { ageDays: TEN_WEEKS });
    await openNutritionAssessment(page);
    await openEarlierVisitsTask(page);
    await addEarlierVisit(page, twoWeeks);
    await expectListed(page, [twoWeeks]);
    await addEarlierVisit(page, sixtyDays);
    await expectListed(page, [twoWeeks, sixtyDays]);
    await syncAndWait(page);
    const entered = [twoWeeks, sixtyDays].map(storedValue);
    expect(queryEarlierVisits(fullName, entered).records).toHaveLength(1);

    backdateStandardPediatricVisit(fullName, 14);
    const first = queryEarlierVisits(fullName, entered);
    expect(first.encounters).toHaveLength(1);
    expect(first.records[0].dateMeasured).not.toBe(new Date().toISOString().slice(0, 10));
    await syncAndWait(page);
    // Reload so the app reads the backdated encounter. A reload reopens the
    // current page, so go to the dashboard first.
    await page.goto('/');
    await reloadAndSignIn(page, '1234', HEALTH_CENTER);

    await openStandardPediatricVisit(page, fullName);
    await openNutritionAssessment(page);
    await openEarlierVisitsTask(page);
    await expectListed(page, [twoWeeks, sixtyDays]);

    // Another value of the first one is corrected.
    const correctedWeight = { ...twoWeeks, weight: '3.8' };
    await openListedEarlierVisitForm(page, 0);
    await fillEarlierVisitValue(page, 'weight', correctedWeight.weight);
    await pressEarlierVisitButton(page, 'Save');
    await expectListed(page, [correctedWeight, sixtyDays]);

    // The second one is refused until it has a date before the first visit.
    const dayBeforeFirstVisit = new Date(first.records[0].dateMeasured);
    dayBeforeFirstVisit.setUTCDate(dayBeforeFirstVisit.getUTCDate() - 1);
    const correctedDate = { ...sixtyDays, date: dayBeforeFirstVisit };
    await openListedEarlierVisitForm(page, 1);
    await pressEarlierVisitButton(page, 'Save');
    await expect(earlierVisitsSection(page).locator('.error')).toHaveText(
      'The visit must have been before the first Standard Pediatric Visit.',
    );
    await pickEarlierVisitDate(page, correctedDate.date);
    await expectNoLaterDateOffered(page);
    await pressEarlierVisitButton(page, 'Save');
    await expectListed(page, [correctedWeight, correctedDate]);

    const thirtyDays = { date: atAgeInDays(30), weight: '4.2', height: '53' };
    await addEarlierVisit(page, thirtyDays);
    await expectListed(page, [correctedWeight, thirtyDays, correctedDate]);
    await syncAndWait(page);

    const expectedValues = [correctedWeight, thirtyDays, correctedDate].map(storedValue);
    const { encounters, records } = queryEarlierVisits(fullName, expectedValues);
    expect(encounters, 'the child should have a second encounter').toHaveLength(2);
    expect(records, 'the record should keep its encounter and date').toEqual([
      { ...first.records[0], values: expectedValues },
    ]);
  });

  // Scenario: two earlier visits are entered and synced, then both removed.
  // Conditions: the first removal is cancelled once before it is confirmed. The
  // second device downloads the visits before they are removed.
  // Backend: the record stays, with no visits in it.
  test('earlier visits are removed, down to the last one, on a second device as well', async ({
    browser,
    page,
  }) => {
    const oneWeek = { date: atAgeInDays(7), weight: '3.2', height: '50' };
    const twoWeeks = { date: atAgeInDays(14), weight: '3.6', height: '51' };

    const { fullName } = await createChildAndStartWellChildEncounter(page, { ageDays: TEN_WEEKS });
    await openNutritionAssessment(page);
    await openEarlierVisitsTask(page);
    await addEarlierVisit(page, oneWeek);
    await expectListed(page, [oneWeek]);
    await addEarlierVisit(page, twoWeeks);
    await expectListed(page, [oneWeek, twoWeeks]);
    await syncAndWait(page);
    const entered = [oneWeek, twoWeeks].map(storedValue);
    const { encounters, records } = queryEarlierVisits(fullName, entered);
    expect(records.map((record) => record.values)).toEqual([entered]);

    const secondPairingCode = '88888888';
    resetDevice(secondPairingCode);
    const secondContext = await browser.newContext();
    try {
      const secondPage = await secondContext.newPage();
      await setupDevice(secondPage, '1234', HEALTH_CENTER, HEALTH_CENTER, secondPairingCode);
      await openStandardPediatricVisit(secondPage, fullName);
      await openNutritionAssessment(secondPage);
      await openEarlierVisitsTask(secondPage);
      await expectListed(secondPage, [oneWeek, twoWeeks]);

      await openEarlierVisitsTask(page);
      await removeListedEarlierVisit(page, 1, twoWeeks, 'Cancel');
      await expectListed(page, [oneWeek, twoWeeks]);
      await removeListedEarlierVisit(page, 1, twoWeeks, 'Continue');
      await expectListed(page, [oneWeek]);
      await clickSubTaskTab(page, 'height');
      const previousValue = page.locator('div.page-activity.well-child .previous-value');
      await expect(previousValue).toHaveText('Previous measurement: 50 cm');

      await openEarlierVisitsTask(page);
      await removeListedEarlierVisit(page, 0, oneWeek, 'Continue');
      await expectListed(page, []);
      await clickSubTaskTab(page, 'height');
      await expect(previousValue).toContainText('No previous measurement on record');
      await expect(earlierVisitsTask(page)).not.toHaveClass(/completed/);

      await syncAndWait(page);
      expect(queryEarlierVisits(fullName, []), 'the record should stay, emptied').toEqual({
        encounters,
        records: [{ ...records[0], values: [] }],
      });

      // The removal reaches the second device with one of its next syncs.
      await expect(async () => {
        await secondPage.goto('/');
        await reloadAndSignIn(secondPage, '1234', HEALTH_CENTER);
        await openStandardPediatricVisit(secondPage, fullName);
        await openNutritionAssessment(secondPage);
        await openEarlierVisitsTask(secondPage);
        await expectListed(secondPage, []);
      }).toPass({ timeout: 180000 });
    } finally {
      await secondContext.close();
    }
  });

  // Scenario: a child of ten weeks whose nurse enters no earlier visit.
  // Conditions: the task is offered, and left alone.
  // Backend: no well_child_earlier_visits node.
  test('the visit can be ended with no earlier visits entered', async ({ page }) => {
    const { fullName } = await createChildAndStartWellChildEncounter(page, { ageDays: TEN_WEEKS });

    await openNutritionAssessment(page);
    await expect(earlierVisitsTask(page)).toHaveText('Earlier Visits');
    await expect(earlierVisitsTask(page)).not.toHaveClass(/completed/);
    await leaveActivity(page);

    await completeDangerSigns(page);
    await completeNutritionAssessment(page, {
      height: '58',
      headCircumference: '39',
      weight: '5.5',
      nutritionSigns: [],
    });
    await completeECD(page);
    await completeImmunisation(page, { isChw: false });
    await completeNextSteps(page, {
      hasContributingFactors: false,
      hasHealthEducation: false,
      hasSendToHC: false,
      hasFollowUp: false,
    });

    const report = await openReport(page, 'well-child');
    await expect(report.locator('.pane.growth svg.z-score').first()).toBeVisible();
    await expect(report.locator('.growth-legend')).toHaveCount(0);
    await closeReport(page, 'well-child');

    await endWellChildEncounter(page);
    await syncAndWait(page);

    const nodes = queryWellChildNodes(fullName, ['well_child_weight', 'well_child_next_visit']);
    expect(nodes['well_child_weight'], 'well_child_weight should exist').toBe(true);
    expect(nodes['well_child_next_visit'], 'well_child_next_visit should exist').toBe(true);
    expect(nodes['well_child_earlier_visits'], 'well_child_earlier_visits should not exist').toBe(false);
  });
});

test.describe('Nurse: Well Child earlier visits, without Healthy Start', () => {
  test.describe.configure({ timeout: 600000 });

  useHealthyStart('0');

  // Scenario: the same child of ten weeks, on a site without Healthy Start.
  // Conditions: Nutrition Assessment shows its tasks, and no earlier visits.
  test('Nutrition Assessment has no earlier visits task', async ({ page }) => {
    await createChildAndStartWellChildEncounter(page, { ageDays: TEN_WEEKS });
    await openNutritionAssessment(page);

    await expect(page.locator('.form-input.measurement.height')).toBeVisible();
    await expect(earlierVisitsTask(page)).toHaveCount(0);
    await expect(earlierVisitsSection(page)).toHaveCount(0);
  });
});
