import { execSync } from 'child_process';

import { Page, expect } from '@playwright/test';
import { click } from './auth';
import { drushEnv } from './device';
import {
  WAIT,
  answerYesNo,
  backdateEncounter,
  clickSubTaskTab,
  expectMeasurementsOutOfRangeRefused,
  fillMeasurement,
  findPersonNid,
  formInput,
  openActivity as openActivityBase,
  queryMeasurementNodes,
  saveActivity,
  saveSubTask,
  selectByLabel,
  selectCheckbox,
  selectCheckboxInForm,
  setDate,
} from './common';

// ---------------------------------------------------------------------------
// Private form helpers
// ---------------------------------------------------------------------------

async function dismissPopup(page: Page) {
  // Nutrition assessment diagnosis popup.
  const diagnosisPopup = page.locator('div.ui.active.modal.diagnosis-popup');
  if (await diagnosisPopup.isVisible({ timeout: 2000 }).catch(() => false)) {
    const btn = diagnosisPopup.locator('button.ui.primary.fluid.button');
    await btn.waitFor({ timeout: 3000 }).catch(() => {});
    if (await btn.isVisible().catch(() => false)) {
      await btn.click({ force: true });
      await page.waitForTimeout(WAIT.sectionTransition);
      // Verify popup is gone.
      await diagnosisPopup.waitFor({ state: 'hidden', timeout: 5000 }).catch(() => {});
      return;
    }
  }
  // Danger signs popup on encounter page.
  const dangerSignsPopup = page.locator('div.ui.active.modal.danger-signs-popup');
  if (await dangerSignsPopup.isVisible({ timeout: 1000 }).catch(() => false)) {
    // Click "Cancel" to dismiss without triggering Acute Illness encounter.
    const cancelBtn = dangerSignsPopup.locator('button.ui.fluid.button', { hasText: 'Cancel' });
    if (await cancelBtn.isVisible({ timeout: 500 }).catch(() => false)) {
      await click(cancelBtn, page);
      await page.waitForTimeout(WAIT.elmRerender);
      return;
    }
    // ECD popup only has "Continue".
    const continueBtn = dangerSignsPopup.locator('button.ui.fluid.button', { hasText: 'Continue' });
    if (await continueBtn.isVisible({ timeout: 500 }).catch(() => false)) {
      await click(continueBtn, page);
      await page.waitForTimeout(WAIT.elmRerender);
      return;
    }
  }
  // Head circumference popup (macro/microcephaly).
  const hcPopup = page.locator('div.ui.active.modal.danger-signs-popup button', { hasText: 'Continue' });
  if (await hcPopup.isVisible({ timeout: 1000 }).catch(() => false)) {
    await click(hcPopup, page);
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/**
 * Open an activity, dismissing any popup first.
 * Well-child may show diagnosis or danger signs popups after activities.
 */
async function openActivity(page: Page, activityIcon: string) {
  await dismissPopup(page);
  await openActivityBase(page, 'well-child', activityIcon);
}

// ---------------------------------------------------------------------------
// Participant registration
// ---------------------------------------------------------------------------

export async function createChildAndStartWellChildEncounter(
  page: Page,
  options?: {
    /** Age in days, for a child too young to describe in months. */
    ageDays?: number;
    ageMonths?: number;
    firstName?: string;
    isChw?: boolean;
    isFemale?: boolean;
  },
) {
  const ageMonths = options?.ageMonths ?? 24;
  const firstName = options?.firstName ?? `TestChild${Date.now()}`;
  const secondName = 'E2ETest';
  const isChw = options?.isChw ?? false;
  const isFemale = options?.isFemale ?? false;

  // Navigate: Dashboard → Clinical
  await click(page.locator('.icon-task-clinical'), page);
  await page.locator('div.page-clinical').waitFor({ timeout: 10000 });

  // Clinical → Individual Encounter
  await click(page.locator('button.individual-assessment'), page);
  await page.locator('div.page-encounter-types').waitFor({ timeout: 10000 });

  // Individual Encounter → Well Child
  const encounterTypeText = isChw ? 'Well Child Visit' : 'Standard Pediatric Visit';
  await click(
    page.locator('button.encounter-type', { hasText: encounterTypeText }),
    page,
  );
  await page.locator('div.page-participants').waitFor({ timeout: 10000 });

  // Click "Register a new participant"
  await click(
    page.locator('button.ui.primary.button.fluid', {
      hasText: 'Register a new participant',
    }),
    page,
  );
  await page
    .locator('.ui.grid .column', { hasText: 'First Name:' })
    .waitFor({ timeout: 10000 });

  // Fill the registration form.
  await formInput(page, 'First Name:').fill(firstName);
  await formInput(page, 'Second Name:').fill(secondName);

  // Set date of birth.
  const dob = new Date();
  if (options?.ageDays === undefined) {
    dob.setMonth(dob.getMonth() - ageMonths);
  } else {
    dob.setDate(dob.getDate() - options.ageDays);
  }
  await setDate(page, dob, '.date-input');

  // Select gender.
  const genderRadios = page
    .locator('.ui.grid')
    .filter({ hasText: 'Gender:' })
    .locator('input[type="radio"]');
  if (isFemale) {
    await genderRadios.last().check();
  } else {
    await genderRadios.first().check();
  }

  // Wait for form to re-render after DOB (fields change based on age).
  await page.waitForTimeout(WAIT.sectionTransition);

  // Fill all visible required fields — older children (> 12yr) show both
  // child fields (Mode of delivery) and adult fields (Education, Marital Status).
  const modeOfDelivery = page.locator('.ui.grid').filter({ hasText: 'Mode of delivery:' });
  if (await modeOfDelivery.isVisible({ timeout: 500 }).catch(() => false)) {
    await selectByLabel(page, 'Mode of delivery:', 1);
  }
  const educationField = page.locator('.ui.grid').filter({ hasText: 'Level of Education:' });
  if (await educationField.isVisible({ timeout: 500 }).catch(() => false)) {
    await educationField.scrollIntoViewIfNeeded();
    await page.waitForTimeout(WAIT.formInteraction);
    await selectByLabel(page, 'Level of Education:', 1);
    await selectByLabel(page, 'Marital Status:', 1);
  }

  if (!isChw) {
    // Nurse: fill address (cascading dropdowns) and health center.
    await selectByLabel(page, 'Province:', 1);
    await page.waitForTimeout(WAIT.elmRerender);
    await selectByLabel(page, 'District:', 1);
    await page.waitForTimeout(WAIT.elmRerender);
    await selectByLabel(page, 'Sector:', 1);
    await page.waitForTimeout(WAIT.elmRerender);
    await selectByLabel(page, 'Cell:', 1);
    await page.waitForTimeout(WAIT.elmRerender);
    await selectByLabel(page, 'Village:', 1);

    const hcSelect = page
      .locator('.ui.grid')
      .filter({ hasText: 'Health Center:' })
      .locator('select');
    await hcSelect.selectOption({ label: 'Nyange Health Center' });
  }

  // Submit the form.
  await click(page.locator('button[type="submit"]'), page);

  // Wait for the participant page.
  await page
    .locator('div.page-participant.individual.well-child')
    .waitFor({ timeout: 30000 });

  // Click the encounter button to start.
  const encounterBtnText = isChw ? 'Well Child Visit' : 'Standard Pediatric Visit Encounter';
  await click(
    page.locator('div.ui.primary.button', { hasText: encounterBtnText }),
    page,
  );
  await page
    .locator('div.page-encounter.well-child')
    .waitFor({ timeout: 30000 });
  await page.waitForTimeout(WAIT.sectionTransition);

  return { firstName, secondName, fullName: `${secondName} ${firstName}` };
}

// ---------------------------------------------------------------------------
// Danger Signs activity
// ---------------------------------------------------------------------------

export async function completeDangerSigns(
  page: Page,
  options?: {
    symptoms?: string[];
    respiratoryRate?: string;
    bodyTemp?: string;
    /** When true, click the RR "Unable to take measurement" checkbox instead of filling. */
    respiratoryRateNotTaken?: boolean;
    /** When true, click the BT "Unable to take measurement" checkbox instead of filling. */
    bodyTemperatureNotTaken?: boolean;
    /** When true, after switching to the Vitals tab, asserts that no
     *  ".ui.checkbox.activity" elements appear in the Vitals form section
     *  (negative gate — used by nurse / non-CHW tests). */
    expectNoSkipCheckboxes?: boolean;
  },
) {
  const symptoms = options?.symptoms ?? [];
  const respiratoryRate = options?.respiratoryRate ?? '20';
  const bodyTemp = options?.bodyTemp ?? '36.5';
  const respiratoryRateNotTaken = options?.respiratoryRateNotTaken ?? false;
  const bodyTemperatureNotTaken = options?.bodyTemperatureNotTaken ?? false;
  const expectNoSkipCheckboxes = options?.expectNoSkipCheckboxes ?? false;

  await openActivity(page, 'danger-signs');

  // --- SymptomsReview tab ---
  await clickSubTaskTab(page, 'symptoms');
  if (symptoms.length === 0) {
    await selectCheckbox(page, 'None of these');
  } else {
    for (const symptom of symptoms) {
      await selectCheckbox(page, symptom);
    }
  }
  await saveSubTask(page);

  // --- Vitals tab ---
  await clickSubTaskTab(page, 'vitals');

  const vitalsForm = page.locator('.ui.form.vitals');
  await vitalsForm.waitFor({ timeout: 5000 });

  if (expectNoSkipCheckboxes) {
    // Negative gate: in non-CHW Well Child Vitals, no skip checkboxes render.
    const skipCheckboxCount = await vitalsForm.locator('.ui.checkbox.activity').count();
    if (skipCheckboxCount !== 0) {
      throw new Error(
        `expectNoSkipCheckboxes: expected 0 ".ui.checkbox.activity" inside ".ui.form.vitals", found ${skipCheckboxCount}`,
      );
    }
  }

  // The two skip checkboxes are siblings inside .ui.form.vitals and render
  // only when allowSkipping is on (CHW Well Child). In DOM order:
  //   index 0 = Respiratory Rate, index 1 = Body Temperature.
  const skipCheckboxes = vitalsForm.locator('.ui.checkbox.activity');

  if (respiratoryRateNotTaken) {
    // Click the outer div: onClick is on .ui.checkbox.activity, not the label.
    await click(skipCheckboxes.nth(0), page);
    await page.waitForTimeout(WAIT.formInteraction);
  } else {
    await fillMeasurement(page, 'respiratory-rate', respiratoryRate);
  }

  if (bodyTemperatureNotTaken) {
    await click(skipCheckboxes.nth(1), page);
    await page.waitForTimeout(WAIT.formInteraction);
  } else {
    await fillMeasurement(page, 'body-temperature', bodyTemp);
  }

  await saveSubTask(page);

  // Wait for return to encounter page.
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Nutrition Assessment activity
// ---------------------------------------------------------------------------

export async function completeNutritionAssessment(
  page: Page,
  options?: {
    height?: string;
    headCircumference?: string;
    muac?: string;
    nutritionSigns?: string[];
    weight?: string;
    // Type a wrong value into each measurement first, and check the nurse is
    // told the range and kept on the form, before entering the right one.
    checkRanges?: boolean;
    // Save the height as one that could not be taken first, and check that
    // goes through, before going back and recording it. CHW only: the
    // checkbox is not drawn for a nurse.
    heightNotTakenFirst?: boolean;
    // Save the head circumference as not taken first, and check that goes
    // through, before going back and recording it.
    headCircumferenceNotTakenFirst?: boolean;
  },
) {
  const nutritionSigns = options?.nutritionSigns ?? [];

  // Wrong in a way the nurse could type: a height in millimetres, a MUAC in
  // millimetres where centimetres are asked for, a weight in the wrong place.
  const enter = async (id: string, good: string, bad: string, otherClasses: string[]) => {
    if (options?.checkRanges) {
      await expectMeasurementsOutOfRangeRefused(
        page,
        `.form-input.measurement.${id}`,
        [{ inputId: id, popupClass: `${id}-out-of-range`, bad, good }],
        otherClasses,
      );
    } else {
      await fillMeasurement(page, id, good);
    }
  };

  await openActivity(page, 'nutrition-assessment');

  // --- Height tab (if visible) ---
  const heightTab = page.locator('.link-section:has(.icon-activity-task.icon-height)');
  if (options?.height && await heightTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'height');

    if (options?.heightNotTakenFirst) {
      const notTaken = page.locator('div.ui.checkbox.activity', {
        hasText: 'Unable to take measurement',
      });
      await click(notTaken, page);
      await page.waitForTimeout(WAIT.formInteraction);

      // Nothing is recorded, so there is nothing to be out of range: the
      // button answers, and no warning comes up.
      const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
      await expect(saveBtn).toHaveClass(/active/);
      await click(saveBtn, page);
      await page.waitForTimeout(WAIT.sectionTransition);
      await expect(page.locator('div.ui.active.modal.measurement-out-of-range')).toHaveCount(0);

      // Back to the height, this time recording one.
      await clickSubTaskTab(page, 'height');
      await click(notTaken, page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    await enter('height', options.height, '1050', ['muac-out-of-range', 'weight-out-of-range']);
    await saveSubTask(page);
  }

  // --- Head Circumference tab (if visible) ---
  const hcTab = page.locator('.link-section:has(.icon-activity-task.icon-head-circumference)');
  if (options?.headCircumference && await hcTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'head-circumference');

    if (options?.headCircumferenceNotTakenFirst) {
      const notTaken = page.locator('div.ui.checkbox.activity', {
        hasText: 'head circumference was not taken today',
      });
      await click(notTaken, page);
      await page.waitForTimeout(WAIT.formInteraction);

      // Not taken is stored as 0 cm, which is not out of range: the save goes
      // through, and no warning comes up.
      const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
      await expect(saveBtn).toHaveClass(/active/);
      await click(saveBtn, page);
      await page.waitForTimeout(WAIT.sectionTransition);
      await expect(page.locator('div.ui.active.modal.measurement-out-of-range')).toHaveCount(0);

      // Back to the head circumference, this time recording one.
      await clickSubTaskTab(page, 'head-circumference');
      await click(notTaken, page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // The wrong value is a 0 typed in place of ticking "not taken".
    await enter('head-circumference', options.headCircumference, '0', [
      'height-out-of-range',
      'muac-out-of-range',
      'weight-out-of-range',
    ]);
    await saveSubTask(page);

    // Handle macro/microcephaly popup.
    await dismissPopup(page);
  }

  // --- MUAC tab (if visible) ---
  const muacTab = page.locator('.link-section:has(.icon-activity-task.icon-muac)');
  if (options?.muac && await muacTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'muac');
    await enter('muac', options.muac, '125', ['height-out-of-range', 'weight-out-of-range']);
    await saveSubTask(page);
  }

  // --- Nutrition tab ---
  const nutritionTab = page.locator('.link-section:has(.icon-activity-task.icon-nutrition)');
  if (await nutritionTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'nutrition');
    if (nutritionSigns.length === 0) {
      await selectCheckbox(page, 'None of These');
    } else {
      for (const sign of nutritionSigns) {
        await selectCheckbox(page, sign);
      }
    }
    await saveSubTask(page);

    // Nutrition assessment may trigger a diagnosis popup.
    await dismissPopup(page);
  }

  // --- Weight tab ---
  const weightTab = page.locator('.link-section:has(.icon-activity-task.icon-weight)');
  if (options?.weight && await weightTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'weight');
    await enter('weight', options.weight, '850', ['height-out-of-range', 'muac-out-of-range']);
    await saveSubTask(page);
  }

  // Wait for return to encounter page (or NextSteps if diagnosis triggered).
  // The diagnosis popup may take a moment to appear after the last save.
  await page.waitForTimeout(WAIT.pageNavigation);
  await dismissPopup(page);
  await page.waitForTimeout(WAIT.elmRerender);
  // Double-check — the popup may appear after a re-render.
  await dismissPopup(page);
}

// ---------------------------------------------------------------------------
// Earlier visits, a task of Nutrition Assessment (Healthy Start, nurse only)
// ---------------------------------------------------------------------------

export interface EarlierVisit {
  date: Date;
  weight?: string;
  height?: string;
  headCircumference?: string;
}

const EARLIER_VISIT_FORM = '.ui.form.earlier-visit';

/** The Earlier Visits task, in the row of tasks. */
export function earlierVisitsTask(page: Page) {
  return page.locator('.link-section:has(.icon-activity-task.icon-history)');
}

/** Open the Earlier Visits task, unless Nutrition Assessment is on it already. */
export async function openEarlierVisitsTask(page: Page) {
  await clickSubTaskTab(page, 'history');
  await earlierVisitsSection(page).waitFor({ timeout: 5000 });
}

/** The box that lists the earlier visits, and holds their form while open. */
export function earlierVisitsSection(page: Page) {
  return page.locator('div.page-activity.well-child .earlier-visits');
}

/** The listed visits, one row each. */
export function earlierVisitRows(page: Page) {
  return earlierVisitsSection(page).locator('.earlier-visits-list .earlier-visit');
}

/** What the row of a visit shows, cell by cell. */
export function earlierVisitCells(visit: EarlierVisit): string[] {
  const [year, month, day] = visit.date.toISOString().slice(0, 10).split('-');
  const cell = (value: string | undefined, unit: string) => (value ? `${value} ${unit}` : '–');
  return [
    `${day}/${month}/${year}`,
    cell(visit.weight, 'kg'),
    cell(visit.height, 'cm'),
    cell(visit.headCircumference, 'cm'),
  ];
}

export async function openNutritionAssessment(page: Page) {
  await openActivity(page, 'nutrition-assessment');
}

/** Go back from the activity to the encounter it belongs to. */
export async function leaveActivity(page: Page) {
  await click(page.locator('div.page-activity.well-child .link-back .icon-back'), page);
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Open the form of a new visit. The button has no action while an earlier
 * save is running, so wait for it to be active.
 */
export async function openNewEarlierVisitForm(page: Page) {
  const addButton = earlierVisitsSection(page).locator('button.active', {
    hasText: 'Add an earlier visit',
  });
  await addButton.waitFor({ timeout: 10000 });
  await click(addButton, page);
  await page.locator(EARLIER_VISIT_FORM).waitFor({ timeout: 5000 });
}

/** Open the form of the visit listed at `index`, counting from 0. */
export async function openListedEarlierVisitForm(page: Page, index: number) {
  const editButton = earlierVisitRows(page).nth(index).locator('button.active', { hasText: 'Edit' });
  await editButton.waitFor({ timeout: 10000 });
  await click(editButton, page);
  await page.locator(EARLIER_VISIT_FORM).waitFor({ timeout: 5000 });
}

/**
 * Press Remove on the visit listed at `index`, counting from 0, and answer the
 * confirmation, which names the date of the visit.
 */
export async function removeListedEarlierVisit(
  page: Page,
  index: number,
  visit: EarlierVisit,
  answer: 'Cancel' | 'Continue',
) {
  const removeButton = earlierVisitRows(page)
    .nth(index)
    .locator('button.active', { hasText: 'Remove' });
  await removeButton.waitFor({ timeout: 10000 });
  await click(removeButton, page);

  const dialog = page.locator('div.ui.tiny.active.modal');
  await expect(dialog.locator('.content')).toHaveText(
    `The earlier visit of ${earlierVisitCells(visit)[0]} will be removed.`,
  );
  await click(dialog.locator('button', { hasText: answer }), page);
  await dialog.waitFor({ state: 'hidden', timeout: 5000 });
}

export async function pickEarlierVisitDate(page: Page, date: Date) {
  await setDate(page, date, `${EARLIER_VISIT_FORM} .form-input.date`);
}

/**
 * Fill one value of the form. Scoped to the form, since the inputs of the
 * tasks have the same classes.
 */
export async function fillEarlierVisitValue(
  page: Page,
  id: 'weight' | 'height' | 'head-circumference',
  value: string,
) {
  await page
    .locator(`${EARLIER_VISIT_FORM} .form-input.measurement.${id} input[type="number"]`)
    .fill(value);
}

/** Press one of the two buttons under the form. */
export async function pressEarlierVisitButton(page: Page, label: 'Cancel' | 'Save') {
  await click(
    earlierVisitsSection(page).locator('.actions.two button', { hasText: label }),
    page,
  );
}

export async function addEarlierVisit(page: Page, visit: EarlierVisit) {
  await openNewEarlierVisitForm(page);
  await pickEarlierVisitDate(page, visit.date);
  if (visit.weight) await fillEarlierVisitValue(page, 'weight', visit.weight);
  if (visit.height) await fillEarlierVisitValue(page, 'height', visit.height);
  if (visit.headCircumference) {
    await fillEarlierVisitValue(page, 'head-circumference', visit.headCircumference);
  }
  await pressEarlierVisitButton(page, 'Save');
  await page.locator(EARLIER_VISIT_FORM).waitFor({ state: 'hidden', timeout: 5000 });
}

/**
 * Go to the open Standard Pediatric Visit of a child registered on another
 * device: Dashboard → Clinical → Individual Encounter → search → encounter.
 */
export async function openStandardPediatricVisit(page: Page, fullName: string) {
  await click(page.locator('.icon-task-clinical'), page);
  await page.locator('div.page-clinical').waitFor({ timeout: 10000 });
  await click(page.locator('button.individual-assessment'), page);
  await page.locator('div.page-encounter-types').waitFor({ timeout: 10000 });
  await click(
    page.locator('button.encounter-type', { hasText: 'Standard Pediatric Visit' }),
    page,
  );
  await page.locator('div.page-participants').waitFor({ timeout: 10000 });

  const searchInput = page.getByPlaceholder('Enter participant name here');
  await searchInput.waitFor({ timeout: 5000 });
  await searchInput.fill(fullName);
  const child = page.locator('.item.participant-view', { hasText: fullName }).first();
  await child.waitFor({ timeout: 10000 });
  await click(child.locator('.action-icon.forward'), page);

  await page.locator('div.page-participant.individual.well-child').waitFor({ timeout: 15000 });
  await click(
    page.locator('div.ui.primary.button', { hasText: 'Standard Pediatric Visit Encounter' }),
    page,
  );
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 30000 });
  await page.waitForTimeout(WAIT.sectionTransition);
}

// ---------------------------------------------------------------------------
// ECD activity (PediatricCare nurse only)
// ---------------------------------------------------------------------------

export async function completeECD(page: Page) {
  await openActivity(page, 'ecd');

  // The ECD form shows boolean Yes/No questions for age-appropriate milestones.
  // Answer "Yes" to all by clicking each "Yes" label in the form.
  const ecdForm = page.locator('.ui.form.ecd');
  await ecdForm.waitFor({ timeout: 5000 });

  const boolInputs = ecdForm.locator('.form-input.yes-no');
  const count = await boolInputs.count();
  for (let i = 0; i < count; i++) {
    const yesLabel = boolInputs.nth(i).locator('label', { hasText: 'Yes' });
    if (await yesLabel.isVisible({ timeout: 500 }).catch(() => false)) {
      await click(yesLabel, page);
    }
  }

  await saveActivity(page, 'well-child');

  // May trigger ECD warning popup on encounter page.
  await dismissPopup(page);
}

// ---------------------------------------------------------------------------
// Medication activity (PediatricCare nurse only)
// ---------------------------------------------------------------------------

export async function completeMedication(page: Page) {
  await openActivity(page, 'medication');

  // Iterate through visible medication sub-task tabs.
  // Tab icons from Elm: albendazole, mebendezole, treatment-review (Vitamin A)
  const tabIcons = ['albendazole', 'mebendezole', 'treatment-review'];
  for (const icon of tabIcons) {
    const tab = page.locator(`.link-section:has(.icon-activity-task.icon-${icon})`);
    if (await tab.isVisible({ timeout: 2000 }).catch(() => false)) {
      await clickSubTaskTab(page, icon);

      // The medication form shows "Administered <medication>?" with Yes/No.
      // Click "Yes" for administered.
      const adminField = page.locator('.form-input.yes-no');
      if (await adminField.isVisible({ timeout: 2000 }).catch(() => false)) {
        await click(adminField.locator('label', { hasText: 'Yes' }).first(), page);
      }

      await saveSubTask(page);
    }
  }

  // Wait for return to encounter page.
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Immunisation activity
// ---------------------------------------------------------------------------

export async function completeImmunisation(
  page: Page,
  options?: { isChw?: boolean },
) {
  const isChw = options?.isChw ?? false;

  await openActivity(page, 'immunisation');

  // Get all visible vaccine tabs (non-Overview).
  const allTabs = page.locator('#tasks-bar .link-section');
  const tabCount = await allTabs.count();

  for (let i = 0; i < tabCount; i++) {
    const tab = allTabs.nth(i);
    const hasOverview = await tab.locator('.icon-vaccination-overview').count();
    if (hasOverview > 0) continue;

    // Check if this is a vaccine tab (has an icon-activity-task).
    const hasVaccineIcon = await tab.locator('.icon-activity-task').count();
    if (hasVaccineIcon === 0) continue;

    // Click the tab.
    await click(tab, page);
    await page.waitForTimeout(WAIT.elmRerender);

    // Wait for the vaccination form.
    await page.locator('.ui.form.vaccination').waitFor({ timeout: 5000 });

    // "Was this vaccine administered previously?" → No
    // This is the first bool input in the form.
    const boolInputs = page.locator('.ui.form.vaccination .form-input.yes-no');
    const firstBoolInput = boolInputs.first();
    await firstBoolInput.waitFor({ timeout: 3000 });
    await click(firstBoolInput.locator('label', { hasText: 'No' }), page);
    await page.waitForTimeout(WAIT.formInteraction);

    if (!isChw) {
      // Nurse: "Will receive vaccine today?" → Yes (second bool input).
      const secondBoolInput = boolInputs.nth(1);
      if (await secondBoolInput.isVisible({ timeout: 2000 }).catch(() => false)) {
        await click(secondBoolInput.locator('label', { hasText: 'Yes' }), page);
        await page.waitForTimeout(WAIT.formInteraction);
      }
    }

    // Save this vaccine tab.
    await saveSubTask(page);
  }

  // Click Overview tab and save to return to encounter page.
  const overviewTab = page.locator('.link-section:has(.icon-vaccination-overview)');
  if (await overviewTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await click(overviewTab, page);
    await page.waitForTimeout(WAIT.elmRerender);

    // Overview save returns to encounter page.
    const saveBtn = page.locator('.actions button.ui.fluid.primary.button.active');
    if (await saveBtn.isVisible({ timeout: 3000 }).catch(() => false)) {
      await click(saveBtn, page);
    }
  }

  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Pregnancy Summary activity (NewbornExam only)
// ---------------------------------------------------------------------------

export async function completePregnancySummary(page: Page) {
  await openActivity(page, 'history');

  const form = page.locator('.ui.form.pregnancy-summary');
  await form.waitFor({ timeout: 5000 });

  // Expected Date Concluded — click the date input to open calendar.
  const expectedDate = new Date();
  expectedDate.setMonth(expectedDate.getMonth() - 1);
  await setDate(page, expectedDate, '.form-input.date');

  // APGAR Scores Available → Yes
  const boolInputs = form.locator('.form-input.yes-no');
  await click(boolInputs.first().locator('label', { hasText: 'Yes' }), page);
  await page.waitForTimeout(WAIT.formInteraction);

  // Fill APGAR 1 minute and 5 minute scores.
  await fillMeasurement(page, 'apgar.one-min', '8');
  await fillMeasurement(page, 'apgar.five-min', '9');

  // Birth Length Available → No to begin with. The length is not asked for
  // then, so there is no length on screen to correct and the form must not be
  // held up over one.
  const birthLengthBoolInput = boolInputs.nth(1);
  await click(birthLengthBoolInput.locator('label', { hasText: 'No' }), page);
  await page.waitForTimeout(WAIT.formInteraction);

  // Delivery Complications Present → No
  const complicationsBoolInput = boolInputs.nth(2);
  await click(complicationsBoolInput.locator('label', { hasText: 'No' }), page);
  await page.waitForTimeout(WAIT.formInteraction);

  // Birth Defects Present → No
  const defectsBoolInput = boolInputs.nth(3);
  await click(defectsBoolInput.locator('label', { hasText: 'No' }), page);
  await page.waitForTimeout(WAIT.formInteraction);

  // A birth weight that is in range, so that nothing else stands in the way.
  await fillMeasurement(page, 'birth-weight', '3000');
  await page.waitForTimeout(WAIT.formInteraction);

  // With no birth length recorded, the activity saves and we leave it.
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  await expect(saveBtn).toHaveClass(/active/);
  await saveActivity(page, 'well-child');

  // Back into the activity, this time recording a birth length. The form comes
  // up with what was just saved, so this also covers correcting a measurement
  // on a record that already exists. Saving it moved it to the Completed tab,
  // so it is reached from there rather than from the list of things to do.
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
  await click(page.locator('#completed-tab'), page);
  await page.waitForTimeout(WAIT.elmRerender);
  // Birth History and Child Scorecard are drawn with the same icon, so the
  // card is picked by its name rather than by the icon alone.
  await click(page.locator('.card', { hasText: 'BIRTH HISTORY' }).locator('.icon-task-history'), page);
  await page.locator('div.page-activity.well-child').waitFor({ timeout: 10000 });
  await form.waitFor({ timeout: 5000 });
  await click(boolInputs.nth(1).locator('label', { hasText: 'Yes' }), page);
  await page.waitForTimeout(WAIT.formInteraction);

  // Everything the form asks for as a number is wrong at once -- Apgar scores
  // that cannot be scores out of ten, a weight in kilograms and a length in
  // metres -- so the warning has to name all four, in the order the form asks
  // for them, before any of them is entered as it should be.
  //
  // 36 is the value recorded most often that cannot be an Apgar score, and
  // 30000 the largest.
  await expectMeasurementsOutOfRangeRefused(page, '.ui.form.pregnancy-summary', [
    {
      inputId: 'apgar.one-min',
      popupClass: 'apgar-one-minute-out-of-range',
      bad: '36',
      good: '8',
      saysInWarning: 'Apgar score at one minute',
    },
    {
      inputId: 'apgar.five-min',
      popupClass: 'apgar-five-minutes-out-of-range',
      bad: '30000',
      good: '9',
      saysInWarning: 'Apgar score at five minutes',
    },
    {
      inputId: 'birth-weight',
      popupClass: 'birth-weight-out-of-range',
      bad: '3',
      good: '3000',
      saysInWarning: 'Birth weight is recorded in grams',
    },
    {
      inputId: 'birth-length',
      popupClass: 'birth-length-out-of-range',
      bad: '0.5',
      good: '50',
      saysInWarning: 'Birth length is recorded in centimetres',
    },
  ]);

  await saveActivity(page, 'well-child');

  // Reaching the saved activity left us on the Completed tab. Go back to the
  // things still to do, so the activity after this one can be reached.
  await click(page.locator('#pending-tab'), page);
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Home Visit activity (PediatricCareChw only)
// ---------------------------------------------------------------------------

export async function completeHomeVisit(page: Page) {
  await openActivity(page, 'home-visit');

  // --- Feeding tab ---
  await clickSubTaskTab(page, 'feeding');
  await answerYesNo(page, 'receive-supplement', 'No');
  await answerYesNo(page, 'encouraged-to-eat', 'Yes');
  await answerYesNo(page, 'refusing-to-eat', 'No');
  await answerYesNo(page, 'breastfeeding', 'Yes');
  await answerYesNo(page, 'clean-water-available', 'Yes');
  await saveSubTask(page);

  // --- Caring tab ---
  await clickSubTaskTab(page, 'caring');
  await answerYesNo(page, 'parents-health', 'Yes');
  await selectCheckbox(page, 'Parent');
  await answerYesNo(page, 'child-clean', 'Yes');
  await saveSubTask(page);

  // --- Hygiene tab ---
  await clickSubTaskTab(page, 'hygiene');
  await selectCheckbox(page, 'Piped Water to Home');
  await selectCheckbox(page, 'Boiled');
  await answerYesNo(page, 'soap-in-the-house', 'Yes');
  await answerYesNo(page, 'wash-hands-before-feeding', 'Yes');
  await answerYesNo(page, 'food-covered', 'Yes');
  await saveSubTask(page);

  // --- Food Security tab ---
  await clickSubTaskTab(page, 'food-security');
  await selectCheckbox(page, 'Homebased Agriculture / Livestock');
  // Note: typo in Elm source — class is "household-got-fFood" (capital F).
  await answerYesNo(page, 'household-got-fFood', 'Yes');
  await saveSubTask(page);

  // Wait for return to encounter page.
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Next Steps activity
// ---------------------------------------------------------------------------

export async function completeNextSteps(
  page: Page,
  options?: {
    hasContributingFactors?: boolean;
    hasHealthEducation?: boolean;
    hasSendToHC?: boolean;
    hasFollowUp?: boolean;
  },
) {
  const hasContribFactors = options?.hasContributingFactors ?? true;
  const hasHealthEd = options?.hasHealthEducation ?? true;
  const hasSendToHC = options?.hasSendToHC ?? true;
  const hasFollowUp = options?.hasFollowUp ?? true;

  // Dismiss any popup that may be overlaying the page.
  await dismissPopup(page);

  // May already be on the NextSteps page after diagnosis popup auto-navigation.
  const alreadyOnActivity = await page
    .locator('div.page-activity.well-child')
    .isVisible()
    .catch(() => false);
  if (!alreadyOnActivity) {
    await openActivity(page, 'next-steps');
  }

  // Dismiss any popup that may be overlaying the activity page.
  await dismissPopup(page);

  // --- Contributing Factors ---
  if (hasContribFactors) {
    const cfTab = page.locator('.link-section:has(.icon-activity-task.icon-next-steps-contributing-factors)');
    if (await cfTab.isVisible({ timeout: 2000 }).catch(() => false)) {
      await clickSubTaskTab(page, 'next-steps-contributing-factors');
      // Select a contributing factor.
      const factorCheckbox = page.locator('.ui.checkbox.activity').first();
      if (await factorCheckbox.isVisible({ timeout: 2000 }).catch(() => false)) {
        await click(factorCheckbox.locator('label'), page);
      }
      await saveSubTask(page);
    }
  }

  // --- Health Education ---
  if (hasHealthEd) {
    const heTab = page.locator('.link-section:has(.icon-activity-task.icon-next-steps-health-education)');
    if (await heTab.isVisible({ timeout: 2000 }).catch(() => false)) {
      await clickSubTaskTab(page, 'next-steps-health-education');
      await page.locator('.ui.form.health-education').waitFor({ timeout: 5000 });
      await answerYesNo(page, 'education-for-diagnosis', 'Yes');
      await saveSubTask(page);
    }
  }

  // --- Send to HC ---
  if (hasSendToHC) {
    const stTab = page.locator('.link-section:has(.icon-activity-task.icon-next-steps-send-to-hc)');
    if (await stTab.isVisible({ timeout: 2000 }).catch(() => false)) {
      await clickSubTaskTab(page, 'next-steps-send-to-hc');

      // Check if this is the nurse "Refer to Program" form or CHW "Send to HC" form.
      const referToHcField = page.locator('.form-input.yes-no.refer-to-hc');
      if (await referToHcField.isVisible({ timeout: 2000 }).catch(() => false)) {
        await answerYesNo(page, 'refer-to-hc', 'Yes');
        const handForm = page.locator('.form-input.yes-no.hand-referral-form');
        if (await handForm.isVisible({ timeout: 1000 }).catch(() => false)) {
          await answerYesNo(page, 'hand-referral-form', 'Yes');
        }
      } else {
        // Nurse at HC: "Enroll to Nutrition Program" bool inputs.
        const boolInputs = page.locator('.form-input.yes-no');
        const count = await boolInputs.count();
        for (let i = 0; i < count; i++) {
          const noLabel = boolInputs.nth(i).locator('label', { hasText: 'No' });
          if (await noLabel.isVisible({ timeout: 500 }).catch(() => false)) {
            await click(noLabel, page);
          }
        }
      }
      await saveSubTask(page);
    }
  }

  // --- Follow Up ---
  if (hasFollowUp) {
    const fuTab = page.locator('.link-section:has(.icon-activity-task.icon-next-steps-follow-up)');
    if (await fuTab.isVisible({ timeout: 2000 }).catch(() => false)) {
      await clickSubTaskTab(page, 'next-steps-follow-up');
      await page.locator('.ui.form.follow-up').waitFor({ timeout: 5000 });
      await selectCheckboxInForm(page, '.ui.form.follow-up', '3 Days');
      await saveSubTask(page);
    }
  }

  // --- Next Visit (read-only, just save) ---
  const nvTab = page.locator('.link-section:has(.icon-activity-task.icon-next-steps-next-visit)');
  if (await nvTab.isVisible({ timeout: 2000 }).catch(() => false)) {
    await clickSubTaskTab(page, 'next-steps-next-visit');
    const saveBtn = page.locator('.actions button.ui.fluid.primary.button.active');
    if (await saveBtn.isVisible({ timeout: 3000 }).catch(() => false)) {
      await click(saveBtn, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }
  }

  // After completing all Next Steps tasks, the app auto-navigates to
  // the Progress Report page (not back to the encounter page).
  // Navigate back to the encounter page by clicking back arrows.
  await page.waitForTimeout(WAIT.sectionTransition);
  for (let i = 0; i < 5; i++) {
    const onEncounterPage = await page
      .locator('div.page-encounter.well-child')
      .isVisible()
      .catch(() => false);
    if (onEncounterPage) break;
    await page.goBack();
    await page.waitForTimeout(WAIT.sectionTransition);
  }
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

// ---------------------------------------------------------------------------
// Encounter lifecycle
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// NCDA activity (Nurse-only, child < 24 months, atHealthCenter=true)
// ---------------------------------------------------------------------------

/**
 * Answer an NCDA yes/no question by its question text.
 */
async function answerNCDAYesNo(page: Page, questionSubstring: string, answer: 'Yes' | 'No') {
  const ncdaForm = page.locator('.ui.form.ncda');
  const questionLabel = ncdaForm.locator('.label', { hasText: questionSubstring }).first();
  await questionLabel.waitFor({ timeout: 5000 });

  const yesNoId = await questionLabel.evaluate((el) => {
    function findFormInput(startEl: Element): Element | null {
      let sibling = startEl.nextElementSibling;
      while (sibling) {
        if (sibling.classList.contains('form-input')) return sibling;
        sibling = sibling.nextElementSibling;
      }
      return null;
    }
    let formInput = findFormInput(el);
    if (!formInput && el.parentElement) formInput = findFormInput(el.parentElement);
    if (formInput) {
      const tmpId = 'ncda-yn-' + Math.random().toString(36).slice(2);
      formInput.id = tmpId;
      return tmpId;
    }
    return null;
  });

  if (!yesNoId) throw new Error(`Could not find yes/no input after question: "${questionSubstring}"`);
  await click(page.locator(`#${yesNoId} label`, { hasText: answer }), page);
  await page.waitForTimeout(WAIT.formInteraction);
}

/**
 * Click an NCDA step tab icon.
 */
async function clickNCDAStepTab(page: Page, iconClass: string) {
  const tab = page.locator(`.link-section:has(.icon-activity-task.icon-${iconClass})`);
  const isActive = await tab.evaluate(el => el.classList.contains('active')).catch(() => false);
  if (!isActive) {
    await click(tab, page);
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/**
 * Click the NCDA Save button.
 */
async function clickNCDASave(page: Page) {
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  await click(saveBtn, page);
  await page.waitForTimeout(WAIT.sectionTransition);
}

/**
 * Complete the NCDA activity in a Well Child encounter (Nurse, atHealthCenter).
 * Same form as Nutrition NCDA — shared Measurement.View.viewNCDAContent.
 *
 * Creates: well_child_ncda
 */
export async function completeNCDA(page: Page) {
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
  await click(page.locator('.icon-task-history'), page);

  // Handle NCDA confirmation popup.
  const confirmPopup = page.locator('div.ui.active.modal');
  await confirmPopup.waitFor({ timeout: 5000 }).catch(() => {});
  if (await confirmPopup.isVisible()) {
    const proceedBtn = confirmPopup.locator('button').first();
    await proceedBtn.click({ force: true });
    await confirmPopup.waitFor({ state: 'hidden', timeout: 5000 });
  }

  await page.locator('div.page-activity.well-child').waitFor({ timeout: 10000 });

  // --- Step 1: Antenatal Care (first fill only) ---
  const antenatalTab = page.locator('.link-section:has(.icon-activity-task.icon-ncda-antenatal)');
  if (await antenatalTab.isVisible({ timeout: 1000 }).catch(() => false)) {
    await clickNCDAStepTab(page, 'ncda-antenatal');
    await page.waitForTimeout(WAIT.elmRerender);
    await answerNCDAYesNo(page, 'ANC encounters that are not recorded', 'No');
    await answerNCDAYesNo(page, 'receive Iron, Folic Acid', 'Yes');
    await answerNCDAYesNo(page, 'taken it as per guidance', 'Yes');

    const birthWeightInput = page.locator('.form-input.measurement.birth-weight input[type="number"]');
    if (await birthWeightInput.isVisible({ timeout: 1000 }).catch(() => false)) {
      await birthWeightInput.fill('3200');
      await page.waitForTimeout(WAIT.formInteraction);
    }
    const birthDefectQ = page.locator('.ui.form.ncda .label', { hasText: 'born with a birth defect' });
    if (await birthDefectQ.isVisible({ timeout: 1000 }).catch(() => false)) {
      await answerNCDAYesNo(page, 'born with a birth defect', 'No');
    }
    await clickNCDASave(page);
  }

  // --- Step 2: Universal Interventions (atHealthCenter: only OngeraMNP) ---
  await clickNCDAStepTab(page, 'ncda-universal-intervention');
  await page.waitForTimeout(WAIT.elmRerender);
  await answerNCDAYesNo(page, 'receive Ongera-MNP', 'Yes');
  await clickNCDASave(page);

  // --- Step 3: Nutrition Behavior (child >= 6 months) ---
  const nutritionBehaviorTab = page.locator('.link-section:has(.icon-activity-task.icon-ncda-nutrition-behavior)');
  if (await nutritionBehaviorTab.isVisible({ timeout: 1000 }).catch(() => false)) {
    await clickNCDAStepTab(page, 'ncda-nutrition-behavior');
    await page.waitForTimeout(WAIT.elmRerender);
    await answerNCDAYesNo(page, '5 food groups', 'Yes');
    const breastfedQ = page.locator('.ui.form.ncda .label', { hasText: 'breastfed for 6 months' });
    if (await breastfedQ.isVisible({ timeout: 1000 }).catch(() => false)) {
      await answerNCDAYesNo(page, 'breastfed for 6 months', 'Yes');
    }
    await answerNCDAYesNo(page, 'appropriate complementary feeding', 'Yes');
    await answerNCDAYesNo(page, 'eat at the recommended times', 'Yes');
    await clickNCDASave(page);
  }

  // --- Step 4: NutritionAssessment — NOT shown at health center ---

  // --- Step 5: Targeted Interventions (atHealthCenter: no FBF, no diarrhea) ---
  await clickNCDAStepTab(page, 'ncda-targeted-intervention');
  await page.waitForTimeout(WAIT.elmRerender);
  await answerNCDAYesNo(page, 'beneficiary of cash transfer', 'No');
  await answerNCDAYesNo(page, 'other support', 'No');
  await answerNCDAYesNo(page, 'have disability', 'No');
  await clickNCDASave(page);

  // --- Step 6: Infrastructure & Environment ---
  await clickNCDAStepTab(page, 'ncda-infrastructure-environment');
  await page.waitForTimeout(WAIT.elmRerender);
  await answerNCDAYesNo(page, 'clean water', 'Yes');
  await answerNCDAYesNo(page, 'handwashing facility', 'Yes');
  await answerNCDAYesNo(page, 'have toilets', 'Yes');
  await answerNCDAYesNo(page, 'kitchen garden', 'Yes');
  await answerNCDAYesNo(page, 'insecticide-treated bednets', 'Yes');
  await clickNCDASave(page);

  // Wait for encounter page (may land on progress report).
  const encounterPage = page.locator('div.page-encounter.well-child');
  const progressReport = page.locator('h1', { hasText: 'PROGRESS REPORT' });
  await Promise.race([
    encounterPage.waitFor({ timeout: 15000 }),
    progressReport.waitFor({ timeout: 15000 }),
  ]);
  if (await progressReport.isVisible({ timeout: 500 }).catch(() => false)) {
    await click(page.locator('span.icon-back').first(), page);
    await encounterPage.waitFor({ timeout: 10000 });
  }
  await page.waitForTimeout(WAIT.elmRerender);
}

export async function endWellChildEncounter(page: Page) {
  await page.locator('div.page-encounter.well-child').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.pageNavigation);

  // Dismiss any popup first.
  await dismissPopup(page);

  const endBtn = page.locator('.actions button.ui.fluid.primary.button', {
    hasText: 'End Encounter',
  });
  await endBtn.waitFor({ timeout: 10000 });
  await endBtn.click({ force: true });

  // Handle NCDA skip dialog if it appears.
  const skipDialog = page.locator('div.ui.tiny.active.modal');
  if (await skipDialog.isVisible({ timeout: 3000 }).catch(() => false)) {
    // The skip NCDA dialog has a "Skip" button.
    const skipBtn = skipDialog.locator('button', { hasText: /Skip|Continue/i });
    if (await skipBtn.isVisible({ timeout: 2000 }).catch(() => false)) {
      await skipBtn.click({ force: true });
      await page.waitForTimeout(WAIT.sectionTransition);
    }
  }

  // Handle end encounter confirmation dialog.
  const confirmModal = page.locator('div.ui.tiny.active.modal');
  if (await confirmModal.isVisible({ timeout: 3000 }).catch(() => false)) {
    await confirmModal.locator('button', { hasText: 'Continue' }).click({ force: true });
  }

  // Wait for navigation away from encounter page.
  await page
    .locator('div.page-encounter.well-child')
    .waitFor({ state: 'hidden', timeout: 30000 });
}

// ---------------------------------------------------------------------------
// Backend verification via drush
// ---------------------------------------------------------------------------

export function queryWellChildNodes(
  personName: string,
  expectedTypes?: string[],
): Record<string, boolean> {
  return queryMeasurementNodes(personName, [
    'well_child_symptoms_review',
    'well_child_vitals',
    'well_child_height',
    'well_child_weight',
    'well_child_muac',
    'well_child_head_circumference',
    'well_child_nutrition',
    'well_child_earlier_visits',
    'well_child_ecd',
    'well_child_photo',
    'well_child_albendazole',
    'well_child_mebendezole',
    'well_child_vitamin_a',
    'well_child_bcg_immunisation',
    'well_child_dtp_immunisation',
    'well_child_dtp_sa_immunisation',
    'well_child_hpv_immunisation',
    'well_child_ipv_immunisation',
    'well_child_mr_immunisation',
    'well_child_opv_immunisation',
    'well_child_pcv13_immunisation',
    'well_child_rotarix_immunisation',
    'well_child_contributing_factors',
    'well_child_health_education',
    'well_child_send_to_hc',
    'well_child_follow_up',
    'well_child_next_visit',
    'well_child_feeding',
    'well_child_caring',
    'well_child_hygiene',
    'well_child_food_security',
    'well_child_pregnancy_summary',
    'well_child_ncda',
  ], expectedTypes);
}

/**
 * Query the most recent `well_child_vitals` row for `personName`, returning
 * the `field_respiratory_rate` and `field_body_temperature` values. A field
 * with no value (skipped at form-save time) is reported as `null`.
 *
 * Drupal stores person titles reversed: `"secondName firstName"`.
 *
 * Retries up to `expectedAttempts` times (5-second delay) until either:
 *  - The vitals node exists AND `expected` (if supplied) matches; or
 *  - Attempts are exhausted (returns whatever was last read).
 *
 * The retry is needed because writes flow through service-worker shardChanges
 * → Advanced Queue → node_save asynchronously after `syncAndWait` reports
 * "Status: Success".
 */
export function queryWellChildVitalsValues(
  personName: string,
  expected?: { rr: number | null; temp: number | null },
): { rr: number | null; temp: number | null } {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
    \\$name = base64_decode('${personNameB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$name)
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'Person not found']); return; }
    \\$pid = key(\\$r['node']);

    \\$vq = new EntityFieldQuery();
    \\$vr = \\$vq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'well_child_vitals')
      ->fieldCondition('field_person', 'target_id', \\$pid)
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$vr['node'])) { echo json_encode(['error' => 'No well_child_vitals row']); return; }

    \\$vid = key(\\$vr['node']);
    \\$node = node_load(\\$vid);
    \\$rrItems = field_get_items('node', \\$node, 'field_respiratory_rate');
    \\$tempItems = field_get_items('node', \\$node, 'field_body_temperature');
    \\$rr = (\\$rrItems && isset(\\$rrItems[0]['value']) && \\$rrItems[0]['value'] !== '' && \\$rrItems[0]['value'] !== null)
      ? \\$rrItems[0]['value']
      : null;
    \\$temp = (\\$tempItems && isset(\\$tempItems[0]['value']) && \\$tempItems[0]['value'] !== '' && \\$tempItems[0]['value'] !== null)
      ? \\$tempItems[0]['value']
      : null;
    echo json_encode(['rr' => \\$rr, 'temp' => \\$temp]);
  `;

  const matches = (got: { rr: number | null; temp: number | null }) => {
    if (!expected) return true;
    return got.rr === expected.rr && got.temp === expected.temp;
  };

  let last: { rr: number | null; temp: number | null } = { rr: null, temp: null };
  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (parsed.error) {
        console.log(`queryWellChildVitalsValues attempt ${attempt + 1}: ${parsed.error}`);
        if (attempt < 9) { execSync('sleep 5'); continue; }
        return last;
      }
      const rr = parsed.rr === null ? null : Number(parsed.rr);
      const temp = parsed.temp === null ? null : Number(parsed.temp);
      last = { rr, temp };
      if (matches(last)) return last;
      console.log(
        `queryWellChildVitalsValues attempt ${attempt + 1}: got ${JSON.stringify(last)}, expected ${JSON.stringify(expected)}`,
      );
      if (attempt < 9) execSync('sleep 5');
    } catch (err) {
      console.log(`queryWellChildVitalsValues attempt ${attempt + 1}: error`, err);
      if (attempt < 9) execSync('sleep 5');
    }
  }
  return last;
}

/**
 * Move the child's Standard Pediatric Visit, and the earlier visits recorded
 * at it, to `daysAgo` days ago, so that another visit can be started today.
 */
export function backdateStandardPediatricVisit(personName: string, daysAgo: number) {
  backdateEncounter(personName, 'well_child_encounter', daysAgo);

  const { drushCmd, cwd } = drushEnv();
  const personNid = findPersonNid(personName);
  const php = `
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'well_child_earlier_visits')
      ->fieldCondition('field_person', 'target_id', ${personNid})
      ->execute();
    foreach (node_load_multiple(array_keys(\\$r['node'])) as \\$node) {
      \\$node->field_date_measured[LANGUAGE_NONE][0]['value'] = date('Y-m-d 00:00:00', strtotime('-${daysAgo} days'));
      node_save(\\$node);
    }
  `;
  execSync(`${drushCmd} eval "${php}"`, { cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe' });
}

export interface EarlierVisitsRecord {
  /** The encounter the record points at. */
  encounter: number;
  /** The day the record was measured, as YYYY-MM-DD. */
  dateMeasured: string;
  /** The stored visits, in their stored order. */
  values: string[];
}

/**
 * The child's encounters, oldest first, and `well_child_earlier_visits` records on the
 * backend. Retries until exactly one record holds `expectedValues`, or the
 * attempts run out, and returns what was last read.
 */
export function queryEarlierVisits(
  personName: string,
  expectedValues: string[],
): { encounters: number[]; records: EarlierVisitsRecord[] } {
  const { drushCmd, cwd } = drushEnv();
  const personNid = findPersonNid(personName);

  const php = `
    \\$records = array();
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'well_child_earlier_visits')
      ->fieldCondition('field_person', 'target_id', ${personNid})
      ->execute();
    \\$nids = empty(\\$r['node']) ? array() : array_keys(\\$r['node']);
    foreach (node_load_multiple(\\$nids) as \\$node) {
      \\$encounter = field_get_items('node', \\$node, 'field_well_child_encounter');
      \\$visits = field_get_items('node', \\$node, 'field_earlier_visits');
      \\$values = array();
      foreach (\\$visits ? \\$visits : array() as \\$visit) {
        \\$values[] = \\$visit['value'];
      }
      \\$records[] = array(
        'encounter' => \\$encounter ? (int) \\$encounter[0]['target_id'] : 0,
        'dateMeasured' => substr(\\$node->field_date_measured[LANGUAGE_NONE][0]['value'], 0, 10),
        'values' => \\$values,
      );
    }

    \\$encounters = array();
    \\$pq = new EntityFieldQuery();
    \\$pr = \\$pq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'individual_participant')
      ->fieldCondition('field_person', 'target_id', ${personNid})
      ->execute();
    if (!empty(\\$pr['node'])) {
      \\$eq = new EntityFieldQuery();
      \\$er = \\$eq->entityCondition('entity_type', 'node')
        ->propertyCondition('type', 'well_child_encounter')
        ->fieldCondition('field_individual_participant', 'target_id', array_keys(\\$pr['node']), 'IN')
        ->execute();
      \\$encounters = empty(\\$er['node']) ? array() : array_keys(\\$er['node']);
      sort(\\$encounters);
    }
    echo json_encode(array('encounters' => \\$encounters, 'records' => \\$records));
  `;

  let last: { encounters: number[]; records: EarlierVisitsRecord[] } = { encounters: [], records: [] };
  for (let attempt = 0; attempt < 10; attempt++) {
    const output = execSync(`${drushCmd} eval "${php}"`, {
      cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
    }).trim();
    last = JSON.parse(output);
    if (
      last.records.length === 1
      && JSON.stringify(last.records[0].values) === JSON.stringify(expectedValues)
    ) {
      return last;
    }
    console.log(`queryEarlierVisits attempt ${attempt + 1}: ${output}`);
    if (attempt < 9) execSync('sleep 5');
  }
  return last;
}
