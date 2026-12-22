import { execSync } from 'child_process';

import { Page, Locator, expect } from '@playwright/test';
import { click } from './auth';
import { drushEnv } from './device';
import {
  answerYesNo,
  backdateEncounter,
  clickSubTaskTab,
  expectGlucoseRangeRefusesMillimoles,
  fillChildRegistrationFields,
  fillMeasurement,
  formInput,
  GLUCOSE_IN_RANGE,
  isGlucoseInput,
  isHemoglobinInput,
  openActivity,
  queryMeasurementNodes,
  registerAdult,
  saveActivity,
  saveSubTask,
  selectByLabel,
  selectCheckbox,
  setDate,
  WAIT,
} from './common';

// The Next Steps page of an initial antenatal visit.
const NEXT_STEPS_URL = /#prenatal-activity\/[^/]+\/next-steps$/;

// ---------------------------------------------------------------------------
// Private form helpers
// ---------------------------------------------------------------------------

/**
 * Fill a number input identified by its CSS ID class.
 * Number inputs render as: .form-input.number.{id} input[type="number"]
 */
async function fillNumber(page: Page, id: string, value: string) {
  await page
    .locator(`.form-input.number.${id} input[type="number"]`)
    .fill(value);
}

// ---------------------------------------------------------------------------
// Participant registration
// ---------------------------------------------------------------------------

/**
 * Register an adult female for prenatal care and start an encounter.
 * Flow: Dashboard → Clinical → Individual Assessment → Antenatal Care →
 *       Register → fill form → submit → participant page →
 *       click encounter button
 *
 * Returns { firstName, secondName, fullName }.
 */
export async function createAdultFemaleAndStartEncounter(
  page: Page,
  options?: {
    ageYears?: number;
    firstName?: string;
    isChw?: boolean;
    encounterType?: 'first' | 'subsequent' | 'postpartum';
  },
) {
  const encounterType = options?.encounterType ?? 'first';

  const result = await registerAdult(page, 'Antenatal Care', 'prenatal', {
    ageYears: options?.ageYears ?? 25,
    firstName: options?.firstName ?? `TestMother${Date.now()}`,
    isFemale: true,
    isChw: options?.isChw,
  });

  // Start the encounter.
  await startPrenatalEncounter(page, encounterType);

  return result;
}

// ---------------------------------------------------------------------------
// Encounter lifecycle
// ---------------------------------------------------------------------------

/**
 * Start a prenatal encounter from the participant page.
 * Clicks the appropriate encounter button and waits for the encounter page.
 */
export async function startPrenatalEncounter(
  page: Page,
  encounterType: 'first' | 'subsequent' | 'postpartum',
) {
  let buttonText: string;
  switch (encounterType) {
    case 'first':
      buttonText = 'First Antenatal';
      break;
    case 'subsequent':
      buttonText = 'Subsequent Antenatal';
      break;
    case 'postpartum':
      buttonText = 'Postpartum';
      break;
  }

  // Wait for the button to be enabled (not .disabled) — after backdating,
  // the Elm model may need time to re-render with updated encounter data.
  const btn = page.locator('div.ui.primary.button:not(.disabled)', {
    hasText: buttonText,
  });
  await btn.waitFor({ timeout: 30000 });
  await click(btn, page);
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 30000 });
  await page.waitForTimeout(WAIT.sectionTransition);

  // Dismiss any informational popup (e.g. "has not yet been seen at the
  // health center for this pregnancy").
  const okBtn = page.locator('button', { hasText: 'OK' });
  if (await okBtn.isVisible({ timeout: 2000 }).catch(() => false)) {
    await okBtn.click({ force: true });
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/**
 * End the current prenatal encounter: click "End Encounter",
 * confirm in the dialog, wait for navigation away.
 */
export async function endPrenatalEncounter(page: Page) {
  await page.waitForTimeout(WAIT.pageNavigation);

  // "End Encounter" may be on the encounter page or the progress report.
  const endBtn = page.locator('button', { hasText: 'End Encounter' }).first();
  await endBtn.waitFor({ timeout: 10000 });
  await endBtn.click({ force: true });

  // Wait for and confirm the "End Encounter?" dialog.
  const continueBtn = page.locator('button', { hasText: 'Continue' });
  await continueBtn.waitFor({ timeout: 5000 }).catch(() => {});
  if (await continueBtn.isVisible()) {
    await continueBtn.click({ force: true });
  }

  // Wait for navigation away (may go to participant page or dashboard).
  await page.waitForTimeout(WAIT.heavyOperation);
}

/**
 * Complete the Ultrasound activity (Healthy Start only): a viable, single,
 * intrauterine pregnancy, scanned on `scanDate` at the given gestational age.
 * Creates: prenatal_ultrasound
 */
export async function completeUltrasound(page: Page, scanDate: Date, egaWeeks: number) {
  await openActivity(page, 'prenatal', 'ultrasound');
  const form = page.locator('.ui.form.ultrasound');

  await click(form.locator('.form-input.yes-no.viable label', { hasText: /^Yes$/ }), page);
  await click(form.locator('.form-input.yes-no.fetuses label', { hasText: 'Single' }), page);
  await click(form.locator('.form-input.yes-no.location label', { hasText: 'Normal (intrauterine)' }), page);
  await setDate(page, scanDate, '.ui.form.ultrasound .form-input.date');
  await fillMeasurement(page, 'weeks', String(egaWeeks));
  await fillMeasurement(page, 'days', '0');

  await saveActivity(page, 'prenatal');
}

/**
 * Navigate to the participant page for a given person.
 * Works from the dashboard or encounter page.
 * Navigates: Dashboard → Clinical → Individual Assessment → Antenatal Care
 * → clicks on participant by name.
 */
export async function navigateToParticipantPage(
  page: Page,
  fullName?: string,
) {
  // If already on the participant page, nothing to do.
  const participantPage = page.locator('div.page-participant.individual.prenatal');
  if (await participantPage.isVisible({ timeout: 500 }).catch(() => false)) {
    return;
  }

  // If on the encounter page, just click back.
  const encounterPage = page.locator('div.page-encounter.prenatal');
  if (await encounterPage.isVisible({ timeout: 500 }).catch(() => false)) {
    await click(page.locator('.icon-back').first(), page);
    await participantPage.waitFor({ timeout: 10000 });
    return;
  }

  // Otherwise, navigate from the dashboard.
  await click(page.locator('.icon-task-clinical'), page);
  await page.locator('div.page-clinical').waitFor({ timeout: 10000 });

  await click(page.locator('button.individual-assessment'), page);
  await page.locator('div.page-encounter-types').waitFor({ timeout: 10000 });

  await click(
    page.locator('button.encounter-type', { hasText: 'Antenatal Care' }),
    page,
  );
  await page.locator('div.page-participants').waitFor({ timeout: 10000 });

  // The participants page is a search page — type the name to find results.
  const searchInput = page.getByPlaceholder('Enter participant name here');
  await searchInput.waitFor({ timeout: 5000 });
  await searchInput.fill(fullName || 'E2ETest');

  // Wait for search results, then click the forward-arrow action icon.
  const resultItem = page.locator('.item.participant-view', {
    hasText: fullName || 'E2ETest',
  });
  await resultItem.first().waitFor({ timeout: 10000 });
  await click(resultItem.first().locator('.action-icon.forward'), page);

  await participantPage.waitFor({ timeout: 15000 });
}

// ---------------------------------------------------------------------------
// Simple activity helpers
// ---------------------------------------------------------------------------

/**
 * Complete PregnancyDating: set LMP date, confirm confidence.
 * With { notConfidentReason: 'Irregular Menses' }: answer "not confident"
 * and tick that reason, which makes the nurse's Next Steps ask about an
 * ultrasound referral.
 * Creates: last_menstrual_period
 */
export async function completePregnancyDating(
  page: Page,
  lmpDate: Date,
  options?: { notConfidentReason?: string },
) {
  await openActivity(page, 'prenatal', 'pregnancy-dating');

  // Click the LMP date input to open calendar.
  await setDate(page, lmpDate, '.form-input.date');

  const notConfidentReason = options?.notConfidentReason;
  if (notConfidentReason) {
    await answerYesNo(page, 'is-confident', 'No');
    await page.waitForTimeout(WAIT.formInteraction);
    await selectCheckbox(page, notConfidentReason);
  } else {
    await answerYesNo(page, 'is-confident', 'Yes');
  }

  // If late ANC (past first trimester), a "Why not first trimester?" checkbox
  // group appears. Select a reason if visible.
  const lateAncCheckbox = page.locator('.ui.checkbox label', {
    hasText: /^Lack of awareness/,
  });
  if (await lateAncCheckbox.isVisible({ timeout: 1000 }).catch(() => false)) {
    await click(lateAncCheckbox, page);
  }

  await saveActivity(page, 'prenatal');
}

/**
 * Complete DangerSigns. Default: select "None of These" (normal path).
 * With { premature: true }: select "Premature Onset of Contractions"
 * instead — used to exercise IndicatorPrematureOnsetContractions on the
 * Peripartum report. Selecting that danger sign does NOT trigger any
 * additional prenatal diagnoses (verified against
 * client/src/elm/Pages/Prenatal/Activity/Utils.elm), so existing
 * downstream assertions remain valid.
 * With { signs: [...] }: select each listed sign by its label.
 * For a CHW whose mandatory activities are done, a danger sign opens Next
 * Steps behind a referral warning; completeNextSteps carries on from there.
 * Creates: danger_signs
 */
export async function completeDangerSigns(
  page: Page,
  options?: { premature?: boolean; signs?: string[] },
) {
  await openActivity(page, 'prenatal', 'danger-signs');

  const signs = options?.signs
    ?? [options?.premature ? 'Premature Onset of Contractions' : 'None of These'];
  for (const sign of signs) {
    await selectCheckbox(page, sign);
  }

  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  await click(saveBtn, page);
  // Stored once the visit page no longer lists Danger Signs as pending, or
  // once a CHW's danger sign has opened Next Steps.
  await page.waitForFunction(
    (nextStepsUrl) => new RegExp(nextStepsUrl).test(location.href)
      || (!!document.querySelector('div.page-encounter.prenatal')
        && !document.querySelector('.icon-task-danger-signs')),
    NEXT_STEPS_URL.source,
    { timeout: 10000 },
  );
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Complete FamilyPlanning: select one method.
 * Creates: prenatal_family_planning
 */
export async function completeFamilyPlanning(page: Page) {
  await openActivity(page, 'prenatal', 'planning');

  // Select "Auto-observation" as the family planning method.
  await selectCheckbox(page, 'Auto-observation');

  await saveActivity(page, 'prenatal');
}

/**
 * Complete MalariaPrevention: answer Yes to mosquito net.
 * Creates: malaria prevention node
 */
export async function completeMalariaPrevention(page: Page) {
  await openActivity(page, 'prenatal', 'malaria');

  await answerYesNo(page, 'mosquito-net', 'Yes');

  await saveActivity(page, 'prenatal');
}

/**
 * Complete Laboratory for CHW: select pregnancy test result.
 * Creates: pregnancy_testing
 */
export async function completeLaboratoryChw(page: Page) {
  await openActivity(page, 'prenatal', 'laboratory');

  // The CHW lab form is a dropdown for pregnancy test result.
  // Select "Positive".
  const selectEl = page.locator('select').first();
  await selectEl.waitFor({ timeout: 5000 });
  await selectEl.selectOption({ index: 1 });

  await saveActivity(page, 'prenatal');
}

/**
 * Complete HealthEducation: answer Yes to all education questions.
 * Creates: prenatal_health_education
 *
 * @param encounterNum - 1 for first, 2 for second, 3 for third+
 */
export async function completeHealthEducation(
  page: Page,
  encounterNum: number = 1,
) {
  await openActivity(page, 'prenatal', 'health-education');

  // First encounter always shows expectations, visits-review, warning-signs.
  // Subsequent encounters only show these if health education was NOT
  // completed at a prior encounter — check visibility before answering.
  const expectationsField = page.locator('.form-input.yes-no.expectations');
  if (await expectationsField.isVisible({ timeout: 1000 }).catch(() => false)) {
    await answerYesNo(page, 'expectations', 'Yes');
    await answerYesNo(page, 'visits-review', 'Yes');
    await answerYesNo(page, 'warning-signs', 'Yes');
  }

  // CHW second+ encounter: hemorrhaging
  if (encounterNum >= 2) {
    await answerYesNo(page, 'hemorrhaging', 'Yes');
  }

  // CHW third+ encounter: breastfeeding
  if (encounterNum >= 3) {
    await answerYesNo(page, 'breastfeeding', 'Yes');
  }

  await saveActivity(page, 'prenatal');
}

/**
 * Complete BirthPlan: answer all Yes/No questions + family planning selection.
 * Creates: birth_plan
 */
export async function completeBirthPlan(page: Page) {
  await openActivity(page, 'prenatal', 'birth-plan');

  await answerYesNo(page, 'insurance', 'Yes');
  await answerYesNo(page, 'clothes', 'Yes');
  await answerYesNo(page, 'caregiver-accompany', 'Yes');
  // Both "saved money" and "transportation" share the CSS class "saved-money".
  // Use .first() and .nth(1) to disambiguate.
  const savedMoneyFields = page.locator('.form-input.yes-no.saved-money');
  await click(savedMoneyFields.first().locator('label', { hasText: 'Yes' }), page);
  await click(savedMoneyFields.nth(1).locator('label', { hasText: 'Yes' }), page);

  // Family planning selection — select "Auto-observation".
  await selectCheckbox(page, 'Auto-observation');

  await saveActivity(page, 'prenatal');
}

// ---------------------------------------------------------------------------
// Complex activity helpers
// ---------------------------------------------------------------------------

/**
 * Complete History: all sub-tasks (Obstetric step 1 & 2, Medical).
 * Social is never shown. OutsideCare only on subsequent encounters.
 * Creates: obstetric_history, obstetric_history_step2, medical_history
 */
export async function completeHistory(
  page: Page,
  options?: { isSubsequent?: boolean; preeclampsiaPrevious?: boolean },
) {
  await openActivity(page, 'prenatal', 'history');

  if (!options?.isSubsequent) {
    // --- Obstetric History Step 1 (initial encounter only) ---
    await clickSubTaskTab(page, 'obstetric');
    await page.locator('.form.history.obstetric.first').waitFor({ timeout: 5000 });

    await answerYesNo(page, 'currently-pregnant', 'Yes');
    await fillNumber(page, 'term-pregnancy', '2');
    await fillNumber(page, 'preterm-pregnancy', '0');
    await fillNumber(page, 'stillbirths-at-term', '0');
    await fillNumber(page, 'stillbirths-pre-term', '0');
    await fillNumber(page, 'abortions', '0');
    await fillNumber(page, 'live-children', '2');

    await saveSubTask(page);

    // --- Obstetric History Step 2 ---
    await page.locator('.form.history.obstetric.second').waitFor({ timeout: 5000 });
    await answerYesNo(page, 'c-section-past', 'No');
    // First checkbox group: "Previous delivery" → "None of these".
    await selectCheckbox(page, 'None of these');
    // Second checkbox group: "conditions during previous pregnancy".
    if (options?.preeclampsiaPrevious) {
      await selectCheckbox(page, 'Preeclampsia');
    } else {
      await selectCheckbox(page, 'None of the above');
    }

    await saveSubTask(page);

    // --- Medical History ---
    await clickSubTaskTab(page, 'medical');
    await page.locator('.form.history.medical').waitFor({ timeout: 5000 });

    const noneCheckboxes = page.locator('.ui.checkbox label', {
      hasText: /^None of the above$/i,
    });
    const noneCount = await noneCheckboxes.count();
    for (let i = 0; i < noneCount; i++) {
      await click(noneCheckboxes.nth(i), page);
    }

    const noPreeclampsia = page.locator('.ui.checkbox label', {
      hasText: /^No$/,
    });
    if (await noPreeclampsia.isVisible()) {
      await click(noPreeclampsia, page);
    }

    await saveSubTask(page);
  }

  // --- OutsideCare (subsequent encounters only) ---
  if (options?.isSubsequent) {
    // "Have you been seen at another facility since your last visit?" → No
    await answerYesNo(page, 'seen-at-another-facility', 'No');

    await saveSubTask(page);
  }

  // Wait for return to encounter page.
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });
}

/**
 * Complete Examination: all sub-tasks.
 * Creates: vitals, prenatal_nutrition, core_physical_exam,
 *          obstetrical_exam (not postpartum), breast_exam,
 *          prenatal_gu_exam (postpartum only)
 */
/**
 * Enters a value outside the range the measurement can take, and checks the
 * nurse is told which one is wrong rather than left with a button that will not
 * answer. Closing the warning saves nothing: this page's other warnings save on
 * the way out, and this one must not.
 */
async function refusesOutOfRange(page: Page, id: string, value: string, named: string) {
  await fillMeasurement(page, id, value);
  await page.waitForTimeout(WAIT.formInteraction);

  // This page marks refusal by adding `disabled`, not by removing `active`.
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await expect(saveBtn, `save should answer for ${id} ${value}`).not.toHaveClass(/disabled/);
  await click(saveBtn, page);

  const popup = page.locator('div.ui.active.modal.measurement-out-of-range');
  await popup.waitFor({ timeout: 10000 });
  await expect(popup, `the warning should name the ${id}`).toHaveClass(
    new RegExp(`(^| )${named}( |$)`),
  );

  // Still on the form, so nothing out of range was saved.
  await expect(page.locator(`.form-input.measurement.${id}`).first()).toBeVisible();

  await click(popup.locator('button.ui.primary.fluid.button'), page);
  await popup.waitFor({ state: 'hidden', timeout: 10000 });
  await page.waitForTimeout(WAIT.formInteraction);
}

export async function completeExamination(
  page: Page,
  options?: {
    isPostpartum?: boolean;
    vitals?: { sys?: string; dia?: string };
    weight?: string;
    // Type a MUAC in the wrong unit first, and check the nurse is told.
    checkRanges?: boolean;
  },
) {
  await openActivity(page, 'prenatal', 'examination');

  // --- Vitals ---
  await clickSubTaskTab(page, 'vitals');
  await page.waitForTimeout(WAIT.elmRerender);

  await fillMeasurement(page, 'sys-blood-pressure', options?.vitals?.sys ?? '120');
  await fillMeasurement(page, 'dia-blood-pressure', options?.vitals?.dia ?? '80');
  await fillMeasurement(page, 'heart-rate', '72');
  await fillMeasurement(page, 'respiratory-rate', '18');
  await fillMeasurement(page, 'body-temperature', '36.5');

  await saveSubTask(page);

  // --- Nutrition Assessment ---
  await clickSubTaskTab(page, 'nutrition-assessment');
  await page.waitForTimeout(WAIT.elmRerender);

  // Height might be hidden if previously measured; fill if visible.
  const heightInput = page.locator('.form-input.measurement.height input[type="number"]');
  if (await heightInput.isVisible()) {
    await heightInput.fill('160');
  }
  const weight = options?.weight ?? '60';
  await fillMeasurement(page, 'weight', weight);

  if (options?.checkRanges) {
    // All three are asked for behind one button, so the others have to hold a
    // value for it to answer at all. Each is then made wrong in turn: a height
    // in millimetres, a weight with the decimal in the wrong place, and a MUAC
    // in millimetres where centimetres are asked for.
    await fillMeasurement(page, 'muac', '25');

    if (await heightInput.isVisible()) {
      await refusesOutOfRange(page, 'height', '1600', 'height-out-of-range');
      await heightInput.fill('160');
      await page.waitForTimeout(WAIT.formInteraction);
    }

    await refusesOutOfRange(page, 'weight', '850', 'weight-out-of-range');
    await fillMeasurement(page, 'weight', weight);

    await refusesOutOfRange(page, 'muac', '125', 'muac-out-of-range');
  }

  await fillMeasurement(page, 'muac', '25');

  await saveSubTask(page);

  // --- Core Physical Exam ---
  await clickSubTaskTab(page, 'core-physical-exam');
  await page.waitForTimeout(WAIT.elmRerender);

  // Head/Hair: bool input (BrittleHair/Normal) — select "Normal".
  await answerYesNo(page, 'head-hair', 'Normal');
  // Eyes: bool input (PaleConjuctiva/Normal) — select "Normal".
  await answerYesNo(page, 'eyes', 'Normal');
  // Heart Murmur: bool input (Yes/No) — select "No".
  await answerYesNo(page, 'heart-murmur', 'No');

  // Checkbox groups (Neck, Heart, Lungs, Abdomen, Hands, Legs) —
  // select every "Normal" checkbox.
  const normalCheckboxes = page.locator('.ui.checkbox label', {
    hasText: /^Normal/i,
  });
  const normalCount = await normalCheckboxes.count();
  for (let i = 0; i < normalCount; i++) {
    await click(normalCheckboxes.nth(i), page);
  }

  await saveSubTask(page);

  // --- Obstetrical Exam (not shown for postpartum) ---
  if (!options?.isPostpartum) {
    await clickSubTaskTab(page, 'obstetrical-exam');
    await page.waitForTimeout(WAIT.elmRerender);

    // Is fundal palpable? → Yes
    await answerYesNo(page, 'fundal-palpable', 'Yes');
    await page.waitForTimeout(WAIT.elmRerender);

    // Fundal height measurement (appears after answering Yes above).
    const fundalInput = page.locator(
      '.form-input.measurement.fundal-height input[type="number"]',
    );
    if (await fundalInput.isVisible({ timeout: 3000 }).catch(() => false)) {
      await fundalInput.fill('30');
    }
    await page.waitForTimeout(WAIT.formInteraction);

    // Fetal presentation — select "Cephalic".
    await selectCheckbox(page, 'Cephalic');
    await page.waitForTimeout(WAIT.formInteraction);

    // Fetal movement → Yes
    await answerYesNo(page, 'fetal-movement', 'Yes');
    await page.waitForTimeout(WAIT.formInteraction);

    // Fetal heart rate.
    const heartRateInput = page.locator(
      '.form-input.measurement.fetal-heart-rate input[type="number"]',
    );
    if (await heartRateInput.isVisible({ timeout: 3000 }).catch(() => false)) {
      await heartRateInput.fill('140');
    }
    await page.waitForTimeout(WAIT.formInteraction);

    // Previous c-section scar → None
    await selectCheckbox(page, 'None');

    if (options?.checkRanges && (await fundalInput.isVisible().catch(() => false))) {
      // The range this work gives fundal height, which had none before. Asked
      // last, because the rest of this form has to hold values for the button
      // to answer at all.
      await refusesOutOfRange(page, 'fundal-height', '120', 'fundal-height-out-of-range');
      await fundalInput.fill('30');
      await page.waitForTimeout(WAIT.formInteraction);
    }

    await saveSubTask(page);
  }

  // --- Breast Exam ---
  await clickSubTaskTab(page, 'breast-exam');
  await page.waitForTimeout(WAIT.elmRerender);

  // Breast exam — select "Normal".
  await selectCheckbox(page, 'Normal');

  // Self-examination guidance → Yes
  const selfExamYes = page.locator('.form-input.yes-no.self-guidance label', { hasText: 'Yes' });
  if (await selfExamYes.isVisible()) {
    await click(selfExamYes, page);
  }

  await saveSubTask(page);

  // --- GU Exam (postpartum only) ---
  if (options?.isPostpartum) {
    await clickSubTaskTab(page, 'gu-exam');
    await page.waitForTimeout(WAIT.elmRerender);

    // Vaginal Examination: select "Normal".
    await selectCheckbox(page, 'Normal');

    // Episiotomy/perineal tear: select "No".
    await answerYesNo(page, 'episiotomy', 'No');
    await page.waitForTimeout(WAIT.elmRerender);

    // Rectal Hemorrhoids? (appears after answering episiotomy): select "No".
    await answerYesNo(page, 'rectal-hemorrhoids', 'No');

    await saveSubTask(page);
  }

  // Wait for return to encounter page.
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });
}

/**
 * Complete SymptomReview: Step 1 (select "None"), save.
 * With "None" selected, there's no step 2 (no follow-up questions).
 * Creates: prenatal_symptom_review
 */
export async function completeSymptomReview(page: Page) {
  await openActivity(page, 'prenatal', 'symptoms');

  // Wait for the symptom checkboxes to render.
  const noneCheckbox = page.locator('.ui.checkbox.activity label', {
    hasText: /^None of these$/i,
  });
  await noneCheckbox.waitFor({ timeout: 10000 });

  // Click "None of these".
  await click(noneCheckbox, page);

  // Wait for Save button to become active (Elm only attaches onClick when active).
  await page.locator('button.ui.fluid.primary.button.active').waitFor({ timeout: 10000 });

  await saveActivity(page, 'prenatal');
}

/**
 * Complete MaternalMentalHealth: answer all sequential questions.
 * 10 EPDS questions + specialist question.
 * Creates: prenatal_mental_health
 */
export async function completeMentalHealth(page: Page) {
  await openActivity(page, 'prenatal', 'mental-health');

  // Questions 1-10: Each shows one question with multiple answer options.
  // Click the best (score=0) answer for each question.
  // Questions 1,2,4 have normal order (Option0 first).
  // Questions 3,5-10 have reversed order (Option3 first, Option0 last).
  const normalOrder = [0, 1, 3]; // 0-indexed question numbers
  for (let q = 0; q < 10; q++) {
    const options = page.locator('.ui.checkbox label');
    if (normalOrder.includes(q)) {
      await click(options.first(), page);
    } else {
      await click(options.last(), page);
    }

    // Click the forward/next button to advance.
    const nextBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
    await click(nextBtn, page);
    await page.waitForTimeout(WAIT.elmRerender);
  }

  // Question 11: Specialist at HC → Yes
  await answerYesNo(page, 'specialist', 'Yes');

  // With Option0 selected for all questions (including Q10), no suicide
  // risk is diagnosed, so Save navigates directly back to encounter page.
  await saveActivity(page, 'prenatal');
}

/**
 * Complete PrenatalImmunisation: mark tetanus vaccination.
 * Creates: prenatal_tetanus_immunisation
 *
 * Flow: answer "No" to "previously administered?" → "Yes" to "receive today?"
 * This keeps the form in ViewModeInitial so the regular Save button works.
 */
export async function completeImmunisation(page: Page) {
  await openActivity(page, 'prenatal', 'immunisation');

  // The Tetanus tab should be available.
  const tetanusTab = page.locator('.link-section:has(.icon-activity-task.icon-tetanus-vaccine)');
  if (await tetanusTab.isVisible()) {
    await click(tetanusTab, page);
    await page.waitForTimeout(WAIT.elmRerender);
  }

  // Question 1: "Was Tetanus Dose 1 previously administered?" → No
  const yesNoInputs = page.locator('.form-input.yes-no');
  await yesNoInputs.first().waitFor({ timeout: 5000 });
  await click(yesNoInputs.first().locator('label', { hasText: 'No' }), page);
  await page.waitForTimeout(WAIT.elmRerender);

  // Question 2: "Will patient receive Tetanus Dose 1 today?" → Yes
  // This second question appears after answering "No" to the first.
  await yesNoInputs.nth(1).waitFor({ timeout: 5000 });
  await click(yesNoInputs.nth(1).locator('label', { hasText: 'Yes' }), page);
  await page.waitForTimeout(WAIT.elmRerender);

  // Save Tetanus tab → auto-switches to Overview tab.
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await click(saveBtn, page);
  await page.waitForTimeout(WAIT.sectionTransition);

  // Save Overview tab → navigates back to encounter page.
  await saveActivity(page, 'prenatal');
}

/**
 * Complete Medication: iterate through visible medication tabs.
 * Each tab: select whether medication was administered.
 * Creates: prenatal_iron, prenatal_folate, etc.
 */
export async function completeMedication(
  page: Page,
  options?: { preferIronFolate?: boolean },
): Promise<string[]> {
  await openActivity(page, 'prenatal', 'medication');

  const completedMeds: string[] = [];
  // Default order: fefol before iron/folate (fefol blocks both).
  // With preferIronFolate: iron+folate first (blocks fefol).
  const medicationIcons = options?.preferIronFolate
    ? ['calcium', 'iron', 'folate', 'fefol', 'mms', 'mebendezole']
    : ['calcium', 'fefol', 'folate', 'iron', 'mms', 'mebendezole'];

  for (const med of medicationIcons) {
    const tab = page.locator(`.link-section:has(.icon-activity-task.icon-${med})`);
    if (await tab.isVisible()) {
      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);

      // Each medication form has a "Not Administered" note selection or
      // administration toggle. For simplicity, try to save with default values.
      // First, check if there's a Yes/No toggle for administration.
      const yesLabel = page.locator('.form-input.yes-no label', { hasText: 'Yes' }).first();
      if (await yesLabel.isVisible()) {
        await click(yesLabel, page);
      } else {
        // Try selecting a reason for non-administration.
        const firstCheckbox = page.locator('.ui.checkbox label').first();
        if (await firstCheckbox.isVisible()) {
          await click(firstCheckbox, page);
        }
      }

      // Save this medication tab.
      const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
      if (await saveBtn.isVisible()) {
        await click(saveBtn, page);
        completedMeds.push(med);
        await page.waitForTimeout(WAIT.elmRerender);
      }
    }
  }

  // Wait for return to encounter page.
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });

  return completedMeds;
}

/**
 * Complete Laboratory for Nurse: iterate through visible lab test tabs.
 * Each test: interact with the form to complete it.
 * Creates: prenatal_hiv_test, prenatal_syphilis_test, etc.
 */
export async function completeLaboratoryNurse(
  page: Page,
  options?: {
    // HIV test performed at point of care with this result; omitted = not performed.
    hivResult?: 'positive' | 'negative';
    // Partner known as HIV positive and not on ARVs, saved LAST, so that
    // save alone has to raise the discordant partnership diagnosis.
    discordantPartnership?: boolean;
    // Record the partner as HIV positive and not on ARVs on the patient's OWN
    // HIV test, which is the other source of the discordant partnership. The
    // question is only asked while the partner's own result is unknown, so it
    // has to be answered on the HIV tab, before the partner tab is saved.
    partnerPositiveOnHIVTab?: boolean;
  },
): Promise<string[]> {
  const hivResult = options?.hivResult;
  const discordantPartnership = options?.discordantPartnership ?? false;
  const partnerPositiveOnHIVTab = options?.partnerPositiveOnHIVTab ?? false;
  await openActivity(page, 'prenatal', 'laboratory');

  const completedTests: string[] = [];

  // Iterate through all visible task tabs. We can't use icon classes because
  // Partner HIV, HIV, and HIV PCR all share the same icon-laboratory-hiv class.
  const allTabs = page.locator('.link-section');
  const tabLabels = await allTabs.allTextContents();
  const tabOrder = tabLabels.map((_, i) => i);
  if (discordantPartnership) {
    // Partner HIV is the first tab; move it to the end so it is saved last.
    const partnerIndex = tabLabels.findIndex(label => label.includes('Partner HIV'));
    tabOrder.push(...tabOrder.splice(partnerIndex, 1));
  }

  for (const i of tabOrder) {
    const tab = allTabs.nth(i);
    if (!(await tab.isVisible())) continue;

    // Skip if already completed.
    const isCompleted = await tab.evaluate(el =>
      el.classList.contains('completed'),
    ).catch(() => false);
    if (isCompleted) continue;

    // Skip if this is the currently active tab (already showing its form).
    const isActive = await tab.evaluate(el =>
      el.classList.contains('active'),
    ).catch(() => false);
    if (!isActive) {
      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    const tabLabel = tabLabels[i] || `tab-${i}`;

    // Answer yes/no fields by their specific CSS classes.
    // Fields appear sequentially: known-as-positive → test-performed → why-not → blood-smear.

    // Detect if this is the HIV tab (not Partner HIV, not HIV PCR).
    const isHivTab = hivResult !== undefined
      && /^\s*HIV\s*$/i.test(tabLabel)
      && !tabLabel.includes('Partner')
      && !tabLabel.includes('PCR');

    const isDiscordantPartnerTab = discordantPartnership && tabLabel.includes('Partner HIV');

    // 1. "Known as positive?" (HIV, Partner HIV, Hepatitis B) → No,
    //    except the discordant partner → Yes, not taking ARVs.
    const knownPositive = page.locator('.form-input.yes-no.known-as-positive');
    if (await knownPositive.isVisible().catch(() => false)) {
      await answerYesNo(page, 'known-as-positive', isDiscordantPartnerTab ? 'Yes' : 'No');
      await page.waitForTimeout(WAIT.elmRerender);
    }
    if (isDiscordantPartnerTab) {
      await answerYesNo(page, 'partner-taking-arv', 'No');
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // 2. "Will this test be performed today?"
    const testPerformed = page.locator('.form-input.yes-no.test-performed');
    if (await testPerformed.isVisible().catch(() => false)) {
      if (isHivTab) {
        // HIV tab: perform the test at point of care.
        await click(testPerformed.locator('label', { hasText: 'Yes' }), page);
        await page.waitForTimeout(WAIT.elmRerender);

        // "Immediate result?" → Yes (Point of Care) to satisfy immediateResult check.
        const immediateResult = page.locator('.form-input.yes-no.immediate-result');
        if (await immediateResult.isVisible({ timeout: 2000 }).catch(() => false)) {
          await click(immediateResult.locator('label').first(), page);
          await page.waitForTimeout(WAIT.elmRerender);
        }

        // Select result.
        const resultSelect = page.locator('select.form-input').first();
        if (await resultSelect.isVisible({ timeout: 2000 }).catch(() => false)) {
          const resultOption = resultSelect.locator('option', {
            hasText: hivResult === 'positive' ? 'Positive' : 'Negative',
          });
          if (await resultOption.count() > 0) {
            const val = await resultOption.getAttribute('value');
            if (val) await resultSelect.selectOption(val);
          }
          await page.waitForTimeout(WAIT.formInteraction);
        }

        // "Does the health center have an ARV services program?" → Yes
        const hivProgram = page.locator('.form-input.yes-no.hiv-program');
        if (await hivProgram.isVisible({ timeout: 2000 }).catch(() => false)) {
          await click(hivProgram.locator('label', { hasText: 'Yes' }), page);
          await page.waitForTimeout(WAIT.formInteraction);
        }

        // A negative result while the partner test is still unrecorded asks
        // "Is partner known to be HIV positive?". Answered No, the partner
        // tab saved later is what carries the diagnosis; answered Yes, the
        // partner signs on this test carry it on their own.
        const partnerPositive = page.locator('.form-input.yes-no.partner-hiv-positive');
        if (await partnerPositive.isVisible({ timeout: 2000 }).catch(() => false)) {
          await answerYesNo(page, 'partner-hiv-positive', partnerPositiveOnHIVTab ? 'Yes' : 'No');
          await page.waitForTimeout(WAIT.formInteraction);

          if (partnerPositiveOnHIVTab) {
            await answerYesNo(page, 'partner-taking-arv', 'No');
            await page.waitForTimeout(WAIT.formInteraction);
          }
        }
      } else {
        // All other tabs: test not performed.
        await click(testPerformed.locator('label', { hasText: 'No' }), page);
        await page.waitForTimeout(WAIT.elmRerender);
      }
    }

    // 3. "Why not?" reason checkbox → select first option (only when test not performed)
    const whyNot = page.locator('.why-not .ui.checkbox label').first();
    if (await whyNot.isVisible().catch(() => false)) {
      await click(whyNot, page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // 4. "Did you perform a blood smear?" (Malaria only) → No
    const bloodSmear = page.locator('.form-input.yes-no.got-results-previously');
    if (await bloodSmear.isVisible().catch(() => false)) {
      await click(bloodSmear.locator('label', { hasText: 'No' }), page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    // Save this lab test tab.
    const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
    if (await saveBtn.isVisible()) {
      await click(saveBtn, page);
      completedTests.push(tabLabel);
      await page.waitForTimeout(WAIT.elmRerender);
    }
  }

  // Wait for return to encounter page.
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });

  return completedTests;
}

/**
 * Open a saved lab test from the encounter page, change its answers with
 * `answer`, and save it.
 */
async function correctLabTest(
  page: Page,
  tabLabel: RegExp,
  answer: () => Promise<void>,
): Promise<void> {
  // The correction can follow an activity, and Laboratory is opened from the
  // encounter page, so step back to it when an activity is still on screen.
  const activityPage = page.locator('div.page-activity.prenatal');
  if (await activityPage.isVisible({ timeout: 1000 }).catch(() => false)) {
    await click(page.locator('.icon-back').first(), page);
    await page
      .locator('div.page-encounter.prenatal')
      .waitFor({ timeout: 10000 });
  }

  // Every lab test has been saved by now, so Laboratory is listed under the
  // encounter's completed activities rather than its pending ones.
  await click(page.locator('#completed-tab'), page);
  await page.waitForTimeout(WAIT.elmRerender);

  await openActivity(page, 'prenatal', 'laboratory');

  const tab = page.locator('.link-section').filter({ hasText: tabLabel });
  await click(tab.first(), page);
  await page.waitForTimeout(WAIT.elmRerender);

  await answer();

  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await click(saveBtn, page);
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });

  // The tab the encounter page opens with, so what follows finds the
  // activities that are still pending.
  await click(page.locator('#pending-tab'), page);
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Correct the patient's own HIV test to "known as positive" and save it.
 *
 * The answer means the patient is HIV positive and no test is performed, so
 * the result and the questions asked under it are withdrawn from the screen.
 * What they held has to go with them: read back, the partner answers of the
 * negative test they replaced diagnose a discordant partnership and offer
 * PrEP to a woman who is HIV positive.
 */
export async function correctHIVTestToKnownPositive(page: Page): Promise<void> {
  await correctLabTest(page, /^\s*HIV\s*$/, async () => {
    await answerYesNo(page, 'known-as-positive', 'Yes');
    await page.waitForTimeout(WAIT.elmRerender);
  });
}

/**
 * Correct the Partner HIV test and save it: the partner is tested today at
 * point of care with a negative result, or tested today with the sample sent to
 * the lab, or known as HIV positive and not taking ARVs.
 */
export async function correctPartnerHIVTest(
  page: Page,
  partner: 'tested-negative' | 'sent-to-lab' | 'known-positive',
): Promise<void> {
  await correctLabTest(page, /Partner HIV/, async () => {
    if (partner === 'known-positive') {
      await answerYesNo(page, 'known-as-positive', 'Yes');
      await page.waitForTimeout(WAIT.elmRerender);
      await answerYesNo(page, 'partner-taking-arv', 'No');
      await page.waitForTimeout(WAIT.formInteraction);
      return;
    }

    await answerYesNo(page, 'known-as-positive', 'No');
    await page.waitForTimeout(WAIT.elmRerender);
    await answerYesNo(page, 'test-performed', 'Yes');
    await page.waitForTimeout(WAIT.elmRerender);

    // "Immediate result?" → Lab for a sample sent to the lab, Point of Care
    // otherwise. The answer is checked before saving, so the correction that
    // follows starts from the run asked for.
    const immediateResult = page.locator('.form-input.yes-no.immediate-result');
    const option = immediateResult
      .locator('div.column')
      .filter({ hasText: partner === 'sent-to-lab' ? /^\s*Lab\s*$/ : /^\s*Point of Care\s*$/ });
    await click(option.locator('label'), page);
    await page.waitForTimeout(WAIT.elmRerender);
    await expect(option.locator('input'), 'the immediate result answer should be selected').toHaveClass(/checked/);
    if (partner === 'sent-to-lab') {
      return;
    }

    const resultSelect = page.locator('select.form-input').first();
    const negative = await resultSelect
      .locator('option', { hasText: 'Negative' })
      .getAttribute('value');
    await resultSelect.selectOption(negative!);
    await page.waitForTimeout(WAIT.formInteraction);
  });
}

/**
 * Complete Laboratory for Nurse, ordering tests for lab processing.
 * Unlike completeLaboratoryNurse (which declines all tests), this helper
 * answers "Yes" to performing each test and selects "Lab" (not Point of Care)
 * for the immediate-result question. This leaves results pending for a Lab
 * Technician to enter later via Case Management.
 * Creates: prenatal_hiv_test, prenatal_syphilis_test, etc. with executionNote=RunToday.
 *
 * `bloodSmearAtLab` orders the malaria test the other way round: the rapid
 * test is not run, a reason is given for that, and a blood smear is taken and
 * sent to the lab. It is the one order that reaches the lab technician
 * carrying a reason a test was not performed.
 */
export async function completeLaboratoryNurseForLab(
  page: Page,
  options?: {
    hivPointOfCareNegative?: boolean;
    bloodSmearAtLab?: boolean;
    onlyTabs?: string[];
  },
): Promise<string[]> {
  const hivPointOfCareNegative = options?.hivPointOfCareNegative ?? false;
  const bloodSmearAtLab = options?.bloodSmearAtLab ?? false;
  // Ordering every test is most of the time this helper spends. A caller that
  // needs only one of them can say so.
  const onlyTabs = options?.onlyTabs;
  let hivPointOfCareDone = false;
  let bloodSmearDone = false;
  await openActivity(page, 'prenatal', 'laboratory');

  const completedTests: string[] = [];
  const allTabs = page.locator('.link-section');
  const tabCount = await allTabs.count();

  for (let i = 0; i < tabCount; i++) {
    const tab = allTabs.nth(i);
    if (!(await tab.isVisible())) continue;

    const isCompleted = await tab.evaluate(el =>
      el.classList.contains('completed'),
    ).catch(() => false);
    if (isCompleted) continue;

    const isActive = await tab.evaluate(el =>
      el.classList.contains('active'),
    ).catch(() => false);
    if (!isActive) {
      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    const tabLabel = (await tab.textContent()) || `tab-${i}`;

    if (onlyTabs && !onlyTabs.includes(tabLabel.trim())) continue;

    // 1. "Known as positive?" (HIV, Partner HIV, Hepatitis B) → No
    const knownPositive = page.locator('.form-input.yes-no.known-as-positive');
    if (await knownPositive.isVisible().catch(() => false)) {
      await click(knownPositive.locator('label', { hasText: 'No' }), page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    // The patient's own HIV test can be run point of care while the rest go to
    // the lab. That mix is what puts a partner result in the recurrent phase
    // while the patient's own result is already known.
    const isHivTab = hivPointOfCareNegative && /^\s*HIV\s*$/i.test(tabLabel);
    const isBloodSmearTab = bloodSmearAtLab && /^\s*Malaria\s*$/i.test(tabLabel);

    // 2. "Will this test be performed today?" → Yes, except the malaria test
    // the caller asked for a blood smear on, which is not performed.
    const testPerformed = page.locator('.form-input.yes-no.test-performed');
    if (await testPerformed.isVisible().catch(() => false)) {
      await click(
        testPerformed.locator('label', { hasText: isBloodSmearTab ? 'No' : 'Yes' }),
        page,
      );
      await page.waitForTimeout(WAIT.elmRerender);
    }

    // 2b. The reason the rapid test was not run, and the blood smear taken
    // in its place. The reason belongs to the rapid test alone - the smear is
    // taken, and its result is what the lab is being asked for.
    if (isBloodSmearTab) {
      const whyNot = page.locator('.why-not .ui.checkbox label').first();
      await whyNot.waitFor({ timeout: 5000 });
      await click(whyNot, page);
      await page.waitForTimeout(WAIT.formInteraction);

      const bloodSmear = page.locator('.form-input.yes-no.got-results-previously');
      await bloodSmear.waitFor({ timeout: 5000 });
      await click(bloodSmear.locator('label', { hasText: 'Yes' }), page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    // 3. "Immediate result?" → Lab (the "No" side of the bool input), or
    // Point of Care for the HIV test when asked for.
    const immediateResult = page.locator('.form-input.yes-no.immediate-result');
    if (await immediateResult.isVisible().catch(() => false)) {
      if (isHivTab) {
        // First label is the "Yes" side: Point of Care.
        await click(immediateResult.locator('label').first(), page);
        await page.waitForTimeout(WAIT.elmRerender);

        const resultSelect = page.locator('select.form-input').first();
        await resultSelect.waitFor({ timeout: 5000 });
        const negOption = resultSelect.locator('option', { hasText: 'Negative' });
        const negValue = await negOption.first().getAttribute('value');
        if (!negValue) {
          throw new Error('HIV test: no Negative option to select');
        }
        await resultSelect.selectOption(negValue);
        await page.waitForTimeout(WAIT.formInteraction);
        hivPointOfCareDone = true;

        // With the partner's own test still pending, a negative result on the
        // patient's test asks her whether her partner is HIV positive. Answer
        // No, so the diagnosis can only come from the partner's lab result.
        const partnerHivPositive = page.locator('.form-input.yes-no.partner-hiv-positive');
        if (await partnerHivPositive.isVisible({ timeout: 2000 }).catch(() => false)) {
          await click(partnerHivPositive.locator('label', { hasText: 'No' }), page);
          await page.waitForTimeout(WAIT.formInteraction);
        }
      } else {
        await click(immediateResult.locator('label', { hasText: 'Lab' }), page);
        await page.waitForTimeout(WAIT.elmRerender);
      }
    }

    // 4. "Urine Dipstick variant?" → Short Dip (checkbox, appears for Urine Dipstick)
    const shortDip = page.locator('.ui.checkbox label', { hasText: /^Short Dip$/i });
    if (await shortDip.isVisible().catch(() => false)) {
      await click(shortDip, page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // 5. "Was this test performed before a meal?" → No (Random Blood Sugar only)
    const patientFasted = page.locator('.form-input.yes-no.patient-fasted');
    if (await patientFasted.isVisible().catch(() => false)) {
      await click(patientFasted.locator('label', { hasText: 'No' }), page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // Save this lab test tab. An incomplete form leaves the button disabled,
    // which Elm renders as a class and no click handler rather than the
    // disabled attribute - so it is still visible, still clickable, and the
    // click does nothing. Matching on the class is what tells the two apart.
    const saveBtn = page.locator(
      'button.ui.fluid.primary.button:not(.disabled)',
      { hasText: 'Save' },
    );
    if (await saveBtn.isVisible()) {
      await click(saveBtn, page);
      completedTests.push(tabLabel);
      if (isBloodSmearTab) {
        bloodSmearDone = true;
      }
      await page.waitForTimeout(WAIT.elmRerender);
    }
  }

  // A caller asking for the point-of-care HIV test is asking for a specific
  // mix of immediate and lab results. Falling back to sending that test to the
  // lab as well would leave the caller's test passing while proving nothing, so
  // say so instead.
  if (hivPointOfCareNegative && !hivPointOfCareDone) {
    throw new Error(
      `HIV test was not run point of care. Tabs seen: ${completedTests.join(', ')}`,
    );
  }

  // Same reasoning: without the smear order there is nothing pending for the
  // lab technician to be asked about, and the caller's assertions would hold
  // against any code at all.
  if (bloodSmearAtLab && !bloodSmearDone) {
    throw new Error(
      `No blood smear was ordered on the malaria test. Tabs seen: ${completedTests.join(', ')}`,
    );
  }

  // Saving the last tab returns to the encounter page; a caller that ordered
  // only some of them is still on the activity and goes back itself.
  if (!onlyTabs) {
    await page
      .locator('div.page-encounter.prenatal')
      .waitFor({ timeout: 10000 });
  }
  return completedTests;
}

/**
 * Complete Lab Results as Lab Technician: iterate through visible lab test
 * tabs on the LabResults recurrent activity page. For each test:
 * 1. Confirm the test was run ("Yes" to test-performed).
 * 2. Enter a result (select from dropdown or fill a numeric input).
 * 3. Save.
 * Returns the list of completed test tab labels.
 */
/**
 * Complete the tabs of an open recurrent-phase lab activity as whoever is
 * signed in — "Lab Results", or "Lab Results Follow Ups", which asks the
 * questions a lab technician left for the nurse. The two activities and the
 * two roles are shown different questions on the same tab layout, so every
 * step below is guarded on the field being visible.
 */
export async function completeLabResults(
  page: Page,
  options?: {
    checkGlucoseRange?: boolean;
    hemoglobinCount?: string;
    negativeResultTests?: string[];
  },
): Promise<string[]> {
  const checkGlucoseRange = options?.checkGlucoseRange ?? false;
  // Above 11 g/dL, so no anemia is diagnosed unless a caller asks for it.
  const hemoglobinCount = options?.hemoglobinCount ?? '12';
  // Tabs, by their label, whose result should be Negative. The generic pass
  // below takes the first real option of a dropdown, which is Positive for a
  // test result, so a test that must not be diagnosed has to be named here.
  const negativeResultTests = options?.negativeResultTests ?? [];
  const completedTests: string[] = [];
  const allTabs = page.locator('.link-section');
  const tabCount = await allTabs.count();

  for (let i = 0; i < tabCount; i++) {
    const tab = allTabs.nth(i);
    if (!(await tab.isVisible())) continue;

    const isCompleted = await tab.evaluate(el =>
      el.classList.contains('completed'),
    ).catch(() => false);
    if (isCompleted) continue;

    const isActive = await tab.evaluate(el =>
      el.classList.contains('active'),
    ).catch(() => false);
    if (!isActive) {
      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    const tabLabel = (await tab.textContent()) || `tab-${i}`;

    await confirmTestPerformed(page);

    // Matched loosely: a tab is labelled by its test, and some carry the
    // method too - the syphilis tab reads "Syphilis - RPR".
    const wantsNegative = negativeResultTests.some(name =>
      tabLabel.trim().toLowerCase().includes(name.trim().toLowerCase()),
    );
    if (wantsNegative) {
      const resultSelect = page.locator('select.form-input').first();
      if (await resultSelect.isVisible().catch(() => false)) {
        const negOption = resultSelect.locator('option', { hasText: 'Negative' });
        const negValue = await negOption.first().getAttribute('value');
        if (!negValue) {
          throw new Error(`${tabLabel.trim()} test: no Negative option to select`);
        }
        await resultSelect.selectOption(negValue);
        await page.waitForTimeout(WAIT.formInteraction);
      }
    }

    // 2. Enter result — fill all visible select dropdowns and numeric inputs.
    // The select element itself has class "form-input select" (not a wrapper).
    const allSelects = page.locator('select.form-input');
    const selectCount = await allSelects.count();
    for (let s = 0; s < selectCount; s++) {
      const sel = allSelects.nth(s);
      if (await sel.isVisible().catch(() => false)) {
        const opts = sel.locator('option');
        const oCount = await opts.count();
        if (oCount > 1) {
          const currentVal = await sel.inputValue();
          if (!currentVal) {
            const val = await opts.nth(1).getAttribute('value');
            if (val !== null) {
              await sel.selectOption(val);
              await page.waitForTimeout(WAIT.formInteraction);
            }
          }
        }
      }
    }

    // Numeric inputs (hemoglobin count, random blood sugar, etc.)
    // Elm renders these as: <div class="form-input measurement <id>"><input type="number" ...>
    const numericInputs = page.locator('.form-input.measurement input[type="number"]');
    const numCount = await numericInputs.count();
    for (let n = 0; n < numCount; n++) {
      const numInput = numericInputs.nth(n);
      if (await numInput.isVisible().catch(() => false)) {
        const currentVal = await numInput.inputValue();
        if (!currentVal) {
          if (await isGlucoseInput(numInput)) {
            if (checkGlucoseRange) {
              await expectGlucoseRangeRefusesMillimoles(page);
            } else {
              await numInput.fill(GLUCOSE_IN_RANGE);
            }
          } else if (await isHemoglobinInput(numInput)) {
            await numInput.fill(hemoglobinCount);
          } else {
            await numInput.fill('12');
          }
          await page.waitForTimeout(WAIT.formInteraction);
        }
      }
    }

    // "Does the health center have an ARV services program?" → Yes (HIV only).
    const hivProgram = page.locator('.form-input.yes-no.hiv-program');
    if (await hivProgram.isVisible({ timeout: 1000 }).catch(() => false)) {
      await click(hivProgram.locator('label', { hasText: 'Yes' }), page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // "Is partner taking ARVs?" → No. Partner HIV only, and only for a nurse:
    // a lab technician does not answer the follow up questions, they are left
    // for the nurse in the "Lab Results Follow Ups" activity. A positive
    // partner who is not on ARVs is the discordant-partnership condition.
    const partnerTakingArv = page.locator('.form-input.yes-no.partner-taking-arv');
    if (await partnerTakingArv.isVisible({ timeout: 1000 }).catch(() => false)) {
      await click(partnerTakingArv.locator('label', { hasText: 'No' }), page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // Conditional symptom/sign checkboxes (e.g., Syphilis positive → symptoms).
    // Select "None of these" if visible.
    const noneCheckbox = page.locator('.ui.checkbox label', { hasText: /^None of these$/i });
    if (await noneCheckbox.isVisible({ timeout: 1000 }).catch(() => false)) {
      await click(noneCheckbox, page);
      await page.waitForTimeout(WAIT.formInteraction);
    }

    // Save this lab test tab. As in completeLaboratoryNurseForLab, an
    // incomplete form leaves the button disabled as a class rather than as the
    // disabled attribute, so it stays visible and clickable and the click does
    // nothing - matching on the class is what keeps such a tab out of
    // completedTests.
    const saveBtn = page.locator(
      'button.ui.fluid.primary.button:not(.disabled)',
      { hasText: 'Save' },
    );
    if (await saveBtn.isVisible()) {
      await click(saveBtn, page);
      completedTests.push(tabLabel);
      await page.waitForTimeout(WAIT.elmRerender);
    }
  }

  return completedTests;
}

/**
 * Enter one test's result on the open recurrent Laboratory activity (the
 * nurse's lab results, or the lab technician's), then save that test.
 *
 * `result` gives the form's fields in order: a dropdown takes the option
 * with that exact text, a number input takes the number. Examples:
 * `enterLabResult(page, 'Hepatitis B', 'Positive')`,
 * `enterLabResult(page, 'Blood Group', ['A', '+'])`.
 */
export async function enterLabResult(
  page: Page,
  testLabel: string,
  result: string | string[],
): Promise<void> {
  await click(page.locator('.link-section', { hasText: testLabel }).first(), page);
  await page.waitForTimeout(WAIT.elmRerender);
  await confirmTestPerformed(page);
  await fillLabResultFields(page, testLabel, [result].flat());
  await saveLabResultForm(page, testLabel);
  await dismissWarningPopup(page);
}

/**
 * "Will this test be performed today?" → Yes. Only a lab technician is asked
 * this, and answering it records the run as confirmed by them.
 */
async function confirmTestPerformed(page: Page): Promise<void> {
  const testPerformed = page.locator('.form-input.yes-no.test-performed');
  if (await testPerformed.isVisible().catch(() => false)) {
    await click(testPerformed.locator('label', { hasText: 'Yes' }), page);
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/**
 * Fill the open result form's dropdowns and number inputs in page order.
 * Fields are looked up again for each value, because a value can reveal the
 * next field.
 */
async function fillLabResultFields(page: Page, testLabel: string, values: string[]): Promise<void> {
  const fields = page.locator(
    'div.page-activity select:visible, div.page-activity input[type="number"]:visible',
  );
  for (let k = 0; k < values.length; k++) {
    if ((await fields.count()) <= k) {
      throw new Error(`${testLabel}: the result form has no field for value ${k + 1} ("${values[k]}")`);
    }
    const field = fields.nth(k);
    if ((await field.evaluate(el => el.tagName)) === 'SELECT') {
      await field.selectOption({ label: values[k] });
    } else {
      await field.fill(values[k]);
    }
    await page.waitForTimeout(WAIT.formInteraction);
  }
}

/**
 * Elm renders an incomplete form's Save without the "active" class and
 * without an onClick, so a click would do nothing. Say so instead.
 */
async function saveLabResultForm(page: Page, testLabel: string): Promise<void> {
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 10000 });
  if (!(await saveBtn.evaluate(el => el.classList.contains('active')))) {
    const counter = await page.locator('.tasks-count').textContent().catch(() => null);
    throw new Error(
      `${testLabel}: the result form still has unanswered questions` +
        (counter ? ` (${counter.trim()})` : '') +
        ', so its Save button is inactive',
    );
  }
  await click(saveBtn, page);
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Dismiss the warning popup that may open with Next Steps
 * (e.g., "Depression not Likely").
 */
export async function dismissWarningPopup(page: Page) {
  const warningContinue = page.locator('button', { hasText: 'Continue' });
  if (await warningContinue.isVisible({ timeout: 2000 }).catch(() => false)) {
    await warningContinue.click({ force: true });
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/** One answer per "Have you referred the patient to …?" question. */
export type ReferralAnswer = 'Yes' | 'No';

/**
 * Answer the open Referral form's "Have you referred the patient to …?"
 * questions, in the order the form shows them (the hospital comes first).
 *
 * A Yes answers the questions it reveals with Yes (referral form handed,
 * accompanied). A No ticks `reason`, "Client refused" unless given.
 * Throws when the form asks more or fewer questions than there are answers.
 */
export async function answerReferral(
  page: Page,
  answers: ReferralAnswer[],
  options?: { reason?: string },
): Promise<void> {
  const form = page.locator('.ui.form.referral');
  await form.waitFor({ timeout: 10000 });
  const questions = form.locator('.form-input.yes-no.referral');
  const questionCount = await questions.count();
  if (questionCount !== answers.length) {
    throw new Error(
      `Referral form asks ${questionCount} referral question(s), ` +
        `but ${answers.length} answer(s) were given`,
    );
  }

  const reason = options?.reason ?? 'Client refused';
  for (let i = 0; i < answers.length; i++) {
    const question = questions.nth(i);
    await click(question.locator('label', { hasText: answers[i] }), page);
    await page.waitForTimeout(WAIT.formInteraction);

    // The inputs an answer reveals sit right after its question.
    if (answers[i] === 'Yes') {
      await click(followingInput(question, 'hand-referral-form').locator('label', { hasText: 'Yes' }), page);
      await page.waitForTimeout(WAIT.formInteraction);

      // Only some places ask about accompanying; an accompany question past the
      // next place's question belongs to that place.
      const accompany = followingInput(question, 'accompany-to-hc');
      if (await accompany.count() > 0 && (await precedesNextPlace(accompany, questions, i))) {
        await click(accompany.locator('label', { hasText: 'Yes' }), page);
        await page.waitForTimeout(WAIT.formInteraction);
      }
    } else {
      await click(
        question.locator(
          `xpath=following::div[contains(concat(' ', normalize-space(@class), ' '), ' checkbox ')]` +
            `[.//label[normalize-space()='${reason}']][1]//label`,
        ),
        page,
      );
      await page.waitForTimeout(WAIT.formInteraction);
    }
  }
}

/** The first `.form-input.<cls>` after `from` in the page. */
function followingInput(from: Locator, cls: string): Locator {
  return from.locator(
    `xpath=following::div[contains(concat(' ', normalize-space(@class), ' '), ' form-input ')]` +
      `[contains(concat(' ', normalize-space(@class), ' '), ' ${cls} ')][1]`,
  );
}

/** True when `input` comes before the referral question after question `index`. */
async function precedesNextPlace(input: Locator, questions: Locator, index: number): Promise<boolean> {
  if (index + 1 >= (await questions.count())) return true;
  const nextQuestion = await questions.nth(index + 1).elementHandle();
  return input.evaluate(
    (el, next) => !!next && (el.compareDocumentPosition(next) & Node.DOCUMENT_POSITION_FOLLOWING) !== 0,
    nextQuestion,
  );
}

/**
 * Complete NextSteps: iterate through visible sub-task tabs.
 * With { referral: ['No', 'Yes'] }: answer the Referral form with
 * answerReferral instead of Yes everywhere.
 * Creates: appointment_confirmation, prenatal_follow_up, prenatal_send_to_hc, etc.
 */
export async function completeNextSteps(
  page: Page,
  options?: { referral?: ReferralAnswer[] },
): Promise<string[]> {
  // For CHW encounters with no danger signs, the icon changes to
  // "appointment-confirmation" instead of "next-steps".
  // For subsequent encounters with no diagnoses, NextSteps may not appear at all.
  const nextStepsIcon = page.locator('.icon-task-next-steps');
  const appointmentIcon = page.locator('.icon-task-appointment-confirmation');
  if (NEXT_STEPS_URL.test(page.url())) {
    // Already open: a CHW's danger sign leads straight here.
  } else if (await nextStepsIcon.isVisible({ timeout: 1000 }).catch(() => false)) {
    await openActivity(page, 'prenatal', 'next-steps');
  } else if (await appointmentIcon.isVisible({ timeout: 1000 }).catch(() => false)) {
    await openActivity(page, 'prenatal', 'appointment-confirmation');
  } else {
    // NextSteps not available for this encounter type/state.
    return [];
  }

  await dismissWarningPopup(page);

  const completedSteps: string[] = [];
  const nextStepIcons = [
    { icon: 'next-steps-send-to-hc', name: 'appointmentConfirmation' }, // AppointmentConfirmation uses send-to-hc icon!
    { icon: 'next-steps-follow-up', name: 'followUp' },
    { icon: 'next-steps-referral', name: 'sendToHC' },
    { icon: 'next-steps-health-education', name: 'healthEducation' },
    { icon: 'next-steps-treatment', name: 'medicationDistribution' },
    { icon: 'next-steps-next-visit', name: 'nextVisit' },
    { icon: 'next-steps-wait', name: 'wait' },
  ];

  for (const step of nextStepIcons) {
    const tab = page.locator(`.link-section:has(.icon-activity-task.icon-${step.icon})`);
    if (await tab.isVisible()) {
      const isCompleted = await tab.evaluate(el => el.classList.contains('completed')).catch(() => false);
      if (isCompleted) continue;

      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);

      // Handle each NextSteps sub-task type.
      if (step.name === 'appointmentConfirmation') {
        // Select an appointment date via calendar popup.
        const dateInput = page.locator('.form-input.date');
        if (await dateInput.isVisible()) {
          const appointmentDate = new Date();
          appointmentDate.setDate(appointmentDate.getDate() + 30);
          await setDate(page, appointmentDate, '.form-input.date');
        }
      } else if (step.name === 'followUp') {
        // Select a follow-up period (e.g., "3 Days").
        const firstOption = page.locator('.ui.checkbox label').first();
        if (await firstOption.isVisible()) {
          await click(firstOption, page);
        }
      } else if (step.name === 'sendToHC') {
        if (options?.referral) {
          await answerReferral(page, options.referral);
        }
        // Referral form — answer Yes/No fields sequentially.
        // Some fields appear conditionally after answering "Yes" to previous ones.
        for (let round = 0; round < 5; round++) {
          const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
          const yesCount = await yesLabels.count();
          let clicked = false;
          for (let i = 0; i < yesCount; i++) {
            const label = yesLabels.nth(i);
            // Skip if parent already has a checked radio.
            const parent = label.locator('..');
            const isChecked = await parent.locator('input.checked').count() > 0;
            if (!isChecked) {
              await click(label, page);
              clicked = true;
              await page.waitForTimeout(WAIT.elmRerender);
            }
          }
          if (!clicked) break;
        }
      } else if (step.name === 'healthEducation') {
        // Health education — answer Yes/No fields.
        const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
        const yesCount = await yesLabels.count();
        for (let i = 0; i < yesCount; i++) {
          await click(yesLabels.nth(i), page);
        }
      } else if (step.name === 'medicationDistribution') {
        // Medication distribution — try to fill the form.
        const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
        const yesCount = await yesLabels.count();
        for (let i = 0; i < yesCount; i++) {
          await click(yesLabels.nth(i), page);
        }
        // Select recommended treatment if checkbox is visible.
        const treatmentCheckbox = page.locator('.ui.checkbox label').first();
        if (await treatmentCheckbox.isVisible()) {
          await click(treatmentCheckbox, page);
        }
      } else if (step.name === 'nextVisit') {
        // Next visit date — auto-calculated, just save.
        // May have a date input or just display the calculated date.
        const dateInput = page.locator('.form-input.date');
        if (await dateInput.isVisible()) {
          const nextDate = new Date();
          nextDate.setDate(nextDate.getDate() + 30);
          await setDate(page, nextDate, '.form-input.date');
        }
      } else if (step.name === 'wait') {
        // Wait has no form inputs. It shows "Pause Encounter" button instead of "Save".
        // Clicking it closes the encounter and navigates to PinCodePage.
        const pauseBtn = page.locator('div.actions button', { hasText: 'Pause Encounter' });
        if (await pauseBtn.isVisible({ timeout: 2000 }).catch(() => false)) {
          await click(pauseBtn, page);
          completedSteps.push(step.name);
          // App navigates to PinCodePage after pause — return immediately.
          await page.waitForTimeout(WAIT.pageNavigation);
          return completedSteps;
        }
      }

      // Save this sub-task.
      const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
      if (await saveBtn.isVisible({ timeout: 2000 }).catch(() => false)) {
        await click(saveBtn, page);
        completedSteps.push(step.name);
        await page.waitForTimeout(WAIT.elmRerender);
      }
    }
  }

  // After saving the last tab, the app may return to the encounter page
  // OR navigate to the progress report (if all activities are now done).
  // Accept either destination.
  await Promise.race([
    page.locator('div.page-encounter.prenatal').waitFor({ timeout: 15000 }),
    page.locator('div.page-activity.prenatal').waitFor({ state: 'hidden', timeout: 15000 }),
  ]).catch(() => {});
  await page.waitForTimeout(WAIT.elmRerender);

  return completedSteps;
}

// ---------------------------------------------------------------------------
// Subsequent/Postpartum activity helpers
// ---------------------------------------------------------------------------

/**
 * Complete every Next Steps task the recurrent encounter offers.
 *
 * Each task is its own tab with its own Save button, and the button only
 * carries an onClick once every question the task asks is answered. Answering
 * "Yes" everywhere keeps the encounter on the path where a medication is
 * handed over and nothing is refused. With { referral: ['No'] }, the Referral
 * form is answered with answerReferral instead.
 *
 * Returns the labels of the tasks that were saved.
 */
export async function completeRecurrentNextSteps(
  page: Page,
  options?: { referral?: ReferralAnswer[] },
): Promise<string[]> {
  await openActivity(page, 'prenatal', 'next-steps');
  await dismissWarningPopup(page);

  const completedTasks: string[] = [];
  const allTabs = page.locator('.link-section');
  const tabCount = await allTabs.count();

  for (let i = 0; i < tabCount; i++) {
    const tab = allTabs.nth(i);
    if (!(await tab.isVisible())) continue;

    const isCompleted = await tab.evaluate(el =>
      el.classList.contains('completed'),
    ).catch(() => false);
    if (isCompleted) continue;

    const isActive = await tab.evaluate(el =>
      el.classList.contains('active'),
    ).catch(() => false);
    if (!isActive) {
      await click(tab, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }

    const tabLabel = (await tab.textContent()) || `tab-${i}`;

    if (options?.referral && (await page.locator('.ui.form.referral').isVisible().catch(() => false))) {
      await answerReferral(page, options.referral);
    }

    // Answering one question can reveal another, so keep going until a pass
    // leaves nothing unanswered.
    for (let pass = 0; pass < 5; pass++) {
      const boolInputs = page.locator('.form-input.yes-no');
      const boolCount = await boolInputs.count();
      let answeredOne = false;

      for (let b = 0; b < boolCount; b++) {
        const boolInput = boolInputs.nth(b);
        if (!(await boolInput.isVisible().catch(() => false))) continue;
        // A chosen option carries the "checked" class on its radio.
        const alreadyAnswered = await boolInput.locator('input.checked').count();
        if (alreadyAnswered > 0) continue;

        await click(boolInput.locator('label', { hasText: 'Yes' }).first(), page);
        await page.waitForTimeout(WAIT.formInteraction);
        answeredOne = true;
      }

      if (!answeredOne) break;
    }

    // Elm renders a disabled Save without an onClick, so clicking one does
    // nothing and the test would hang on the next step. Say which task was
    // left incomplete instead.
    const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
    await saveBtn.waitFor({ timeout: 10000 });
    const saveActive = await saveBtn.evaluate(el => el.classList.contains('active'));
    if (!saveActive) {
      const counter = await page.locator('.tasks-count').textContent().catch(() => null);
      throw new Error(
        `Next Steps task "${tabLabel.trim()}" still has unanswered questions` +
          (counter ? ` (${counter.trim()})` : '') +
          ', so its Save button is inactive',
      );
    }

    await saveSubTask(page);
    completedTasks.push(tabLabel.trim());
  }

  return completedTasks;
}


/**
 * Complete TreatmentReview: iterate through medication review tabs.
 * Creates: medication
 */
export async function completeTreatmentReview(page: Page) {
  await openActivity(page, 'prenatal', 'prior-treatment');

  // Treatment review has tabs for each medication type being reviewed.
  // All tabs use icon-medication class.
  // Iterate through visible tabs and answer "Taking as prescribed? → Yes".
  const tabs = page.locator('.link-section:has(.icon-activity-task.icon-medication)');
  const tabCount = await tabs.count();

  for (let i = 0; i < tabCount; i++) {
    const tab = tabs.nth(i);
    const isCompleted = await tab.evaluate(el => el.classList.contains('completed')).catch(() => false);
    if (isCompleted) continue;

    await click(tab, page);
    await page.waitForTimeout(WAIT.elmRerender);

    // Answer all Yes/No questions on this tab with "Yes".
    const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
    const yesCount = await yesLabels.count();
    for (let j = 0; j < yesCount; j++) {
      await click(yesLabels.nth(j), page);
      await page.waitForTimeout(WAIT.quickInput);
    }

    const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
    if (await saveBtn.isVisible()) {
      await click(saveBtn, page);
      await page.waitForTimeout(WAIT.elmRerender);
    }
  }

  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 10000 });
}

/**
 * Complete Breastfeeding: answer breastfeeding questions.
 * Creates: prenatal_breastfeeding
 */
export async function completeBreastfeeding(page: Page) {
  await openActivity(page, 'prenatal', 'breastfeeding');

  // "Are you breastfeeding?" → Yes (triggers 5 more questions).
  await answerYesNo(page, 'is-breastfeeding', 'Yes');
  await page.waitForTimeout(WAIT.elmRerender);

  // Answer the follow-up questions.
  await answerYesNo(page, 'breastfed-first-hour', 'Yes');
  await answerYesNo(page, 'breast-pain', 'No');
  await answerYesNo(page, 'breast-redness', 'No');
  await answerYesNo(page, 'enough-milk', 'Yes');
  await answerYesNo(page, 'latching-well', 'Yes');

  await saveActivity(page, 'prenatal');
}

/**
 * Complete SpecialityCare (if visible).
 * Creates: prenatal_speciality_care
 */
export async function completeSpecialityCare(page: Page): Promise<boolean> {
  // SpecialityCare is conditional — only shown if prior diagnoses require it.
  const activityCard = page.locator('.icon-task-speciality-care');
  if (!(await activityCard.isVisible())) {
    return false;
  }

  await openActivity(page, 'prenatal', 'speciality-care');

  // Fill the form — answer Yes/No fields.
  const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
  const count = await yesLabels.count();
  for (let i = 0; i < count; i++) {
    await click(yesLabels.nth(i), page);
  }

  await saveActivity(page, 'prenatal');
  return true;
}

/**
 * Complete PostpartumTreatmentReview: simple treatment review.
 * Creates: medication
 */
export async function completePostpartumTreatmentReview(page: Page) {
  await openActivity(page, 'prenatal', 'postpartum-treatment-review');

  // Answer medication questions.
  const yesLabels = page.locator('.form-input.yes-no label', { hasText: 'Yes' });
  const count = await yesLabels.count();
  for (let i = 0; i < count; i++) {
    await click(yesLabels.nth(i), page);
  }

  await saveActivity(page, 'prenatal');
}

/**
 * A pregnancy outcome, as the outcome form's dropdown values name it
 * (pregnancyOutcomeToString in Backend/IndividualEncounterParticipant/Utils.elm).
 */
export type PregnancyOutcome =
  | 'live-at-term'
  | 'live-pre-term'
  | 'still-at-term'
  | 'still-pre-term'
  | 'abortions';

/**
 * Fill the open Pregnancy Outcome form — concluded today, delivered at a
 * facility — and press Save.
 */
async function fillPregnancyOutcomeForm(page: Page, outcome: PregnancyOutcome) {
  await page.locator('div.page-outcome.pregnancy').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);

  // 1. Date Pregnancy Concluded — calendar popup via .form-input.date.
  await setDate(page, new Date(), '.form-input.date');

  // 2. Pregnancy Outcome — dropdown.
  await page.locator('select').first().selectOption(outcome);
  await page.waitForTimeout(WAIT.formInteraction);

  // 3. Delivery Location — bool input (Facility/Home).
  await click(
    page.locator('.form-input.yes-no.delivery-location label', { hasText: 'Facility' }),
    page,
  );

  await click(
    page.locator('button.ui.fluid.primary.button', { hasText: 'Save' }),
    page,
  );
}

/**
 * Complete PregnancyOutcome: fill delivery information.
 * This activity redirects to the outcome page.
 * Default outcome: live birth at term.
 */
export async function completePregnancyOutcome(
  page: Page,
  options?: { outcome?: PregnancyOutcome },
) {
  // Pregnancy Outcome uses a special page (div.page-outcome.pregnancy),
  // not the standard activity page.
  await click(page.locator('.icon-task-pregnancy-outcome'), page);
  await fillPregnancyOutcomeForm(page, options?.outcome ?? 'live-at-term');

  // Wait for return to encounter page.
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 15000 });
}

/**
 * Record Pregnancy Outcome from the participant page.
 * This is required before starting a Postpartum encounter.
 * Clicks "Record Pregnancy Outcome", fills the form, and saves.
 * After saving, the app navigates to PinCodePage.
 *
 * Default outcome: live birth at term. With { preTerm: true }: live
 * birth pre-term — used to exercise the Peripartum report's "Preterm
 * birth newborns" row. `liveChildBorn` treats both identically, so
 * postpartum-encounter activity expectations are unchanged.
 */
export async function recordPregnancyOutcome(
  page: Page,
  options?: { preTerm?: boolean },
) {
  await click(
    page.locator('div.ui.primary.button', { hasText: 'Record Pregnancy Outcome' }),
    page,
  );
  await fillPregnancyOutcomeForm(page, options?.preTerm ? 'live-pre-term' : 'live-at-term');

  // Save navigates to PinCodePage.
  await page.waitForTimeout(WAIT.heavyOperation);
}

/**
 * Complete a CHW postpartum visit, starting on its encounter page:
 * Pregnancy Outcome, Danger Signs with none for mother and child, and
 * Next Steps, whose Health Education questions are all answered Yes.
 *
 * After a live birth, Next Steps also enrols the newborn: the baby is
 * registered as `E2ETest <newbornFirstName>`, born on the conclusion date.
 * `onRegistrationForm` runs once the registration form is open, before it
 * is filled in (to reload the app on it, or to leave it open a while). Back
 * on Next Steps, the task must read done with its button disabled.
 *
 * Ends on the progress report that carries End Encounter; follow with
 * endPrenatalEncounter. Returns the newborn's full name, or null.
 */
export async function completeChwPostpartumVisit(
  page: Page,
  options?: {
    outcome?: PregnancyOutcome;
    newbornFirstName?: string;
    onRegistrationForm?: (page: Page) => Promise<void>;
  },
): Promise<string | null> {
  const outcome = options?.outcome ?? 'live-at-term';
  await completePregnancyOutcome(page, { outcome });

  // Danger Signs: one "None of these" for the mother, one for the child.
  await openActivity(page, 'prenatal', 'danger-signs');
  const noSigns = page.locator('.ui.checkbox label', { hasText: 'None of these' });
  await noSigns.first().waitFor({ timeout: 10000 });
  for (const label of await noSigns.all()) {
    await click(label, page);
  }
  await saveActivity(page, 'prenatal');

  // Next Steps → Health Education.
  await openActivity(page, 'prenatal', 'next-steps');
  const yesLabels = page.locator('.form-input.yes-no label', { hasText: /^Yes$/ });
  await yesLabels.first().waitFor({ timeout: 10000 });
  for (const label of await yesLabels.all()) {
    await click(label, page);
  }

  let newbornName: string | null = null;
  if (outcome === 'live-at-term' || outcome === 'live-pre-term') {
    await saveSubTask(page);

    // Next Steps → Newborn Enrollment opens the registration form, with the
    // date of birth already set; saving it returns to Next Steps.
    await click(page.locator('button', { hasText: 'Enroll Newborn' }), page);
    await formInput(page, 'First Name:').waitFor({ timeout: 10000 });
    if (options?.onRegistrationForm) {
      await options.onRegistrationForm(page);
      await formInput(page, 'First Name:').waitFor({ timeout: 30000 });
    }
    const newborn = await fillChildRegistrationFields(
      page,
      options?.newbornFirstName ?? `Newborn${Date.now()}`,
      false,
    );
    await click(page.locator('button[type="submit"]'), page);
    // Back on Next Steps. After a reload the page opens on its first tab, so
    // open Newborn Enrollment before reading it.
    await clickSubTaskTab(page, 'next-steps-newborn-enrolment');
    await page
      .locator('div.page-activity.prenatal', { hasText: 'Newborn is already enrolled' })
      .waitFor({ timeout: 15000 });
    // The task is done, so it no longer offers to register a baby.
    await expect(
      page.locator('button.ui.fluid.primary.button.disabled', { hasText: 'Enroll Newborn' }),
    ).toBeVisible();
    newbornName = newborn.fullName;
  }

  // Saving the last task opens the progress report.
  await click(
    page.locator('button.ui.fluid.primary.button:not(.disabled)', { hasText: 'Save' }),
    page,
  );
  await page
    .locator('button', { hasText: 'End Encounter' })
    .first()
    .waitFor({ timeout: 15000 });

  return newbornName;
}

// ---------------------------------------------------------------------------
// Recurrent encounter helpers
// ---------------------------------------------------------------------------

/**
 * Navigate to Case Management from the nurse menu (PinCodePage when logged in).
 */
export async function navigateToCaseManagement(page: Page) {
  // Menu card icons use class "icon-task icon-task-{name}".
  await click(page.locator('.icon-task-case-management'), page);
  await page.locator('.page-case-management').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Open the results a lab technician entered, from the nurse's Case Management.
 * Once every result is in, the entry opens the progress report for review
 * rather than the encounter, so the report is what comes back.
 */
export async function openLabsResultsReviewFromCaseManagement(
  page: Page,
  personName: string,
): Promise<Locator> {
  const entry = page.locator('.follow-up-entry', {
    has: page.locator('.name', { hasText: personName }),
  });
  await entry.waitFor({ timeout: 10000 });
  await click(entry.locator('.icon-forward'), page);
  const report = page.locator('div.page-report.clinical');
  await report.waitFor({ timeout: 15000 });
  await page.waitForTimeout(WAIT.elmRerender);
  return report;
}

/**
 * Accept the results under review, which records the review and opens the
 * recurrent encounter, where the nurse answers the follow up questions.
 */
export async function acceptLabsResults(page: Page): Promise<void> {
  await click(
    page.locator('button.ui.primary.fluid.button', { hasText: 'Review & Accept' }),
    page,
  );
  await page
    .locator('div.page-encounter.prenatal')
    .waitFor({ timeout: 15000 });
  await page.waitForTimeout(WAIT.elmRerender);
}


/**
 * Open the lab results entry of a patient from the lab technician's Case
 * Management. The forward icon lands directly on the Lab Results activity.
 */
export async function openLabResultsEntryFromCaseManagement(
  page: Page,
  personName: string,
): Promise<void> {
  const entry = page.locator('.follow-up-entry', {
    has: page.locator('.name', { hasText: personName }),
  });
  await entry.waitFor({ timeout: 15000 });
  await click(entry.locator('.icon-forward'), page);
  await page.locator('div.page-activity.prenatal').waitFor({ timeout: 15000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Open a recurrent encounter from the Case Management Prenatal Labs pane.
 * Finds the patient entry by name and clicks the forward icon.
 */
export async function openRecurrentEncounterFromCaseManagement(
  page: Page,
  personName: string,
) {
  const entry = page.locator('.follow-up-entry', {
    has: page.locator('.name', { hasText: personName }),
  });
  await entry.waitFor({ timeout: 10000 });
  await click(entry.locator('.icon-forward'), page);
  // Recurrent encounter page has same CSS as initial: div.page-encounter.prenatal.
  await page.locator('div.page-encounter.prenatal').waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Complete RecurrentExamination: vitals recheck (BP only).
 * The recurrent vitals form uses VitalsFormRepeated mode — only sys and dia
 * blood pressure fields (no heart rate, respiratory rate, body temperature).
 * After saving the last recurrent activity, the app auto-navigates to the
 * Clinical Progress Report page.
 */
export async function completeRecurrentExamination(
  page: Page,
  options?: { sys?: string; dia?: string },
) {
  await openActivity(page, 'prenatal', 'examination');

  // Wait for form to fully render before filling inputs.
  const sysInput = page.locator(
    '.form-input.measurement.sys-blood-pressure input[type="number"]',
  );
  await sysInput.waitFor({ timeout: 5000 });
  await page.waitForTimeout(WAIT.elmRerender);

  // VitalsFormRepeated: only BP fields shown.
  // Use click + fill to ensure the input is focused and the value registers.
  await sysInput.click();
  await sysInput.fill(options?.sys ?? '120');
  // Wait for Elm to process the input event before filling the next field.
  await page.waitForTimeout(WAIT.elmRerender);

  const diaInput = page.locator(
    '.form-input.measurement.dia-blood-pressure input[type="number"]',
  );
  await diaInput.click();
  await diaInput.fill(options?.dia ?? '80');

  // Wait for save button to become enabled (Elm processed both inputs).
  await page
    .locator('button.ui.fluid.primary.button:not(.disabled)', { hasText: 'Save' })
    .waitFor({ timeout: 10000 });

  // Save.
  await click(
    page.locator('button.ui.fluid.primary.button', { hasText: 'Save' }),
    page,
  );
  await page.waitForTimeout(WAIT.pageNavigation);

  // For nurses, the app navigates back to the recurrent encounter page
  // (where "End Encounter" button appears since all activities are done).
  // For lab techs, it navigates to ClinicalProgressReportPage.
  await page
    .locator('div.page-encounter.prenatal')
    .or(page.locator('div.page-report.clinical'))
    .waitFor({ timeout: 15000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * End the recurrent encounter.
 * For nurses: "End Encounter" button on the encounter page (all activities done).
 * For lab techs: "End Encounter" button on the Clinical Progress Report page.
 */
export async function endRecurrentEncounter(page: Page) {
  const endBtn = page.locator('button', { hasText: 'End Encounter' });
  await endBtn.waitFor({ timeout: 10000 });
  await click(endBtn, page);
  await page.waitForTimeout(WAIT.heavyOperation);
}

// ---------------------------------------------------------------------------
// Backend verification via drush
// ---------------------------------------------------------------------------

/**
 * Query Drupal for all prenatal-related measurement nodes linked to a person.
 * Returns an object keyed by node type with boolean (exists) values.
 */
/**
 * Backdate the most recent prenatal encounter for a given person.
 * @param daysAgo - how many days to backdate (default: 1 = yesterday)
 * This is needed because the app prevents starting a subsequent encounter on
 * the same day the previous encounter was completed.
 */
export function backdatePrenatalEncounter(personName: string, daysAgo: number = 1) {
  backdateEncounter(personName, 'prenatal_encounter', daysAgo);
}

/**
 * Returns the title of the person the mother's most recent pregnancy links as
 * its newborn (`field_newborn` of her antenatal `individual_participant`), or
 * null when the pregnancy has none. Retries until a link appears, to tolerate
 * sync eventual-consistency; also returns how many people carry `newbornName`,
 * so a test can tell an unlinked duplicate registration.
 */
export function queryPregnancyNewborn(
  motherName: string,
  newbornName: string,
): { newborn: string | null; peopleNamedAsNewborn: number } {
  const { drushCmd, cwd } = drushEnv();
  const motherB64 = Buffer.from(motherName, 'utf8').toString('base64');
  const newbornB64 = Buffer.from(newbornName, 'utf8').toString('base64');

  const php = `
    \\$mother = base64_decode('${motherB64}');
    \\$baby = base64_decode('${newbornB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$mother)
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'Mother not found']); return; }
    \\$nid = key(\\$r['node']);

    \\$bq = new EntityFieldQuery();
    \\$babies = \\$bq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$baby)
      ->count()
      ->execute();

    \\$pq = new EntityFieldQuery();
    \\$pr = \\$pq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'individual_participant')
      ->fieldCondition('field_person', 'target_id', \\$nid)
      ->fieldCondition('field_encounter_type', 'value', 'antenatal')
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$pr['node'])) { echo json_encode(['error' => 'No pregnancy found']); return; }

    \\$p = node_load(key(\\$pr['node']));
    \\$newborn = null;
    if (isset(\\$p->field_newborn[LANGUAGE_NONE][0]['target_id'])) {
      \\$n = node_load(\\$p->field_newborn[LANGUAGE_NONE][0]['target_id']);
      \\$newborn = \\$n ? \\$n->title : null;
    }
    echo json_encode(['newborn' => \\$newborn, 'babies' => (int) \\$babies]);
  `;

  let last = { newborn: null as string | null, peopleNamedAsNewborn: 0 };
  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error) {
        last = { newborn: parsed.newborn, peopleNamedAsNewborn: parsed.babies };
        if (parsed.newborn) return last;
      }
      console.log(`queryPregnancyNewborn attempt ${attempt + 1}: ${parsed.error || 'no newborn linked yet'}`);
    } catch (err) {
      console.log(`queryPregnancyNewborn attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return last;
}

/**
 * Birth date and village group enrolments (`pmtct_participant`) of a child,
 * found by name. Dates are YYYY-MM-DD, null when not set. Retries until an
 * enrolment appears, to tolerate sync eventual-consistency. Graduation is
 * counted by the server's own rule, for comparison.
 */
export function queryChildGroupEnrolments(childName: string): {
  birthDate: string | null;
  graduationDate: string | null;
  enrolments: { start: string | null; end: string | null }[];
} {
  const { drushCmd, cwd } = drushEnv();
  const childB64 = Buffer.from(childName, 'utf8').toString('base64');

  const php = `
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', base64_decode('${childB64}'))
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'Child not found']); return; }
    \\$nid = key(\\$r['node']);
    \\$birth = strtotime(node_load(\\$nid)->field_birth_date[LANGUAGE_NONE][0]['value']);

    \\$pq = new EntityFieldQuery();
    \\$pr = \\$pq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'pmtct_participant')
      ->fieldCondition('field_person', 'target_id', \\$nid)
      ->execute();
    \\$day = function (\\$value) { return empty(\\$value) ? NULL : substr(\\$value, 0, 10); };
    \\$enrolments = [];
    foreach (array_keys(isset(\\$pr['node']) ? \\$pr['node'] : []) as \\$id) {
      \\$expected = node_load(\\$id)->field_expected[LANGUAGE_NONE][0];
      \\$enrolments[] = ['start' => \\$day(\\$expected['value']), 'end' => \\$day(\\$expected['value2'])];
    }
    echo json_encode([
      'birthDate' => date('Y-m-d', \\$birth),
      'graduationDate' => date('Y-m-d', strtotime('+26 month', \\$birth)),
      'enrolments' => \\$enrolments,
    ]);
  `;

  let last: ReturnType<typeof queryChildGroupEnrolments> = {
    birthDate: null, graduationDate: null, enrolments: [],
  };
  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error) {
        last = parsed;
        if (last.enrolments.length > 0) return last;
      }
      console.log(`queryChildGroupEnrolments attempt ${attempt + 1}: ${parsed.error || 'no enrolment yet'}`);
    } catch (err) {
      console.log(`queryChildGroupEnrolments attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return last;
}

export function queryPrenatalNodes(
  personName: string,
  expectedTypes?: string[],
): Record<string, boolean> {
  return queryMeasurementNodes(personName, [
    'last_menstrual_period',
    'obstetric_history',
    'obstetric_history_step2',
    'medical_history',
    'social_history',
    'prenatal_outside_care',
    'vitals',
    'prenatal_nutrition',
    'core_physical_exam',
    'obstetrical_exam',
    'breast_exam',
    'prenatal_gu_exam',
    'prenatal_family_planning',
    'danger_signs',
    'prenatal_symptom_review',
    'prenatal_mental_health',
    'prenatal_tetanus_immunisation',
    'prenatal_iron',
    'prenatal_folate',
    'prenatal_fefol',
    'prenatal_calcium',
    'prenatal_aspirin',
    'prenatal_mms',
    'prenatal_mebendazole',
    'prenatal_hiv_test',
    'prenatal_syphilis_test',
    'prenatal_hepatitis_b_test',
    'prenatal_malaria_test',
    'prenatal_blood_gprs_test',
    'prenatal_urine_dipstick_test',
    'prenatal_hemoglobin_test',
    'prenatal_random_blood_sugar_test',
    'prenatal_hiv_pcr_test',
    'prenatal_partner_hiv_test',
    'prenatal_labs_results',
    'pregnancy_testing',
    'prenatal_health_education',
    'prenatal_follow_up',
    'prenatal_send_to_hc',
    'appointment_confirmation',
    'prenatal_medication_distribution',
    'medication',
    'birth_plan',
    'prenatal_breastfeeding',
    'prenatal_speciality_care',
    'prenatal_photo',
    'prenatal_ultrasound',
  ], expectedTypes);
}
