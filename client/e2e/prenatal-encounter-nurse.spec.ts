import { openReport, closeReport } from './helpers/progress-report';
import { test, expect } from '@playwright/test';
import { click, setupDevice } from './helpers/auth';
import { verifyCaseManagementEntry } from './helpers/case-management';
import { installCursorScript } from './helpers/cursor';
import { resetDevice } from './helpers/device';
import { readFeatureFlag, setFeatureFlag } from './helpers/features';
import { clickSubTaskTab, openActivity, reloadAndSignIn, syncAndWait, queryPregnancyEdd, queryPrenatalLmp, queryPrenatalDiagnoses, WAIT } from './helpers/common';
import {
  createAdultFemaleAndStartEncounter,
  startPrenatalEncounter,
  endPrenatalEncounter,
  navigateToParticipantPage,
  completePregnancyDating,
  completeUltrasound,
  completeHistory,
  completeExamination,
  completeFamilyPlanning,
  completeDangerSigns,
  completeSymptomReview,
  completeMalariaPrevention,
  completeMentalHealth,
  completeImmunisation,
  completeMedication,
  completeLaboratoryNurse,
  completeLaboratoryNurseForLab,
  correctHIVTestToKnownPositive,
  correctPartnerHIVTest,
  completeLabResults,
  completeNextSteps,
  dismissWarningPopup,
  completeTreatmentReview,
  completeBreastfeeding,
  completeSpecialityCare,
  completePostpartumTreatmentReview,
  completePregnancyOutcome,
  backdatePrenatalEncounter,
  queryPrenatalNodes,
  navigateToCaseManagement,
  openRecurrentEncounterFromCaseManagement,
  completeRecurrentExamination,
  endRecurrentEncounter,
} from './helpers/prenatal';

test.describe('Nurse: Prenatal Initial Encounter', () => {
  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  // Login as Nurse (PIN 1234), select Nyange Health Center.
  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', 'Nyange Health Center');
  });

  test('complete all activities and verify backend sync', async ({ page }) => {
    // Nurse initial encounter completes 12+ activities; needs more than the default 2m.
    test.setTimeout(600000);
    // LMP date ~30 weeks ago — ensures EGA >= 28w for MentalHealth,
    // >= 13w for MalariaPrevention, and triggers all Medication tabs.
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    // Complete all nurse initial encounter activities.
    await completePregnancyDating(page, lmpDate);
    await completeHistory(page);
    // Stage 2 hypertension (sys=160, dia=100) → triggers MedicationDistribution.
    // Note: marginal BP (Stage 1) would trigger Wait/Pause flow instead.
    await completeExamination(page, { vitals: { sys: '160', dia: '100' } });
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeMalariaPrevention(page);
    await completeMentalHealth(page);
    await completeImmunisation(page);
    // Prefer iron+folate over fefol (mutually exclusive — iron blocks fefol).
    await completeMedication(page, { preferIronFolate: true });
    // HIV test positive → creates HIV diagnosis, triggers NextSteps
    // (HealthEducation, SendToHC) + HIV PCR in subsequent.
    // Combined with Stage 1 hypertension → also triggers MedicationDistribution.
    await completeLaboratoryNurse(page, { hivResult: 'positive' });
    await completeNextSteps(page);
    // PrenatalPhoto skipped (file upload; encounter allows ending without it).

    // End encounter.
    // Progress report must show what this encounter recorded.
    const report = await openReport(page, 'prenatal');
    await expect(report).toContainText(fullName);
    await expect(report).toContainText(/weeks/i);
    await closeReport(page, 'prenatal');
    const demographics = await openReport(page, 'prenatal-demographics');
    await expect(demographics).toContainText(fullName.split(' ').slice(-1)[0]);
    await expect(demographics).toContainText(/female/i);
    await closeReport(page, 'prenatal-demographics');

    await endPrenatalEncounter(page);

    // Sync to backend.
    await syncAndWait(page);

    // Verify CTs exist in Drupal.
    const expectedTypes = [
      'last_menstrual_period',
      'obstetric_history',
      'prenatal_hiv_test',
      'prenatal_calcium',
      'prenatal_send_to_hc',
      'prenatal_medication_distribution',
    ];
    const nodes = queryPrenatalNodes(fullName, expectedTypes);

    // PregnancyDating
    expect(nodes['last_menstrual_period'], 'last_menstrual_period should exist').toBe(true);

    // EDD must be populated on the pregnancy after recording LMP + sync, and
    // must equal LMP + 280 days. Guards the bug where the EDD update to the
    // pregnancy was silently dropped while the LMP measurement still saved.
    const edd = queryPregnancyEdd(fullName);
    expect(edd, 'pregnancy EDD (field_expected_date_concluded) should be set').not.toBeNull();
    // Verify the invariant EDD == LMP + 280 days against the LMP the backend
    // actually stored, rather than re-deriving the expected date from the test's
    // input. This keeps the assertion independent of any date-entry or timezone
    // drift in the calendar picker -- the job here is to prove EDD is persisted
    // and consistent with the stored LMP, not to re-check date entry.
    const storedLmp = queryPrenatalLmp(fullName);
    expect(
      storedLmp,
      'stored LMP date (field_last_menstrual_period) should be set',
    ).not.toBeNull();
    const [lmpYear, lmpMonth, lmpDay] = storedLmp!.split('-').map(Number);
    const eddFromLmp = new Date(Date.UTC(lmpYear, lmpMonth - 1, lmpDay + 280));
    const expectedEdd = `${eddFromLmp.getUTCFullYear()}-${String(eddFromLmp.getUTCMonth() + 1).padStart(2, '0')}-${String(eddFromLmp.getUTCDate()).padStart(2, '0')}`;
    expect(edd, 'EDD should equal stored LMP + 280 days').toBe(expectedEdd);

    // History
    expect(nodes['obstetric_history'], 'obstetric_history should exist').toBe(true);
    expect(nodes['obstetric_history_step2'], 'obstetric_history_step2 should exist').toBe(true);
    expect(nodes['medical_history'], 'medical_history should exist').toBe(true);

    // Examination
    expect(nodes['vitals'], 'vitals should exist').toBe(true);
    expect(nodes['prenatal_nutrition'], 'prenatal_nutrition should exist').toBe(true);
    expect(nodes['core_physical_exam'], 'core_physical_exam should exist').toBe(true);
    expect(nodes['obstetrical_exam'], 'obstetrical_exam should exist').toBe(true);
    expect(nodes['breast_exam'], 'breast_exam should exist').toBe(true);

    // Simple activities
    expect(nodes['prenatal_family_planning'], 'prenatal_family_planning should exist').toBe(true);
    expect(nodes['danger_signs'], 'danger_signs should exist').toBe(true);
    expect(nodes['prenatal_symptom_review'], 'prenatal_symptom_review should exist').toBe(true);
    expect(nodes['prenatal_mental_health'], 'prenatal_mental_health should exist').toBe(true);
    expect(nodes['prenatal_tetanus_immunisation'], 'prenatal_tetanus_immunisation should exist').toBe(true);

    // Medication (EGA ~30w, first encounter, preferIronFolate):
    // Calcium (>= 14w), Iron+Folate (blocks Fefol), MMS, Mebendazole (>= 24w).
    expect(nodes['prenatal_calcium'], 'prenatal_calcium should exist').toBe(true);
    expect(nodes['prenatal_iron'], 'prenatal_iron should exist').toBe(true);
    expect(nodes['prenatal_folate'], 'prenatal_folate should exist').toBe(true);
    expect(nodes['prenatal_mms'], 'prenatal_mms should exist').toBe(true);
    expect(nodes['prenatal_mebendazole'], 'prenatal_mebendazole should exist').toBe(true);

    // Laboratory (8 standard tests).
    expect(nodes['prenatal_hiv_test'], 'prenatal_hiv_test should exist').toBe(true);
    expect(nodes['prenatal_syphilis_test'], 'prenatal_syphilis_test should exist').toBe(true);
    expect(nodes['prenatal_hepatitis_b_test'], 'prenatal_hepatitis_b_test should exist').toBe(true);
    expect(nodes['prenatal_malaria_test'], 'prenatal_malaria_test should exist').toBe(true);
    expect(nodes['prenatal_blood_gprs_test'], 'prenatal_blood_gprs_test should exist').toBe(true);
    expect(nodes['prenatal_urine_dipstick_test'], 'prenatal_urine_dipstick_test should exist').toBe(true);
    expect(nodes['prenatal_hemoglobin_test'], 'prenatal_hemoglobin_test should exist').toBe(true);
    expect(nodes['prenatal_random_blood_sugar_test'], 'prenatal_random_blood_sugar_test should exist').toBe(true);
    expect(nodes['prenatal_partner_hiv_test'], 'prenatal_partner_hiv_test should exist').toBe(true);

    // NextSteps (HIV diagnosis → referral + education; hypertension → medication).
    expect(nodes['prenatal_health_education'], 'prenatal_health_education should exist').toBe(true);
    expect(nodes['prenatal_send_to_hc'], 'prenatal_send_to_hc should exist').toBe(true);
    expect(nodes['prenatal_medication_distribution'], 'prenatal_medication_distribution should exist').toBe(true);
  });

  test('partner HIV positive after a negative HIV test offers TDF+3TC, and withdraws it once the partner is tested negative or the patient is known as positive', async ({
    page,
  }) => {
    test.setTimeout(600000);
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    await completePregnancyDating(page, lmpDate);
    await completeHistory(page);
    // Normal BP: nothing but the discordant partnership can put
    // medication on Next Steps.
    await completeExamination(page, { vitals: { sys: '120', dia: '80' } });
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeMalariaPrevention(page);
    await completeMentalHealth(page);
    await completeImmunisation(page);
    await completeMedication(page);
    // HIV negative, with the partner recorded as HIV positive on both of the
    // tests that can carry it: the patient's own HIV test, and the partner's
    // test, which is the last lab saved.
    await completeLaboratoryNurse(page, {
      hivResult: 'negative',
      discordantPartnership: true,
      partnerPositiveOnHIVTab: true,
    });

    // Reading the report leaves the encounter on its Reports tab, so Next
    // Steps is asked for again from the pending activities.
    const openNextSteps = async () => {
      await click(page.locator('#pending-tab'), page);
      await page.waitForTimeout(WAIT.elmRerender);
      await openActivity(page, 'prenatal', 'next-steps');
      await dismissWarningPopup(page);
    };

    // The discordant partnership diagnosis puts TDF+3TC on Next Steps.
    const expectPrEPOffered = async (message: string) => {
      await openNextSteps();
      const medicationTab = page.locator(
        '.link-section:has(.icon-activity-task.icon-next-steps-treatment)',
      );
      await expect(medicationTab, message).toBeVisible();
      await clickSubTaskTab(page, 'next-steps-treatment');
      await expect(page.locator('div.page-activity.prenatal'), message).toContainText('TDF+3TC');
    };

    const expectNoDiscordantCouple = async (message: string) => {
      const report = await openReport(page, 'prenatal');
      await expect(
        report.locator('.medical-diagnosis li', { hasText: 'Discordant Couple' }),
        message,
      ).toHaveCount(0);
      await closeReport(page, 'prenatal');
    };

    await expectPrEPOffered('Next Steps should offer TDF+3TC to a discordant couple');

    // The partner is then tested, and is negative. The answer on her own HIV
    // test that the partner is positive is still stored, but that question is
    // asked only while the partner has no result, so it no longer counts.
    await correctPartnerHIVTest(page, 'tested-negative');
    await expectNoDiscordantCouple('a partner tested negative is not a discordant couple');

    // Without the diagnosis nothing may put Next Steps on the list at all.
    // Where it is listed, it must not offer PrEP.
    await click(page.locator('#pending-tab'), page);
    await page.waitForTimeout(WAIT.elmRerender);
    if (await page.locator('.icon-task-next-steps').isVisible()) {
      await openNextSteps();
      await expect(
        page.locator('div.page-activity.prenatal'),
        'PrEP should not be offered once the partner is tested negative',
      ).not.toContainText('TDF+3TC');
    }

    // Back to a partner known as positive, by way of a test sent to the lab:
    // that test owes no result once it is replaced, so the discordant couple
    // returns at this phase, with PrEP.
    await correctPartnerHIVTest(page, 'sent-to-lab');
    await correctPartnerHIVTest(page, 'known-positive');
    await expectPrEPOffered('a partner known as positive again is a discordant couple again');

    // Corrected to known as positive, the patient is HIV positive and both
    // sources of the discordant partnership go with the negative result they
    // were recorded against: the partner signs on her own test, and her own
    // result, which the partner's test needs to see a discordant couple.
    await correctHIVTestToKnownPositive(page);
    await expectNoDiscordantCouple('a patient who is known as HIV positive is not a discordant couple');

    // PrEP is what the diagnosis prescribes, and it is what must not be
    // offered to a woman who is HIV positive.
    await openNextSteps();
    await expect(
      page.locator('div.page-activity.prenatal'),
      'PrEP should not be offered once the patient is known as HIV positive',
    ).not.toContainText('TDF+3TC');
  });

  test('preeclampsia in a previous pregnancy, recorded after Danger Signs, is diagnosed as a high risk of preeclampsia', async ({
    page,
  }) => {
    test.setTimeout(300000);
    // Preeclampsia risk diagnoses appear from EGA week 12.
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    await completePregnancyDating(page, lmpDate);
    // Danger Signs is what the nurse assessment waits for, so every later
    // save of an input the diagnoses read has to assess again.
    await completeDangerSigns(page);
    await completeHistory(page, { preeclampsiaPrevious: true });

    await syncAndWait(page);

    const diagnoses = queryPrenatalDiagnoses(fullName);
    expect(diagnoses, 'encounter diagnoses should be readable').not.toBeNull();
    expect(
      diagnoses,
      'preeclampsia in a previous pregnancy should be diagnosed as a high risk of preeclampsia',
    ).toContain('high-risk-of-preeclampsia-initial');
  });
});

// =========================================================================
// Test 2: Nurse Initial → Subsequent → Postpartum (chained)
// =========================================================================

test.describe('Nurse: Prenatal Initial → Subsequent → Postpartum', () => {
  test.describe.configure({ timeout: 600000 });

  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', 'Nyange Health Center');
  });

  test('complete all three encounter phases and verify backend sync', async ({
    page,
  }) => {
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    // =====================================================================
    // PHASE 1: Initial Encounter
    // =====================================================================

    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    await completePregnancyDating(page, lmpDate);
    await completeHistory(page);
    await completeExamination(page, { checkRanges: true });
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeMalariaPrevention(page);
    await completeMentalHealth(page);
    await completeImmunisation(page);
    await completeMedication(page);
    // HIV known positive → triggers HIV PCR in subsequent + SpecialityCare in postpartum.
    await completeLaboratoryNurse(page, { hivResult: 'positive' });
    await completeNextSteps(page);
    // Progress report must show what this encounter recorded.
    const report = await openReport(page, 'prenatal');
    await expect(report).toContainText(fullName);
    await expect(report).toContainText(/weeks/i);
    await closeReport(page, 'prenatal');

    await endPrenatalEncounter(page);

    // Sync + backdate initial encounter to 2 weeks ago.
    await syncAndWait(page);
    backdatePrenatalEncounter(fullName, 14);
    await syncAndWait(page);
    // Reload so the app reads the backdated encounter.
    await reloadAndSignIn(page, '1234', 'Nyange Health Center');

    // =====================================================================
    // PHASE 2: Subsequent Encounter
    // =====================================================================

    await navigateToParticipantPage(page, fullName);
    await startPrenatalEncounter(page, 'subsequent');

    await completeHistory(page, { isSubsequent: true });
    await completeExamination(page);
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeTreatmentReview(page);
    await completeLaboratoryNurse(page);
    await completeNextSteps(page);
    await endPrenatalEncounter(page);

    // Sync + backdate subsequent encounter to 1 week ago.
    await syncAndWait(page);
    backdatePrenatalEncounter(fullName, 7);
    await syncAndWait(page);
    // Reload so the app reads the backdated encounter.
    await reloadAndSignIn(page, '1234', 'Nyange Health Center');

    // =====================================================================
    // PHASE 3: Postpartum Encounter
    // =====================================================================

    await navigateToParticipantPage(page, fullName);
    await startPrenatalEncounter(page, 'postpartum');

    await completePregnancyOutcome(page);
    await completeSymptomReview(page);
    await completeMentalHealth(page);
    await completeBreastfeeding(page);
    await completeExamination(page, { isPostpartum: true });
    await completeFamilyPlanning(page);
    await completePostpartumTreatmentReview(page);
    // SpecialityCare: appears because initial encounter set HIV known positive.
    await completeSpecialityCare(page);
    await endPrenatalEncounter(page);

    // =====================================================================
    // Sync + Verify all phases
    // =====================================================================

    await syncAndWait(page);

    const expectedTypes = [
      'medication',
      'prenatal_outside_care',
      'prenatal_hiv_pcr_test',
      'prenatal_breastfeeding',
      'prenatal_gu_exam',
      'prenatal_speciality_care',
    ];
    const nodes = queryPrenatalNodes(fullName, expectedTypes);

    // Subsequent encounter CTs.
    expect(nodes['medication'], 'medication should exist').toBe(true);
    expect(nodes['prenatal_outside_care'], 'prenatal_outside_care should exist').toBe(true);
    // HIV PCR (subsequent — triggered by HIV known positive in initial).
    expect(nodes['prenatal_hiv_pcr_test'], 'prenatal_hiv_pcr_test should exist').toBe(true);
    // Postpartum encounter CTs.
    expect(nodes['prenatal_breastfeeding'], 'prenatal_breastfeeding should exist').toBe(true);
    expect(nodes['prenatal_gu_exam'], 'prenatal_gu_exam should exist').toBe(true);
    // SpecialityCare (postpartum — triggered by HIV known positive in initial).
    expect(nodes['prenatal_speciality_care'], 'prenatal_speciality_care should exist').toBe(true);
  });
});

// =========================================================================
// Test 3: Nurse Recurrent Encounter (BP Recheck)
// =========================================================================

test.describe('Nurse: Prenatal Recurrent Encounter (BP Recheck)', () => {
  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', 'Nyange Health Center');
  });

  test('marginal BP triggers recurrent phase with vitals recheck', async ({
    page,
  }) => {
    // Recurrent encounter: full initial (with marginal BP) + sync + case management
    // + recurrent vitals recheck — needs extra time.
    test.setTimeout(600000);
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    // --- Phase 1: Complete initial encounter with marginal blood pressure ---
    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    await completePregnancyDating(page, lmpDate);
    await completeHistory(page);
    // Marginal BP: sys=145 (140 ≤ x < 160), dia=95 (90 ≤ x < 110).
    // This triggers TestVitalsRecheck → Wait task → Pause Encounter flow.
    await completeExamination(page, { vitals: { sys: '145', dia: '95' } });
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeMalariaPrevention(page);
    await completeMentalHealth(page);
    await completeImmunisation(page);
    await completeMedication(page);
    await completeLaboratoryNurse(page);
    // NextSteps will show the Wait sub-task due to marginal BP.
    // completeNextSteps handles Wait → clicks "Pause Encounter" → PinCodePage.
    const completedSteps = await completeNextSteps(page);
    expect(completedSteps, 'completedSteps should contain wait sub-task for marginal BP').toContain('wait');

    // --- Phase 2: Sync and navigate to recurrent encounter via Case Management ---
    // After pause, nurse is on PinCodePage (still logged in).
    await syncAndWait(page);

    // Navigate to Case Management from the nurse menu.
    await navigateToCaseManagement(page);

    // Verify Case Management: ANC Labs pane shows entry for this patient.
    await verifyCaseManagementEntry(page, 'ANC Labs', 'ANC Labs', fullName);

    // Find the patient in the Prenatal Labs pane and open the recurrent encounter.
    await openRecurrentEncounterFromCaseManagement(page, fullName);

    // --- Phase 3: Complete recurrent encounter (vitals recheck) ---
    // RecurrentExamination: VitalsFormRepeated mode (BP only, no HR/RR/temp).
    // Normal BP (120/80) — no hypertension confirmed.
    await completeRecurrentExamination(page);

    // End the recurrent encounter from the progress report page.
    await endRecurrentEncounter(page);

    // --- Phase 4: Sync and verify backend ---
    await syncAndWait(page);

    const expectedTypes = ['prenatal_labs_results'];
    const nodes = queryPrenatalNodes(fullName, expectedTypes);
    expect(nodes['prenatal_labs_results'], 'prenatal_labs_results should exist').toBe(true);
  });

});

// =========================================================================
// Test 4: Nurse Recurrent Encounter (lab results)
// =========================================================================

test.describe('Nurse: Prenatal Recurrent Encounter (Lab Results)', () => {
  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', 'Nyange Health Center');
  });

  test('partner HIV result from the lab is diagnosed as a recurrent-phase discordant partnership', async ({
    page,
  }) => {
    // Full initial encounter + sync + case management + recurrent lab results.
    test.setTimeout(600000);
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 30 * 7);

    // --- Phase 1: initial encounter, patient HIV point of care, partner to lab ---
    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });

    await completePregnancyDating(page, lmpDate);
    await completeHistory(page);
    await completeExamination(page);
    await completeFamilyPlanning(page);
    await completeDangerSigns(page);
    await completeSymptomReview(page);
    await completeMalariaPrevention(page);
    await completeMentalHealth(page);
    await completeImmunisation(page);
    await completeMedication(page);
    // The patient's own HIV test is run point of care and is negative, so her
    // result is known during the initial phase. Everything else, the Partner
    // HIV test included, goes to the lab, so the partner's result only arrives
    // at the recurrent phase. That mix is what decides the phase the
    // discordant-partnership diagnosis is recorded under.
    await completeLaboratoryNurseForLab(page, { hivPointOfCareNegative: true });
    // Labs are pending, so NextSteps offers the Wait sub-task and pauses.
    const completedSteps = await completeNextSteps(page);
    expect(completedSteps, 'completedSteps should contain wait sub-task').toContain('wait');

    // --- Phase 2: sync, then reopen the encounter from Case Management ---
    await syncAndWait(page);
    await navigateToCaseManagement(page);
    await openRecurrentEncounterFromCaseManagement(page, fullName);

    // --- Phase 3: enter the lab results, partner HIV positive, no ARVs ---
    await click(page.locator('.icon-task-laboratory'), page);
    await page.locator('div.page-activity.prenatal').waitFor({ timeout: 10000 });
    const completedResults = await completeLabResults(page);
    expect(completedResults.length, 'at least one lab result should have been completed').toBeGreaterThan(0);
    await page.waitForTimeout(WAIT.pageNavigation);

    // --- Phase 4: sync and read the diagnoses off the encounter ---
    await syncAndWait(page);

    const diagnoses = queryPrenatalDiagnoses(fullName);
    expect(diagnoses, 'encounter diagnoses should be readable').not.toBeNull();
    // The partner's result arrived at the recurrent phase, so the diagnosis
    // belongs to that phase -- that is the variant the recurrent Next Steps
    // prescribes PrEP for. Recorded as the initial-phase variant, the
    // prescription is offered in a phase that is already over.
    expect(diagnoses, 'discordant partnership should be recorded for the recurrent phase').toContain('partner-hiv-recurrent');
    expect(diagnoses, 'discordant partnership should NOT be recorded for the initial phase').not.toContain('partner-hiv');
  });
});

test.describe('Nurse: Prenatal Healthy Start', () => {
  test.describe.configure({ timeout: 600000 });

  // Rwanda runs with Healthy Start on. No other e2e test sets it, so on CI
  // they all run with it off. The flag lives in the shared database and is
  // put back below; the device reads it when it pairs, in beforeEach.
  //
  // Undefined until the flag has been read, so a failed read restores nothing
  // rather than writing a made-up value over it.
  let healthyStartFeature: string | null | undefined;

  test.beforeAll(() => {
    healthyStartFeature = readFeatureFlag('healthy_start');
    setFeatureFlag('healthy_start', '1');
  });

  test.afterAll(() => {
    if (healthyStartFeature !== undefined) {
      setFeatureFlag('healthy_start', healthyStartFeature);
    }
  });

  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '1234', 'Nyange Health Center');
  });

  test('Ultrasound is offered until one is recorded, and the progress report shows the Healthy Start weight-gain chart', async ({
    page,
  }) => {
    const lmpDate = new Date();
    lmpDate.setDate(lmpDate.getDate() - 20 * 7);
    // The first visit is backdated two weeks below, so the scan is dated then,
    // at the 18 weeks the LMP gives that day.
    const scanDate = new Date();
    scanDate.setDate(scanDate.getDate() - 14);
    const ultrasound = page.locator('.icon-task-ultrasound');

    // First visit: Ultrasound is offered, and its record reaches the backend.
    const { fullName } = await createAdultFemaleAndStartEncounter(page, {
      isChw: false,
      encounterType: 'first',
    });
    await completePregnancyDating(page, lmpDate);
    await completeUltrasound(page, scanDate, 18);
    await completeExamination(page);
    await endPrenatalEncounter(page);

    await syncAndWait(page);
    const nodes = queryPrenatalNodes(fullName, ['prenatal_ultrasound', 'prenatal_nutrition']);
    expect(nodes.prenatal_ultrasound, 'the ultrasound reaches the backend').toBe(true);
    expect(nodes.prenatal_nutrition, 'the weight reaches the backend').toBe(true);

    backdatePrenatalEncounter(fullName, 14);
    await syncAndWait(page);
    await reloadAndSignIn(page, '1234', 'Nyange Health Center');

    // Later visit: an ultrasound was recorded, so it is not offered again.
    await navigateToParticipantPage(page, fullName);
    await startPrenatalEncounter(page, 'subsequent');
    await page.locator('.icon-task-danger-signs').waitFor({ timeout: 10000 });
    await expect(ultrasound, 'Ultrasound is not offered once recorded').toHaveCount(0);
    await completeExamination(page, { weight: '62' });

    // The weight-gain chart has a point per nurse visit with a weight. The
    // Healthy Start chart has a blank zone before booking, then one red and
    // one green zone, and no yellow; the standard one has four red and two
    // yellow.
    const report = await openReport(page, 'prenatal');
    const weightGain = report.locator('.weight-gain-info');
    await expect(weightGain).toBeVisible();
    await expect(weightGain.locator('table')).toBeVisible();
    const chart = weightGain.locator('svg');
    await expect(chart.locator('.red-area')).toHaveCount(1);
    await expect(chart.locator('.green-area')).toHaveCount(1);
    await expect(chart.locator('.blank-area')).toHaveCount(1);
    await expect(chart.locator('.yellow-area')).toHaveCount(0);
    await expect(chart.locator('circle')).toHaveCount(2);
    await closeReport(page, 'prenatal');
  });
});
