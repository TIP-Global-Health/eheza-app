import { execSync } from 'child_process';

import { Page, expect } from '@playwright/test';
import { click, signIn } from './auth';
import { drushEnv } from './device';

// ---------------------------------------------------------------------------
// Timeout constants — named waits for common Elm/Playwright timing patterns
// ---------------------------------------------------------------------------

export const WAIT = {
  /** Brief pause between rapid form inputs (e.g., clicking multiple checkboxes in a loop). */
  quickInput: 200,
  /** Between individual form field interactions (single checkbox, radio click). */
  formInteraction: 300,
  /** Elm framework re-render after state changes (tab switch, dropdown cascade, form toggle). */
  elmRerender: 500,
  /** Between form sections, after search input, or after sub-task save. */
  sectionTransition: 1000,
  /** Page-level navigation after completing multiple activities or before End Encounter. */
  pageNavigation: 2000,
  /** Backend sync, device pairing, PIN retry loops, or data availability retries. */
  heavyOperation: 3000,
} as const;

/**
 * Click the sync icon, wait for sync to complete on a health center,
 * then navigate back.
 *
 * After the initial "Status: Success" is detected, waits 1 second and
 * re-verifies the status is still "Success" to guard against false
 * positives (e.g., download completes but upload is still in progress).
 *
 * @param page - Playwright page
 * @param healthCenter - Health center name to wait for (default: 'Nyange Health Center')
 * @param timeout - Max time in ms to wait for sync success (default: 300000)
 */
export async function syncAndWait(
  page: Page,
  healthCenter = 'Nyange Health Center',
  timeout = 300000,
) {
  await click(page.locator('span.sync-icon'), page);

  await page.locator('.device-status').waitFor({ timeout: 10000 });

  const hcSection = page.locator('.health-center', {
    has: page.locator('h2', { hasText: healthCenter }),
  });
  await hcSection.waitFor({ timeout: 10000 });

  // Wait for sync to complete.
  await hcSection
    .locator('.sync-status', { hasText: 'Status: Success' })
    .waitFor({ timeout });

  // Verify status is stable (not a transient state between phases).
  await page.waitForTimeout(WAIT.sectionTransition);
  await hcSection
    .locator('.sync-status', { hasText: 'Status: Success' })
    .waitFor({ timeout });

  await page.goBack();
}

/**
 * Finds a person node by Drupal title and returns its nid.
 *
 * Retries up to 10 times (5-second delay between attempts) to handle cases
 * where the node has not yet been synced to the backend.
 *
 * @param personName - The full name of the person as stored in the node title
 * @returns The numeric node ID (nid) of the matching person node
 * @throws If the person is not found after 10 attempts
 */
export function findPersonNid(personName: string): number {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
    \\$name = base64_decode('${personNameB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$name)
      ->execute();
    if (empty(\\$r['node'])) { echo 'NOT_FOUND'; return; }
    echo key(\\$r['node']);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    const output = execSync(`${drushCmd} eval "${php}"`, {
      cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
    }).trim();

    if (output !== 'NOT_FOUND') {
      const nid = parseInt(output, 10);
      if (!isNaN(nid)) return nid;
    }

    console.log(`findPersonNid("${personName}") attempt ${attempt + 1}: ${output}`);
    if (attempt < 9) execSync('sleep 5');
  }

  throw new Error(`findPersonNid: person "${personName}" not found after 10 attempts`);
}

/**
 * Queries which measurement node types exist for a given person.
 *
 * Retries up to 10 times (5-second delay between attempts). If `expectedTypes`
 * is provided, keeps retrying until all expected types are present in the
 * result, making this suitable for post-sync verification.
 *
 * @param personName    - The full name of the person as stored in the node title
 * @param nodeTypes     - List of Drupal node type machine names to check
 * @param expectedTypes - Optional subset of `nodeTypes` that must all be `true`
 *                        before returning early
 * @returns A map of node type → boolean indicating whether at least one node
 *          of that type exists for the person
 */
export function queryMeasurementNodes(
  personName: string,
  nodeTypes: string[],
  expectedTypes?: string[],
): Record<string, boolean> {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');
  const typesStr = nodeTypes.map(t => `'${t}'`).join(', ');

  const php = `
    \\$name = base64_decode('${personNameB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$name)
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'Person not found']); return; }
    \\$nid = key(\\$r['node']);

    \\$types = array(${typesStr});
    \\$found = array();
    foreach (\\$types as \\$type) {
      \\$tq = new EntityFieldQuery();
      \\$tr = \\$tq->entityCondition('entity_type', 'node')
        ->propertyCondition('type', \\$type)
        ->fieldCondition('field_person', 'target_id', \\$nid)
        ->range(0, 1)
        ->execute();
      \\$found[\\$type] = !empty(\\$tr['node']);
    }
    echo json_encode(\\$found);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();

      const parsed = JSON.parse(output);
      if (parsed.error) {
        console.log(`queryMeasurementNodes attempt ${attempt + 1}: ${parsed.error}`);
        if (attempt < 9) { execSync('sleep 5'); continue; }
        return parsed;
      }

      if (expectedTypes) {
        const missing = expectedTypes.filter(t => !parsed[t]);
        if (missing.length === 0) return parsed;
        console.log(`queryMeasurementNodes attempt ${attempt + 1}: missing [${missing.join(', ')}]`);
        if (attempt < 9) { execSync('sleep 5'); continue; }
      }

      return parsed;
    } catch (err) {
      console.log(`queryMeasurementNodes attempt ${attempt + 1}: error`, err);
      if (attempt < 9) execSync('sleep 5');
    }
  }

  return {};
}

/**
 * Backdates the most recent encounter of the given type for a person.
 *
 * Resolves the chain: person → individual_participant → encounter, then sets
 * `field_scheduled_date` to `daysAgo` days in the past. Retries up to 5 times
 * (10-second delay between attempts) and logs each outcome.
 *
 * @param personName    - The full name of the person as stored in the node title
 * @param encounterType - Drupal node type machine name for the encounter
 * @param daysAgo       - How many days back to set the scheduled date (default: 7)
 */
export function backdateEncounter(personName: string, encounterType: string, daysAgo = 7): void {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
    \\$name = base64_decode('${personNameB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$name)
      ->execute();
    if (empty(\\$r['node'])) { echo 'Person not found'; return; }
    \\$nid = key(\\$r['node']);

    \\$pq = new EntityFieldQuery();
    \\$pr = \\$pq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'individual_participant')
      ->fieldCondition('field_person', 'target_id', \\$nid)
      ->execute();
    if (empty(\\$pr['node'])) { echo 'No participant found'; return; }

    \\$participant_nids = array_keys(\\$pr['node']);
    \\$eq = new EntityFieldQuery();
    \\$er = \\$eq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', '${encounterType}')
      ->fieldCondition('field_individual_participant', 'target_id', \\$participant_nids, 'IN')
      ->propertyOrderBy('nid', 'DESC')
      ->execute();
    if (empty(\\$er['node'])) { echo 'No encounter found'; return; }

    \\$target_date = date('Y-m-d H:i:s', strtotime('-${daysAgo} days'));
    \\$enc_nid = key(\\$er['node']);
    \\$enc = node_load(\\$enc_nid);
    \\$enc->field_scheduled_date[LANGUAGE_NONE][0]['value'] = \\$target_date;
    \\$enc->field_scheduled_date[LANGUAGE_NONE][0]['value2'] = \\$target_date;
    node_save(\\$enc);
    echo 'Backdated encounter ' . \\$enc_nid;
  `;

  for (let attempt = 0; attempt < 5; attempt++) {
    const output = execSync(`${drushCmd} eval "${php}"`, {
      cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
    }).trim();
    console.log(`backdateEncounter(${encounterType}) attempt ${attempt + 1}: ${output}`);
    if (output.startsWith('Backdated')) return;
    if (attempt < 4) execSync('sleep 10');
  }
  console.error(`backdateEncounter(${encounterType}): failed after 5 attempts`);
}

/**
 * The PHP each query below opens with: resolve the person by name, take their
 * most recent participant of the given encounter type, and load that
 * participant's encounter ids into `$encounters`. Each caller adds its own
 * query on top and echoes the JSON it asked for.
 */
function participantEncountersPhp(personNameB64: string, encounterType: string): string {
  return `    \\$name = base64_decode('${personNameB64}');
    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'person')
      ->propertyCondition('title', \\$name)
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'Person not found']); return; }
    \\$nid = key(\\$r['node']);

    \\$pq = new EntityFieldQuery();
    \\$pr = \\$pq->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'individual_participant')
      ->fieldCondition('field_person', 'target_id', \\$nid)
      ->fieldCondition('field_encounter_type', 'value', '${encounterType}')
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$pr['node'])) { echo json_encode(['error' => 'No participant found']); return; }
    \\$participant_id = key(\\$pr['node']);

    \\$encounters = hedley_person_load_individual_participant_encounters_ids(\\$participant_id);
`;
}


/**
 * Returns the EDD (`field_expected_date_concluded`, as a 'YYYY-MM-DD' string)
 * set on a person's antenatal pregnancy (individual_participant), or null if it
 * is not populated. Retries up to 10 times (5s apart) so it can be used for
 * post-sync verification.
 */
export function queryPregnancyEdd(personName: string): string | null {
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
    \\$nid = key(\\$r['node']);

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
    \\$edd = isset(\\$p->field_expected_date_concluded[LANGUAGE_NONE][0]['value'])
      ? \\$p->field_expected_date_concluded[LANGUAGE_NONE][0]['value'] : null;
    echo json_encode(['edd' => \\$edd]);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error && parsed.edd) {
        // Stored as 'YYYY-MM-DD HH:MM:SS' or 'YYYY-MM-DD'; return the date part.
        return String(parsed.edd).slice(0, 10);
      }
      console.log(`queryPregnancyEdd attempt ${attempt + 1}: ${parsed.error || 'EDD not set yet'}`);
    } catch (err) {
      console.log(`queryPregnancyEdd attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return null;
}

/**
 * Returns the stored LMP date (`field_last_menstrual_period` of the most recent
 * `last_menstrual_period` measurement for the person's antenatal pregnancy) as a
 * 'YYYY-MM-DD' string, or null if not found. Mirrors `queryPregnancyEdd`'s
 * person -> pregnancy lookup and `populate-edd.php`'s LMP lookup (the measurement
 * links to the pregnancy via `field_prenatal_encounter`). Retries to tolerate
 * sync eventual-consistency. Used to assert EDD == LMP + 280 against the value
 * the backend actually persisted, independent of how the date was entered.
 */
export function queryPrenatalLmp(personName: string): string | null {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
${participantEncountersPhp(personNameB64, 'antenatal')}    if (empty(\\$encounters)) { echo json_encode(['error' => 'No encounters']); return; }

    \\$lq = hedley_general_create_entity_field_query_excluding_deleted();
    \\$lr = \\$lq->entityCondition('entity_type', 'node')
      ->entityCondition('bundle', 'last_menstrual_period')
      ->propertyCondition('status', NODE_PUBLISHED)
      ->fieldCondition('field_prenatal_encounter', 'target_id', \\$encounters, 'IN')
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$lr['node'])) { echo json_encode(['error' => 'No LMP found']); return; }

    \\$lmp = node_load(key(\\$lr['node']));
    \\$date = isset(\\$lmp->field_last_menstrual_period[LANGUAGE_NONE][0]['value'])
      ? \\$lmp->field_last_menstrual_period[LANGUAGE_NONE][0]['value'] : null;
    echo json_encode(['lmp' => \\$date]);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error && parsed.lmp) {
        // Stored as 'YYYY-MM-DD HH:MM:SS' or 'YYYY-MM-DD'; return the date part.
        return String(parsed.lmp).slice(0, 10);
      }
      console.log(`queryPrenatalLmp attempt ${attempt + 1}: ${parsed.error || 'LMP not set yet'}`);
    } catch (err) {
      console.log(`queryPrenatalLmp attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return null;
}

/**
 * Returns the execution note of the partner HIV test on the person's most
 * recent antenatal encounter, or null if it cannot be found. A note of
 * `run-confirmed-by-lab-tech` is written only when a lab technician confirms
 * the run, so it is the signal that the lab technician's own save has reached
 * the backend. Mirrors `queryPrenatalLmp`'s person -> pregnancy lookup.
 */
export function queryPartnerHIVTestExecutionNote(personName: string): string | null {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
${participantEncountersPhp(personNameB64, 'antenatal')}    if (empty(\\$encounters)) { echo json_encode(['error' => 'No encounters']); return; }

    \\$tq = hedley_general_create_entity_field_query_excluding_deleted();
    \\$tr = \\$tq->entityCondition('entity_type', 'node')
      ->entityCondition('bundle', 'prenatal_partner_hiv_test')
      ->propertyCondition('status', NODE_PUBLISHED)
      ->fieldCondition('field_prenatal_encounter', 'target_id', \\$encounters, 'IN')
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$tr['node'])) { echo json_encode(['error' => 'No partner HIV test found']); return; }

    \\$test = node_load(key(\\$tr['node']));
    \\$note = isset(\\$test->field_test_execution_note[LANGUAGE_NONE][0]['value'])
      ? \\$test->field_test_execution_note[LANGUAGE_NONE][0]['value'] : null;
    echo json_encode(['note' => \\$note]);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error && parsed.note) {
        return String(parsed.note);
      }
      console.log(`queryPartnerHIVTestExecutionNote attempt ${attempt + 1}: ${parsed.error || 'note not set yet'}`);
    } catch (err) {
      console.log(`queryPartnerHIVTestExecutionNote attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return null;
}

/**
 * Returns the execution note and blood smear result of the malaria test on the
 * person's most recent antenatal encounter, or null if it cannot be found.
 *
 * A smear the nurse ordered at the lab is stored as `pending-input`, so this
 * retries while it still reads that way: whatever the lab technician saved
 * replaces it, and until then their save has not reached the backend.
 */
export function queryMalariaTest(
  personName: string,
): {
  note: string | null;
  bloodSmearResult: string | null;
  testResult: string | null;
  bloodSmearOrdered: boolean;
} | null {
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
${participantEncountersPhp(personNameB64, 'antenatal')}    if (empty(\\$encounters)) { echo json_encode(['error' => 'No encounters']); return; }

    \\$tq = hedley_general_create_entity_field_query_excluding_deleted();
    \\$tr = \\$tq->entityCondition('entity_type', 'node')
      ->entityCondition('bundle', 'prenatal_malaria_test')
      ->propertyCondition('status', NODE_PUBLISHED)
      ->fieldCondition('field_prenatal_encounter', 'target_id', \\$encounters, 'IN')
      ->propertyOrderBy('nid', 'DESC')
      ->range(0, 1)
      ->execute();
    if (empty(\\$tr['node'])) { echo json_encode(['error' => 'No malaria test found']); return; }

    \\$test = node_load(key(\\$tr['node']));
    \\$note = isset(\\$test->field_test_execution_note[LANGUAGE_NONE][0]['value'])
      ? \\$test->field_test_execution_note[LANGUAGE_NONE][0]['value'] : null;
    \\$smear = isset(\\$test->field_blood_smear_result[LANGUAGE_NONE][0]['value'])
      ? \\$test->field_blood_smear_result[LANGUAGE_NONE][0]['value'] : null;
    \\$result = isset(\\$test->field_test_result[LANGUAGE_NONE][0]['value'])
      ? \\$test->field_test_result[LANGUAGE_NONE][0]['value'] : null;
    \\$ordered = !empty(\\$test->field_blood_smear_ordered[LANGUAGE_NONE][0]['value']);
    echo json_encode(['note' => \\$note, 'smear' => \\$smear, 'result' => \\$result, 'ordered' => \\$ordered]);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      if (!parsed.error && parsed.smear && parsed.smear !== 'pending-input') {
        return {
          note: parsed.note ? String(parsed.note) : null,
          bloodSmearResult: String(parsed.smear),
          testResult: parsed.result ? String(parsed.result) : null,
          bloodSmearOrdered: Boolean(parsed.ordered),
        };
      }
      console.log(`queryMalariaTest attempt ${attempt + 1}: ${parsed.error || 'blood smear still awaiting the lab'}`);
    } catch (err) {
      console.log(`queryMalariaTest attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return null;
}


/**
 * Returns the diagnoses recorded on the person's most recent encounter of the
 * given type, or null if the encounter cannot be found. Mirrors
 * `queryPregnancyEdd`'s person -> participant lookup and retries to tolerate
 * sync eventual-consistency, but resolves an empty diagnosis set to `[]` rather
 * than retrying, so a genuinely undiagnosed encounter is a result and not a
 * timeout.
 *
 * `minEncounters` guards the "most recent" part: a caller asserting on the
 * second encounter of a flow passes 2, and a reply naming fewer is a sync that
 * has not landed rather than an answer -- without it the older encounter's
 * diagnoses come back as if they were the newer encounter's.
 */
function queryEncounterDiagnoses(
  label: string,
  personName: string,
  encounterType: string,
  diagnosesField: string,
  options?: { allowEmpty?: boolean; minEncounters?: number },
): string[] | null {
  // An encounter that is expected to carry no diagnosis yet should not pay the
  // retry loop below, which exists for a sync that has not landed.
  const allowEmpty = options?.allowEmpty ?? false;
  const minEncounters = options?.minEncounters ?? 1;
  const { drushCmd, cwd } = drushEnv();
  const personNameB64 = Buffer.from(personName, 'utf8').toString('base64');

  const php = `
${participantEncountersPhp(personNameB64, encounterType)}    if (empty(\\$encounters)) { echo json_encode(['error' => 'No encounters']); return; }
    \\$count = count(\\$encounters);

    \\$encounter = node_load(max(\\$encounters));
    if (empty(\\$encounter)) { echo json_encode(['error' => 'Encounter not loaded']); return; }
    \\$diagnoses = [];
    if (!empty(\\$encounter->${diagnosesField}[LANGUAGE_NONE])) {
      foreach (\\$encounter->${diagnosesField}[LANGUAGE_NONE] as \\$item) {
        \\$diagnoses[] = \\$item['value'];
      }
    }
    echo json_encode(['diagnoses' => \\$diagnoses, 'encounters' => \\$count]);
  `;

  for (let attempt = 0; attempt < 10; attempt++) {
    try {
      const output = execSync(`${drushCmd} eval "${php}"`, {
        cwd, timeout: 30000, encoding: 'utf-8', stdio: 'pipe',
      }).trim();
      const parsed = JSON.parse(output);
      const newestEncounterSynced = !parsed.error && parsed.encounters >= minEncounters;
      // The encounter node exists from the moment the encounter starts and its
      // diagnoses are written later, so an empty set is retried rather than
      // returned -- otherwise a lagging sync reads as "no diagnosis". An
      // encounter that genuinely has none returns [] once the retries run out.
      if (newestEncounterSynced && (allowEmpty || parsed.diagnoses.length > 0)) {
        return parsed.diagnoses as string[];
      }
      if (newestEncounterSynced && attempt === 9) return [];
      const reason = parsed.error
        ? parsed.error
        : parsed.encounters < minEncounters
          ? `only ${parsed.encounters} of ${minEncounters} encounters synced`
          : 'no diagnoses yet';
      console.log(`${label} attempt ${attempt + 1}: ${reason}`);
    } catch (err) {
      console.log(`${label} attempt ${attempt + 1}: error`, err);
    }
    if (attempt < 9) execSync('sleep 5');
  }
  return null;
}

/**
 * Diagnoses on the person's most recent antenatal encounter.
 */
export function queryPrenatalDiagnoses(
  personName: string,
  options?: { allowEmpty?: boolean; minEncounters?: number },
): string[] | null {
  return queryEncounterDiagnoses(
    'queryPrenatalDiagnoses',
    personName,
    'antenatal',
    'field_prenatal_diagnoses',
    options,
  );
}

/**
 * Diagnoses on the person's most recent NCD encounter.
 */
export function queryNCDDiagnoses(
  personName: string,
  options?: { allowEmpty?: boolean; minEncounters?: number },
): string[] | null {
  return queryEncounterDiagnoses(
    'queryNCDDiagnoses',
    personName,
    'ncd',
    'field_ncd_diagnoses',
    options,
  );
}

// ---------------------------------------------------------------------------
// Save helpers
// ---------------------------------------------------------------------------

/**
 * Verify that measurements outside their range are refused, then enter values
 * that are within it.
 *
 * Anthropometric measurements are stored in a particular unit, and a value in
 * the wrong unit lands far outside the range that unit can take -- a birth
 * weight typed in kilograms, a birth length typed in metres. Pressing the
 * button to go on must show the warning, naming every measurement that is
 * wrong, and save nothing (issue #1980).
 *
 * Call with the rest of the form already filled in, so that the button is
 * active: Elm gives a button that is not active no click handler at all, and
 * clicking it would do nothing.
 *
 * @param stillOnFormSelector - something on the form that must still be there
 *   afterwards, proving the form was not left and nothing was saved.
 * @param measurements - for each: the input's CSS id, the class the popup
 *   carries for it, a value outside the range, and one within it.
 * @param notNamed - classes of measurements that are in range, which the
 *   warning must NOT carry. Without this a check that named every measurement
 *   regardless, or one that lost its "is this even asked for" guard, would
 *   still pass.
 */
export async function expectMeasurementsOutOfRangeRefused(
  page: Page,
  stillOnFormSelector: string,
  measurements: Array<{
    inputId: string;
    popupClass: string;
    bad: string;
    good: string;
    /** Words from the warning's line for this one. Give it for every
     *  measurement to also check the order they are named in. */
    saysInWarning?: string;
  }>,
  notNamed: string[] = [],
): Promise<void> {
  for (const m of measurements) {
    await fillMeasurement(page, m.inputId, m.bad);
    await page.waitForTimeout(WAIT.formInteraction);
  }

  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  // A button without `active` has no click handler, so the click below would be
  // silently dropped and the warning would never appear.
  await expect(saveBtn).toHaveClass(/active/);
  await click(saveBtn, page);

  const popup = page.locator('div.ui.active.modal.measurement-out-of-range');
  await popup.waitFor({ timeout: 10000 });

  // Match whole class names: `birth-weight-out-of-range` holds
  // `weight-out-of-range` inside it, so a loose match names the wrong one.
  const named = (cls: string) => new RegExp(`(^| )${cls}( |$)`);

  // Every measurement that is wrong is named, not just the first one.
  for (const m of measurements) {
    await expect(popup).toHaveClass(named(m.popupClass));
  }

  // And nothing that is in range is named.
  for (const cls of notNamed) {
    await expect(popup).not.toHaveClass(named(cls));
  }

  // They are named in the order the form asks for them. Otherwise the nurse
  // reads them in a different order to the fields in front of her.
  if (measurements.length > 1 && measurements.every(m => m.saysInWarning)) {
    const said = await popup.locator('.popup-action .out-of-range-measurement').allTextContents();
    expect(said.length, 'the warning says one block per measurement named').toBe(measurements.length);
    measurements.forEach((m, i) => {
      expect(said[i], `line ${i + 1} of the warning is about ${m.inputId}`)
        .toContain(m.saysInWarning as string);
    });
  }

  // The form is still up, so nothing out of range was saved.
  await expect(page.locator(stillOnFormSelector).first()).toBeVisible();

  await click(popup.locator('button.ui.primary.fluid.button'), page);
  await popup.waitFor({ state: 'hidden', timeout: 10000 });
  await page.waitForTimeout(WAIT.formInteraction);

  // Now the values as they are meant to be recorded.
  for (const m of measurements) {
    await fillMeasurement(page, m.inputId, m.good);
    await page.waitForTimeout(WAIT.formInteraction);
  }
}

/** A blood glucose reading inside the range the field takes (20-1200 mg/dL). */
export const GLUCOSE_IN_RANGE = '120';

/** A blood glucose reading as a glucometer set to millimoles per litre shows
 *  it, which the field refuses because it reads as milligrams. */
export const GLUCOSE_IN_MILLIMOLES = '12';

/** A blood glucose reading that diagnoses diabetes when the patient has not
 *  fasted (the threshold is 200 mg/dL). */
export const GLUCOSE_DIABETIC = '250';

/** Whether a numeric measurement input is the blood glucose one. */
export async function isGlucoseInput(
  input: import('@playwright/test').Locator,
): Promise<boolean> {
  return input.evaluate(
    el => el.parentElement?.classList.contains('sugar-count') ?? false,
  );
}


/**
 * The hemoglobin count field, told apart from the other numeric result inputs
 * by the class its wrapper carries.
 */
export async function isHemoglobinInput(
  input: import('@playwright/test').Locator,
): Promise<boolean> {
  return input.evaluate(
    el => el.parentElement?.classList.contains('hemoglobin-count') ?? false,
  );
}


/**
 * Open one of the encounter page's activity tabs. Activities move from
 * "pending" to "completed" as they are saved, and each tab lists only its own,
 * so a card can only be found under the tab it currently belongs to.
 */
export async function openEncounterTab(
  page: Page,
  tab: 'pending' | 'completed',
): Promise<void> {
  await click(page.locator(`#${tab}-tab`), page);
  await page.waitForTimeout(WAIT.elmRerender);
}


/**
 * Assert an activity is listed under one of the encounter page's tabs, and
 * not under the other. Checking both sides is what makes the assertion mean
 * something: a tab that failed to switch leaves the other tab's cards on
 * screen, and a one sided check passes on them.
 */
export async function expectActivityInTab(
  page: Page,
  activityIcon: string,
  tab: 'pending' | 'completed',
  message: string,
): Promise<void> {
  const other = tab === 'pending' ? 'completed' : 'pending';
  const card = page.locator(`.icon-task-${activityIcon}`);

  await openEncounterTab(page, tab);
  await expect(card, message).toBeVisible({ timeout: 10000 });

  await openEncounterTab(page, other);
  await expect(card, `${message} - and not under ${other}`).toBeHidden({
    timeout: 10000,
  });

  await openEncounterTab(page, tab);
}


/**
 * Assert an activity card is offered in neither tab of the encounter page.
 */
export async function expectActivityAbsent(
  page: Page,
  activityIcon: string,
  message: string,
): Promise<void> {
  const card = page.locator(`.icon-task-${activityIcon}`);

  for (const tab of ['pending', 'completed'] as const) {
    await openEncounterTab(page, tab);
    await expect(card, `${message} - and not under ${tab}`).toBeHidden({
      timeout: 10000,
    });
  }

  await openEncounterTab(page, 'pending');
}


/**
 * The blood glucose field refuses a reading typed in millimoles per litre, and
 * says which unit it wants. Leaves a reading in range behind.
 *
 * Call it with the glucose input on screen.
 */
export async function expectGlucoseRangeRefusesMillimoles(page: Page): Promise<void> {
  await expectMeasurementsOutOfRangeRefused(
    page,
    '.form-input.measurement.sugar-count',
    [
      {
        inputId: 'sugar-count',
        popupClass: 'blood-glucose-out-of-range',
        bad: GLUCOSE_IN_MILLIMOLES,
        good: GLUCOSE_IN_RANGE,
      },
    ],
  );
}


/**
 * The HbA1c field refuses a blood sugar reading, and says that it wants a
 * percentage. Leaves a result in range behind.
 *
 * Call it with the HbA1c input on screen.
 */
export async function expectHbA1cRangeRefusesBloodSugar(page: Page): Promise<void> {
  await expectMeasurementsOutOfRangeRefused(
    page,
    '.form-input.measurement.hba1c-result',
    [
      {
        inputId: 'hba1c-result',
        popupClass: 'hba1c-out-of-range',
        bad: '90',
        good: '6.5',
      },
    ],
  );
}


/**
 * Click the Save button and wait for return to the encounter page.
 * @param encounterType - CSS class for the encounter page (e.g., 'ncd', 'prenatal').
 */
export async function saveActivity(page: Page, encounterType: string): Promise<void> {
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  await click(saveBtn, page);
  await page.locator(`div.page-encounter.${encounterType}`).waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
}

/**
 * Click the Save button for a sub-task (stays on the activity page).
 */
export async function saveSubTask(page: Page): Promise<void> {
  const saveBtn = page.locator('button.ui.fluid.primary.button', { hasText: 'Save' });
  await saveBtn.waitFor({ timeout: 5000 });
  await click(saveBtn, page);
  await page.waitForTimeout(WAIT.sectionTransition);
}

// ---------------------------------------------------------------------------
// Form interaction helpers
// ---------------------------------------------------------------------------

/**
 * Locate a form input by its label text (grid row pattern).
 * Elm's Gizra/elm-form does NOT set HTML name attributes on inputs,
 * so we locate by label text in the .ui.grid layout.
 */
export function formInput(page: Page, labelText: string) {
  return page
    .locator('.ui.grid')
    .filter({ hasText: labelText })
    .locator('input')
    .first();
}

/**
 * Select an option in a form dropdown identified by its label text.
 * @param optionIndex - 1-based index (skips blank default).
 */
export async function selectByLabel(page: Page, labelText: string, optionIndex: number) {
  const row = page.locator('.ui.grid').filter({ hasText: labelText });
  const select = row.locator('select').first();
  const options = select.locator('option');
  const count = await options.count();
  if (count > optionIndex) {
    const value = await options.nth(optionIndex).getAttribute('value');
    if (value !== null) {
      await select.selectOption(value);
    }
  }
}

/**
 * Answer a Yes/No boolean field by its CSS class.
 * Radio inputs are CSS-hidden by Semantic UI; click the label instead.
 */
export async function answerYesNo(
  page: Page,
  fieldClass: string,
  answer: 'Yes' | 'No',
) {
  await click(
    page.locator(`.form-input.yes-no.${fieldClass} label`, {
      hasText: answer,
    }),
    page,
  );
}

/**
 * Select a checkbox option by clicking its label (exact match).
 * @param selector - CSS selector for the checkbox container (default: '.ui.checkbox label').
 */
export async function selectCheckbox(page: Page, optionText: string, selector = '.ui.checkbox label') {
  await click(
    page.locator(selector, {
      hasText: new RegExp(`^${optionText}$`, 'i'),
    }),
    page,
  );
}

/**
 * Select a checkbox inside a specific form container.
 */
export async function selectCheckboxInForm(page: Page, formSelector: string, optionText: string) {
  await click(
    page.locator(`${formSelector} .ui.checkbox`, {
      hasText: new RegExp(`^${optionText}$`, 'i'),
    }).locator('label'),
    page,
  );
}

/**
 * Click a sub-task tab icon and wait for it to become active.
 */
export async function clickSubTaskTab(page: Page, iconClass: string) {
  const tab = page.locator(`.link-section:has(.icon-activity-task.icon-${iconClass})`);
  const isActive = await tab.evaluate(el => el.classList.contains('active')).catch(() => false);
  if (!isActive) {
    await click(tab, page);
    await page.waitForTimeout(WAIT.elmRerender);
  }
}

/**
 * Fill a measurement number input identified by its CSS ID class.
 */
export async function fillMeasurement(page: Page, id: string, value: string) {
  await page
    .locator(`.form-input.measurement.${id} input[type="number"]`)
    .fill(value);
}

/**
 * Open the calendar popup, select a date (UTC), and confirm.
 * Elm date pickers derive dates via Time.utc.
 */
export async function setDate(page: Page, date: Date, triggerSelector = '.date-input') {
  await click(page.locator(triggerSelector).first(), page);
  await page
    .locator('.ui.active.modal.calendar-popup')
    .waitFor({ timeout: 5000 });

  const year = date.getUTCFullYear().toString();
  await page
    .locator('div.calendar > div.year > select')
    .selectOption(year);
  // Let the Elm calendar grid re-render for the selected year/month before
  // clicking the day; without these waits the click can race a stale grid and
  // land on the wrong day (an off-by-one in date entry).
  await page.waitForTimeout(WAIT.elmRerender);

  const monthValue = (date.getUTCMonth() + 1).toString();
  await page
    .locator('div.calendar > div.month > select')
    .selectOption(monthValue);
  await page.waitForTimeout(WAIT.elmRerender);

  // The grid also shows the neighbouring months' days: dimmed when in range,
  // disabled when outside the picker's range. A disabled cell ignores the click.
  const day = date.getUTCDate();
  const dayPattern = new RegExp(`^${day}$`);
  const dayCell = page.locator(
    'div.calendar table tbody td:not(.date-selector--dimmed):not(.date-selector--disabled)',
    { hasText: dayPattern },
  );
  const wanted = date.toISOString().slice(0, 10);
  if ((await dayCell.count()) === 0) {
    throw new Error(`setDate: ${wanted} is outside the date picker's range`);
  }
  await dayCell.first().click();

  const selected = page.locator('div.calendar table tbody td.date-selector--selected', {
    hasText: dayPattern,
  });
  await selected.waitFor({ timeout: 3000 }).catch(() => {
    throw new Error(`setDate: the date picker did not select ${wanted}`);
  });

  await click(
    page.locator('.ui.active.modal.calendar-popup div.ui.button'),
    page,
  );

  await page
    .locator('.ui.active.modal.calendar-popup')
    .waitFor({ state: 'hidden', timeout: 3000 })
    .catch(() => {});
}

/**
 * Open an activity from the encounter page by clicking its card icon.
 * @param encounterType - CSS class for the encounter page (e.g., 'ncd', 'prenatal').
 * @param activityIcon - icon class suffix (e.g., 'danger-signs', 'history').
 */
export async function openActivity(page: Page, encounterType: string, activityIcon: string) {
  await page.locator(`div.page-encounter.${encounterType}`).waitFor({ timeout: 10000 });
  await page.waitForTimeout(WAIT.elmRerender);
  const icon = page.locator(`.icon-task-${activityIcon}`);
  await icon.waitFor({ timeout: 10000 });
  await click(icon, page);
  await page.locator(`div.page-activity.${encounterType}`).waitFor({ timeout: 10000 });
}

// ---------------------------------------------------------------------------
// Participant registration helpers
// ---------------------------------------------------------------------------

/**
 * Navigate from dashboard to individual encounter type and register a new adult.
 *
 * Handles the common flow: Dashboard → Clinical → Individual Assessment →
 * encounter type selection → "Register a new participant" → fill form → submit.
 *
 * @param encounterTypeText - Button text for the encounter type (e.g., 'Noncommunicable Diseases')
 * @param participantClass  - CSS class for the participant page (e.g., 'ncd', 'hiv')
 * @returns Patient name info for backend verification
 */
export async function registerAdult(
  page: Page,
  encounterTypeText: string,
  participantClass: string,
  options?: {
    ageYears?: number;
    firstName?: string;
    isFemale?: boolean;
    isChw?: boolean;
  },
): Promise<{ firstName: string; secondName: string; fullName: string }> {
  const ageYears = options?.ageYears ?? 30;
  const firstName = options?.firstName ?? `TestAdult${Date.now()}`;
  const secondName = 'E2ETest';
  const isFemale = options?.isFemale ?? false;
  const isChw = options?.isChw ?? false;

  // Navigate: Dashboard → Clinical
  await click(page.locator('.icon-task-clinical'), page);
  await page.locator('div.page-clinical').waitFor({ timeout: 10000 });

  // Clinical → Individual Encounter
  await click(page.locator('button.individual-assessment'), page);
  await page.locator('div.page-encounter-types').waitFor({ timeout: 10000 });

  // Individual Encounter → specific encounter type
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
  dob.setFullYear(dob.getFullYear() - ageYears);
  await setDate(page, dob);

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

  // Adult required fields.
  await selectByLabel(page, 'Level of Education:', 1);
  await selectByLabel(page, 'Marital Status:', 1);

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
    .locator(`div.page-participant.individual.${participantClass}`)
    .waitFor({ timeout: 30000 });

  return { firstName, secondName, fullName: `${secondName} ${firstName}` };
}

/**
 * Navigate from dashboard to individual encounter type and register a new child.
 *
 * @param encounterTypeText - Button text for the encounter type
 * @param participantClass  - CSS class for the participant page
 * @returns Patient name info for backend verification
 */
export async function registerChild(
  page: Page,
  encounterTypeText: string,
  participantClass: string,
  options?: {
    ageMonths?: number;
    firstName?: string;
    isFemale?: boolean;
    isChw?: boolean;
  },
): Promise<{ firstName: string; secondName: string; fullName: string }> {
  const ageMonths = options?.ageMonths ?? 24;
  const firstName = options?.firstName ?? `TestChild${Date.now()}`;
  const isFemale = options?.isFemale ?? false;
  const isChw = options?.isChw ?? false;

  // Navigate: Dashboard → Clinical
  await click(page.locator('.icon-task-clinical'), page);
  await page.locator('div.page-clinical').waitFor({ timeout: 10000 });

  // Clinical → Individual Encounter
  await click(page.locator('button.individual-assessment'), page);
  await page.locator('div.page-encounter-types').waitFor({ timeout: 10000 });

  // Individual Encounter → specific encounter type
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

  // Set date of birth.
  const dob = new Date();
  dob.setMonth(dob.getMonth() - ageMonths);
  await setDate(page, dob);

  const names = await fillChildRegistrationFields(page, firstName, isFemale);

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
    .locator(`div.page-participant.individual.${participantClass}`)
    .waitFor({ timeout: 30000 });

  return names;
}

/**
 * Fill the fields every child registration asks for: names (second name
 * `E2ETest`), gender and mode of delivery. Set the date of birth first —
 * Mode of delivery appears only for a child.
 */
export async function fillChildRegistrationFields(
  page: Page,
  firstName: string,
  isFemale: boolean,
): Promise<{ firstName: string; secondName: string; fullName: string }> {
  const secondName = 'E2ETest';
  await formInput(page, 'First Name:').fill(firstName);
  await formInput(page, 'Second Name:').fill(secondName);

  const genderRadios = page
    .locator('.ui.grid')
    .filter({ hasText: 'Gender:' })
    .locator('input[type="radio"]');
  if (isFemale) {
    await genderRadios.last().check();
  } else {
    await genderRadios.first().check();
  }

  await selectByLabel(page, 'Mode of delivery:', 1);

  return { firstName, secondName, fullName: `${secondName} ${firstName}` };
}

/**
 * Upload a minimal test image through the photo form's dropzone.
 */
export async function uploadTestPhoto(page: Page) {
  // Dropzone.js adds its hidden file input to the end of the page body, not
  // inside the dropzone. It replaces the input after each file.
  const fileInput = page.locator('input.dz-hidden-input').last();

  // A minimal 1x1 PNG.
  const pngBase64 =
    'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==';

  await fileInput.setInputFiles({
    name: 'test-photo.png',
    mimeType: 'image/png',
    buffer: Buffer.from(pngBase64, 'base64'),
  });

  // Wait for the dropzone to process the upload.
  await page.waitForTimeout(WAIT.pageNavigation);
}

/**
 * Reload the app, sign in again if it asks, and sync. Used after
 * backdating, so the app reads the changed encounter.
 */
export async function reloadAndSignIn(page: Page, pin: string, location: string) {
  const pinInput = page.locator('input[name="pincode"]');
  await page.reload();
  await Promise.race([
    pinInput.waitFor({ timeout: 30000 }),
    page.locator('.wrap-cards').waitFor({ timeout: 30000 }),
  ]);
  if (await pinInput.isVisible().catch(() => false)) {
    await signIn(page, pin, location);
  }
  await page.locator('.wrap-cards').waitFor({ timeout: 30000 });
  await syncAndWait(page);
}
