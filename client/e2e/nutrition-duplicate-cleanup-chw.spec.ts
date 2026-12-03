import { execSync } from 'child_process';

import { test, expect, Page } from '@playwright/test';
import { click, setupDevice } from './helpers/auth';
import { installCursorScript } from './helpers/cursor';
import { drushEnv, resetDevice } from './helpers/device';
import { WAIT, expectActivityInTab, openEncounterTab, syncAndWait } from './helpers/common';
import {
  createChildAndStartEncounter,
  enterMuac,
  enterNutritionSigns,
  enterWeight,
  queryBackendNodes,
  saveActivity,
  skipHeight,
} from './helpers/nutrition';
import { closeReport, openReport } from './helpers/progress-report';

/**
 * Does on the server what the nightly duplicate clean-up does to the child's
 * MUAC, while the device keeps the encounter open.
 *
 * With `keepCopy`, a second copy of the MUAC is saved first, then the copy the
 * device uploaded is marked deleted. The server keeps the newest copy, so the
 * device downloads the kept copy and then the deletion, in that order (sync
 * hands out revisions by ascending vid).
 *
 * Without `keepCopy`, the copy the device shows is deleted and nothing replaces
 * it.
 */
function cleanUpMuacOnServer(personName: string, keepCopy: boolean): void {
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
    \\$person = key(\\$r['node']);

    \\$q = new EntityFieldQuery();
    \\$r = \\$q->entityCondition('entity_type', 'node')
      ->propertyCondition('type', 'nutrition_muac')
      ->fieldCondition('field_person', 'target_id', \\$person)
      ->execute();
    if (empty(\\$r['node'])) { echo json_encode(['error' => 'MUAC not found']); return; }
    \\$original = node_load(key(\\$r['node']));

    \\$copy_nid = NULL;
    if (${keepCopy ? 'TRUE' : 'FALSE'}) {
      \\$copy = clone \\$original;
      unset(\\$copy->nid, \\$copy->vid, \\$copy->original, \\$copy->uuid, \\$copy->vuuid);
      \\$copy->is_new = TRUE;
      \\$copy->field_uuid = [];
      node_save(\\$copy);
      \\$copy_nid = \\$copy->nid;
    }

    \\$wrapper = entity_metadata_wrapper('node', \\$original);
    \\$wrapper->field_deleted->set(TRUE);
    \\$wrapper->save();
    echo json_encode(['deleted' => \\$original->nid, 'kept' => \\$copy_nid]);
  `;

  const output = execSync(`${drushCmd} eval "${php}"`, {
    cwd, timeout: 60000, encoding: 'utf-8', stdio: 'pipe',
  }).trim();
  const parsed = JSON.parse(output);
  if (parsed.error) {
    throw new Error(`cleanUpMuacOnServer: ${parsed.error}`);
  }
}

/**
 * Registers a child, records height (skipped), weight 12 kg and MUAC 11 cm in
 * a nutrition encounter, leaves the encounter open and uploads the MUAC.
 * MUAC 11 cm is in the red zone, which the progress report marks as a red "t"
 * and the nutrition assessment acts on.
 */
async function openEncounterWithUploadedMuac(page: Page): Promise<string> {
  const { fullName } = await createChildAndStartEncounter(page, {
    ageMonths: 18,
    isChw: true,
  });

  await skipHeight(page);
  await enterWeight(page, '12');
  await saveActivity(page);
  await enterMuac(page, '11');
  await saveActivity(page);

  await syncAndWait(page);
  // Wait for the MUAC to reach the server before touching it there.
  const nodes = queryBackendNodes(fullName, ['muac']);
  expect(nodes.muac, 'muac should have reached the server').toBe(11);

  return fullName;
}

test.describe('CHW: Nutrition encounter open during the duplicate measurement clean-up', () => {
  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(async ({ page }) => {
    resetDevice();
    await setupDevice(page, '2345', 'Akanduga');
  });

  // Scenario: the server holds a second copy of the child's MUAC and the
  // clean-up deletes the copy the device shows. The sync brings the kept copy
  // first, then the deletion. The encounter stays open throughout.
  // Expected: MUAC stays done, the progress report keeps its red value, and
  // saving Nutrition afterwards assesses with the kept MUAC (diagnosis popup).
  test('the kept MUAC stays done, in the report and in the assessment, after its duplicate is deleted', async ({
    page,
  }) => {
    const fullName = await openEncounterWithUploadedMuac(page);

    cleanUpMuacOnServer(fullName, true);
    await syncAndWait(page);
    await page.locator('div.page-encounter.nutrition').waitFor({ timeout: 10000 });

    // With an encounter open, a sync that brings the deletion of a duplicate
    // leaves the kept measurement shown as done.
    await expectActivityInTab(
      page,
      'muac',
      'completed',
      'MUAC should stay done after the sync brings the deletion of its duplicate',
    );

    // The progress report keeps showing the kept value: the MUAC row of the
    // fill-the-blanks table holds a red "t" for 11 cm.
    const report = await openReport(page, 'nutrition');
    // The report opens on "Standard Pediatric Report"; the fill-the-blanks
    // table is on the "Child Scorecard" tab.
    await click(report.locator('div.ui.segment.tabs button.ui.button', { hasText: 'Child Scorecard' }), page);
    await report.locator('div.pane.fill-the-blanks').waitFor({ timeout: 10000 });
    const muacRow = report.locator('.table-row', {
      has: page.locator('.activity', { hasText: /^MUAC$/ }),
    });
    await expect(
      muacRow.locator('span.red', { hasText: 't' }),
      'progress report should still show the kept MUAC in the red zone',
    ).toBeVisible({ timeout: 10000 });
    await closeReport(page, 'nutrition');
    // Closing the report leaves the encounter on its "Progress Report" tab;
    // the Nutrition activity is on "To Do".
    await openEncounterTab(page, 'pending');

    // A save made in that encounter afterwards runs its assessments with the
    // kept value: Nutrition is the last mandatory activity, and MUAC 11 cm
    // makes the assessment positive, so the diagnosis popup appears.
    await enterNutritionSigns(page, ['None']);
    await click(page.locator('button.ui.fluid.primary.button.active'), page);
    await expect(
      page.locator('div.ui.active.modal.diagnosis-popup'),
      'saving Nutrition should assess with the kept MUAC and show the diagnosis popup',
    ).toBeVisible({ timeout: 5000 });
  });

  // Scenario: the clean-up deletes the copy the device shows, and no other
  // copy exists. Expected, as today: MUAC goes back to pending.
  test('the MUAC the device shows disappears from the encounter when it is itself deleted', async ({
    page,
  }) => {
    const fullName = await openEncounterWithUploadedMuac(page);

    cleanUpMuacOnServer(fullName, false);
    await syncAndWait(page);
    await page.locator('div.page-encounter.nutrition').waitFor({ timeout: 10000 });
    await page.waitForTimeout(WAIT.elmRerender);

    await expectActivityInTab(
      page,
      'muac',
      'pending',
      'MUAC should return to pending once the copy the device shows is deleted',
    );
  });
});
