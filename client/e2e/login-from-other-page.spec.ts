import { test, expect, Page } from '@playwright/test';
import { click, login } from './helpers/auth';
import { installCursorScript } from './helpers/cursor';
import { resetDevice } from './helpers/device';

// The login form is also shown in place of a page that needs a login. These
// tests log in from there, and expect to select a location and land on that page.

// Leaves the app, reloaded, on the login form shown in place of the page for
// finding a participant.
async function openLoginFormInPlaceOfParticipants(page: Page) {
  await click(page.locator('.icon-task-participant-directory'), page);
  await page.locator('.page-people').waitFor({ timeout: 30000 });
  await click(page.locator('.page-people .link-back'), page);
  await click(page.locator('button.ui.button.logout'), page);
  await page.locator('input[name="pincode"]').waitFor({ timeout: 10000 });

  // The device's Back button, until the form says which page needs the login.
  const mustLogin = page.getByText('You must sign in before you can access the');
  for (let press = 0; press < 5 && !(await mustLogin.isVisible()); press++) {
    await page.goBack();
    await page.waitForTimeout(1000);
  }
  await expect(mustLogin).toBeVisible();

  // The reload empties the app's memory, so the locations have to load again.
  await page.reload();
  await expect(mustLogin).toBeVisible({ timeout: 60000 });
}

async function logInAndSelect(page: Page, pin: string, location: string) {
  await page.locator('input[name="pincode"]').fill(pin);
  await click(page.getByRole('button', { name: 'Sign In' }), page);
  await page.locator('p.select-location').waitFor({ timeout: 30000 });

  const locationButton = page.locator('button.ui.primary.button', { hasText: location });
  await expect(locationButton).toBeVisible({ timeout: 15000 });
  await click(locationButton, page);

  await expect(page.locator('.page-people')).toBeVisible({ timeout: 30000 });
}

test.describe('Login form shown in place of another page', () => {
  test.describe.configure({ timeout: 300000 });

  if (process.env.RECORD) {
    test.beforeEach(async ({ page }) => {
      await page.addInitScript(installCursorScript());
    });
  }

  test.beforeEach(() => {
    resetDevice();
  });

  // Scenario: a nurse signs out, goes back to the page for finding a
  // participant, reloads and logs in there.
  // Verifies: the health center has a button, and selecting it opens that page.
  test('a nurse selects a health center and the page they were on opens', async ({ page }) => {
    await login(page, '1234', 'Nyange Health Center');
    await openLoginFormInPlaceOfParticipants(page);
    await logInAndSelect(page, '1234', 'Nyange Health Center');
  });

  // Scenario: the same for a CHW, who selects a village.
  // Verifies: the village has a button, and selecting it opens that page.
  test('a CHW selects a village and the page they were on opens', async ({ page }) => {
    await login(page, '2345', 'Akanduga');
    await openLoginFormInPlaceOfParticipants(page);
    await logInAndSelect(page, '2345', 'Akanduga');
  });
});
