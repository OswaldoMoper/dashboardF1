import { expect, test, type Page } from '@playwright/test';
import { openDashboard } from './serve';
import feedP3 from './recordings/live-feed-p3.json';

// El retraso aplicado en el campo pasa a la dirección y se recuerda al recargar. Un
// `?retraso=` en la dirección manda sobre lo recordado y no lo pisa; sin él, la dirección
// pasa a decir el retraso vigente al abrir.
test('el retraso del campo sobrevive a recargar', async ({ page }) => {
  await openDashboard(page);
  const field = page.locator('.delay-field__input');
  await expect(field).toHaveValue('0:41');
  await expect(page).toHaveURL(/\/\?retraso=0:41$/);

  await field.fill('2:00');
  await field.press('Enter');
  await expect(page).toHaveURL(/\/\?retraso=2:00$/);

  await page.goto('/');
  await expect(field).toHaveValue('2:00');
  await expect(page).toHaveURL(/\/\?retraso=2:00$/);

  await page.goto('/?retraso=1:30');
  await expect(field).toHaveValue('1:30');
  await expect(page).toHaveURL(/\/\?retraso=1:30$/);

  await page.goto('/');
  await expect(field).toHaveValue('2:00');
});

// El directo en espera tras acabar la P3, con `/api/live` servido por la prueba.
async function waitingLive(page: Page, endedAgo: number): Promise<void> {
  await openDashboard(page);
  await page.route('**/api/live', (route) =>
    route.fulfill({
      contentType: 'application/json;charset=utf-8',
      headers: { 'X-Data-Source': 'feed', 'X-Data-Origin': 'live', 'X-Data-Fetched-At': new Date().toISOString() },
      body: JSON.stringify({ ...feedP3, liveEndedAgo: endedAgo }),
    }),
  );
  const answered = page.waitForResponse((r) => new URL(r.url()).pathname === '/api/live');
  await page.goto('/?retraso=1:00');
  await answered;
}

test('con la sesión recién acabada, la cuenta calla mientras la página espera', async ({ page }) => {
  await waitingLive(page, 10);
  await page.waitForTimeout(2000);
  await expect(page.locator('.session-band__next')).not.toContainText(/Próxima|en /);
});

test('con la sesión acabada hace más que el diferido, la cuenta se dice al momento', async ({ page }) => {
  await waitingLive(page, 120);
  await expect(page.locator('.session-band__next')).toContainText(/Qualifying · en /);
});
