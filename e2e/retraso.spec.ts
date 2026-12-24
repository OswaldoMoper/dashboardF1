import { expect, test, type Page } from '@playwright/test';
import { answerRollingLive, answerSeason, openDashboard } from './serve';
import feedP3 from './recordings/live-feed-p3.json';

// Un `?retraso=` en la dirección manda al abrir y no se guarda; sin él, la dirección pasa
// a decir el diferido vigente al abrir. `?retraso=0` abre en Directo y el número sigue a la vista.
test('el diferido de la dirección manda al abrir y no se guarda', async ({ page }) => {
  await openDashboard(page);
  const on = page.locator('.delay-switch__btn--on');
  await expect(on).toHaveText('Diferido 0:41');
  await expect(page).toHaveURL(/\/\?retraso=0:41$/);

  await page.goto('/?retraso=1:30');
  await expect(on).toHaveText('Diferido 1:30');
  await expect(page).toHaveURL(/\/\?retraso=1:30$/);

  await page.goto('/');
  await expect(on).toHaveText('Diferido 0:41');

  await page.goto('/?retraso=0');
  await expect(on).toHaveText('Directo');
  await expect(page.locator('.delay-switch__btn').nth(1)).toHaveText('Diferido 0:41');
  await expect(page).toHaveURL(/\/\?retraso=0$/);
});

// El ✎ abre la caja con el número vigente; Enter aplica un número mayor que 0 y pasa a
// Diferido; Esc, 0 y lo que no se lee no cambian nada.
test('el lápiz cambia el número: Enter aplica, Esc y lo que no vale no', async ({ page }) => {
  await openDashboard(page);
  const on = page.locator('.delay-switch__btn--on');
  const pen = page.locator('.delay-switch__edit');
  const box = page.locator('.delay-switch__input');

  await pen.click();
  await expect(box).toBeFocused();
  await expect(box).toHaveValue('0:41');
  await box.fill('2:00');
  await box.press('Enter');
  await expect(on).toHaveText('Diferido 2:00');
  await expect(page).toHaveURL(/\/\?retraso=2:00$/);

  await page.goto('/');
  await expect(on).toHaveText('Diferido 2:00');

  await pen.click();
  await box.fill('1:00');
  await box.press('Escape');
  await expect(box).toHaveCount(0);
  await expect(on).toHaveText('Diferido 2:00');

  await pen.click();
  await box.fill('abc');
  await box.press('Enter');
  await expect(box).toHaveCount(0);
  await expect(on).toHaveText('Diferido 2:00');

  await pen.click();
  await box.fill('0');
  await box.press('Enter');
  await expect(box).toHaveCount(0);
  await expect(on).toHaveText('Diferido 2:00');

  await page.locator('.delay-switch__btn', { hasText: 'Directo' }).click();
  await expect(on).toHaveText('Directo');
  await pen.click();
  await box.fill('1:30');
  await box.press('Enter');
  await expect(on).toHaveText('Diferido 1:30');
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

test('con diferido y la página sin historia, avisos y tiempo esperan; en directo, dicen que no hay', async ({ page }) => {
  await openDashboard(page);
  await page.goto('/?retraso=41');
  await page.getByRole('button', { name: 'Carrera', exact: true }).click();
  const layer = '.canvas__layer:not(.canvas__layer--hidden)';
  const waiting = /^En espera · diferido 0:41 · empieza en \d+ s$/;
  await expect(page.locator(`${layer} .widget--race-control p.status`)).toHaveText(waiting);
  await expect(page.locator(`${layer} .widget--weather p.status`)).toHaveText(waiting);

  await page.goto('/?retraso=0');
  await page.getByRole('button', { name: 'Carrera', exact: true }).click();
  await expect(page.locator(`${layer} .widget--race-control p.status`)).toHaveText('Sin avisos en esta sesión.');
  await expect(page.locator(`${layer} .widget--weather p.status`)).toHaveText('Sin datos del tiempo en esta sesión.');
});

test('con diferido y avisos y lecturas aún por llegar, avisos y tiempo dicen cuándo se ven', async ({ page }) => {
  await openDashboard(page);
  const later = Math.floor(Date.now() / 1000) + 120;
  await page.route(/\/api\/race-control(\?.*)?$/, (route) =>
    route.fulfill({
      contentType: 'application/json',
      body: JSON.stringify([
        {
          rcAt: later,
          rcCategory: 'Other',
          rcMessage: 'TRACK SURFACE SLIPPERY',
          rcFlag: '',
          rcScope: 'Track',
          rcSector: null,
          rcCar: '',
          rcLap: null,
          rcStatus: '',
          rcMode: '',
        },
      ]),
    }),
  );
  await page.route(/\/api\/weather(\?.*)?$/, (route) =>
    route.fulfill({
      contentType: 'application/json',
      body: JSON.stringify([
        {
          weAt: later,
          weReading: {
            wrAirTemp: 24.5,
            wrTrackTemp: 31.2,
            wrHumidity: 48,
            wrPressure: 1012,
            wrWindSpeed: 1.8,
            wrWindDirection: 120,
            wrRainfall: false,
          },
        },
      ]),
    }),
  );
  await page.goto('/?retraso=0:05');
  await page.getByRole('button', { name: 'Carrera', exact: true }).click();
  const layer = '.canvas__layer:not(.canvas__layer--hidden)';
  await expect
    .poll(() => page.locator(`${layer} .widget--race-control p.status`).textContent(), { timeout: 15000 })
    .toMatch(/^Sin avisos todavía · el primero se ve en 1 min \d+ s$/);
  await expect
    .poll(() => page.locator(`${layer} .widget--weather p.status`).textContent(), { timeout: 15000 })
    .toMatch(/^Sin lecturas todavía · la primera se ve en 1 min \d+ s$/);
});

test('con diferido y una radio aún por llegar, la radio dice cuándo se ve', async ({ page }) => {
  await openDashboard(page);
  const later = Math.floor(Date.now() / 1000) + 120;
  await page.route(/\/api\/radio(\?.*)?$/, (route) =>
    route.fulfill({
      contentType: 'application/json',
      body: JSON.stringify([{ rmAt: later, rmCar: '16', rmUrl: '' }]),
    }),
  );
  await page.goto('/?retraso=0:05');
  await page.getByRole('button', { name: 'Carrera', exact: true }).click();
  const layer = '.canvas__layer:not(.canvas__layer--hidden)';
  await expect
    .poll(() => page.locator(`${layer} .widget--radio p.status`).textContent(), { timeout: 15000 })
    .toMatch(/^Sin mensajes de radio todavía · el primero se ve en 1 min \d+ s$/);
});

test('un clic cambia de modo en toda la página, y el modo y el número se recuerdan', async ({ page }) => {
  // Abre la página cinco veces.
  test.setTimeout(60_000);
  await openDashboard(page);
  await answerRollingLive(page);
  await answerSeason(page, -1800);
  const on = page.locator('.delay-switch__btn--on');
  const buttons = page.locator('.delay-switch__btn');
  const timing = page.locator('.canvas__layer').nth(0).locator('.widget--live-timing');

  await page.goto('/');
  await expect(on).toHaveText('Diferido 0:41');
  await expect(page).toHaveURL(/\/\?retraso=0:41$/);

  await buttons.nth(0).click();
  await expect(on).toHaveText('Directo');
  await expect(page).toHaveURL(/\/\?retraso=0:00$/);
  await expect(timing.locator('tbody tr')).toHaveCount(22, { timeout: 5000 });

  await page.goto('/');
  await expect(on).toHaveText('Directo');
  await expect(page).toHaveURL(/\/\?retraso=0:00$/);

  await buttons.nth(1).click();
  await expect(page).toHaveURL(/\/\?retraso=0:41$/);
  await expect(timing.locator('p.status')).toHaveText(/^En espera · diferido 0:41 · empieza en \d+ s$/);

  await page.goto('/?retraso=1:30');
  await expect(on).toHaveText('Diferido 1:30');
  await buttons.nth(0).click();
  await buttons.nth(1).click();
  await expect(page).toHaveURL(/\/\?retraso=1:30$/);

  await page.goto('/');
  await expect(on).toHaveText('Diferido 1:30');
});
