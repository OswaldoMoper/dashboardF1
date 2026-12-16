import type { Page } from '@playwright/test';
import feedP3 from './recordings/live-feed-p3.json';

const har = 'recordings/api.har';

/**
 * Abre el dashboard sin salir a la red: la página sale del frontend construido
 * (`E2E_FRONTEND`) y `/api/*` del HAR que escribe `dashboardF1-e2e-datos`; una petición
 * que no está en el HAR se aborta.
 */
export async function openDashboard(page: Page): Promise<void> {
  const frontend = process.env.E2E_FRONTEND;
  if (!frontend) throw new Error('falta E2E_FRONTEND: lánzalo con dashboardF1-e2e');
  await page.route('**/*', (route) => {
    const { pathname } = new URL(route.request().url());
    if (pathname.includes('..')) return route.abort();
    return route.fulfill({ path: frontend + (pathname === '/' ? '/index.html' : pathname) });
  });
  await page.routeFromHAR(har, { url: '**/api/**', notFound: 'abort' });
  await page.route(/\/api\/(race-control|weather|radio)(\?.*)?$/, (route) =>
    route.fulfill({ status: 200, contentType: 'application/json', body: '[]' }),
  );
  await page.goto('/');
}

// La temporada del selector: São Paulo corrida entera y Las Vegas con la Q corrida y la
// carrera por correr, a horas relativas a ahora; con `vegasRace` negativo, la carrera ya
// empezó hace esos segundos.
export async function answerSeason(page: Page, vegasRace = 86400): Promise<void> {
  const now = Math.floor(Date.now() / 1000);
  const race = (round: number, name: string, starts: [string, number][]) =>
    ({ raceRound: round, raceName: name, raceSessions: starts.map(([code, t]) => ({ ssnKey: `2026-${round}-${code}`, ssnStart: t })) });
  await page.route((url) => url.pathname === '/api/season', (route) => route.fulfill({
    json: [
      race(20, 'São Paulo Grand Prix', [['Q', now - 90000], ['R', now - 80000]]),
      race(21, 'Las Vegas Grand Prix', [['Q', now - 3600], ['R', now + vegasRace]]),
    ],
  }));
}

// El directo sin sesión, rodando: la carrera de Las Vegas en la vuelta 30 de 50.
export async function answerRollingLive(page: Page): Promise<void> {
  const live = {
    ...feedP3,
    liveNext: { tag: 'NextSilent' },
    liveSession: {
      ...feedP3.liveSession,
      siType: 'Race', siName: 'Race',
      siState: { srBasis: 'Heard', srState: 'Started' },
      siLaps: { lpCurrent: 30, lpTotal: 50 },
    },
  };
  await page.route(
    (url) => url.pathname === '/api/live' && !url.searchParams.has('session'),
    (route) => route.fulfill({
      contentType: 'application/json;charset=utf-8',
      headers: { 'X-Data-Source': 'feed', 'X-Data-Origin': 'live', 'X-Data-Fetched-At': new Date().toISOString() },
      body: JSON.stringify(live),
    }),
  );
}
