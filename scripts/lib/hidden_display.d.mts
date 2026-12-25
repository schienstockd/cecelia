// Types for hidden_display.mjs, for its test (frontend/src/utils/hiddenDisplay.test.ts, type-checked by vue-tsc).
import type { Browser } from 'playwright-core'
export function hiddenDisplay(): Promise<{ display: string; stop: () => Promise<void> }>
export function launchViewerBrowser(viewport: { width: number; height: number }, platform?: string): Promise<Browser>
