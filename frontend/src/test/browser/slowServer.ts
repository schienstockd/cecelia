// A fake backend for the browser tests of a plot's LOAD: the routes named in `slow` never answer on
// their own (a slow server) and reject with the platform AbortError once their request is aborted;
// the track vocabulary answers with one tracked segmentation; anything else answers `[]`. The test
// reads `requests` to see what went out and whether it was stopped.
import { vi } from 'vitest'

export interface SlowRequest { path: string; params: URLSearchParams; signal: AbortSignal | null | undefined }

const json = (v: unknown) => new Response(JSON.stringify(v), { headers: { 'Content-Type': 'application/json' } })

export function slowServer(slow: string[]): SlowRequest[] {
  const requests: SlowRequest[] = []
  vi.stubGlobal('fetch', vi.fn((url: string, init?: RequestInit) => {
    const u = new URL(String(url), location.origin)
    if (slow.includes(u.pathname)) {
      requests.push({ path: u.pathname, params: u.searchParams, signal: init?.signal })
      return new Promise<Response>((_res, rej) => init?.signal?.addEventListener('abort',
        () => rej(new DOMException('aborted', 'AbortError')), { once: true }))
    }
    if (u.pathname === '/api/gating/channels')
      return Promise.resolve(json({ valueNames: ['tracks'], trackedValueNames: ['tracks'], valueName: 'tracks', columns: [] }))
    return Promise.resolve(json([]))
  }))
  return requests
}

/** Poll until `cond` holds (or `ms` pass) — a load goes out after its debounce and a microtask chain. */
export async function until(cond: () => boolean, ms = 1000): Promise<void> {
  for (let t = 0; t < ms && !cond(); t += 20) await new Promise(r => setTimeout(r, 20))
}
