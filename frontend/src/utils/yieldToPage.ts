// Handing the page back to the browser in the middle of a long client-side job (an export walking its
// plots): `yieldToPage` lets queued input, timers and paints run before the next step; `nextFrame`
// waits for a paint, so a busy wheel set just before is on screen before synchronous work starts.
// An `await` on an already-resolved promise does neither — it continues in the same task.
export const yieldToPage = (): Promise<void> => new Promise(r => setTimeout(r, 0))
// looked up at call time so a test can stub requestAnimationFrame (slowPaint's tests do)
export const nextFrame = (): Promise<void> => new Promise(r => globalThis.requestAnimationFrame(() => r()))
