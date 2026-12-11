// A select-all checkbox shows the SELECTION, not the click.
//
// When a click leaves the bound value unchanged — a half-ticked header that clears
// (`bulkTurnsOn`, clear first) has `:checked` false before and after — Vue never patches the input,
// so the browser's own tick stays on screen over an empty selection. Same fix as `CcToggle`: set the
// input back from the state on the next tick, after Vue has flushed. (`@click.prevent` does NOT work:
// the browser undoes a cancelled click AFTER Vue's microtask patch, reverting a correct render.)
import { nextTick } from 'vue'

export function resyncCheckbox(e: Event, checked: () => boolean, indeterminate: () => boolean = () => false): void {
  const el = e.target as HTMLInputElement | null
  if (!el) return
  void nextTick(() => { el.checked = checked(); el.indeterminate = indeterminate() })
}
