// The one reading of the undo keys: Ctrl/⌘+Z undoes; Ctrl/⌘+Shift+Z and Ctrl/⌘+Y redo. Shared by the
// chain editor, the population manager, the Analysis board and the viewer's Edit mode.
import { takesText } from './typingTarget'

type UndoKeyEvent = Pick<KeyboardEvent, 'key' | 'ctrlKey' | 'metaKey' | 'shiftKey' | 'altKey'>
  & { target?: EventTarget | null }

/** What this key press asks for, or null. A field that takes text keeps the keys for its own undo. A
 *  slider or a dropdown holds focus after a change and has no undo of its own, so it doesn't:
 *  `takesText` counts a dropdown as text for the single-letter keys, which select in one. */
export function undoKey(e: UndoKeyEvent): 'undo' | 'redo' | null {
  if (!(e.ctrlKey || e.metaKey) || e.altKey) return null
  const el = (e.target ?? null) as HTMLElement | null
  if (el?.tagName !== 'SELECT' && takesText(el)) return null
  const k = e.key.toLowerCase()
  if (k === 'z') return e.shiftKey ? 'redo' : 'undo'
  return k === 'y' && !e.shiftKey ? 'redo' : null
}
