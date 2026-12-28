import { describe, expect, it } from 'vitest'
import { undoKey } from './undoKey'

const press = (key: string, mods: string, target: object | null = { tagName: 'BODY' }) => undoKey({
  key, ctrlKey: mods.includes('c'), metaKey: mods.includes('m'), shiftKey: mods.includes('s'), altKey: mods.includes('a'),
  target: target as EventTarget | null })

describe('undoKey', () => {
  it('reads Ctrl/⌘+Z as undo, with Shift or as Ctrl/⌘+Y as redo', () => {
    expect([press('z', 'c'), press('z', 'm'), press('z', 'c', null)]).toEqual(['undo', 'undo', 'undo'])
    expect([press('Z', 'cs'), press('Z', 'ms'), press('y', 'c')]).toEqual(['redo', 'redo', 'redo'])
  })
  it('takes no other key', () => {
    for (const k of [press('z', ''), press('z', 'ca'), press('y', ''), press('y', 'cs'), press('x', 'c')]) expect(k).toBeNull()
  })
  it('leaves a text field its own undo', () => {
    for (const el of [{ tagName: 'INPUT', type: 'text' }, { tagName: 'INPUT', type: 'number' }, { tagName: 'TEXTAREA' },
                      { tagName: 'DIV', isContentEditable: true }])
      expect(press('z', 'c', el)).toBeNull()
  })
  it('works while a slider, a dropdown or a toggle holds focus', () => {
    for (const el of [{ tagName: 'INPUT', type: 'range' }, { tagName: 'SELECT' }, { tagName: 'INPUT', type: 'checkbox' }])
      expect(press('z', 'c', el)).toBe('undo')
  })
})
