import { describe, it, expect } from 'vitest'
import { keptFileKind, keptShownFiles, keptFileUrl, previewTable } from './keptAnalysis'

describe('kept analysis files', () => {
  it('sorts figures, then tables, then the rest', () => {
    expect(keptFileKind('out/plot.SVG')).toBe('figure')
    expect(keptFileKind('counts.tsv')).toBe('table')
    expect(keptFileKind('notes.json')).toBe('other')
    expect(keptShownFiles(['a.json', 'b.csv', 'c.png', 'd.csv', 'e.svg'])).toEqual(['c.png', 'e.svg', 'b.csv', 'd.csv', 'a.json'])
  })
  it('names the run and file in the URL, encoded', () => {
    expect(keptFileUrl('P1', { name: 'speeds', run: 'r 1' }, 'sub/a&b.csv'))
      .toBe('/api/analyses/file?projectUid=P1&name=speeds&run=r+1&file=sub%2Fa%26b.csv')
  })
})

describe('previewTable', () => {
  it('reads RFC 4180 quoting through parseTable: separators, doubled quotes and line breaks in a field', () => {
    const t = previewTable('pop,"note, long",n\r\nA,"say ""hi""",3\nB,"two\nlines",4\n')
    expect(t.header).toEqual(['pop', 'note, long', 'n'])
    expect(t.rows).toEqual([['A', 'say "hi"', '3'], ['B', 'two\nlines', '4']])
    expect(t.more).toBe(0)
  })
  it('cuts at maxRows and says how many more', () => {
    const t = previewTable('a\tb\n1\t2\n3\t4\n5\t6', '\t', 2)
    expect(t.rows).toEqual([['1', '2'], ['3', '4']])
    expect(t.more).toBe(1)
  })
  it('reads an empty file as nothing', () => {
    expect(previewTable('')).toEqual({ header: [], rows: [], more: 0 })
  })
})
