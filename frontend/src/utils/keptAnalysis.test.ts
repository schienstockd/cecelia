import { describe, it, expect } from 'vitest'
import { keptFileKind, keptShownFiles, keptFileUrl, scratchFileUrl, previewTable } from './keptAnalysis'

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
  it('names a scratch file by its path under scratch/, encoded', () => {
    expect(scratchFileUrl('P1', '20261214-1200-ab12/a b.png'))
      .toBe('/api/scratch/file?projectUid=P1&file=20261214-1200-ab12%2Fa+b.png')
    expect(scratchFileUrl('P1', 's/a.png', 'ab12'))
      .toBe('/api/scratch/file?projectUid=P1&file=s%2Fa.png&sha256=ab12')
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
