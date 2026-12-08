import { describe, it, expect } from 'vitest'
import { plotRequestFor, arrangeRequestFor } from './plotRequest'

const req = { type: 'plot:request', projectUid: 'P', plotId: 'cluster:3', requestId: 'plot-1', args: { maxSide: 800 } }

describe('plotRequestFor', () => {
  it('answers the request addressed to this panel', () => {
    expect(plotRequestFor(req, 'cluster:3', 'P')).toEqual({ requestId: 'plot-1', kind: 'image', maxSide: 800 })
  })
  it('ignores another panel or another project', () => {
    expect(plotRequestFor(req, 'cluster:4', 'P')).toBeNull()
    expect(plotRequestFor(req, 'cluster:3', 'Q')).toBeNull()
  })
  it('ignores a request with no id, and a panel with no key', () => {
    expect(plotRequestFor({ ...req, requestId: '' }, 'cluster:3', 'P')).toBeNull()
    expect(plotRequestFor(req, '', 'P')).toBeNull()
  })
  it('drops a maxSide that is not a positive number', () => {
    expect(plotRequestFor({ ...req, args: { maxSide: 'big' } }, 'cluster:3', 'P')).toEqual({ requestId: 'plot-1', kind: 'image' })
    expect(plotRequestFor({ ...req, args: undefined }, 'cluster:3', 'P')).toEqual({ requestId: 'plot-1', kind: 'image' })
  })
  it('a view request carries its settings', () => {
    expect(plotRequestFor({ ...req, kind: 'view', args: { settings: { colourBy: 'population' } } }, 'cluster:3', 'P'))
      .toEqual({ requestId: 'plot-1', kind: 'view', settings: { colourBy: 'population' } })
  })
})

describe('arrangeRequestFor', () => {
  const req = { kind: 'arrange', projectUid: 'P', plotId: 'summary:workbench:S', requestId: 'r1',
                args: { rows: [['3', '1'], ['2', 'x']] } }
  it('the canvas named reads its rows as panel ids, dropping what is not one', () => {
    expect(arrangeRequestFor(req, 'summary:workbench:S', 'P')).toEqual({ requestId: 'r1', rows: [[3, 1], [2]] })
  })
  it('another canvas, project or kind is not addressed', () => {
    expect(arrangeRequestFor(req, 'summary:workbench:T', 'P')).toBeNull()
    expect(arrangeRequestFor(req, 'summary:workbench:S', 'Q')).toBeNull()
    expect(arrangeRequestFor({ ...req, kind: 'view' }, 'summary:workbench:S', 'P')).toBeNull()
  })
  it('a panel never answers an arrange, even one keyed like the canvas', () => {
    expect(plotRequestFor(req, 'summary:workbench:S', 'P')).toBeNull()
  })
})
