import { describe, expect, it } from 'vitest'
import GOLDEN from './shaders/golden.json'
import UNIFORMS from './shaders/uniforms.json'
import { expandSource, expandWgsl, packUniforms, SHADER_CONSTANTS, uniformLayout, type WgslVars } from './shaderSource'
import { MIP_WGSL, POINTS_WGSL, SEGMENTS_WGSL } from './mipShader'
import { TILE_WGSL, TILE_POINTS_WGSL, TILE_SEGMENTS_WGSL } from './tileShader'
import { BRICK_WGSL, BRICK_POINTS_WGSL, BRICK_SEGMENTS_WGSL, makeBrickShader } from './brickShader'
import { MAX_CHANNELS, LUT_STOPS, VIEW_HALF_ANGLE } from '../../utils/volumeViewer'
import { PICK_BITSET_CAPACITY, PICK_BITSET_WORDS, labelPaletteBytes, LABEL_PALETTE_N } from '../../utils/viewerLabels'
import { fitCamera, lutTextureBytes, pickTileLevel, type ViewerChannel, type ViewerMeta } from '../../utils/volumeViewer'
import { applyViewStateToBrowser, type ViewerViewState } from '../../utils/viewer/viewState'
import LABEL_PALETTE from './shaders/label_palette.json'

interface ExpandCase { name: string; files: Record<string, string>; vars: WgslVars; out?: string; error?: boolean }

// The same cases `python/cecelia/tests/test_wgsl_utils.py` runs: passing on both sides is what
// makes the browser's shader text and the movie host's the same text.
describe('expandSource — the shared golden', () => {
  for (const c of GOLDEN.expand as unknown as ExpandCase[]) {
    it(c.name, () => {
      const read = (f: string) => {
        if (!(f in c.files)) throw new Error(`no ${f}`)
        return c.files[f]
      }
      if (c.error) expect(() => expandSource('main.wgsl', c.vars, read)).toThrow()
      else expect(expandSource('main.wgsl', c.vars, read)).toBe(c.out)
    })
  }
})

describe('uniform layouts — the shared golden', () => {
  for (const [name, g] of Object.entries(GOLDEN.layout)) {
    it(`${name}: size and hand-derived slots`, () => {
      const L = uniformLayout(name)
      expect(L.floats).toBe(g.floats)
      expect(L.bytes).toBe(g.floats * 4)
      const u = packUniforms(name, Object.fromEntries(Object.keys(g.slots).map((k, i) => [k, i + 1])))
      Object.values(g.slots).forEach((slot, i) => expect(u[slot]).toBe(i + 1))
      expect(u.reduce((n, v) => n + (v !== 0 ? 1 : 0), 0)).toBe(Object.keys(g.slots).length)
    })
  }
  for (const [name, lanes] of Object.entries(GOLDEN.badLanes)) {
    for (const lane of lanes) {
      it(`${name}: '${lane}' is rejected`, () => {
        expect(() => packUniforms(name, { [lane]: 1 })).toThrow()
      })
    }
  }
})

/** `name: type` per member of `struct <name> { … };` in expanded WGSL. */
function structMembers(wgsl: string, struct: string): { name: string; type: string }[] {
  const m = new RegExp(`struct\\s+${struct}\\s*\\{([\\s\\S]*?)\\};`).exec(wgsl)
  if (!m) throw new Error(`no struct ${struct}`)
  return m[1].split('\n')
    .map(l => l.replace(/\/\/.*$/, '').trim())
    .filter(Boolean)
    .map(l => {
      const mm = /^(\w+)\s*:\s*(.+?),?$/.exec(l)
      if (!mm) throw new Error(`unparsed struct line '${l}'`)
      return { name: mm[1], type: mm[2].replace(/\s+/g, '') }
    })
}

describe('uniforms.json matches the shader structs', () => {
  for (const name of Object.keys(UNIFORMS)) {
    it(`${name}: same fields, same order, same types`, () => {
      const L = uniformLayout(name)
      const members = structMembers(expandWgsl(L.file), L.struct)
      const want = L.fields.map(f => ({
        name: f.name,
        type: f.count ? `array<vec4<f32>,${SHADER_CONSTANTS[f.count]}>` : 'vec4<f32>',
      }))
      expect(members).toEqual(want)
    })
  }
})

describe('the shaders the renderers compile', () => {
  const brick = [1, 2, 3, 4].map(n => makeBrickShader({ nAtlases: n }).code)
  const all = { MIP_WGSL, POINTS_WGSL, SEGMENTS_WGSL, TILE_WGSL, TILE_POINTS_WGSL, TILE_SEGMENTS_WGSL, BRICK_WGSL, BRICK_POINTS_WGSL, BRICK_SEGMENTS_WGSL,
                BRICK_N2: brick[1], BRICK_N3: brick[2], BRICK_N4: brick[3] }
  for (const [k, code] of Object.entries(all)) {
    it(`${k} has nothing left to expand`, () => {
      expect(code).not.toMatch(/\$\{/)
      expect(code).not.toMatch(/^\s*#include/m)
    })
  }

  // The tile pass and its overlays must project through the ONE tileNdc — a second copy of the
  // orthographic maths is a marker drawn beside its cell that still looks plausible.
  for (const [k, code] of Object.entries({ TILE_WGSL, TILE_POINTS_WGSL, TILE_SEGMENTS_WGSL })) {
    it(`${k} projects through the one shared tileNdc`, () => {
      expect(code.match(/fn tileNdc\(/g)).toHaveLength(1)
      // The half-angle appears once, inside tileNdc — no pass re-derives the projection inline.
      const halfAngle = `* ${SHADER_CONSTANTS.VIEW_HALF_ANGLE}`
      expect(code.split(halfAngle)).toHaveLength(2)
    })
  }

  // Every overlay pass — MIP, brick, tile — draws its quads through the ONE overlay_quads.wgsl; a pass
  // carrying its own copy of the marker or ribbon maths is how the three drift apart.
  const overlays = { POINTS_WGSL, SEGMENTS_WGSL, BRICK_POINTS_WGSL, BRICK_SEGMENTS_WGSL,
                     TILE_POINTS_WGSL, TILE_SEGMENTS_WGSL }
  for (const [k, code] of Object.entries(overlays)) {
    it(`${k} uses the one shared overlay_quads`, () => {
      expect(code).toContain(expandWgsl('overlay_quads.wgsl'))
      expect(code.match(/smoothstep\(0\.75, 1\.0/g)).toHaveLength(1)
      expect(code.match(/vec2\(-dir\.y, dir\.x\)/g)).toHaveLength(1)
    })
  }

  // A colour table (negative paletteRows) must mean the same thing in every raycast that draws labels:
  // the brick copies once clamped it to row 0 and drew hidden labels.
  const labelled = { MIP_WGSL, BRICK_WGSL, BRICK_N2: brick[1], BRICK_N3: brick[2], BRICK_N4: brick[3] }
  for (const [k, code] of Object.entries(labelled)) {
    it(`${k} colours labels with the one shared labColour / labShown`, () => {
      expect(code).toContain(expandWgsl('label_colour.wgsl'))
      expect(code.match(/fn labColour\(/g)).toHaveLength(1)
      expect(code).toMatch(/if \(id != 0u && labShown\(id\)\) \{ labId = id;/)
    })
  }

  // One fade for the viewer's three renderers AND the movie host (which runs mip_segments.wgsl), so a
  // tail in a recorded movie fades exactly as it does on screen.
  const fades = { SEGMENTS_WGSL: 'p.trail.x, p.trail.y', BRICK_SEGMENTS_WGSL: 'p.trail.x, p.trail.y',
                  TILE_SEGMENTS_WGSL: 'p.ovx.z, p.ovx.w' }
  const segCode: Record<string, string> = { SEGMENTS_WGSL, BRICK_SEGMENTS_WGSL, TILE_SEGMENTS_WGSL }
  for (const [k, lanes] of Object.entries(fades)) {
    it(`${k} fades tails by age with the one shared tailAlpha`, () => {
      const code = segCode[k]
      expect(code.match(/fn tailAlpha\(/g)).toHaveLength(1)
      expect(code).toMatch(/@location\(4\) tEnd: f32/)
      expect(code).toContain(`o.alpha = tailAlpha(tEnd, ${lanes});`)
      // the tail keeps its age alpha; the colour only takes the spotlight lens's dim (lens.wgsl)
      expect(code).toMatch(/return vec4\(in\.rgb \* lensShade\(in\.pos\.xy\), in\.alpha\);/)
    })
  }

  // The pick outline (correction cockpit, plot brushing, the viewer's own pick selection) is ONE
  // snippet in every label pass — the tiled 2D view used to have none, so picked cells went unmarked.
  const picked = { MIP_WGSL: SHADER_CONSTANTS.MIP_PICK_BINDING, TILE_WGSL: SHADER_CONSTANTS.TILE_PICK_BINDING,
                   BRICK_WGSL: SHADER_CONSTANTS.BRICK_PICK_BINDING }
  const pickedCode: Record<string, string> = { MIP_WGSL, TILE_WGSL, BRICK_WGSL }
  for (const [k, binding] of Object.entries(picked)) {
    it(`${k} outlines picked cells with the one shared pick snippet`, () => {
      const code = pickedCode[k]
      expect(code).toContain(expandWgsl('pick.wgsl', { PICK_BINDING: binding }))
      expect(code).toMatch(/labPickEdge\(\w+, \w+, pw\)/)
      expect(code).toMatch(/labInPick\(\w+\)\) \{ acc = vec3\(1\.0, 1\.0, 1\.0\); \}/)
    })
  }

  it('TILE_WGSL colours its mask with the one shared labColour / labShown', () => {
    expect(TILE_WGSL).toContain(expandWgsl('label_colour.wgsl'))
    expect(TILE_WGSL.match(/fn labColour\(/g)).toHaveLength(1)
    expect(TILE_WGSL).toMatch(/id != 0u && labShown\(id\)/)
  })

  // The contour loop once lived in all four label passes, each its own copy; one shared body means a
  // change to the outline rule reaches the 2D tile view and the 3D views together.
  const edged = { MIP_WGSL: [MIP_WGSL, 'labAt'], TILE_WGSL: [TILE_WGSL, 'labAt'],
                  BRICK_WGSL: [BRICK_WGSL, 'labAtlasSample'], BRICK_N2: [brick[1], 'labAtlasSample'],
                  BRICK_N3: [brick[2], 'labAtlasSample'], BRICK_N4: [brick[3], 'labAtlasSample'] }
  for (const [k, [code, fetch]] of Object.entries(edged)) {
    it(`${k} draws contours with the one shared labEdge, through label_layers`, () => {
      expect(code).toContain(expandWgsl('label_layers.wgsl', { LAB_AT: fetch }))
      expect(code.match(/fn labEdge\(/g)).toHaveLength(1)
      // the one loop, instantiated for the base region and the derived-file region
      expect(code.match(/for \(var k = 1; k <= w;/g)).toHaveLength(2)
      expect(code.match(/fn labDrawn\(/g)).toHaveLength(1)
      expect(code).not.toMatch(/labEdge\(labVi, labId/)   // composites go through labDrawn / labPickEdge
    })
  }

  it('the TS constants are the shader constants', () => {
    expect([MAX_CHANNELS, LUT_STOPS, VIEW_HALF_ANGLE, PICK_BITSET_CAPACITY, PICK_BITSET_WORDS]).toEqual([
      SHADER_CONSTANTS.MAX_CHANNELS, SHADER_CONSTANTS.LUT_STOPS, SHADER_CONSTANTS.VIEW_HALF_ANGLE,
      SHADER_CONSTANTS.PICK_BITSET_CAPACITY, SHADER_CONSTANTS.PICK_BITSET_WORDS,
    ])
    expect(PICK_BITSET_WORDS * 32).toBe(PICK_BITSET_CAPACITY)
  })

  it('every constant is a plain number both hosts print the same way', () => {
    for (const v of Object.values(SHADER_CONSTANTS)) {
      expect(typeof v).toBe('number')
      expect(String(v)).toMatch(/^\d+(\.\d+)?$/)
    }
  })
})

// What the movie host (`python/cecelia/utils/wgpu_host.py`) must compute the same way the viewer does:
// the camera a view state applies to, the LUT rows, the label palette. Same golden, both sides.
interface CameraCase {
  name: string; camera: { zoom: number; center: number[]; angles: number[] }; snapH: number | null
  canvasH: number; nX: number; nY: number; voxelUm: number[]; halfAngle: number
  want: { dist: number; panX: number; panY: number; yaw: number; pitch: number }
}

describe('the host-side inputs — the shared golden', () => {
  for (const c of GOLDEN.viewCamera as unknown as CameraCase[]) {
    it(`camera: ${c.name}`, () => {
      const vs = { camera: { ...c.camera, perspective: 0 }, dims: { ndisplay: 3, current_step: [0, 0] }, layers: {},
                   ...(c.snapH ? { canvas: { width: 1, height: c.snapH } } : {}) } as unknown as ViewerViewState
      const meta = { nX: c.nX, nY: c.nY, nZ: 1, voxelUm: c.voxelUm, channels: [] } as unknown as ViewerMeta
      const { cam } = applyViewStateToBrowser({
        vs, meta, currentCam: { yaw: 0, pitch: 0, dist: 1, panX: 0, panY: 0 },
        canvasH: c.canvasH, viewHalfAngle: c.halfAngle,
      })
      for (const k of ['dist', 'panX', 'panY', 'yaw', 'pitch'] as const) expect(cam[k]).toBeCloseTo(c.want[k], 9)
    })
  }

  it('LUT rows', () => {
    const channels = GOLDEN.lut.luts.map(lut => ({ lut }) as unknown as ViewerChannel)
    const bytes = lutTextureBytes(channels)
    for (const [c, stops] of Object.entries(GOLDEN.lut.rows)) {
      for (const [i, want] of Object.entries(stops as Record<string, number[]>)) {
        const o = (Number(c) * LUT_STOPS + Number(i)) * 4
        expect(Array.from(bytes.slice(o, o + 4))).toEqual(want)
      }
    }
  })

  it('2D level for a zoom (pickTileLevel, first pick)', () => {
    for (const c of GOLDEN.planeLevel.cases) {
      const meta = { levels: Array.from({ length: c.nLevels }, () => ({})) } as unknown as ViewerMeta
      expect(pickTileLevel(c.zoom, meta)).toBe(c.level)
    }
  })

  // the movie renderer's `_fit_zoom_3d` (Julia) checks the same cases — a 3D state with no zoom = this fit
  it('fit camera (orthographic, face-on): visible height', () => {
    for (const c of GOLDEN.fitCamera.cases) {
      const cam = fitCamera(c.extent as [number, number, number], c.aspect)
      expect(cam.dist * 2 * VIEW_HALF_ANGLE).toBeCloseTo(c.visibleUm, 9)
    }
  })

  it('label palette = shaders/label_palette.json', () => {
    const bytes = labelPaletteBytes()
    expect(LABEL_PALETTE.rgb.length).toBe(LABEL_PALETTE_N)
    LABEL_PALETTE.rgb.forEach((rgb, i) => expect(Array.from(bytes.slice(i * 4, i * 4 + 4))).toEqual([...rgb, 255]))
  })
})
