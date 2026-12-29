import { describe, it, expect } from 'vitest'
import { createRenderer, defineComponent, h, KeepAlive, nextTick, shallowRef, type Component } from '@vue/runtime-core'
import { createPinia, setActivePinia } from 'pinia'
import { useCanvasShareHost, useShareTargetStore } from './shareTarget'

// Minimal node-op renderer: lets real KeepAlive activate/deactivate run without a DOM.
type N = { tag: string; children: N[]; parent: N | null; text?: string }
const mk = (tag: string): N => ({ tag, children: [], parent: null })
const { createApp } = createRenderer<N, N>({
  createElement: mk, createText: t => ({ ...mk('#t'), text: t }), createComment: t => ({ ...mk('#c'), text: t }),
  setText: (n, t) => { n.text = t }, setElementText: (n, t) => { n.children = []; n.text = t },
  insert: (c, p, a) => { if (c.parent) c.parent.children.splice(c.parent.children.indexOf(c), 1)
    const i = a ? p.children.indexOf(a) : -1; i >= 0 ? p.children.splice(i, 0, c) : p.children.push(c); c.parent = p },
  remove: c => { if (c.parent) c.parent.children.splice(c.parent.children.indexOf(c), 1); c.parent = null },
  parentNode: n => n.parent, nextSibling: n => { const p = n.parent; return p ? p.children[p.children.indexOf(n) + 1] ?? null : null },
  patchProp: () => {},
})

const Canvas = defineComponent({ props: { module: String }, setup(p) {
  useCanvasShareHost({ beginShare: () => {}, label: `${p.module} · plot canvas` })
  return () => h('canvas')
} })
// `gen` re-keys every canvas — what a hot reload (or any remount) of the canvas component does, on
// hidden kept-alive pages as well as the visible one.
const gen = shallowRef(0)
const page = (name: string, module: string) => defineComponent({ name,
  setup: () => () => h('div', [h(Canvas, { module, key: `${module}:${gen.value}` })]) })
const Phenotype = page('PhenotypeModule', 'phenotype')
const Behaviour = page('BehaviourModule', 'behaviourAnalysis')

describe('canvas share host under KeepAlive', () => {
  it('targets the visible page after every switch', async () => {
    const pinia = createPinia(); setActivePinia(pinia)
    const current = shallowRef<Component>(Behaviour)
    const app = createApp({ setup: () => () => h(KeepAlive, { include: ['PhenotypeModule', 'BehaviourModule'] }, [h(current.value)]) })
    app.use(pinia); app.mount(mk('root'))
    const store = useShareTargetStore()
    const label = () => store.canvasHost?.label
    await nextTick(); expect(label()).toBe('behaviourAnalysis · plot canvas')
    current.value = Phenotype; await nextTick(); await nextTick()
    expect(label()).toBe('phenotype · plot canvas')
    current.value = Behaviour; await nextTick(); await nextTick()
    expect(label()).toBe('behaviourAnalysis · plot canvas')
    current.value = Phenotype; await nextTick(); await nextTick()
    expect(label()).toBe('phenotype · plot canvas')
  })
  it('a canvas re-created on a hidden page does not take the target', async () => {
    const pinia = createPinia(); setActivePinia(pinia)
    // Behaviour created FIRST, so a re-render of both pages reaches the hidden Phenotype one last.
    const current = shallowRef<Component>(Behaviour)
    const app = createApp({ setup: () => () => h(KeepAlive, { include: ['PhenotypeModule', 'BehaviourModule'] }, [h(current.value)]) })
    app.use(pinia); app.mount(mk('root'))
    const store = useShareTargetStore()
    current.value = Phenotype; await nextTick(); await nextTick()
    current.value = Behaviour; await nextTick(); await nextTick()
    expect(store.canvasHost?.label).toBe('behaviourAnalysis · plot canvas')
    gen.value++; await nextTick(); await nextTick()
    expect(store.canvasHost?.label).toBe('behaviourAnalysis · plot canvas')
    current.value = Phenotype; await nextTick(); await nextTick()
    expect(store.canvasHost?.label).toBe('phenotype · plot canvas')
  })
})
