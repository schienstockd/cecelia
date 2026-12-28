export interface ParamDef {
  key: string
  label: string
  type: 'int' | 'float' | 'bool' | 'text' | 'dirPath' | 'filePath' | 'select' | 'chipSelect'
       | 'channelSelection' | 'channelRoles' | 'valueNameSelection' | 'valueNameInput'
       | 'popSelection' | 'labelPropsColsSelection'
       | 'motionDimsSelection'
       | 'imagePicker'
       | 'imageSelection'   // one image of the open project, by uid ('' = none) — e.g. an exemplar
       | 'setSelection'     // one set of the open project, by uid ('' = the image's own set) — where output goes
       | 'group' | 'section'
  // imagePicker: which spatial selection to author. v1 = 'box3d' (crop's box + z/t ranges).
  // box2d / point2d / line2d / polygon2d slot into the same modal when a task needs them.
  geometry?: 'box3d'
  tip?: string
  // A tip whose applicable text depends on the IMAGE (in practice, whether it carries T). Ordered
  // list, first-with-satisfied-`requires` wins; an entry without `requires` matches anything, so it
  // is the fallback and belongs LAST. Absent tips (nothing matched, or the entry was T-only and the
  // image is static) render no info icon — better than showing prose that does not apply.
  // Declarative on purpose: the alternative was a Vue computed sniffing image axes and switching
  // strings, which is exactly the "hand-rolled visibility" this exists to delete.
  tips?: Array<{ text: string; requires?: { axes?: string[] } }>
  placeholder?: string  // text / dirPath / filePath: shown when empty — for dirPath, the default destination
  trimPrefix?: string   // labelPropsColsSelection: strip this prefix from option labels (display only)
  allObs?: boolean      // labelPropsColsSelection: offer every obs measure, not just behaviour + contacts/distances
  acrossSegmentations?: boolean  // popSelection: list populations across ALL segmentations (value_name-prefixed)
  includeRoot?: boolean          // popSelection (across, legacy popType path): also offer each segmentation's whole population ("<seg> · all")
  popScope?: 'cells' | 'tracks'  // popSelection: LEGACY two-scope shim (cells → live+clust+region, tracks → track+trackclust). Built-ins all declare `accepts`; kept so user custom modules written against it still render
  includeClusters?: boolean      // popSelection (popScope): also offer clustering-derived pops (clust/trackclust); default true
  accepts?: string[]             // popSelection: explicit pop_type allow-list (Decision 14) — the exact types this function RESOLVES (any of 'live'/'flow','clust','region','track','trackclust','branch'). Multi/across mode offers all of them; single mode reads ONE map, so takes one token (`singlePopType`)
  // int / float
  min?: number
  max?: number
  step?: number
  // A length (`um`) or area (`um2`): the slider range scales with the selected images' pixel size and
  // a typed value outside it is allowed (`tasks/umRange.ts`; server checks sign only). Its default
  // scales with the slider (`scaledDefault`)
  unit?: 'um' | 'um2' | 'min' | 'um/min'
  // A `min` param: what the minutes become once they are frames (docs/MODULES.md → Time params):
  // a frame difference, consecutive missed frames, or a count of detections — then held to
  // `minFrames`/`maxFrames`. `framesKey`: the key it was stored under in frames, which runs as stored.
  timeAs?: 'interval' | 'missed' | 'points'
  minFrames?: number
  maxFrames?: number
  framesKey?: string
  // What the old key defaulted to (µm per frame for a speed): `OLD_DEFAULT` runs at it.
  framesDefault?: number
  // A speed: the param that sets the smallest search radius it runs with, stated in Methods.
  floorKey?: string
  // What an empty value means in a Methods sentence ("all segmented"); without it the sentence is dropped.
  emptyText?: string
  // A `unit` param's limits the TOOL enforces whatever the image (btrack: join distance ≥ 1 µm), which
  // scaling never crosses — slider, scaled default and the server check all hold them
  hardMin?: number
  hardMax?: number
  default?: unknown
  // The value belongs to ONE run (a correction's edit list): never filled in from an earlier run, and
  // emptied once run, because running it again applies it again. See `withoutOneOff` (paramValues.ts).
  oneOff?: boolean
  // select / valueNameSelection
  // `help` is per-OPTION guidance — "when would I pick this one" — shown under the select once that
  // option is chosen. Distinct from `tip`, which describes the PARAM: a label like "Gated" says
  // nothing on its own and the answer differs per option, so one param-level tip cannot carry it.
  // `backend`: the environment a model option runs in, `installed`: whether it is there (both served
  // with `cellposeModels`).
  options?: { label: string; value: string; help?: string; backend?: string; installed?: boolean }[]
  // A named RUNTIME option source, resolved server-side against a registry (`_OPTION_SOURCES` in
  // app/src/tasks/task.jl): "cellposeModels", "coastalModels", "flowModels". The server injects the
  // resolved values into `options` above; the string is kept because it also names the picker's
  // GLOBAL VAULT — a `valueNameInput` whose per-project record can't answer falls back to the
  // vault's manifest by dispatching on this key. See utils/vaultManifest.ts.
  optionsFrom?: string
  // When true, editing THIS param re-resolves the task's options against the current form — for a
  // param whose value other params' options are derived from (an importer's file path, whose columns
  // become the mapping fields' suggestions). The refetch is debounced at the sink; see TaskRunner.
  // Options obtained this way are SUGGESTIONS only: validation never depends on the form, so a field
  // fed this way must stay valid on its own (`_inject_dynamic_options!` in app/src/tasks/task.jl).
  triggersOptions?: boolean
  // Set by the SERVER (`_inject_dynamic_options!`), never authored in a spec file: this param does
  // not apply to the form as it currently stands, so it renders nowhere. A spec-file `hidden: true`
  // would just be a param nobody can ever set — delete it instead. Chosen over a declarative
  // `showIf` because the condition is often not expressible in the form alone: "the file you picked
  // is an XML export, which has no columns" needs the file read.
  hidden?: boolean
  // Set by the SERVER (`stamp_backend_advisories!`), never authored: a Julia form-time validator is
  // registered for this task + key, so the form shows its advisory (`taskBackendAdvisor`).
  backendAdvisory?: boolean
  // Set by the SERVER beside `backendAdvisory`: sibling keys that validator reads (`reload_on`).
  advisoryReloadOn?: string[]
  /** select: `'chips'` renders the same closed set as a segmented ChipSelect instead of a dropdown.
   *  text: `'chips'` types a comma-separated list as chips (ChipInput); `max` caps how many. */
  variant?: 'chips'
  // Show this param only while the form satisfies these conditions: `{ "mode": "attach" }`, or
  // `{ "method": ["gaussian", "bilateral"] }` for one-of. Keys AND, values within a key OR, compared
  // as strings (a spec is JSON; a control's value is a string). This is the DECLARATIVE half of
  // conditional visibility — the half that can be decided from the form alone. A condition needing a
  // file read stays a server hook setting `hidden`. See `showIfSatisfied` in paramValues.ts.
  // Relabel a `chipSelect`'s options with a physical quantity derived from the SELECTED IMAGES,
  // leaving the values untouched. `frameDuration` reads each option as a frame lag and appends what
  // it spans at the finest frame interval in the set — `"4"` → `"4 · 60s"`. The one case today is
  // `opticalFlow.train`'s temporal scales, where a lag is not a displacement until you know the rate
  // and the whole point of the seconds mode is that the DURATIONS define the model. See
  // `utils/frameDuration.ts`; a value with no rate to read is left exactly as the spec wrote it.
  labelUnit?: 'frameDuration'
  // channelRoles: a sibling channelSelection whose channels get no row (AF correction's target)
  exclude?: string
  // Keys this param was stored under before a rename. A saved value under a former key fills the
  // param when its own key is absent — in the form (`buildParamValues`) and in a run
  // (`_apply_spec_defaults`), so old funParams and chains keep their value. See docs/MODULES.md.
  formerKeys?: string[]
  // What a task makes without naming it, read by chain-from-history's wiring (docs/MODULES.md):
  // a population picker's derived pop (`"_tracked"` → `<label set><pop>/_tracked`) and the cell-table
  // columns a name param writes (`{}` = its value).
  producesPop?: string
  producesColumns?: string[]
  showIf?: Record<string, string | number | boolean | (string | number | boolean)[]
                        | { endsWith?: string | string[]; notEndsWith?: string | string[];
                            minItems?: number; maxItems?: number; equals?: string; above?: number;
                            notIn?: (string | number | boolean)[] }>
  // Gate this param on the IMAGE, not the form — `showIf`'s image-side counterpart. Same shape as
  // `TaskDef.requires`: `axes` lists axis codes the image must carry (e.g. `["T"]`). A param that
  // fails renders nowhere AND is filtered out of the effective run server-side, so the handler's
  // `get(params, key, default)` returns the "off" default. Used when a task's math applies to any
  // image but a subset of controls is temporal-only (smooth: spatial sigma applies to a still,
  // temporal window does not) — splitting the whole task on `TaskDef.requires` would refuse the run
  // for a case that actually works. See `paramApplies` in paramValues.ts.
  requires?: { axes?: string[] }
  // Refuse the run with a readable error when the value is missing or empty. Enforced SERVER-side in
  // `validate_params`, so it holds for a chain and the REPL too — not only for a form that drew it.
  required?: boolean
  // The sentence shown when `required` is unmet. "Required param 'pops' is missing" is a key, not a
  // sentence — the tasks that hand-rolled this check said things like "select at least 2
  // populations", which is the part worth keeping.
  requiredMessage?: string
  /** filePath: pickable suffixes for the Browse dialog (e.g. ['.xml', '.csv']). Empty = any file. */
  extensions?: string[]
  /** filePath: suffixes of a format that is a FOLDER on disk, picked as one file (['.zarr']). */
  dirExtensions?: string[]
  multiple?: boolean
  field?: string        // valueNameSelection: which image field to read names from ('filepaths' | 'labels' | 'spatialGraphs')
  // valueNameSelection over image versions read for INTENSITIES (measureLabels): preselect the version an
  // uncalibrated active one (denoised) was made from — `CciaImage.intensitySources`, `preferredValueName`
  preferCalibrated?: boolean
  // valueNameInput: which storage namespace this param NAMES INTO — the registry entry that makes
  // "the name this task writes under" one greppable concept across six different key spellings
  // (`outputValueName`, `valueNameSuffix`, `graphSuffix`, `statsSuffix`, `colName`, `modelName`).
  // Read by `utils/taskOutput.taskOutput` for the suggestion list, chain propagation and the preview
  // layer stem. See docs/todo/VALUE_NAME_INPUT_PLAN.md → D1.
  namespace?: 'filepaths' | 'labels' | 'spatialGraphs' | 'tracks' | 'branches'
            | 'clusters' | 'regions' | 'stats' | 'patterns' | 'proximity' | 'regionEdges' | 'rois' | 'models'
            | 'obsCols'
  // valueNameInput in the `labels` namespace: which ccid.json registry the written name lands in, when
  // it is not `labels` (segment.branching → 'branch_labels'). One declaration read by the run's
  // taken-name guard (`output_registry`, segmentation.jl), the form's hint (`labelsTakenAdvisory`) and what a
  // chain step hands on (`taskOutput`).
  outputRegistry?: 'labels' | 'branch_labels'
  popType?: string      // popSelection: which population type to list ('flow' | 'live' | 'clust')
  // group / section
  repeatable?: boolean
  sortable?: boolean
  collapsed?: boolean
  params?: ParamDef[]
  labelKey?: string    // group: param key whose value names the entry — its header, and its chip in the order row
  // group + repeatable: starting values for the Nth entry, overlaid on the sub-params' own defaults
  // when that entry is ADDED. Index 0 is the first entry, so it is normally omitted — the plain
  // defaults already describe it.
  //
  // This exists because entries of a repeatable group are not interchangeable. Coastal's `models`
  // group is applied in order and each entry fills only what an earlier one left, so a second entry
  // born as a COPY of the first is the one configuration it must never have: two passes that do the
  // same thing, at twice the cost, where the second contributes almost nothing. See
  // docs/SEGMENTATION.md → *Two passes = two model groups*.
  entryDefaults?: Array<Record<string, unknown>>
  // group + repeatable: HOW the entries combine, in one line, shown as soon as there are two of
  // them. Not hardcoded in the renderer because the rule is per task: coastal's and cellpose's
  // entries are applied in order and each labels only what an earlier one left, while the AF spec's
  // channel combinations are independent and order means nothing. The renderer used to state
  // coastal's rule for all of them.
  entriesTip?: string
  // How this param is DRAWN in the strip beside a repeatable group (`paramVis.ts`). A role, not a
  // key match: matching on `seedSize` inside the renderer would make the picture a second, silently
  // divergent description of the form. Omit it and the param is not drawn.
  //   diameter - a circle of that size (a seed window)
  //   blur     - a soft ring (a gaussian sigma)
  //   distance - a short span (a merge search radius)
  //   area     - a disc whose AREA is the value (a size floor, in um^2)
  //   fraction - a marker on a 0-1 track (a threshold, a weight)
  vis?: 'diameter' | 'blur' | 'distance' | 'area' | 'fraction'
  // A figure offered BESIDE this param, by name — `tasks/paramFigures.ts` owns what each name builds.
  // For a choice whose options differ in what they DO rather than in any number on the form, where
  // `vis` has nothing to draw. Named in the spec rather than matched on the key in the renderer, for
  // the same reason `vis` is a role: a picture keyed off `temporalStat` inside a Vue file is a second
  // description of the form, and the next task that wants one would have to edit the renderer.
  figure?: string
}

/** One step's measured peak memory on the cluster, in GB: base + per_plane·Z + per_frame·frame +
 *  CPUs·(per_cpu + per_cpu_frame·frame), where frame = one timepoint in memory (C·Z·Y·X·bytes, GB). A
 *  task lists one per Python step; the hint uses the largest. docs/HPC.md → *Memory hint*. */
export interface HpcMemModel {
  base_gb: number; per_frame?: number; per_plane_gb?: number; per_cpu_gb?: number; per_cpu_frame?: number
}

export interface TaskDef {
  fun_name: string      // canonical "category.task" identifier, e.g. "importImages.omezarr"
  task: string
  label: string
  category: string
  group?: string        // picker sub-heading — what the function is FOR ("Segment", "Measure",
                        // "Correct", …). Presentational; see utils/taskGroups.ts + docs/MODULES.md.
  env: string[]
  params: ParamDef[]
  composite?: string[]  // a composite's step fun_names, in run order (app/src/tasks/task/composite.jl)
  resource_pool?: string  // default resource profile for this task
  // Cluster job defaults when `env` lists "hpc" (docs/todo/HPC_PLAN.md; utils/hpcRun.ts).
  hpc?: { cpus?: number; mem_gb?: number; gpus?: number; walltime_min?: number; mem?: HpcMemModel[] }
  scope?: string          // "image" (default) | "set" — set-scope runs once over all selected images
  // Parameter sweep opt-in (docs/todo/PARAM_SWEEP_PLAN.md, utils/paramSweep.ts): `output` is the param
  // naming the output (so N runs coexist), `params` the knobs offered. A composite inherits its first
  // step's block (definitions route). Absent = no sweep control. `sequential`: the runs write into one
  // shared file (label-props columns), so they are sent one after another (utils/sweepSequence.ts).
  sweep?: { output: string; params: string[]; sequential?: boolean }
  // A MANUAL chain step (docs/SCHEDULER.md → Manual steps): the task prepares, then a chain run parks at
  // this node until the user continues it. `prompt` is shown while it waits; `open` is where to go to do
  // the work. Absent on every ordinary task.
  manual?: { prompt?: string; open?: string }
  outputValueName?: string // the value_name this task produces (e.g. "driftCorrected"); read by the
                           // whiteboard to prefill a downstream node's input valueName. Absent when
                           // the output name is a user-set param instead (segment.cellpose).
  outputField?: string    // which image field the output lands in ('filepath' | 'labels'); default 'filepath'.
                          // NOTE the singular spelling — consumer params say 'filepaths'. Normalise
                          // both through `utils/taskOutput.normaliseField`, never compare them raw.
  intensityCalibrated?: boolean // false: the version this task writes changes pixel values (denoising) — segment
                                // on it, don't measure intensities from it (`_intensity_sources`, api helpers.jl)
  writesInto?: string     // a task with no output of its own that writes INTO an input names that
                          // input's param key (tracking → 'valueName'); its params are remembered
                          // under that input. `taskParamsName` in utils/taskOutput.ts.
  rewritesInPlace?: string // the param naming the label set whose PIXELS the task rewrites (a label
                          // correction). A correction + re-measure composite is served with `writesInto`
                          // set to the same key (definitions route); a bare correction has this alone.
  outputNamespace?: string // the namespace a FIXED output lands in; supersedes outputField. Absent on
                           // every spec today — outputField still answers it for image versions/labels.
  qcPlot?: string         // plotDefinitions id of this task's default QC plot (e.g. "segmentation_qc"); if set,
                          // the whiteboard Live view auto-shows a QC thumbnail linked to this node
  // Task-applicability gate. `axes`: axis codes the image must carry (e.g. ["T"]). `scale`: physical
  // scales it must RECORD (["xy"], ["xy","t"]) — declared by anything computing in microns, because
  // a missing pixel size falls back to 1.0 and reports pixels as microns. Absent = applies to any
  // image. See utils/taskGating.ts + docs/MODULES.md.
  requires?: { axes?: string[]; scale?: string[] }
  hidden?: boolean        // keep this task OUT of the module page's function list, while leaving it
                          // registered, runnable from the REPL, and available as a chain node. For a
                          // task whose job a purpose-built UI now does better — `importImages.remove`
                          // is the Delete modal's versions scope. Filtered in `useTaskDefs` (the
                          // module-page path) and NOWHERE else on purpose: the chain whiteboard and
                          // the label store read the same route and must still see it.
  retired?: boolean       // refuses to run; its spec stays so old runs and saved chains still have a name and
                          // params. Always `hidden` too, and not offered in the chain palette (`offeredTaskDefs`).
  previewable?: boolean   // can the task preview run this task's compute over the visible region?
                          // DECLARED in Julia (`task_previewable`, tasks/task.jl) and stamped onto the
                          // spec by the definitions route — never inferred from the params here, which
                          // is what this replaced: sniffing for a cellpose-shaped `models` bag was
                          // right about cellpose and silently wrong about every other backend.
  outputEffect?: 'new-image' | 'new-version' | 'in-place'
                          // what the task PRODUCES on disk — surfaced as a one-line note under the
                          // function picker so the user knows, before submitting, whether a run
                          // duplicates the image or just adds a version. DECLARED in Julia
                          // (`task_output_effect`, tasks/task.jl); same stamping route as
                          // `previewable`. Absent = don't show a line (segment/measure/cluster — the
                          // output isn't an image).
  comingSoon?: boolean    // a task that is REGISTERED — its runtime plumbing exists and it runs from
                          // the REPL/API — but is not yet ready for GUI use. `taskGatingReason` short-
                          // circuits with the note, so the picker row greys out and reads
                          // "<label> — Coming soon (…)". Set in the task JSON so a release can flip
                          // the flag off without touching Julia/TS. See docs/MODULES.md → `comingSoon`.
  // What the task is for and when it is — and is not — the right step (docs/MODULES.md → `purpose`).
  // Shown under the function picker (utils/taskDiscovery.ts); also read by the MCP. A line may carry
  // an advisory `check` id, run against the selected images.
  purpose?: string
  useWhen?: import('../utils/taskDiscovery').DiscoveryLine[]
  notWhen?: import('../utils/taskDiscovery').DiscoveryLine[]
  comingSoonNote?: string // bespoke short reason shown after the em-dash (default: "Coming soon").
                          // Keep short — this lands in a `<select>` option label.
}

export type ParamValues = Record<string, unknown>

// ── Chain template types (shared with backend chain.jl format) ────────────────

export interface ChainNodeSpec {
  id: string
  fn: string            // "category.task" — matches TaskDef.fun_name
  scope: string         // "image" | "set" | "incremental"
  params: Record<string, unknown>
  barrier_policy: string
  resource_pool: string
  // "Queue after" wait step (app/src/tasks/chain/after_live.jl): starts nothing, waits for the runs of
  // `fn` already going. Only on the runner's inline chains; absent on every saved template.
  after_live?: boolean
}

export interface ChainEdgeSpec {
  from: string
  to: string
}

export interface ChainTemplate {
  name: string
  nodes: ChainNodeSpec[]
  edges: ChainEdgeSpec[]
  // UML start-dot targets: node ids the start dot links to. When set, a run executes only the nodes
  // reachable from these (rest are drafts). Persisted verbatim; the whiteboard also stores the dot's
  // position under positions['__start__'].
  startTargets?: string[]
  positions?: Record<string, { x: number; y: number }>
  // Stamped on every chain saved since µm defaults scale with the image. Absent = an older chain, whose
  // omitted µm values the server fills at ×1 (`legacy_um_params`, chain/persistence.jl).
  umScaled?: boolean
  // Absent in a file from before time settings were minutes; the server writes down its old frame
  // settings when it hands the file out (`complete_template_frames!`).
  timeInMinutes?: boolean
}
