// "Send to board" (docs/todo/WORKBENCH_PLAN.md → Decision 12, Step 2): a summary canvas's plots become a
// NEW Analysis board, in the rows they sit in, named `<set> · <page>`. The canvas is where the plots are
// worked out, the board is what is kept; the canvas is left as it was. The board autosaves like any
// other. Called by `SummaryCanvas` itself, on every page that has one.
import { useRouter } from 'vue-router'
import { useAnalysisTabsStore } from '../stores/analysisTabs'
import { useAnalysisLayoutStore } from '../stores/analysisLayout'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useLogStore } from '../stores/log'
import { useToast } from './useToast'
import { sendToBoardText, type BoardFromCanvas } from '../utils/workbenchUnits'
import { boardGroupKey } from '../utils/boardKeys'

export function useSendToBoard() {
  const tabs = useAnalysisTabsStore()
  const boards = useAnalysisLayoutStore()
  const meta = useProjectMetaStore()
  const log = useLogStore()
  const toast = useToast()
  const router = useRouter()

  /** Make the board from `b` (the canvas's `boardSnapshot`), named for `setName` and `page`. */
  function sendToBoard(b: BoardFromCanvas & { noted: number }, setName: string, page: string) {
    const uid = meta.current?.uid
    if (!uid) return
    const name = `${setName} · ${page}`
    const t = sendToBoardText(b, name)
    if (!b.contents.length) {
      log.info(t.log, { source: 'canvas' })
      toast.add({ severity: 'info', summary: t.summary, detail: t.detail, life: 4000 })
      return
    }
    const group = boardGroupKey(uid)
    const key = `${group}:tab:${tabs.addTab(group, name)}`
    boards.applyTemplate(key, { id: 'canvas', label: page, cols: b.cols, rows: b.rows, slots: b.slotAreas })
    b.contents.forEach((c, i) => boards.setContent(key, i, c))
    boards.clearHistory(key)   // filling the board is not something to undo on it
    const entry = boards.ensure(key)
    entry.shared = b.shared
    entry.sheet = b.cols > b.rows ? 'a4-landscape' : 'a4-portrait'
    log.info(t.log, { source: 'canvas' })
    // on screen too: the log rail alone left the click looking like it did nothing
    toast.add({ severity: 'success', summary: t.summary, life: 6000, detail: t.detail,
                onClick: () => { void router.push('/analysis') } })
  }
  return { sendToBoard }
}
