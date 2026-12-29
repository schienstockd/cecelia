import { onBeforeUnmount, onMounted } from 'vue'
import { useWsStore } from '../stores/ws'
import { useWhenVisible } from './useKeepAlive'

// "Refetch my population list when THIS image's populations change" — one added, renamed or deleted on
// the Gate page, in another tab or by an agent. The twin of `useDataRefresh` for population writes: the
// server broadcasts `gating:pop-tree` after each one, and no task finishes. For a picker that lists
// populations; a surface that draws the tree itself reads the push's `tree`.
//
// Not matched on pop type: a picker may list several, and may name one by an alias (`live`).

/** What a picker lists: the image, and the one segmentation (`undefined` = all of them). */
export interface PopTreeTarget { imageUid?: string; valueName?: string }

export function usePopTreeRefresh(target: () => PopTreeTarget | null, onRefresh: () => void): void {
  const ws = useWsStore()
  const whenVisible = useWhenVisible()   // a hidden kept-alive page refetches once, on return
  function onPopTree(raw: unknown) {
    const push = raw as { imageUid?: string; valueName?: string }
    const t = target()
    if (!t?.imageUid || push.imageUid !== t.imageUid) return
    if (t.valueName !== undefined && push.valueName !== t.valueName) return
    whenVisible(onRefresh)
  }
  onMounted(() => ws.on('gating:pop-tree', onPopTree))
  onBeforeUnmount(() => ws.off('gating:pop-tree', onPopTree))
}
