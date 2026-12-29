// "Nothing to fix here" on a track flag (POST `/api/tracking/flag-fine`), from the timeline and from the viewer.
import { postJson } from '../utils/api'
import type { TrackIssue } from './trackCorrection'

/** `fine`: take the flag off the list; false puts it back. Changes no track. Throws when it was not saved. */
export const answerTrackFlag = (at: { projectUid: string; imageUid: string; valueName: string }, flag: TrackIssue, fine: boolean) =>
  postJson('/api/tracking/flag-fine', { ...at, key: flag.key, fine })
