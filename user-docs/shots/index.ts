// Every set of docs screenshots: its shots and the fixture they run on (spec.ts → ShotSet). A user-docs
// page, the repository README or the app (What's new, tips). scripts/docshots/ captures and composes
// them; utils/docShots.test.ts checks them in CI.

import type { ShotSet } from './spec.ts'
import { IN_APP_SHOTS } from './in-app.ts'
import { POSTER_AROUND_SHOTS } from './poster-around.ts'
import { POSTER_BEHAVIOUR_SHOTS } from './poster-behaviour.ts'
import { POSTER_CORRECT_SHOTS } from './poster-correct.ts'
import { POSTER_FIND_FOLLOW_SHOTS } from './poster-find-follow.ts'
import { POSTER_GATING_SHOTS } from './poster-gating.ts'
import { POSTER_LEADS_SHOTS } from './poster-leads.ts'
import { POSTER_OVERVIEW_SHOTS } from './poster-overview.ts'
import { POSTER_PAPER_SHOTS } from './poster-paper.ts'
import { POSTER_SPATIAL_SHOTS } from './poster-spatial.ts'
import { POSTER_WORKBENCH_SHOTS } from './poster-workbench.ts'
import { README_SHOTS } from './readme.ts'
import { TRAINING_SHOTS } from './training.ts'
import { USING_AI_SHOTS } from './using-ai.ts'

export const SHOT_SETS: ShotSet[] = [
  USING_AI_SHOTS,
  README_SHOTS,
  IN_APP_SHOTS,
  TRAINING_SHOTS,
  POSTER_AROUND_SHOTS,
  POSTER_FIND_FOLLOW_SHOTS,
  POSTER_GATING_SHOTS,
  POSTER_SPATIAL_SHOTS,
  POSTER_BEHAVIOUR_SHOTS,
  POSTER_WORKBENCH_SHOTS,
  POSTER_PAPER_SHOTS,
  POSTER_OVERVIEW_SHOTS,
  POSTER_LEADS_SHOTS,
  POSTER_CORRECT_SHOTS,
]
