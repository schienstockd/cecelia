// Every poster, in the order the Posters page lists them.

import { AROUND } from './around.ts'
import { BEHAVIOUR } from './behaviour.ts'
import { CORRECT } from './correct.ts'
import { FIND_FOLLOW } from './find-follow.ts'
import { GATING } from './gating.ts'
import { LEADS } from './leads.ts'
import { OVERVIEW } from './overview.ts'
import { PAPER } from './paper.ts'
import { RECITAL } from './recital.ts'
import type { Poster } from './shell.ts'
import { SPATIAL } from './spatial.ts'
import { WORKBENCH } from './workbench.ts'

export const POSTERS: Poster[] = [AROUND, FIND_FOLLOW, CORRECT, GATING, SPATIAL, BEHAVIOUR, WORKBENCH, LEADS, PAPER, OVERVIEW, RECITAL]
