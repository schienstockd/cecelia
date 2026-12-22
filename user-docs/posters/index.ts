// Every poster, in the order the Posters page lists them.

import { AROUND } from './around.ts'
import { BEHAVIOUR } from './behaviour.ts'
import { FIND_FOLLOW } from './find-follow.ts'
import type { Poster } from './shell.ts'
import { SPATIAL } from './spatial.ts'

export const POSTERS: Poster[] = [AROUND, FIND_FOLLOW, SPATIAL, BEHAVIOUR]
