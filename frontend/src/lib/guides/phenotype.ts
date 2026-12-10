// "Check populations" — the Phenotype page, the counterpart of Gate and Cluster cells (mapData
// `pairedWith`). A gate is drawn on one image's scatter and a cluster is named from its profile; whether
// either caught the cells meant is read here, across images: each population's marker levels, count and
// proportion. Its own shape because the page runs no task — it is a summary canvas over the populations.

import type { GuideDef } from './types'
import { PREREQ } from './prereqs'
import { GUIDE_MATURITY } from './maturityRecords'

export const phenotypeGuide: GuideDef = {
  id: 'check-populations',
  maturity: GUIDE_MATURITY['check-populations'],
  title: 'Check populations',
  group: 'Explore',
  icon: 'pi-percentage',
  summary: 'See what each gated or clustered population is: its markers, counts and proportions across images.',
  prereqs: [PREREQ.projectOpen, PREREQ.segmented],

  steps: [
    {
      anchor: 'nav:/phenotype',
      placement: 'right',
      title: 'Phenotype page',
      text: 'Gate and Cluster cells define the populations; this page shows what they are.',
      clickAnchor: true,
    },
    {
      anchor: 'images.table',
      route: '/phenotype',
      placement: 'top-start',
      title: 'Pick the images',
      text: 'Tick the images to check — the plots pool across your selection.',
      when: c => c.selection('phenotype').length > 0,
    },
    {
      anchor: 'layout.plotsSection',
      route: '/phenotype',
      placement: 'top-start',
      title: 'Read the populations',
      text: 'Population summary is on by default: the count and proportion of each population.',
      bullets: [
        'Add Cell properties to see a marker per population — a CD4 gate or a cluster named CD4 T should be CD4-high.',
        'A proportion far off between similar images often means a gate that does not fit there.',
      ],
    },
    {
      title: 'Something looks wrong?',
      text: 'Go back to Gate or Cluster cells, fix the population, then check here again.',
    },
  ],
}
