// The screens of the poster "Did I miss something?" (user-docs/posters/leads.ts), on a made-up study: two colours of cells
// in twelve mice (scripts/docshots/leads_study.jl, which says what is made up and what Cecelia computed). One project per stage, so no shot
// changes what the next one shows.

import type { Action, Shot, ShotSet } from './spec.ts'
import type { FixtureProject } from './fixtures.ts'

const AI = 'poster-ai'
const study = (stage: string): FixtureProject => ({ source: '', made: ['leads_study.jl', stage], images: {}, name: 'Treatment study' })
const CHECKS: Action = { open: 'checks.toggle' }
const LEAD = 'css:.le-item[data-lead="L1"]'
const entry: Pick<Shot, 'project' | 'profile' | 'route'> = { project: 'leads', profile: AI, route: '/blackboard' }
const OPEN: Action[] = [{ click: 'text:Leads · Treatment study' }, { waitFor: `${LEAD} svg circle` }]
/** The lead's plot with its claim box: Claim opens it, and once claimed (a second capture of the same project), Open plot. */
const BOX: Action[] = [...OPEN, { click: `${LEAD} :is(.cc-btn-primary, .cc-btn:has(.pi-chart-bar))` }, { waitFor: 'css:.claim-pop' }, { waitFor: 'css:.lc-slot svg' }]

export const POSTER_LEADS_SHOTS: ShotSet = {
  id: 'poster-leads',
  page: 'posters/leads',
  themes: ['light'],
  column: 1600,
  fixture: {
    projects: { design: study('design'), leads: study('leads'), plot: study('plot'), claim: study('claim') },
    profiles: [{ name: AI, ai: true }],
  },
  shots: [
    { id: 'p10-design', project: 'design', profile: AI, scope: 'segment', route: '/segment', windowWidth: 640, height: 1100,
      actions: [CHECKS, { click: 'css:.checks button:has-text("Design")' }, { click: 'css:.cc-modal-footer button:has-text("Back")' }, { waitFor: 'css:.xd-layout' }], crop: ['css:.xd-step', 'css:.xd-layout'], inset: -6 },
    { id: 'p10-start', project: 'design', profile: AI, scope: 'segment', route: '/segment', stored: { 'cc-images-open:segment': '0' },
      actions: [CHECKS, { click: 'set.findLeads' }, { waitFor: 'css:.leads-pop' }], crop: ['images.checks', 'set.findLeads', 'css:.cc-popover'], inset: -4 },
    { id: 'p10-lead', ...entry, windowWidth: 1100, height: 1200, actions: OPEN, crop: [LEAD, 'css:.le-item[data-lead="L2"]'] },
    { id: 'p10-drop', ...entry, windowWidth: 1100, height: 1200, actions: [...OPEN, { click: `${LEAD} button:has-text("Drop")` }, { click: 'css:.le-drop button:has-text("Artefact")' }],
      crop: ['css:.le-drop'], inset: -5 },
    { id: 'p10-claim', ...entry, project: 'plot', windowWidth: 1500, height: 1200, crop: ['css:.lc-slot'], inset: -2, actions: [...BOX, { press: 'Escape' }] },
    { id: 'p10-claim-box', ...entry, project: 'plot', windowWidth: 1500, height: 1200, crop: ['css:.cc-popover'], inset: 2,
      actions: [...BOX, { fill: 'css:.claim-text', text: 'Orange cells are rounder than blue cells' }] },
    { id: 'p10-checked', ...entry, project: 'claim', windowWidth: 1100, height: 1600, crop: ['css:.claim-title', 'css:.claim-cat:has-text("Replicates")'], actions: [...BOX, { waitFor: 'css:.claim-list' }] },
  ],
}
