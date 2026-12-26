// The single-topic bespoke guides — each answers a question users actually arrive with, and each has a
// shape different enough that the `moduleTaskGuide` builder does not fit:
//
//   use-a-user-profile  — Start group. Who is driving this box, and where switching / creating /
//                         logging-in a profile lives. Targets the header chip → Preferences (NOT the
//                         launch picker, which is a boot interstitial the router bounces away from
//                         mid-session — see GUIDE_ADDITIONS_PLAN D14).
//   use-a-view-profile  — Start group. The sidebar-curation surface in Settings — every step still
//                         works on a single-profile install.
//   fix-metadata        — Data group. "The scale bar is wrong / my channels are called Channel 1".
//                         THE most common first failure, and the import guide already points at it.
//                         Not a task runner (edits apply immediately) so it gets its own steps.
//   run-a-chain         — Pipeline group. "I have forty images, am I really doing this one at a
//                         time?" The whiteboard's a DAG editor, not a function list.
//   use-the-blackboard  — Analysis group. Shared markdown surface where conclusions land durably —
//                         list / new / edit + version / outcome tag / send to Kiwi. Captures arrive
//                         INBOUND from Kiwi (no attach-a-capture button), so the guide teaches the
//                         outbound counterpart (addToKiwi) instead.
//   correct-a-mask      — Populations group. The correction cockpit floating panel — mode picker,
//                         per-mode tools, picked-things chip strip, and Apply. Drops the tour's WIP
//                         caveat now that the walkthrough exists.
//   assist-with-kiwi    — Analysis group. Walks the four Kiwi cockpit rows (help / pairing / chat /
//                         share) plus the lab-log sibling that most users find first. Replaced the
//                         earlier `lab-log-and-claude` two-step pointer in 2026-09 — see D13.

import { aiVariants, type GuideDef, type Reveal } from './types'
import { PREREQ } from './prereqs'
import { settingsClosed, settingsReveal, preferencesClosed } from './settingsSteps'
import { KIWI_LOOP, TERMINAL_MODE } from '../claudeOverview'
import { GUIDE_MATURITY } from './maturityRecords'

// ── User profile: the header chip is the mid-session entry point ─────────────────────────────────
// The launch picker (AppProfilePicker.vue) is a bare-route boot interstitial — the router bounces
// there when appCtl.needsProfilePick is true and away when it's false. A guide's "click here" step
// on it cannot land mid-session, so this walks the always-reachable surfaces instead: the header
// chip and the Profiles pane it opens.
export const userProfileGuide: GuideDef = {
  id: 'use-a-user-profile',
  maturity: GUIDE_MATURITY['use-a-user-profile'],
  title: 'Use a user profile',
  group: 'Start',
  icon: 'pi-user',
  summary: 'Who is driving this box — and where switching, creating or logging in a profile lives.',
  prereqs: [],

  steps: [
    {
      anchor: 'header.profile',
      placement: 'bottom-end',
      title: 'Who is driving',
      text: 'The avatar in the header is the active profile — its menu switches profiles.',
      bullets: ['One profile per person, not per experiment.'],
      clickAnchor: true,
    },
    {
      anchor: 'prefs.profilesPane',
      placement: 'right',
      title: 'The Profiles pane',
      text: 'Every profile has its own credentials, preferences and project list — switching one over reloads the app.',
      bullets: ['No cross-profile sharing by default.'],
    },
    ...aiVariants({
      anchor: 'prefs.newProfile',
      placement: 'top',
      title: 'Add a profile',
      text: 'New profile = fresh credentials and an empty project list.',
      bullets: ['Retire one from the row above; the record stays resolvable for old turn logs.',
                'Log it in to Claude from Kiwi\'s Account row.'],
    }, {
      bullets: ['Retire one from the row above; the record stays resolvable for old turn logs.'],
    }),
  ],
}

// ── View profile: the sidebar curator, lives in Settings ─────────────────────────────────────────
// Different from a user profile — a view profile only decides which sidebar entries this user sees;
// every hidden page is still reachable by URL. Settings → View profile is the only entry point.
export const viewProfileGuide: GuideDef = {
  id: 'use-a-view-profile',
  maturity: GUIDE_MATURITY['use-a-view-profile'],
  title: 'Use a sidebar layout',
  group: 'Start',
  icon: 'pi-eye',
  summary: 'Curate the sidebar down to the pages you actually work on — declutter, not access control.',
  prereqs: [],

  steps: [
    {
      anchor: 'sidebar.settings',
      placement: 'right',
      title: 'Settings',
      text: 'Sidebar layouts live in Settings — they curate the sidebar down to the pages this user actually works on.',
      bullets: ['This is decluttering, not access control — every page still opens by URL.'],
      clickAnchor: true,
    },
    {
      anchor: 'settings.viewProfile',
      placement: 'left',
      title: 'Pick or edit one',
      text: 'The chip row picks which layout is active; Edit opens the builder.',
      reveal: settingsReveal('settings.viewProfile', 'settings.interface', 'Interface'),
      bullets: ['"All pages" is the default — you never lose access to a page by picking a layout.'],
    },
    {
      anchor: 'viewProfile.editor',
      placement: 'bottom',
      title: 'Tick pages into a layout',
      text: 'One row per sidebar group — tick the pages this layout should surface.',
      bullets: ['Great for handing a colleague a "just the segmentation bits" cecelia.'],
      reveal: [
        settingsClosed('settings.interface'),
        {
          needed: c => !c.anchorExists('viewProfile.editor') && !c.anchorExists('settings.viewProfile'),
          anchor: 'settings.interface',
          text: 'Open Interface, then click Edit to open the layout builder.',
          placement: 'right',
        },
        {
          // The editor only exists once the user clicks Edit in the previous step.
          needed: c => !c.anchorExists('viewProfile.editor'),
          anchor: 'settings.viewProfile',
          text: 'Click Edit above to open the layout builder.',
          placement: 'left',
        },
      ],
    },
  ],
}

// ── Metadata: not a task runner (edits apply immediately), so it gets its own steps ──────────────
export const fixMetadataGuide: GuideDef = {
  id: 'fix-metadata',
  maturity: GUIDE_MATURITY['fix-metadata'],
  title: 'Fix pixel size and channel names',
  group: 'Data',
  icon: 'pi-tag',
  summary: 'Correct the voxel size, frame interval and channel names an import guessed wrong.',
  prereqs: [PREREQ.projectOpen, PREREQ.setHasImages],

  steps: [
    {
      anchor: 'nav:/metadata',
      placement: 'right',
      title: 'Metadata',
      text: 'Wrong pixel size silently corrupts every µm measurement downstream — fix it here first.',
      bullets: ['Cell diameters, areas, speeds and distances all depend on it.'],
      clickAnchor: true,
    },
    {
      anchor: 'images.qcDot',
      route: '/metadata',
      placement: 'left',
      title: 'Cecelia flags the suspects',
      text: 'A flag on a row means a metadata field looks implausible — hover to see which.',
      bullets: ['Missing Z spacing and a 1-pixel-per-µm default are the usual two.'],
    },
    {
      anchor: 'metadata.physEditor',
      route: '/metadata',
      placement: 'left',
      title: 'Voxel size and timing',
      text: 'Open the editor to set the real pixel size, Z spacing and frame interval.',
      bullets: [
        'Select several images to fix them in one pass.',
        'Values come from your acquisition software, not from guesswork.',
      ],
      reveal: {
        needed: c => c.rightPanelCollapsed,
        anchor: 'layout.rightPanelHandle',
        text: 'The metadata panel is folded away — open it with this handle.',
        placement: 'left',
      },
    },
    {
      anchor: 'metadata.channels',
      route: '/metadata',
      placement: 'left',
      title: 'Name the channels',
      text: 'Real names make every downstream picker readable — "CD4", not "mean_intensity_2".',
      bullets: [
        'One name per line, in channel order.',
        'Copy from a reference image to do a whole set at once.',
      ],
      reveal: {
        needed: c => c.rightPanelCollapsed,
        anchor: 'layout.rightPanelHandle',
        text: 'The metadata panel is folded away — open it with this handle.',
        placement: 'left',
      },
    },
    {
      anchor: 'metadata.attributes',
      route: '/metadata',
      placement: 'left',
      title: 'Add your experimental groups',
      text: 'Attributes are your own columns — treatment, genotype, mouse, timepoint.',
      bullets: [
        'They are what plots group and compare by later.',
        'Fill them from the filename with the pattern builder.',
      ],
      reveal: {
        needed: c => c.rightPanelCollapsed,
        anchor: 'layout.rightPanelHandle',
        text: 'The metadata panel is folded away — open it with this handle.',
        placement: 'left',
      },
    },
    {
      anchor: 'checks.design',
      route: '/metadata',
      placement: 'bottom',
      title: 'Then set up the experiment design',
      text: 'Say which attribute you compare and which one is the n — a mouse, not a cell.',
      bullets: [
        'Plots then group by it and count one point per replicate.',
        'The check stays amber until the design is confirmed, and when new images fall outside it.',
      ],
    },
    {
      title: 'Do this before you segment',
      text: 'Metadata is read at run time, so fixing it later means re-running what you already ran.',
    },
  ],
}

// ── Chains: the whiteboard. Its own shape — a DAG editor, not a function list ─────────────────────
export const runChainGuide: GuideDef = {
  id: 'run-a-chain',
  maturity: GUIDE_MATURITY['run-a-chain'],
  title: 'Run a pipeline over a whole set',
  group: 'Pipeline',
  icon: 'pi-workflow',
  summary: 'Wire your steps into a chain once, then run the lot across every image in a set.',
  prereqs: [PREREQ.projectOpen, PREREQ.imageImported],

  steps: [
    {
      anchor: 'nav:/chain',
      placement: 'right',
      title: 'Chains',
      text: 'A chain is your pipeline drawn as a graph — correct, segment, track, cluster, in order.',
      bullets: ['Build it once and every new image goes through the same steps.'],
      clickAnchor: true,
    },
    {
      anchor: 'chain.bar',
      route: '/chain',
      placement: 'right',
      title: 'Chains are named templates',
      text: 'Make one per pipeline you use — they are saved with the project.',
      reveal: {
        needed: c => c.anchorExists('chain.bar') && !c.anchorReachable('chain.bar'),
        anchor: 'layout.leftPanelHandle',
        text: 'The step palette is folded away — open it with this handle.',
        placement: 'right',
      },
    },
    {
      anchor: 'chain.palette',
      route: '/chain',
      placement: 'right',
      title: 'Drag in the steps',
      text: 'Every function from every module page is here — drag one onto the canvas.',
      reveal: {
        needed: c => c.anchorExists('chain.palette') && !c.anchorReachable('chain.palette'),
        anchor: 'layout.leftPanelHandle',
        text: 'The step palette is folded away — open it with this handle.',
        placement: 'right',
      },
      bullets: [
        'Connect nodes to set the order.',
        'A node only runs if it is reachable from the start node.',
      ],
    },
    {
      anchor: 'chain.runImages',
      route: '/chain',
      placement: 'left',
      reveal: {
        needed: c => c.rightPanelCollapsed,
        anchor: 'layout.rightPanelHandle',
        text: 'The chain panel is folded away — open it with this handle.',
        placement: 'left',
      },
      title: 'Pick the images',
      text: 'Choose the set and tick the images to push through the chain.',
      bullets: ['Excluded images are greyed out and cannot be selected.'],
    },
    {
      anchor: 'chain.run',
      route: '/chain',
      placement: 'left',
      reveal: {
        needed: c => c.rightPanelCollapsed,
        anchor: 'layout.rightPanelHandle',
        text: 'The chain panel is folded away — open it with this handle.',
        placement: 'left',
      },
      text: 'Run it — each image walks the whole graph, and the pools cap what runs at once.',
      clickAnchor: true,
    },
    {
      anchor: 'chain.tabs',
      route: '/chain',
      placement: 'bottom-start',
      title: 'Watch it live',
      text: 'The Live tab shows the graph filling in per image, with QC as it lands.',
      bullets: [
        'A failure skips only what depends on it — other images and parallel branches carry on.',
        'You can resume a run from a chosen node rather than starting over.',
      ],
    },
    {
      title: 'This is how you scale',
      text: 'Everything the module pages do one image at a time, a chain does for a cohort unattended.',
    },
  ],
}

// ── Blackboard — the shared markdown surface for a project ───────────────────────────────────────
// Captures arrive INBOUND from Kiwi (no attach-a-capture button lives on the pane); the outbound
// counterpart is AddToKiwiButton on the entry pane head, so the guide teaches the outbound flow
// instead. Route /blackboard is confirmed in main.ts; prereq is projectOpen (bb-list is per project).
export const useTheBlackboardGuide: GuideDef = {
  id: 'use-the-blackboard',
  maturity: GUIDE_MATURITY['use-the-blackboard'],
  title: 'Use the blackboard',
  group: 'Analysis',
  icon: 'pi-comment',
  summary: 'Shared markdown between you and the assist — where a conclusion becomes durable, not chat scrollback.',
  prereqs: [PREREQ.projectOpen],

  steps: [
    ...aiVariants({
      anchor: 'nav:/blackboard',
      placement: 'right',
      title: 'Blackboard',
      text: 'One markdown surface per project — save a Kiwi reply here to keep it.',
      bullets: ['Reach it from the sidebar; the list opens straight away.'],
      clickAnchor: true,
    }, {
      text: 'One markdown surface per project — where a conclusion is kept.',
    }),
    ...aiVariants({
      anchor: 'blackboard.new',
      route: '/blackboard',
      placement: 'bottom',
      title: 'Start an entry',
      text: 'One entry per thought you are chasing — captures land under it as they arrive from the viewer or Kiwi.',
      bullets: ['Entries are per project — open a project first.'],
    }, {
      text: 'One entry per thought you are chasing — captures land under it as they arrive from the viewer.',
    }),
    {
      anchor: 'blackboard.list',
      route: '/blackboard',
      placement: 'right',
      title: 'The entry list',
      text: 'Sort by any column; the two chip rows above filter by status and outcome.',
      bullets: ['The About this project row stays pinned to the top.'],
    },
    {
      anchor: 'blackboard.edit',
      route: '/blackboard',
      placement: 'bottom',
      title: 'Edit and version',
      text: 'Edit takes a snapshot before saving — every revision is kept and previewable from the version dropdown.',
      bullets: ['Restore v3 with a click if v4 went sideways.'],
      reveal: {
        needed: c => !c.anchorExists('blackboard.edit'),
        anchor: 'blackboard.list',
        text: 'Pick an entry from the list — the edit button lives on its pane head.',
        placement: 'right',
      },
    },
    {
      anchor: 'blackboard.outcome',
      route: '/blackboard',
      placement: 'bottom',
      title: 'Tag outcome',
      text: 'Good or Bad plus a note when the thread is settled — what carries into the next project.',
      bullets: ['The note is required; it is what a future session actually needs to know.'],
    },
    {
      anchor: 'blackboard.addToKiwi',
      route: '/blackboard',
      placement: 'left',
      title: 'Send to Kiwi',
      text: 'Feed this entry (or a specific version) into a Kiwi turn — appears as context alongside your prompt.',
      bullets: ['Ships the version you are viewing.'],
      onlyIf: c => c.aiEnabled,     // the button renders only while AI is on (AddToKiwiButton)
    },
  ],
}

// ── Correction cockpit — the hand-tools panel for fixing what a run got wrong ────────────────────
// The cockpit is a floating panel over the viewer, so the guide opens it from Track's "Correct tracks"
// (cells are corrected in the viewer, a window it can't point into) and then walks the four anchor targets inside. The chip
// strip only renders once something is picked — reveal covers that. The panel also needs an image
// open in the viewer; the "Open an image in the viewer to begin" empty state is inside the panel
// and covers that.
export const correctAMaskGuide: GuideDef = {
  id: 'correct-a-mask',
  maturity: GUIDE_MATURITY['correct-a-mask'],
  title: 'Correct a mask or a track',
  group: 'Populations',
  icon: 'pi-wrench',
  summary: 'The hand-tools for fixing what an automated run got wrong — merge, split, redraw, delete.',
  keywords: ['fix segmentation', 'edit labels', 'edit tracks', 'join', 'split'],
  prereqs: [PREREQ.projectOpen, PREREQ.segmented],

  steps: [
    {
      anchor: 'segment.correct',
      route: '/segment',
      placement: 'bottom',
      title: 'Correct a cell',
      text: 'With one image selected, this opens it in the viewer, ready to edit: draw round a cell, paint, erase, split, merge or delete.',
      bullets: ['Each edit is saved at once, and Undo takes it back.',
                'Update measures puts the edits into the mask and measures those cells again.'],
    },
    {
      anchor: 'tracking.correct',
      route: '/track',
      placement: 'bottom',
      title: 'Correct a track',
      text: 'Tracks are corrected in a floating panel over the app, so you keep looking at the image.',
      clickAnchor: true,
    },
    {
      anchor: 'correction.modePicker',
      placement: 'bottom',
      title: 'Pick a mode',
      text: 'Tracks edits tracks. Review steps through the cells picked in the viewer, one at a time.',
      reveal: {
        needed: c => !c.anchorExists('correction.modePicker'),
        anchor: 'tracking.correct',
        text: 'Open the correction cockpit first — the mode chips are inside the panel.',
        placement: 'bottom',
      },
    },
    {
      anchor: 'correction.tools',
      placement: 'left',
      title: 'Toolbar for this mode',
      text: 'Each verb QUEUES an edit — nothing is applied until you press Apply below.',
      bullets: ['Undo removes the last queued edit; Clear drops all of them.'],
    },
    {
      anchor: 'correction.selection',
      placement: 'left',
      title: 'What is picked',
      text: 'Chips show the tracks or cells picked — click a chip to drop it.',
      bullets: ['No strip = nothing picked yet; the summary line below still names the state.'],
      reveal: {
        needed: c => !c.anchorExists('correction.selection'),
        anchor: 'correction.tools',
        text: 'Pick a track or a cell first, in the viewer or on the track timeline.',
        placement: 'left',
      },
    },
    {
      anchor: 'correction.apply',
      placement: 'left',
      title: 'Apply',
      text: 'Runs the queued edits as one task and measures the tracks again.',
    },
  ],
}

// ── Turn on AI — the way in for someone with AI off ─────────────────────────────────────────────
// Listed ONLY while AI is off (utils/aiSwitch.ts → AI_OFF_ONLY_GUIDES), the mirror of 'assist-with-kiwi',
// which is listed only while it is on: the person who most needs this path is the one who could not
// see an AI guide. It walks the always-reachable route — avatar menu → Preferences → Kiwi → AI features
// — then the opt-in dialog (the one place AI turns on, AiOptInDialog.vue), and ends at Kiwi's Account row,
// where each profile logs in once. Where it goes next is 'assist-with-kiwi'.
const prefsClosed = preferencesClosed('prefs.kiwi')
export const turnOnAiGuide: GuideDef = {
  id: 'turn-on-ai',
  maturity: GUIDE_MATURITY['turn-on-ai'],
  title: 'Turn on AI',
  group: 'Start',
  icon: 'pi-sparkles',
  summary: 'Optional and off until you turn it on: where the switch is, and what leaves your computer.',
  prereqs: [],

  steps: [
    {
      anchor: 'header.profile',
      placement: 'bottom-end',
      title: 'Off until you turn it on',
      text: 'Everything in Cecelia works with AI off; the switch is in your Preferences.',
      bullets: ['Turning it on is up to you, your lab and your data policy.'],
      clickAnchor: true,
    },
    {
      anchor: 'header.preferences',
      placement: 'left',
      title: 'Preferences',
      text: 'Open Preferences.',
      clickAnchor: true,
      reveal: { needed: c => !c.anchorExists('header.preferences') && !c.anchorExists('prefs.kiwi'),
                anchor: 'header.profile', text: 'Open your avatar menu.', placement: 'bottom-end' },
    },
    {
      anchor: 'prefs.kiwi',
      placement: 'right',
      title: 'Kiwi',
      text: 'AI settings live under Kiwi.',
      clickAnchor: true,
      reveal: prefsClosed,
    },
    {
      anchor: 'prefs.aiFeatures',
      placement: 'bottom',
      title: 'AI features',
      text: 'Switch it on; a dialog says what is sent before anything is.',
      bullets: ['Greyed out, "Turned off for this workstation"? Whoever runs this computer decides — ask them.'],
      clickAnchor: true,
      reveal: settingsReveal('prefs.aiFeatures', 'prefs.kiwi', 'Kiwi', prefsClosed),
    },
    {
      anchor: 'aiOptIn.turnOn',
      placement: 'top',
      title: 'Read it, then Turn on',
      text: 'What is sent, what you gain and what to keep in mind — then Turn on, or Cancel.',
      bullets: ['Turn it off any time in Preferences → Kiwi; everything else works the same.'],
      when: c => c.aiEnabled,
      reveal: { needed: c => !c.aiEnabled && !c.anchorExists('aiOptIn.turnOn'), anchor: 'prefs.aiFeatures',
                text: 'Switch on AI features first.', placement: 'bottom' },
    },
    {
      anchor: 'launcher.kiwi',
      placement: 'bottom-end',
      title: 'Log in to Claude',
      text: 'Open Kiwi; on its Account row, Log in signs this profile in to Claude, once.',
      bullets: ['If the sign-in page does not hand you back, paste the code it shows into Kiwi.',
                'Next: the Assist with Kiwi guide — point at something, ask, keep what holds up.'],
      clickAnchor: true,
    },
  ],
}

// ── Kiwi — the assist cockpit. Replaces the earlier `lab-log-and-claude` two-step pointer ────────
// The `?` moved from the lab-log toolbar to Kiwi on 2026-09-22, and Kiwi grew into the canonical
// cockpit for pairing / chat handoff / capture sharing. The old two-step guide undersold that; this
// one walks the four rows (help, pairing, chat, share) and keeps the lab-log step at the front
// because that's the sibling surface most users find first. See GUIDE_ADDITIONS_PLAN D13.
//
// Pairing / chat / share rows are `v-if`'d on `projectUid` (KiwiCockpit.vue:276-279 — no project =
// no pairing target), so the prereq is `projectOpen`. Kiwi itself is `v-if`'d in App.vue on
// `settings.kiwiOpen`, so anchor-not-found reveals point at `launcher.kiwi`.
// Kiwi's three steps (lib/claudeOverview.ts → KIWI_LOOP), one per control, then Claude Code as the
// OTHER way in — not a fourth step (two ways in, either first: WORKFLOW_RECIPES_PLAN.md → *Two ways
// in*). The titles and text ARE claudeOverview's — Kiwi's `?` dialog and user-docs/README.md say the
// same thing — so they can't drift into three explanations.
const [loopPoint, loopAsk, loopKeep] = KIWI_LOOP
const openKiwiFirst = (anchor: string): Reveal => ({
  needed: c => !c.anchorExists(anchor),
  anchor: 'launcher.kiwi',
  text: 'Open Kiwi first.',
  placement: 'bottom-end',
})
export const kiwiGuide: GuideDef = {
  id: 'assist-with-kiwi',
  maturity: GUIDE_MATURITY['assist-with-kiwi'],
  title: 'Assist with Kiwi',
  group: 'Analysis',
  icon: 'pi-comments',
  summary: 'Point at it, ask, keep what holds up — or work it through in Claude Code instead.',
  prereqs: [PREREQ.projectOpen],

  steps: [
    {
      anchor: 'launcher.kiwi',
      placement: 'bottom-end',
      title: 'Kiwi',
      text: 'Answers you can check: every claim links to its data, and it can’t change anything.',
      bullets: ['Log in once from the account row at the top of the panel.'],
      clickAnchor: true,
    },
    {
      anchor: 'kiwi.attach',
      placement: 'left',
      title: loopPoint.title,
      text: loopPoint.text,
      bullets: ['@ sits on populations, plots, the viewer and Blackboard entries; an image row has it in its ⋯ menu.',
                'Here, + attaches a set, image or task by name.'],
      reveal: openKiwiFirst('kiwi.attach'),
    },
    {
      anchor: 'kiwi.ask',
      placement: 'left',
      title: loopAsk.title,
      text: loopAsk.text,
      bullets: ['Follow up on a reply to keep the same conversation.'],
      reveal: openKiwiFirst('kiwi.ask'),
    },
    {
      anchor: 'kiwi.turnActions',
      placement: 'left',
      title: loopKeep.title,
      text: loopKeep.text,
      bullets: ['Replies expire after 50; the Blackboard keeps them.',
                'Bad tags are how Claude warns you when a failure comes back.'],
      reveal: {
        needed: c => !c.anchorExists('kiwi.turnActions'),
        anchor: 'kiwi.ask',
        text: 'Ask something first — Save sits under the reply.',
        placement: 'left',
      },
    },
    {
      anchor: 'kiwi.chat',
      placement: 'left',
      title: `Or: ${TERMINAL_MODE.title}`,
      text: 'Work the analysis through with Claude in a terminal — it builds for you.',
      bullets: [`${TERMINAL_MODE.start}.`,
                'Or press Continue in terminal on a reply to carry it over.',
                'It marks cells and builds chains, boards and notebooks for you to review.'],
      reveal: openKiwiFirst('kiwi.chat'),
    },
    {
      anchor: 'kiwi.assistantHelp',
      placement: 'bottom-start',
      title: 'Kiwi and Claude Code',
      text: 'The ? recaps both ways in and what each can do.',
      clickAnchor: true,
      reveal: openKiwiFirst('kiwi.assistantHelp'),
    },
  ],
}
