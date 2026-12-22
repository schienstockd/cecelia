// Poster 1: the loop every page shares. Its screens: user-docs/shots/poster-around.ts.

import type { Poster } from './shell.ts'

export const AROUND: Poster = {
  id: 'around',
  area: 'Finding your way around',
  title: 'Every page works the *same way*',
  sub: 'Pick a page, tick images, set it up, run it, look at the result. Learn it once.',
  question: 'How do I get around and run something?',
  rows: [
    { widths: [2020, 1048], blocks: [
      { kind: 'screen', name: 'page', shot: 'p1-page', pins: [
        { n: 1, mark: 'nav:/segment', side: 'c', shift: 0.8 },
        { n: 2, mark: 'images.table', side: 'l' },
        { n: 3, mark: 'task.fun', side: 'l' },
        { n: 4, mark: 'task.run', side: 'l' },
        { n: 5, mark: 'css:.result-log', side: 'r' },
        { n: 6, mark: 'launcher.viewer', side: 'b' },
      ] },
      { kind: 'steps', name: 'steps', steps: [
        { title: 'Pick a page', text: 'The sidebar lists the steps in order. Green dot: it has run.\n**First time?** Do “Before your first run” first.' },
        { title: 'Tick your images', text: 'Tick one to try something. Tick them all when it works.' },
        { title: 'Choose what to do', text: 'Pick the function, change one setting at a time.\nIf there’s a **Preview**, try it on one image first.' },
        { title: 'Press Run', text: 'The orange **▷**. Its number: the images you ticked.\nIt joins the queue. You can keep working.' },
        { title: 'See how it went', text: 'Done, or failed? **Log** says why.' },
        { title: 'Look at the image', text: 'Open the **Viewer**. Do the outlines sit on real cells?' },
      ], tip: { name: 'again', text: '**Not right?** Go back to 3, change one thing, run again on the same image.' } },
    ] },
    { widths: [0.7, 0.88, 1.32, 1.34], gap: 100, blocks: [
      { kind: 'card', name: 'before', title: 'Before your first run', lines: [
        '**Import** the microscope’s own files.', '**Name** the channels.', '**Check** the pixel size.',
        '**Label** mouse, treatment and day: the plots group by these.'] },
      { kind: 'card', name: 'tasks', title: 'Where did my run go?', text: 'Every run, on every image: waiting, running, done or failed.', shot: 'p1-tasks' },
      { kind: 'card', name: 'viewer', title: 'In the Viewer', beside: true, shot: 'p1-viewer', lines: [
        '**Move** around and zoom.', '**Play** the movie.', '**Turn on** channels, cells and tracks.'] },
      { kind: 'card', name: 'chain', title: 'Happy with it? Do them all', text: 'A **chain** runs your steps over the whole set. Build it **from past runs**: Cecelia lines up what you ran on one image. Here each of the three T cell types is tracked on its own.', shot: 'p1-chain' },
    ] },
  ],
  arrows: [
    ...[1, 2, 3, 4, 5].map(i => ({ from: `steps/${i}`, side: 'b' as const, to: `steps/${i + 1}`, toSide: 't' as const })),
    { from: 'again', side: 'r', to: 'steps/3', toSide: 'r', toAt: 0.3, via: 3150, colour: 'wrong' },
    { from: 'before', side: 't', to: 'page', toSide: 'b', toAt: '=', label: 'then start here' },
    { from: 'page', side: 'b', to: 'tasks', toSide: 't', label: 'after you press Run' },
    { from: 'tasks', side: 'r', to: 'viewer', toSide: 'l', label: 'done?|look' },
    { from: 'viewer', side: 'r', to: 'chain', toSide: 'l', label: 'looks|right', colour: 'good' },
    { from: 'viewer', side: 't', at: 0.75, to: 'again', toSide: 'b', toAt: '=', label: 'doesn’t look right', colour: 'wrong' },
  ],
  check: 'A finished run is not a good result. Look at a few images before you do them all.',
  foot: 'Screens: T cells in a mouse, two-photon movies. The sidebar’s steps and dots are newer than 0.2.14.',
}
