// Poster 4: neighbours, regions, contacts. Its screens: user-docs/shots/poster-spatial.ts; its drawings:
// draw-spatial.ts.

import type { Poster } from './shell.ts'
import { byRegion, byType, clumps, fromEdge, inSquare, matrix, nearestFew, nextDoor, thisClose, touching } from './draw-spatial.ts'

export const SPATIAL: Poster = {
  id: 'spatial',
  area: 'Spatial analysis',
  title: 'Who lives *next to* whom?',
  sub: 'First say what a neighbour is. Then find the regions, and ask who meets whom.',
  question: 'What is a neighbour, a region, a contact?',
  gap: 100,
  lanes: 62,
  rows: [
    { widths: [1], blocks: [
      { kind: 'group', name: 'neighbour', title: '1 · What is a neighbour?', note: 'the same cells, four rules. The regions depend on it', colour: 'good', rows: [
        { widths: [1, 1, 1, 1], blocks: [
          { kind: 'card', name: 'door', title: 'The ones next door', text: 'Delaunay. For packed tissue. Long links are cut.', draw: [nextDoor] },
          { kind: 'card', name: 'few', title: 'The nearest few', text: 'Always the same number, however far away.', draw: [nearestFew] },
          { kind: 'card', name: 'close', title: 'Everyone this close', text: 'Fixed radius, in µm. Sparse places have few.', draw: [thisClose] },
          { kind: 'card', name: 'square', title: 'Everyone in this square', text: 'Fixed windows. How crowded it is counts too.', draw: [inSquare] },
        ] },
      ] },
    ] },
    { widths: [1], share: 1.25, blocks: [
      { kind: 'group', name: 'regions', title: '2 · What are the regions?', note: 'places with the same mix of cells', colour: 'pink', rows: [
        { widths: [1.3, 1.02, 1.08], gap: 130, blocks: [
          { kind: 'card', name: 'group', title: 'From neighbours to regions', text: 'Left: cell types. Right: regions. Let Leiden find how many, or set the number (k-means).', draw: [byType, byRegion] },
          { kind: 'card', name: 'made', title: 'What is each made of?', text: 'Yellow: the region with most of that cell.', shot: 'p4-made-of' },
          { kind: 'card', name: 'tissue', title: 'On real tissue', beside: true, shot: 'p4-regions', lines: ['Human small intestine: the table’s four regions, named.', 'Do you recognise them?'],
            key: [{ colour: '#3f97c2', label: '0 · epithelium' }, { colour: '#d595b0', label: '1 · stroma' }, { colour: '#849a23', label: '2 · low signal' }, { colour: '#abc296', label: '3 · lymphoid' }] },
        ] },
      ] },
    ] },
    { widths: [1], share: 1.15, blocks: [
      { kind: 'group', name: 'meet', title: '3 · Who meets whom?', note: 'each question needs something different', colour: 'wrong', rows: [
        { widths: [0.7, 0.7, 0.7, 1.9], blocks: [
          { kind: 'card', name: 'chance', title: 'More than by chance?', text: 'Red: together. Blue: apart. Squares don’t work here.', draw: [matrix] },
          { kind: 'card', name: 'touch', title: 'Who is touching?', text: 'You set the distance, in µm.', draw: [touching] },
          { kind: 'card', name: 'clump', title: 'Where do they clump?', text: 'You set the distance here too.', draw: [clumps] },
          { kind: 'group', name: 'far', rows: [{ widths: [1.42, 1], blocks: [
            { kind: 'card', name: 'edge', title: 'How far from the edge?', beside: true, shot: 'p4-edge', lines: ['Of the lymphoid region, inside and out.'],
              key: [{ colour: '#3f97c2', label: 'at the edge' }, { colour: '#30c060', label: 'further' }, { colour: '#e0a0a0', label: 'furthest' }] },
            { kind: 'card', name: 'profile', title: 'Who sits where?', text: 'Inside, at the edge or outside.', draw: [fromEdge] },
          ] }] },
        ] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'door', side: 'b', at: 0.62, to: 'regions/title', toSide: 't', toAt: '=', label: 'pick one, then group cells with the same neighbours', colour: 'good', join: ['few', 'close', 'square'] },
    { from: 'group', side: 'r', to: 'made', toSide: 'l', label: 'name|them', colour: 'pink' },
    { from: 'made', side: 'r', to: 'tissue', toSide: 'l', label: 'on real|tissue', colour: 'pink' },
    { from: 'tissue', side: 'b', at: 0.2, to: 'edge', toSide: 't', toAt: '=', label: 'pick a region', colour: 'pink' },
    { from: 'door', side: 'l', to: 'chance', toSide: 'l', via: 60, label: 'uses the neighbours you picked', colour: 'good' },
    { from: 'check', side: 'r', to: 'square', toSide: 'r', via: 3140, label: 'makes no sense? change what a neighbour is', colour: 'wrong' },
  ],
  check: 'Region makes no sense? Put the Viewer’s **lens** on it: it counts the cells. Then go back to 1 and change the neighbours, or fix the cell names.',
  foot: 'Drawings: made-up cells. Table and tissue sections: human intestine, HuBMAP, Stanford TMC, doi:10.35079/HBM666.MCZF.973. Most steps are Experimental in the app.',
}
