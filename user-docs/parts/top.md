# Start here: what's in Cecelia

This page names every part of Cecelia once: what it is for and what it needs. In the app, the sidebar
is this map, and **Guides** (Help ▾ → Guides, top right) opens on your next step, where each guide shows
you the buttons.

```mermaid
flowchart LR
  subgraph core["The analysis"]
    D[Data<br/>import · metadata · segment] --> P[Populations<br/>gate · track · cluster]
    P --> E[Explore<br/>phenotype · behaviour · spatial]
  end
  E --> A[Analysis<br/>board · notebooks · movies]
  D -. same steps, every image .-> W[Chains]
  W -. optional .-> H[HPC]
  K[Kiwi + Claude<br/>optional] -. reads .-> core
  K -. reads .-> A
```

## Where to start

1. **Find your way around:** the tour runs by itself the first time you close the welcome dialog.
2. **Open Guides and select your recipe.** Where you start depends on your data: whether it moves, how
   many markers it has, and what you want to know. The recipe lights its pages in the sidebar, and
   Guides shows your next step, each with why it is there. The recipes are listed [below](#recipes).
3. **No recipe fits?** Click **Ask for a recipe** under the recipe list in Guides: tell us what you image and what
   you want to know.

Rather watch or print something? [**Posters and short movies**](https://schienstockd.github.io/cecelia/posters/) (Help ▾ →
Posters): short movies from image to result, and A1 and A3 posters that help you choose the next step.

Everything below "Scaling up" can wait.

## How your data is organised

| Term | Meaning |
|---|---|
| **Project** | One study. Everything below lives inside it. |
| **Set** | A group of images processed together (e.g. one mouse, one condition). |
| **Image** | One acquisition. Belongs to exactly one set. |
| **Image version** | Corrections (drift, autofluorescence, denoise) make a new version; the raw import stays. Pick which one you see in the viewer. |
| **Segmentation** | Each segmentation has a name and its own cell table, so you can keep several side by side. |
| **Population** | A named group of cells or tracks, from a gate or a cluster. Most plots are drawn per population. |

