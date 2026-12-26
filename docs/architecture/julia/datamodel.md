# Julia — the data model

> **Generated** by `scripts/architecture/julia_extract.jl` — do not edit; run `pixi run arch-diagrams`.

The three persisted objects, from their struct definitions. Fields starting with `_` (and `root`)
are runtime-only, not written to `ccid.json` / `project.json`. On-disk shape and the versioned-field
convention: [`docs/OBJECTMODEL.md`](../../OBJECTMODEL.md).

```mermaid
classDiagram
  class CciaProject {
    String uid
    String name
    Vector~String~ set_uids
    Dict~String, Any~ meta
    String root
    Vector~CciaSet~ _sets
  }
  class CciaSet {
    String uid
    String name
    Vector~String~ image_uids
    Dict~String, Any~ meta
    String _dir
    Vector~CciaImage~ _images
  }
  class CciaImage {
    String uid
    String name
    ImageStatus status
    Dict~…~ filepath
    Dict~…~ labels
    Dict~…~ label_props
    Dict~…~ branch_labels
    Dict~…~ im_channel_names
    Dict~String, String~ attr
    Dict~String, Any~ meta
    Bool included
    String note
    ImageRating rating
    String _dir
  }
  CciaProject "1" --> "*" CciaSet : _sets
  CciaSet "1" --> "*" CciaImage : _images
```

Functions taking each object as their first argument, by area — where the code that works on it lives:

| Area | `CciaProject` | `CciaSet` | `CciaImage` |
|---|---|---|---|
| model | 33 | 11 | 79 |
| plots+boards | 14 | 16 | 38 |
| ai+lab log | 40 |  | 24 |
| gating |  | 2 | 62 |
| qc+checks | 4 | 33 | 15 |
| tracking+spatial |  |  | 34 |
| run history |  |  | 28 |
| tasks |  |  | 27 |
| scheduler+chains | 19 |  | 4 |
| run records |  |  | 17 |
| jobs (export, import, maintenance) | 1 |  | 13 |
| cell data |  |  | 8 |
| task framework |  |  | 5 |

