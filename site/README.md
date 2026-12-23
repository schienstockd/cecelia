# site/ — the GitHub Pages site

Published to <https://schienstockd.github.io/cecelia/> by `.github/workflows/pages.yml`: on a push to
`main` that touches it, and after every release. `index.html` is the main page, one static file. The
**Posters page** (`posters/`, and `posters/<id>/` for each poster) is built beside it by
`scripts/docshots/site.mjs`; nothing built is committed.

```
pixi run doc-site -- --release "$(gh release view --json tagName -q .tagName)"   # → docshots-out/site/
```

Then open `docshots-out/site/index.html`; links to a folder (`posters/`) need it served, for example with
`python -m http.server`. `--all` also shows posters that wait for a release.

## The main page

- **Images are not copied in here.** The build takes them from `user-docs/images/readme-lens.jpg`,
  `user-docs/images/readme-viewer.jpg` (the README screenshots) and `frontend/public/feijoa.svg`, and
  serves them as `assets/`. Regenerating the README shots updates the site too.
- **Link previews** (`og:*` / `twitter:card` in `<head>`) use the published `assets/readme-lens.jpg` by
  absolute URL; check a change in Bluesky's post composer.
- **The page restates the README** (principles, recipes, how it was built, install). When one of
  those changes in a way a visitor would notice, change the page in the same PR.
- **The recipes are a hand-reworded copy** of `frontend/src/lib/guides/recipes.ts` (the source of the
  in-app recipes and `user-docs/README.md`). Nothing checks that they stay in step: when a recipe
  gains, loses or reorders a step, update `RECIPES` in `index.html` too. Wording may differ.
- The record demo and the recipe steps are plain JavaScript at the bottom of the page and are
  illustrative: the numbers in them are made up, and the page says so. Check a change with
  `node --check` on the extracted `<script>`, then open the file in a browser.

## The Posters page

- **Its look is the main page's.** `user-docs/posters/page.ts` reads the styles, header and footer out of
  `index.html`, so a change there reaches every page. The few rules it adds are in that file.
- **Posters** come from `user-docs/posters/` (`index.ts` is the order). The build makes the A1 and A3 PDFs, a
  thumbnail, a large picture and a 1200 × 630 link preview. `question` is the poster's line on the page.
  `group` puts it under *Using Cecelia* (the default) or *How it is built*.
- **A poster can wait for a release.** `from: '0.3.0'` keeps it off the site until 0.3.0 is the latest published
  release. When the latest release cannot be found, every poster with a `from` stays off and the rest is published.
- **Movies** are `user-docs/movies/<id>.mp4` with a still `<id>.jpg`, listed in `index.ts` there. H.264, `yuv420p`,
  index at the front (`-movflags +faststart`); at most 2 MiB each, the still 120 kB. The credit is shown with the
  movie and is not optional. A link to a poster that is not out is left out.
- Tests: `frontend/src/utils/postersPage.test.ts` (the pages), `test_repo_images_convention.py` (file sizes).
