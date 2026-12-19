# site/ — the GitHub Pages site

`index.html` is the whole site: one static page, no build step, published to
<https://schienstockd.github.io/cecelia/> by `.github/workflows/pages.yml` on every push to `main`
that touches it.

- **Images are not copied in here.** The workflow takes them at publish time from
  `user-docs/images/readme-lens.jpg`, `user-docs/images/readme-viewer.jpg` (the README screenshots)
  and `frontend/public/feijoa.svg`, and serves them as `assets/`. Regenerating the README shots
  updates the site too.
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
- Preview locally: copy the three images into `site/assets/` (git-ignored) and open
  `site/index.html`.
