"""Convention test: images committed to the repo stay few and small.

An image in git stays in its history for good, even after the file is deleted, and the repo is public.
Review captures for a PR therefore never come here (they stay on the developer's machine, see
`docs/todo/PR_CAPTURES_PLAN.md`); what is committed is an image a page or the app actually shows.

What this asserts:

* **Images live in the folders that show them**: `user-docs/images/` (the docs' and the app's
  screenshots, made by `pixi run doc-images`), `frontend/public/icons/` and `frontend/src/assets/`.
  Anything else must be named in `ALLOWED_ELSEWHERE`, with the doc that cites it. The lists live in
  `cecelia/effectiveness/repo_images.py`, which the `pre-push` hook reads too.
* **`user-docs/images/` stays within its limits**: no file over `_MAX_FILE_BYTES`, and not over
  `_MAX_TOTAL_BYTES` in all. The numbers sit a little above where the folder was when the check was
  added (largest file 338 kB, 1.6 MB in all), so growth fails CI rather than going unnoticed. A
  picture of the image is a JPEG and a whole-window overview too (`user-docs/shots/spec.ts` →
  `imageFile`); a UI screenshot is a PNG at the width the page shows it.
* **A poster's screens** (`user-docs/posters/img/`) stay within their own: the same per file, and
  `_MAX_POSTER_BYTES` for all the images one poster shows (its shots' files share a prefix).
* **The site's short movies** (`user-docs/movies/`) come as an `.mp4` with its `.jpg` still, listed in
  that folder's `index.ts`, each within `_MAX_MOVIE_BYTES` / `_MAX_STILL_BYTES`, `_MAX_MOVIES_BYTES` in all,
  and no video is committed anywhere else. A retake adds its whole size to the history for good.

Run with `pixi run test-py`.
"""
import os
import subprocess
import unittest

_REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))

from cecelia.effectiveness.repo_images import ALLOWED_ELSEWHERE, IMAGE_DIRS, VIDEO_EXTS, image_allowed, is_image  # noqa: E402

_MAX_FILE_BYTES = 350_000
_MAX_TOTAL_BYTES = 2_000_000
_MAX_POSTER_BYTES = 1_000_000
_POSTER_DIR = 'user-docs/posters/img/'
_MOVIE_DIR = 'user-docs/movies/'
_FIGURE_DIR = 'user-docs/shots/figures/'
_MAX_MOVIE_BYTES = 2 * 1024 * 1024   # what the pre-push hook lets through (scripts/pre_push_check.py)
_MAX_STILL_BYTES = 120_000
_MAX_MOVIES_BYTES = 10_000_000


def _files():
    """Every file git tracks or would add (untracked, not ignored): a new one fails before it is committed."""
    out = subprocess.check_output(['git', 'ls-files', '--cached', '--others', '--exclude-standard'], cwd=_REPO).decode()
    return sorted(p for p in out.split('\n') if p and os.path.exists(os.path.join(_REPO, p)))


def _images():
    return [p for p in _files() if is_image(p)]


class TestRepoImages(unittest.TestCase):
    def test_images_live_where_they_are_shown(self):
        stray = [p for p in _images() if not image_allowed(p)]
        self.assertEqual(stray, [], 'images outside ' + ', '.join(IMAGE_DIRS) + ': a review capture belongs on the '
                         'developer\'s machine (docs/todo/PR_CAPTURES_PLAN.md), a docs image in user-docs/images/')

    def test_allowed_elsewhere_still_exist(self):
        # a stale entry would let a new file of that name back in unnoticed
        gone = sorted(p for p in ALLOWED_ELSEWHERE if not os.path.exists(os.path.join(_REPO, p)))
        self.assertEqual(gone, [], 'drop these from ALLOWED_ELSEWHERE in cecelia/effectiveness/repo_images.py')

    def test_docs_images_within_limits(self):
        sizes = {p: os.path.getsize(os.path.join(_REPO, p)) for p in _images() if p.startswith('user-docs/images/')}
        self.assertTrue(sizes, 'no images under user-docs/images/: the listing is broken')
        big = {p: n for p, n in sizes.items() if n > _MAX_FILE_BYTES}
        self.assertEqual(big, {}, f'over {_MAX_FILE_BYTES // 1000} kB each: crop tighter, show narrower, or JPEG for a picture')
        total = sum(sizes.values())
        self.assertLessEqual(total, _MAX_TOTAL_BYTES,
                             f'user-docs/images/ is {total // 1000} kB, over {_MAX_TOTAL_BYTES // 1000} kB: '
                             + ', '.join(f'{p} {n // 1000} kB' for p, n in sorted(sizes.items(), key=lambda x: -x[1])[:5]))


    def test_poster_images_within_limits(self):
        sizes = {p: os.path.getsize(os.path.join(_REPO, p)) for p in _images() if p.startswith(_POSTER_DIR)}
        self.assertTrue(sizes, f'no images under {_POSTER_DIR}: the listing is broken')
        big = {p: n for p, n in sizes.items() if n > _MAX_FILE_BYTES}
        self.assertEqual(big, {}, f'over {_MAX_FILE_BYTES // 1000} kB each: give the shot a `width` nearer its size on the poster')
        per = {}
        for p, n in sizes.items():
            prefix = p[len(_POSTER_DIR):].split('-')[0]
            per[prefix] = per.get(prefix, 0) + n
        self.assertEqual({k: n for k, n in per.items() if n > _MAX_POSTER_BYTES}, {},
                         f'a poster over {_MAX_POSTER_BYTES // 1000} kB of screens')

    def test_figures_within_limits(self):
        # pictures a fixture puts into the app, never shown by a page on their own
        sizes = {p: os.path.getsize(os.path.join(_REPO, p)) for p in _images() if p.startswith(_FIGURE_DIR)}
        self.assertTrue(sizes, f'no images under {_FIGURE_DIR}: the listing is broken')
        self.assertEqual({p: n for p, n in sizes.items() if n > _MAX_STILL_BYTES}, {}, f'over {_MAX_STILL_BYTES // 1000} kB each')

    def test_movies_within_limits(self):
        files = _files()
        videos = [p for p in files if p.lower().endswith(VIDEO_EXTS)]
        self.assertTrue(videos, f'no videos under {_MOVIE_DIR}: the listing is broken')
        self.assertEqual([p for p in videos if not p.startswith(_MOVIE_DIR)], [], f'a video outside {_MOVIE_DIR}')
        sizes = {p: os.path.getsize(os.path.join(_REPO, p)) for p in files
                 if p.startswith(_MOVIE_DIR) and not p.endswith(('.ts', '.md'))}
        stems = {os.path.splitext(p)[0] for p in videos}
        self.assertEqual(sorted(sizes), sorted(f'{s}{e}' for s in stems for e in ('.mp4', '.jpg')),
                         'each movie is one .mp4 with one .jpg still')
        self.assertEqual({p: n for p, n in sizes.items()
                          if n > (_MAX_MOVIE_BYTES if p.endswith('.mp4') else _MAX_STILL_BYTES)}, {}, 'too big')
        self.assertLessEqual(sum(sizes.values()), _MAX_MOVIES_BYTES, f'{_MOVIE_DIR} in all')


if __name__ == '__main__':
    unittest.main()
