"""Where an image may be committed — the one rule, read by the convention test
(`python/cecelia/tests/test_repo_images_convention.py`, CI) and the `pre-push` hook
(`scripts/pre_push_check.py`, before anything reaches the public repo).

An image in git stays in its history for good, so what is committed is an image a page or the app
shows: `user-docs/images/`, the posters' `user-docs/posters/img/`, the site's short movies and their stills
`user-docs/movies/`, the app icons and assets. The hook asks the same of a video. Anything else is named in `ALLOWED_ELSEWHERE`
with the doc that cites it; a review capture stays on the developer's machine
(`docs/todo/PR_CAPTURES_PLAN.md`).
"""
from __future__ import annotations

IMAGE_EXTS = ('.png', '.jpg', '.jpeg', '.gif', '.webp', '.bmp', '.tif', '.tiff', '.ico', '.icns', '.avif', '.heic')

VIDEO_EXTS = ('.mp4', '.webm', '.mov', '.avi', '.m4v', '.mkv')

IMAGE_DIRS = ('user-docs/images/', 'user-docs/posters/img/', 'user-docs/movies/', 'user-docs/shots/figures/', 'frontend/public/icons/', 'frontend/src/assets/')

#: Images outside `IMAGE_DIRS` that a plan cites as its evidence. Left out of the release bundle
#: (`.github/workflows/release.yml` excludes `docs/todo` images); delete them when their plan is archived.
ALLOWED_ELSEWHERE = frozenset({
    # docs/todo/GUI_CLARITY_AUDIT.md (RFtn9f_segment also docs/todo/JOURNEY_WORKFLOW_REVIEW.md)
    'docs/todo/gui-audit/4kS67f_gate.jpg',
    'docs/todo/gui-audit/RFtn9f_chain.jpg',
    'docs/todo/gui-audit/RFtn9f_segment.jpg',
    'docs/todo/gui-audit/RFtn9f_settings.jpg',
    'docs/todo/gui-audit/RFtn9f_welcome.jpg',
    'docs/todo/gui-audit/contact_sheet_RFtn9f.jpg',
    # docs/todo/GUI_LAYOUT_PLAN.md: renders of its spec, gui-layout/mock_final.html
    'docs/todo/gui-layout/mock_final_1.png',
    'docs/todo/gui-layout/mock_final_2.png',
    'docs/todo/gui-layout/mock_final_3.png',
    'docs/todo/gui-layout/mock_final_4.png',
    'docs/todo/gui-layout/mock_final_5.png',
})


def is_image(path: str) -> bool:
    return path.lower().endswith(IMAGE_EXTS)


def image_allowed(path: str) -> bool:
    """`path` (repo-relative, `/`-separated) may hold an image."""
    return path.startswith(IMAGE_DIRS) or path in ALLOWED_ELSEWHERE


def refusal(path: str) -> str | None:
    """Why the push hook refuses `path` (`push.file_check` in `recital.json`), or None."""
    if (is_image(path) or path.lower().endswith(VIDEO_EXTS)) and not image_allowed(path):
        return f"image or video outside {', '.join(IMAGE_DIRS)} and the plans' named evidence"
    return None
