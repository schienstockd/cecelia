"""A fake Cecelia API for the scratch tests: the three routes the project view reads, answered with
REAL replies — produced by calling the handlers (`api_images_list`, `api_projects_list`,
`api_images_meta` with `taskDir=1`) on a project made with `create_project!` / `add_set!` /
`add_image!` + `set_channel_names!(img, ["CD4", "CD8"])` in a throwaway config, as the API suite does.
`imagePaths` / `labelPaths` (added with the kernel's `pixels` / `labels`) are `{}` there, as the handler
answers for an image with no stores; a POST to `/api/viewer/scratch-layer` answers as its handler does.
Only the machine-specific folder (`ROOT_IN_REPLY`) is rewritten, to the test's own temp dir.

INVENTORY-EXEMPT: a test helper, not a shared component.
"""
from __future__ import annotations

import contextlib
import json
import threading
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

ROOT_IN_REPLY = "/tmp/jl_vd5D3U"
PROJECT_UID, SET_UID, IMAGE_UID = "B34G8l", "VJK23Q", "GD6gTu"

REPLIES = json.loads(r'''
{
 "/api/images": {
  "projectUid": "B34G8l",
  "name": "scratch-view",
  "count": 1,
  "sets": [
   {
    "uid": "VJK23Q",
    "name": "set-A",
    "imageCount": 1
   }
  ],
  "images": [
   {
    "uid": "GD6gTu",
    "name": "img-1",
    "status": "pending",
    "included": true,
    "setUid": "VJK23Q",
    "setName": "set-A",
    "attr": {}
   }
  ]
 },
 "/api/projects": {
  "projects": [
   {
    "name": "scratch-view",
    "meta": {},
    "nImages": 1,
    "uid": "B34G8l",
    "set_uids": [
     "VJK23Q"
    ],
    "nSets": 1,
    "path": "/tmp/jl_vd5D3U/B34G8l"
   }
  ],
  "projectsDir": "/tmp/jl_vd5D3U"
 },
 "/api/images/meta": {
  "image": {
   "uid": "GD6gTu",
   "name": "img-1",
   "status": "pending",
   "sizeC": null,
   "sizeT": null,
   "sizeZ": null,
   "physicalSizeX": null,
   "physicalSizeY": null,
   "physicalSizeZ": null,
   "physicalSizeUnit": null,
   "physicalSizeZCorrected": false,
   "timeIncrement": null,
   "timeIncrementUnit": null,
   "channelNames": [
    "CD4",
    "CD8"
   ],
   "oriPath": "/tmp/a.tif",
   "extraMeta": {},
   "cropSource": null,
   "filepath": "",
   "activeValueName": "default",
   "filepaths": {},
   "labels": {},
   "labelPropsNames": [],
   "activeLabelSet": "",
   "branchLabels": {},
   "spatialGraphs": {},
   "trackValueNames": [],
   "statsSuffixes": [],
   "patternSuffixes": [],
   "proximitySuffixes": [],
   "regionEdgeSuffixes": [],
   "roiSuffixes": [],
   "clusterSuffixes": [],
   "regionSuffixes": [],
   "attr": {},
   "included": true,
   "note": "",
   "rating": "",
   "qc": {
    "importImages.omezarr/default": {
     "funName": "importImages.omezarr",
     "valueName": "default",
     "findings": [
      {
       "key": "metadata.pixel_size_unknown",
       "long": "No XY pixel size found — nothing that measures in microns can run until it is set (enter it from your acquisition settings).",
       "short": "Pixel size unknown",
       "detail": {
        "field": "x"
       },
       "code": "metadata.pixel_size_unknown",
       "level": "warn"
      },
      {
       "key": "metadata.pixel_size_unknown",
       "long": "No XY pixel size found — nothing that measures in microns can run until it is set (enter it from your acquisition settings).",
       "short": "Pixel size unknown",
       "detail": {
        "field": "y"
       },
       "code": "metadata.pixel_size_unknown",
       "level": "warn"
      }
     ]
    }
   },
   "cleanupFacts": {
    "tissue": null,
    "sharedStructure": null,
    "drift": [],
    "channels": []
   },
   "acquisition": null,
   "acquisitionMissing": null,
   "runLog": [],
   "dataSource": null,
   "taskDir": "/tmp/jl_vd5D3U/B34G8l/1/GD6gTu",
   "imagePaths": {},
   "labelPaths": {}
  }
 }
}
''')


@contextlib.contextmanager
def serve(projects_dir: str, answers: dict | None = None):
    """Serve REPLIES (paths moved under `projects_dir`) on 127.0.0.1; yields `(base_url, seen)`, where
    `seen` collects each request's path + query. `answers`: `{path: body or query -> (status, reply)}` for other
    routes, looked up per request."""
    text = {k: json.dumps(v).replace(ROOT_IN_REPLY, projects_dir.replace("\\", "/")) for k, v in REPLIES.items()}
    seen: list = []

    class H(BaseHTTPRequestHandler):
        def do_GET(self):
            u = urllib.parse.urlsplit(self.path)
            seen.append((u.path, dict(urllib.parse.parse_qsl(u.query))))
            body, status = text.get(u.path), 200
            if answers is not None and u.path in answers:
                status, reply = answers[u.path](dict(urllib.parse.parse_qsl(u.query)))
                body = json.dumps(reply)
            if body is None:
                self.send_error(404)
                return
            b = body.encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)

        def do_POST(self):
            # `/api/viewer/scratch-layer` (api_viewer_scratch_layer): its reply echoes what it announced
            u = urllib.parse.urlsplit(self.path)
            body = json.loads(self.rfile.read(int(self.headers.get("Content-Length") or 0)).decode("utf-8"))
            seen.append((u.path, body))
            status = 200
            if answers is not None and u.path in answers:
                status, reply = answers[u.path](body)
            elif u.path != "/api/viewer/scratch-layer":
                self.send_error(404)
                return
            else:
                reply = {"ok": True, **{k: body.get(k) for k in ("imageUid", "kind", "name", "session")}}
                if body.get("channel") is not None:   # the real route adds `channel` for an image layer only
                    reply["channel"] = body["channel"]
            b = json.dumps(reply).encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)

        def log_message(self, *a):
            pass

    srv = ThreadingHTTPServer(("127.0.0.1", 0), H)
    threading.Thread(target=srv.serve_forever, daemon=True).start()
    try:
        yield f"http://127.0.0.1:{srv.server_address[1]}", seen
    finally:
        srv.shutdown()
        srv.server_close()
