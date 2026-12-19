"""Every route that asks a browser window and waits for its answer replies before the MCP client gives up.

`/api/viewer/view`, `/roi`, `/screenshot`, `/open`, `/plots/*` and `/landscape/request` broadcast a
request and wait up to a `_…_TIMEOUT_S` constant (api/src/viewer_request.jl, landscape_api.jl) for a
window to answer, then reply `{reason: "no_viewer" | "not_on_screen" | …}`. If the client's HTTP
timeout for that call is not above the wait, the agent gets "HTTP 0 … timed out" instead (#3157).

The waits are read from the Julia source, and the routes from server.jl, so a new ask route or a
longer wait fails here until the client covers it.
"""
import pathlib
import re
import unittest
from unittest import mock

from cecelia_mcp.client import ALLOWED_ROUTES, CeceliaClient

REPO = pathlib.Path(__file__).resolve().parents[2]
API_SRC = REPO / "api" / "src"
# How a route waits on a browser: these helpers take the wait as their last argument.
ASK_CALL = re.compile(r"\b(_ask_viewer|_ask_browser|_ask_plot|_await_viewer_request)\(")


def _julia_constants() -> dict[str, float]:
    out = {}
    for f in API_SRC.glob("*.jl"):
        for m in re.finditer(r"^const (_\w+_TIMEOUT_S)\s*=\s*([\d.]+)", f.read_text(encoding="utf-8"), re.M):
            out[m.group(1)] = float(m.group(2))
    return out


def _function_bodies() -> dict[str, str]:
    """Top-level `function name(...)` … `end` bodies of api/src."""
    out = {}
    for f in API_SRC.glob("*.jl"):
        for m in re.finditer(r"^function (\w+)\(.*?^end\b", f.read_text(encoding="utf-8"), re.M | re.S):
            out[m.group(1)] = m.group(0)
    return out


def ask_route_waits() -> dict[str, float]:
    """route → the longest browser wait its handler can make, in s."""
    consts, bodies = _julia_constants(), _function_bodies()
    server = (API_SRC / "server.jl").read_text(encoding="utf-8")
    routes = re.findall(r'"(/api/[^"]+)"\s*=>\s*\(req, body_bytes\)\s*->\s*\((\w+)\(', server)
    out = {}
    for path, fn in routes:
        body = bodies.get(fn, "")
        if not ASK_CALL.search(body):
            continue
        waits = [consts[c] for c in re.findall(r"\b(_\w+_TIMEOUT_S)\b", body) if c in consts]
        assert waits, f"{path} ({fn}) asks a browser but names no _…_TIMEOUT_S constant"
        out[path] = max(waits)
    return out


def _client_timeout(path: str) -> float:
    """The HTTP timeout the observer client passes for a POST to `path`."""
    c = CeceliaClient(base_url="http://127.0.0.1:1")
    with mock.patch("cecelia_mcp.client.http_json", return_value={}) as hj:
        c._request("POST", path, body={})
    return hj.call_args.args[5] if len(hj.call_args.args) > 5 else hj.call_args.kwargs["timeout"]


class AskTimeoutTest(unittest.TestCase):
    def test_finds_the_ask_routes(self):
        waits = ask_route_waits()
        for p in ("/api/viewer/view", "/api/viewer/roi", "/api/viewer/screenshot", "/api/viewer/open",
                  "/api/viewer/plots/image", "/api/viewer/plots/view", "/api/viewer/plots/arrange",
                  "/api/viewer/landscape/request"):
            self.assertIn(p, waits)

    def test_every_allowed_ask_route_is_listed(self):
        from cecelia_mcp.client import ASK_ROUTES
        asked = {p for p in ask_route_waits() if ("POST", p) in ALLOWED_ROUTES}
        self.assertEqual(asked - ASK_ROUTES, set())

    def test_client_waits_longer_than_every_ask_route(self):
        # a margin for the reply itself to travel (a screenshot's PNG, a landscape's tiles)
        for path, wait in ask_route_waits().items():
            if ("POST", path) not in ALLOWED_ROUTES:
                continue
            with self.subTest(path=path):
                self.assertGreaterEqual(_client_timeout(path), wait + 5.0,
                                        f"{path} waits {wait:g} s for a window")


if __name__ == "__main__":
    unittest.main()
