// What a plugin install / update / remove reply asks the user to restart (Settings → Plugins).
//
// Two processes hold a plugin's handlers when the task runner is on, and a backend restart ADOPTS the
// runner rather than replacing it (docs/RUNNER.md). So "restart the server" alone leaves the runner on
// the old handler — the new form then drives the old code. The server says which restarts are needed
// (`api/src/plugins_api.jl` → `_plugin_restart_reply`); this turns that into the one line the panel shows.

export interface PluginRestartReply {
  restartRequired?: boolean
  runnerRestartRequired?: boolean
}

export function pluginRestartHint(r: PluginRestartReply | null | undefined): string | null {
  if (!r) return null
  if (r.runnerRestartRequired)
    return 'Restart the server, then the task runner row.'
  if (r.restartRequired) return 'Restart the server to pick up the update.'
  return null
}
