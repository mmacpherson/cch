#!/usr/bin/env bash
# Claude Code entry point; rendering is shared with AGY.
repo_renderer="$(dirname -- "${BASH_SOURCE[0]}")/../resources/statusline-render.sh"
if [ -f "$repo_renderer" ]; then
    exec bash "$repo_renderer" claude-code
fi
exec bash "$HOME/.local/share/cch/statusline-render.sh" claude-code
