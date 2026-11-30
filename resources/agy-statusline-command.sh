#!/usr/bin/env bash
# AGY entry point; the shared renderer captures with X-CCH-Agent: agy.
exec bash "$(dirname -- "${BASH_SOURCE[0]}")/statusline-render.sh" agy
