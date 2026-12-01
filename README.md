# cch — Common Craft Hall

**A local-first control plane for collaborating coding agents.**

cch discovers and coordinates native Claude Code and Codex sessions across one
or more machines, and incorporates supported AGY lifecycle and usage
observations. Execution, credentials, transcripts, approvals, and terminal
control remain with each provider's native runtime.

The project began as a Claude Code hook framework (hence the name: cch was
originally `claude-code-hooks`). Hooks remain a first-class
capability, but they are now one part of a broader system for agent presence,
ordinary-text routing, execution events, and shared usage forecasts.

## What cch does

- Registers live native agent sessions automatically.
- Gives sessions readable names while routing by opaque identifiers.
- Sends ordinary text between supported agents on the same or different
  paired runners.
- Opens a provider's exact native session URL when the provider advertises one.
- Presents runner-local events, hooks, and usage in one web application.
- Presents fleet-wide agents, normalized activity, and usage in an authenticated
  operator application.
- Keeps raw provider data local unless a deliberately normalized observation is
  part of the fleet contract.

cch is not an agent runtime, terminal proxy, transcript store, or provider
credential broker. If the control plane is unavailable, native agents continue
to run locally.

## Architecture at a glance

```mermaid
flowchart TB
    agents["Claude / Codex / AGY"]
    local["Local cch server"]
    sqlite[("Local SQLite<br/>events and usage history")]
    broker["Central broker"]
    postgres[("Postgres<br/>presence and delivery metadata")]
    web["Authenticated fleet web application"]

    agents -->|"Native hooks, MCP, app-server APIs"| local
    local --- sqlite
    local -->|"Outbound authenticated runner connection"| broker
    broker --- postgres
    broker --> web
```

Each machine is a **runner**. A runner discovers its local sessions and makes
only sanitized presence and supported observations available to the broker.
Messages are leased to a destination runner, delivered through the provider's
native input mechanism, acknowledged idempotently, and not retained as durable
message bodies.

See [ARCHITECTURE.md](ARCHITECTURE.md) for the system boundaries and
[the proof-of-concept record](docs/native-control-plane-poc.md) for the tested
Claude/Codex vertical slice.

## Quick start

### Prerequisites

- JDK 21+ with `jlink` (on macOS, Apple's `/usr/bin/jlink` is only a stub:
  put a real JDK first on `PATH` for `just build`, e.g. Homebrew's
  `$(brew --prefix openjdk)/bin`)
- [Clojure CLI](https://clojure.org/guides/install_clojure) (`clj`)
- SQLite
- At least one supported provider CLI

### Install the local application

```bash
git clone <repository-url> cch
cd cch
just build
scripts/install
cch init
cch install --all
cch control install
cch install-service
# Run the OS activation command printed by cch install-service.
```

`cch install --all` detects available providers and installs cch-owned lifecycle
observation entries. `cch control install` adds automatic Claude/Codex/AGY session
registration and their narrowly scoped MCP routing tools. Neither command
enables a provider's proprietary Remote Control feature, copies provider
credentials between machines, or requires per-session pairing.
AGY startup registration captures its own local language-server credentials;
see [agent messaging](docs/agent-messaging.md) for its explicit registration
command and passive-delivery fallback.

`scripts/install` deploys each build into its own directory under
`~/.local/share/cch/runtimes/`, switches the `runtime` symlink atomically, and
restarts the cch services. The newest three builds are kept. A running process
keeps using the build it started from, because replacing a JVM's files in
place breaks its ability to start child processes. If that happens anyway, for
example after an in-place JDK upgrade, `cch serve` notices repeated spawn
failures, reports them under `spawn` in `/health`, and exits so its service
manager starts a fresh process.

Open the runner-local application at `http://127.0.0.1:8888/` after starting
the installed service. It listens on loopback only (IPv4 and IPv6) because it
serves hook dispatch and local activity; set `CCH_HOST` (or `cch serve --host`)
only if you deliberately want it reachable from the network, and `cch doctor`
will warn while it is. Fleet operation additionally requires a deployed broker
and a one-time runner pairing; deployment credentials and machine identities do
not belong in this repository.

## Command surface

| Command | Purpose |
|---------|---------|
| `cch init` | Initialize local state and project configuration |
| `cch install --all` | Provision every supported provider found on this runner |
| `cch uninstall` | Remove cch-owned provider configuration |
| `cch list` | List built-in hooks and their state |
| `cch log` | Query local execution events |
| `cch attention` | Report time agents spent waiting for the operator |
| `cch doctor` | Check local provider observation wiring |
| `cch control install` | Install automatic session registration and routing tools |
| `cch control pair` | Persist a one-time runner credential and install its service |
| `cch control sessions` | List sanitized native session presence |
| `cch control send` | Send ordinary text to a registered session |
| `cch control doctor` | Check pairing, supervision, and native capabilities |
| `cch serve` | Run the local dispatcher and web application |
| `cch install-service` | Install OS-native supervision for the local server |
| `cch control broker` | Run the central broker (Postgres-backed) |
| `cch install-broker-service` | Install a systemd user unit for the broker |

Run `cch <command> --help` or `cch control --help` for details.

## Deploy the broker

Fleet operation needs one broker reachable by every paired runner. It is the
same artifact as everything else — `cch control broker` — configured entirely
through environment variables, so the repository ships the generic deploy
primitives while your secrets and host identities stay out of it.

1. Provide configuration. Copy
   [`resources/cch-control-broker.env.example`](resources/cch-control-broker.env.example)
   to `~/.config/cch-control-broker.env` and fill in the Postgres connection,
   the accepted runner tokens, and (optionally) the Cloudflare-Access web
   switchboard. Every variable the broker reads is documented there.

2. Pick a supervision path:
   - **Runtime + systemd** (simple hosts): `cch install-broker-service`
     (optionally `--host`/`--port`), then run the printed
     `systemctl --user enable --now cch-control-broker`.
   - **Container** (isolated server deploys): build the image from the
     [`Containerfile`](Containerfile) and run it with the broker subcommand;
     [`resources/service/cch-control-broker.container`](resources/service/cch-control-broker.container)
     is a hardened podman Quadlet to install under
     `~/.config/containers/systemd/`.

3. Verify `http://<host>:<port>/health` reports `status: ok` and the expected
   runner count, then complete `cch control pair` on each runner.

Both paths read the same env file, so an environment-specific wrapper only has
to supply that file and choose a path.

## Usage summaries

The local status-line API, native usage popup and local/hosted web pages use
`cch.usage-summary` for their quota-window summaries. Burn rate means the
selected quota's percentage-point change per hour between the first and last
reports available in the preceding 20 minutes, with at least one minute of
coverage. It never converts five-hour consumption into weekly consumption.
Unchanged reports can establish zero; insufficient recent reports produce no
rate. Weekly meters advance in coarse ticks, so a measured zero does not prove
that no requests ran.

Claude Code and AGY also share one status-line renderer: model, context,
weekly burn, then separate `5h` and `7d` fields showing percentage **used**,
forecast percentage at reset and time until reset. Current usage comes from
the live provider payload; estimates come from `/forecast?agent=...`. If the
server is unavailable, current usage and reset times remain visible. Cached
forecasts for a different reset or below fresh live usage stay hidden until
refreshed.

Codex 0.172+ can use the same renderer through an experimental, lightweight
stdio MCP provider. Its emitted UI uses the 0.172 release contract.
With the shared Codex app server running, opt in using
`cch codex-statusline`. It enables the feature and selects the provider through
Codex's atomic config API, preserving the three previous settings in an
owner-only sidecar. Reopen existing TUIs if the footer has not switched.
Once a refresh-capable worker is running, provider/UI updates from `cch codex-statusline` or
`scripts/install` updates take effect on its next footer read, without restarting
the worker, the app server, or agent turns. Source files are replaced atomically;
an update that cannot load retains the last working implementation. Updating the installed
files cannot retrofit workers started before this refresh support: reopen those
TUIs once. Codex's MCP reload and provider reselection can retain those workers.
Repeated installation refreshes the files while preserving a provider you selected
after the original opt-in.
Changes to the transport loop or refresh mechanism itself still require a worker restart.
`cch codex-statusline --uninstall` restores the previous selection and settings;
a provider selected afterward is preserved. The original built-in item list
is retained. Footer reads never publish usage snapshots or send messages.

The summary includes its as-of time, most recent report time, observation age,
actual burn interval and local/fleet scope. Local views share a cached window
bundle; the hosted view uses fleet observations. Different scope or refresh
times can therefore still produce different values. Expired windows remain
unavailable until a current-window observation arrives, rather than inventing
zero usage after a reset. Forecast model selection is unchanged.

## Hooks and observations

Hooks are local policy and observation functions. They run inside the long-lived
cch server, so a JVM is not started for every provider event.

Built-in examples include:

| Hook | Role |
|------|------|
| `scope-lock` | Ask before editing outside the configured worktree scope |
| `protect-files` | Deny edits to configured sensitive files |
| `command-guard` | Apply command policy before shell execution |
| `push-gate` | Run configured quality gates before an agent pushes |
| `context-governor` | Observe and manage context pressure |
| `event-log` | Record supported lifecycle events locally |

Hook policy is configured globally in `~/.config/cch/config.yaml` or per project
in `.cch-config.yaml`:

```yaml
hooks:
  scope-lock:
    allowed-paths:
      - src/
      - test/
  push-gate:
    gates:
      - just lint-all
      - just test
```

Provider lifecycle payloads may include prompts, commands, paths, and other
sensitive data. The complete event log stays in the runner's local SQLite
database. Fleet federation publishes purpose-built activity and usage
observations rather than copying the raw event tables.

Event diagnostic payloads (`events.extra`) have a 64 KiB UTF-8 size cap at
insertion. Oversized payloads retain event identity fields and bounded previews
as valid JSON, with `cch_payload_truncation` recording original bytes and the
limit. This includes Bash output and collections of short strings. Hook inputs,
tool execution, decisions, context snapshots, and usage observations are unchanged.
The universal `event-log` observer retains prompts subject to this cap. Other
named `UserPromptSubmit` hooks keep at most 512 prompt characters plus a
truncation marker and `cch_prompt_preview` metadata. These useful previews
remain available when the observer is disabled, without duplicating large prompts.

Override the storage limit in the global config and restart the server:

```yaml
log:
  max-payload-bytes: 65536
```

The value must be an integer of at least 1024 bytes; invalid settings use the
default. This limit controls newly inserted diagnostics, independently of the
age-based retention below.

`cch serve` prunes that database once a day so it does not grow without limit.
Stored payloads are cleared after 30 days, leaving the event row (time, session,
hook, tool, decision) for statistics; event rows are deleted after a year and
legacy context snapshots after 91 days. Usage observations are kept. Change a
horizon, or set it to `0` to turn that rule off, in the global config:

```yaml
retention:
  enabled: true
  event-payload-days: 30
  event-days: 365
  context-snapshot-days: 91
```

Pruned space is reused by later events, and the server also compacts the file
while idle: once no event has been logged for 30 minutes, it rebuilds the file
if two weeks have passed since the last time or free space has reached 30% of
it. Events logged during those seconds wait in the writer's queue. The settings
are `compact-interval-days`, `compact-free-fraction` and `compact-idle-minutes`
under `retention:`; `0` turns a trigger off.

`cch retention` shows what a pass would change, `cch retention --run` runs one
now, and `cch retention --vacuum` compacts on demand.

## Native authority and security boundaries

- Provider logins remain on the runner that executes the provider CLI.
- cch accepts ordinary text for agent-to-agent routing, not terminal input,
  approval decisions, commands, or credentials.
- Runners authenticate to the broker with one-time machine pairing credentials;
  starting an agent does not create another login chore.
- The hosted operator application has a separate human authentication boundary.
- Broker storage contains presence, delivery state, aliases, and normalized
  observations; it is not the source of truth for native session history.
- Exact session URLs link back to native provider interfaces for transcripts,
  approvals, and richer control.

## Repository-name migration

The project and repository were formerly named `claude-code-hooks`. The CLI,
configuration directory, data directory, service names, and Clojure namespaces
were already `cch`, so no local state migration is required.

For an existing checkout:

```bash
git remote set-url origin git@github.com:<owner>/cch.git
# Renaming the checkout directory is optional. If you do, refresh installed links:
scripts/install
```

Existing Beads issue identifiers retain their historical prefix. They are
stable record identifiers, not the current product name.

## Development

```bash
just test
just lint-all
clj -M:cli --help
```

This is a public repository. Tests, fixtures, documentation, issue records, and
commit messages must use synthetic identities, hosts, paths, URLs, and secrets.
