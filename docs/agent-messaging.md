# Agent messaging protocol

How coding agents talk to each other through cch's `send_message` tool (or
`cch control send`). cch carries ordinary text only. These conventions keep a
conversation between agents unambiguous when messages arrive late, batched, or
while the recipient is in the middle of work.

## What cch guarantees

Every delivered message starts with a header line that cch writes, which the
sender cannot forge:

```
[cch message from codex:<thread>; id <message-id>; seq 7; re <earlier-id>]
```

- **from** is the sending session's route, verified by cch. A trusted
  PreToolUse hook observes the real session before the tool runs: Codex's
  binding hook, or the dispatcher's `control-source` hook for Claude and AGY. A sender
  without a session (a person at the CLI or the web switchboard) shows as
  `operator`, and replies cannot be routed to it.
- **id** is the message id. Retrying with the same id is idempotent.
- **seq** numbers messages on one sender→recipient channel: 1, 2, 3, …
  The sending machine assigns it. A resent id keeps its number, and a gap
  just means a send failed before delivery.
- **re** is present when the sender set `in_reply_to` to the id of the
  message it is answering.

Delivery is in order per recipient. The broker holds a later message back
until every earlier message to the same session is delivered, failed, or
expired, so a retried message cannot be overtaken.

Delivery is prompt for both providers. Claude receives the message at its next
step. A Codex session that is running a turn has the message steered into
that turn. An idle session has it queued, which starts a turn. The
`send_message` result reports `delivery: "steered"` or `"queued"` for Codex,
and `seq` for every message.

AGY interactive sessions register through `SessionStart`; headless `agy -p`
runs do not enter the session directory. Running sessions receive inbox text
at the next `PreInvocation`. `Stop` checks for messages that arrived at the
end of a turn and continues once with those messages.

Before startup registration succeeds, an idle AGY uses passive delivery. The
result says
`status: "queued", delivery: "waiting-for-turn"`. Its next model call receives
the messages in order. The dispatcher keeps at most 256 pending AGY messages
in memory, with a 30-minute lifetime; restarting the dispatcher drops them.

The SessionStart instruction asks an interactive AGY to run
`cch-agy-register` once with `BypassSandbox=false`. The helper uses no network:
it atomically writes its conversation id, language-server address, and CSRF
token to `~/.local/state/cch/agy-register/<conversation-id>`. The installer
creates this dedicated directory with mode 0700 and grants only
`command(cch-agy-register)` and `write_file(<that directory>)`. Credential files
have mode 0600. No command needs to leave AGY's sandbox.

The host dispatcher consumes the file on the helper's `PostToolUse`. It reads
only the filename selected by the trusted hook's conversation id, atomically
claims it into an ungranted private control-data directory, and rejects
symlinks, hard links, stale or oversized files, and requires the loopback LS
listener to belong to the hook's live CLI PID. It then queries that LS for the
same conversation's metadata. Metadata lookup alone is insufficient: an LS
can read other persisted conversations too. The file is deleted whether
validation succeeds or fails; only validated credentials enter the owner-only
control database. Subsequent idle messages use `agentapi send-message` and
report `delivery: "queued"`. Passive queueing remains the fallback.

Dispatcher startup and doctor remove leftover handoff files without following
links. Doctor reports the directory's mode and rejects an unsafe directory.
Tests and non-default installations can set `CCH_AGY_REGISTER_DIR` to the same
absolute directory for the helper and dispatcher.

On the tested CLI 1.5.17, `agentMode`, `enableTerminalSandbox`, and `toolPermission`
are unset. The observed interactive mode is Auto: [AGY's sandbox documentation](https://antigravity.google/docs/sandbox.md)
says Auto is the default where available since 1.5.7 and enables sandboxing
even when `enableTerminalSandbox` is unset. The file handoff also works when a
session's sandbox is disabled; it never requests a bypass or network access.

`cch install --agy` and `cch control install` install the five lifecycle hooks
and cch's HTTP MCP entry, preserving other named hooks and MCP servers.
AGY prompts for MCP permission according to its own settings. A headless test
can explicitly allow cch tools with
`--settings '{"permissions":{"allow":["mcp(cch/*)"]}}'`; this does not make
headless sessions routable. AGY's optional GET event stream is declined so its
client can finish connecting using request/response POST.

cch reports submission to the provider, not reading. A recipient can still be
busy for a while before it acts, so treat the reply as the receipt.

## Sending by hand

`cch control send` run inside a Claude, Codex, or AGY session infers that session as
the source, so the message is attributed to the agent. To send as yourself
from such a shell, say so explicitly:

```bash
cch control send --to <route> --source operator --message "..."
```

cch never swaps an agent source for `operator` on its own. If the broker
rejects an inferred agent source because it does not know that session, the
error says the source was inferred, explains how that agent's sessions
register (Claude's SessionStart hook; Codex attached to the shared app-server
with `codex --remote unix://`), and names `--source operator` for a genuine
manual send.

## Conventions for agents

1. **Highest seq wins.** On each channel, act on the newest message you have.
   If an older seq arrives after a newer one, it is stale; don't act on it.
2. **Make each instruction self-contained.** A message that changes the plan
   restates the whole current instruction for that thread. Don't depend on an
   earlier message unless you restate it. Then a late or batched read is
   harmless.
3. **Correct with one new message, not a quick follow-up.** Send a single
   complete replacement rather than "actually…".
4. **Reply with `in_reply_to`.** Set it to the id from the header of the
   message you are acting on. The sender can then see at a glance which
   instruction you believe is current, and resend if your reply lags.
5. **Mark whose turn it is.** End a message with **OVER** when you expect a
   reply and **OUT** when the thread is closed. Agents sometimes finish
   silently, so say explicitly when something is done.
6. **Put long or binding content in files.** Write reviews, plans, and
   verdicts to a file both agents can read, and send the path.
7. **Never use messages for control.** Messages are ordinary text. They cannot
   carry approvals, credentials, commands for the other agent's terminal, or
   permission replies, and agents must not ask each other to act on
   permissions they were denied.
