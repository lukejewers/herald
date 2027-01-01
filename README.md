# herald

A status board for Claude Code, Codex, Pi and Antigravity CLI (`agy`)
agents running in [Rex](https://www.superlogical.com/rex) terminal
blocks via [rexel](https://github.com/dakra/rexel) (built on
[ghostel](https://github.com/dakra/ghostel)). Agents report to Emacs
through hooks and `emacsclient` (or Rex's `herald.report` client action
on remote servers). Because agents run inside persistent Rex sessions,
they survive Emacs restarts and disconnects.

## Commands

- `herald` pops up the board: one line per agent with its status
  (blocked, done, working, idle), buffer, title, model, context used,
  directory and how long it's been in that state. A blocked agent shows
  what it's waiting for instead of its title.
- `herald-control` fills the frame with the board on top and the
  current buffer below. Anything you open from the board goes in the
  bottom window. Press `q` in the board to close it and stay in the
  window below, or run `herald-control` again to get your windows back.
- `herald-launch` starts an agent in a new Rex tab in the project's
  Rex session (creating the session if needed), asking for an optional
  name to give `*claude: PROJECT (NAME)*` or `*claude: PROJECT*`. Set
  `herald-default-agent` to skip the agent prompt. `C-u` asks for a
  project. With `herald-launch-ask-name` set to nil, `C-u C-u` asks
  for a name.
- `herald-next` jumps to the agent that has waited longest. Blocked
  agents come before finished ones.
- `herald-switch-to-agent` picks an agent with `completing-read`,
  most urgent first. Ghostel's and `consult-rexel`'s buffer pickers show
  status too.
- `herald-rename` renames the current agent (or lets you pick one
  outside an agent, or with `C-u`), updating its buffer name, Rex
  block label and transcript buffer.
- `herald-kill` kills the current agent (or lets you pick one outside
  an agent, or with `C-u`), closing its Rex block and killing its
  transcript buffer too.
- `herald-transcript-toggle` swaps an agent's terminal for its
  conversation as read-only Markdown. Prompts are headings and tool calls
  are one line each. Thinking and tool output are left out. `q` goes back
  to the agent and `g` rereads the conversation. For Pi it follows the
  branch you're on. Antigravity's and Codex's transcripts are there once
  you've sent the first prompt.

The mode line shows `[2 blocked, 1 done]` when agents need you. You also
get a message when an agent you're not looking at blocks or finishes. A
finished agent goes back to idle once you look at it.

If `$EDITOR` is `emacsclient`, Ctrl+G in an agent opens its prompt in
Emacs with the transcript above it. `C-x #` sends the prompt. `C-c a t`
hides or shows the transcript.

## Board keys

| Key   | Action                                              |
|-------|-----------------------------------------------------|
| `RET` | Visit the agent                                     |
| `o`   | Show the agent, staying on the board (also `C-o`)   |
| `N`   | Move to the next blocked or finished agent          |
| `a`   | Launch an agent in this agent's project             |
| `t`   | Show the transcript                                 |
| `v`   | Magit status for the agent's directory, or Dired    |
| `j`   | Dired for the agent's directory                     |
| `r`   | Rename the agent                                    |
| `k`   | Kill the agent (closes its Rex block)               |
| `g`   | Refresh                                             |
| `q`   | Close the board                                     |

From the popup, `RET`, `a`, `t`, `v` and `j` close the board and open in
the window you came from. `v` and `j` use the agent's current directory,
which may be a worktree. `a` uses the directory the agent was launched in.

## Install

Requires Emacs 29.1+, [rexel](https://github.com/dakra/rexel) (and
[ghostel](https://github.com/dakra/ghostel) + a Rex server), `jq` and
`timeout`.

```elisp
(use-package herald
  :vc (:url "https://github.com/lukejewers/herald")
  :after rexel
  :bind-keymap ("C-c a" . herald-command-map)
  :config
  (herald-mode 1))
```

| Key         | Command                    |
|-------------|----------------------------|
| `C-c a a`   | `herald-launch`            |
| `C-c a b`   | `herald-switch-to-agent`   |
| `C-c a k`   | `herald-kill`              |
| `C-c a l`   | `herald-control`           |
| `C-c a C-b` | `herald`                   |
| `C-c a n`   | `herald-next`              |
| `C-c a r`   | `herald-rename`            |
| `C-c a t`   | `herald-transcript-toggle` |

`herald-mode` starts an Emacs server if one isn't running, and also
registers the `herald.report` Rexel client action. Because Rex tags every
terminal block with `REX_BLOCK`, agents running in any attached Rex
session are tracked—even those started before `herald-mode` was
enabled or surviving an Emacs restart once you re-attach with
`rexel-attach` / `rexel-attach-all`.

Agents started with `herald-launch` need no other setup. Claude Code
gets this repo as a plugin and `bin/herald-statusline` as its status
line, for that session only. Codex gets `bin/herald-hook` as its
hooks through `-c`. Codex runs a hook only once you've trusted it, so
the first time it says "Hooks need review" for herald's 8 hooks:
review them, or pick "Trust all and continue". It remembers, until the
hooks change. `/hooks` in Codex shows them again. Pi gets
`pi/herald.ts`. Antigravity gets `bin/herald-statusline` as its
status line through `--settings`, wrapping yours from
`~/.gemini/antigravity-cli/settings.json` if you have one.

### Agents started by hand

To track agents you start yourself in any Rex terminal (in Emacs via
`rexel`, or in Rex.app and later attached in Emacs), install the
integrations once. Outside a Rex terminal (`REX_BLOCK` unset) they do
nothing.

```sh
claude plugin marketplace add lukejewers/herald
claude plugin install herald@herald
pi install git:github.com/lukejewers/herald
```

Then set `herald-load-integrations` to nil so launched agents don't
load them twice.

Plugins can't set a status line, so to get the Model and Context columns,
point `statusLine` in `~/.claude/settings.json` at the wrapper. Pass your
own status line command, if you have one:

```json
"statusLine": {
  "type": "command",
  "command": "~/projects/herald/bin/herald-statusline '~/bin/my-statusline'"
}
```

For Codex, add the hooks to `~/.codex/hooks.json`, then trust them in
`/hooks`. Start Codex with `--no-daemon` (see [How it works](#how-it-works)).

```json
{
  "hooks": {
    "SessionStart": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex"}]}],
    "UserPromptSubmit": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex"}]}],
    "PermissionRequest": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex"}]}],
    "PostToolUse": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex"}]}],
    "PostModelRequest": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex", "async": true}]}],
    "Stop": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex"}]}],
    "Interrupt": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex", "timeout": 3}]}],
    "SessionEnd": [{"hooks": [{"type": "command", "command": "~/projects/herald/bin/herald-hook codex", "timeout": 3}]}]
  }
}
```

Antigravity reports only through its status line, so for `agy` that's
the whole integration. Add this to `~/.gemini/antigravity-cli/settings.json`.
`stack_with_default` keeps agy's own status line. If you have a status line
command of your own, pass it as above instead.

```json
"statusLine": {
  "type": "command",
  "command": "~/projects/herald/bin/herald-statusline",
  "stack_with_default": true
}
```

### Remote Rex servers

On a remote Rex server where `emacsclient` cannot reach your local Emacs,
`bin/herald-send` falls back to calling Emacs's `herald.report`
client action over Rex (`rex do herald.report`). Set `rexel-client-label`
(e.g. `"emacs"`) and `REX_CLIENT=emacs` (or `HERALD_CLIENT=emacs`) in
`rexel-environment` so remote hooks always reach your Emacs even while
another client owns the block.

## Options

- `herald-agent-commands`: agents `herald-launch` offers, as
  `(NAME PROGRAM ARGS...)`. Default `claude`, `codex`, `pi` and `agy`.
  Run by the Rex server through your shell's environment, without shell
  parsing.
- `herald-default-agent`: agent name from `herald-agent-commands` that
  `herald-launch` starts without prompting. Default nil (ask each time).
- `herald-host`: default Rex server label for `herald-launch`.
  Default nil (this machine's Rex server).
- `herald-session-function`: function returning the Rex session label
  for a launched agent's directory. Default `herald-project-session-label`
  (one session per project, matching `rexel-project`). Nil creates a new
  session per launch.
- `herald-launch-ask-name`: always ask for a name. Default t.
- `herald-interactive-shell`: read interactive shell startup files (such
  as `~/.zshrc` or `~/.bashrc`) when launching agents, so settings like
  `$EDITOR` apply. Default t.
- `herald-load-integrations`: pass the plugin and extension flags
  when launching. Default t.
- `herald-claude-statusline`: wrap Claude Code's status line when
  launching. Default t.
- `herald-notify-function`: called with the agent. Default echoes a
  message.
- `herald-notify-statuses`: which statuses notify. Default
  `(blocked done)`.
- `herald-refresh-interval`: seconds between board redraws. Default 10.
  Nil redraws only when an agent reports.
- `herald-control-child-frame`: show the `herald-control` board in a
  child frame on graphical Emacs so the agent terminal below is not
  resized. Default t.
- `herald-transcript-major-mode`: mode for transcripts. Default
  `markdown-mode` if installed.
- `herald-transcript-with-prompt`: show the transcript above Ctrl+G
  prompts. Default t.
- `herald-start-server`: start an Emacs server. Default t.

## How it works

Rex automatically sets `REX_BLOCK` (such as `block:<uuid>`) in every
terminal block it creates, and `rexel` exposes that same ID through
`rexel-block-id` and `rexel-block-buffer`. `bin/herald-hook` sends
each hook event to Emacs with `emacsclient --eval '(herald-report
ID JSON)'` (falling back to `rex do herald.report` when `emacsclient` is
unavailable). Outside a Rex terminal `REX_BLOCK` is unset, so the hook
exits straight away. It always exits 0 and times out after 5 seconds, so
a missing Emacs never holds up the agent.

| Hook event                  | Status                                      |
|-----------------------------|---------------------------------------------|
| `SessionStart`              | idle                                        |
| `UserPromptSubmit`          | working                                     |
| `PostToolUse`               | working                                     |
| `PostToolUseFailure`        | working                                     |
| `Notification`              | blocked, if it's asking for permission      |
| `PermissionRequest` (Codex) | blocked                                     |
| `Stop`                      | done                                        |
| `StopFailure`               | done                                        |
| `Interrupt` (Pi, Codex)     | idle                                        |
| `SessionEnd`                | removed, except after `/clear` or `/resume` |

Claude Code has no hook for interrupts, so herald also watches your
keys via `ghostel--on-user-input`. Esc or C-c marks the agent idle, and
any other key marks a blocked agent working. The next hook event corrects
these guesses. One case stays wrong: answering "No" to a permission
prompt leaves the agent marked working until you send it something.

A `claude -p` started by an agent inherits its `REX_BLOCK`. Reports carry
the process ID, so Emacs ignores the child while the agent itself is
running.

Codex can run sessions in a shared background server, which a Codex in
another block may have started. That server wouldn't have this block's
`REX_BLOCK` to give the hooks, so `herald-launch` starts Codex with
`--no-daemon`. Codex's process ID comes from the hook's parent. Codex
sets the terminal title to its directory, so its Title column stays blank
unless a permission prompt is showing.

Antigravity has hooks, but none for permission prompts, and herald
can't load them for one session. Instead `bin/herald-statusline`
reports the agent state from agy's status line: working while it's busy,
blocked while a tool approval is showing, and done when it goes back to
idle. The status line runs at most every 300ms, so a very short turn may
not show as working. Antigravity has no session end either, so an agent
you quit stays on the board until you kill its buffer. It sets no
terminal title, so the Title column shows its conversation title instead.

Claude Code's hooks don't include the model or context use. For Claude
Code these come from `bin/herald-statusline`, which forwards them to
Emacs and then runs your own status line. For Pi, `pi/herald.ts`
reads them after each turn. For Codex, `bin/herald-hook` takes them
from each model request, using Codex's model cache for the model's name
and context window. Both columns are blank until the first reply and just
after a compaction.

## Development

```sh
make check
```

Byte-compiles with warnings as errors, then runs the tests.
