# Using Herdrel

The examples use the `C-c h` prefix from the [installation guide](../README.md#installation).
You can also run each command with `M-x`.

## Discover everything with built-in `transient` menus

- Run **`M-x herdrel-menu`** (or **`C-c h ?`**) for the top-level command hub.
- Press **`D`** in that menu or **`C-c h D`** to [diagnose your setup](troubleshooting.md#run-herdrel-doctor), even while disconnected.
- Inside `*herdrel-agents*` or `*herdrel-machines*`, press **`?`** to open the shortcut menu or **`q`** to quit the view. In Evil normal and motion states, **`g?`** or **`H`** opens the menu and **`?`** searches backward. The header and opening message show the active shortcuts.

## Monitor and jump between agents

```text
C-c h A   -> herdrel-agents          Open unified overview (agents only by default)
C-c h l   -> herdrel-list            Open unified overview (all terminals & CLI shells)
C-c h s   -> herdrel-switch          Search live terminals across projects
C-c h a   -> herdrel-next-attention  Jump to next blocked/error or unread-done agent
```

From a file or terminal, press `C-c h s` and type an address, program, name,
title, group, directory, status or blocking kind. With Orderless, try
`herdrel codex` or `codex herdrel` to match both terms. The picker uses your
Emacs completion styles with substring matching as a fallback. Press `RET`
to open the selected terminal. On an Agents or List row, the command opens
that terminal directly.

`C-c h j` searches the same way within the current local project. Both
pickers search full values even when [columns](configuration.md#terminal-fields)
are hidden or shortened. For example, `working` matches the `◐` indicator.

Both pickers use the selected frame's buffer history by default. The most
recently used group comes first. Within each group, pinned terminals lead,
followed by recently used terminals. Terminals without a live Emacs buffer
keep their status order. Parents precede children in the same group.
Children assigned to a different group stay in that group.

The current terminal comes last among siblings. If its group contains
only that terminal and its descendants, the whole group comes last.
Press `RET` without typing to switch to the first other terminal, even
when it is a child of the current one. In the native minibuffer, `M-n`
inserts just the default address for editing.
Set `(setq herdrel-switch-sort 'priority)` to restore the original order.
This setting leaves Agents, List, Next and Previous unchanged.

### Repeat terminal navigation

To repeat navigation without typing the prefix each time, enable both modes:

```elisp
(repeat-mode 1)
(herdrel-navigation-repeat-mode 1)
```

For example, `C-c h n n p a RET` moves forward twice, back once, then
to the next terminal needing attention. While repeating, **`RET` exits
navigation without sending a newline**. Press it before typing a prompt
that starts with `n`, `p` or `a`, such as `add a test`. Other keys end
the sequence and perform their usual actions. Switch and Project Switch
do not start a repeat sequence.

### Agent list controls

Inside **`*herdrel-agents*`** (unified overview shared by `herdrel-agents` and `herdrel-list`):
- **`s`** cycles through **Priority** (Needs you, Done, Working, Idle and optionally Finished), **By Group** and **By Machine**. Pinned terminals stay at the top. The machine view lists local terminals under Local and remote terminals under their Core machine names.
- Sections and sub-agent trees start expanded. **`TAB`** toggles the section or tree at point. Blocked helpers raise their parent’s priority and force the tree open.
- **`a`** toggles between agents-only and all terminals; **`f`** toggles finished terminals; **`G`** (`gG` in Evil) filters by logical group; **`m`** assigns a logical group.
- **`RET`** opens/attaches (auto-dismissing any popup child-frame); **`o`** observes read-only (never steals size from Herdr App); **`p`** pins (`herdr.pinned`); **`u`** marks unread (`herdr.seen`).
- **`n`** starts a new terminal; **`t`** starts one from `hc` templates (`templates.list`); **`S`** sends text; **`d`** shows `git diff`; **`F`** opens a file; **`q`** closes the window or popup frame.
- **`x`** removes a finished terminal record immediately. For a running terminal, it asks once before killing the program and removing its record.
- **`k`** (`D` in Evil) asks before killing the program and keeps its record.

Blocked and error rows show a one-line preview below the agent when the
program reports a message via OSC 7501. Press **`M`** on that row to read
the full message. Up and down skip previews. The status badge shows
`Perm` for permission requests, `Ask` for questions, `Auth` for authentication
and `Err` for errors, even without a message.
Set `herdrel-agents-show-messages` to `nil` to hide previews.

## Start or duplicate a terminal

Press **`n`** in Agents, List or Machines, or run **`M-x herdrel-run`**
from any buffer. Both use the same command. Herdrel asks for missing
values in this order.

1. **Machine** — Leave it empty to run locally.
2. **Group** — Leave it empty to start without a group.
3. **Working directory** — Choose a local directory. Remote launches use
   Core's default directory on the target machine.
4. **Command** — Enter a command or leave it empty for a shell. Pressing
   `RET` here starts the terminal.

The current buffer determines which questions you see. For example,
pressing `n` on a Machines row asks for **Group → Command**. In Agents
by group, pressing `n` on a named group asks for **Machine**, then
**Working directory** if local, then **Command**.

| Where you run the command | Machine | Group |
| --- | --- | --- |
| Local file buffer | Local | Ask |
| TRAMP buffer | Unique [machine mapping](configuration.md#writable-remote-editing-via-tramp) or ask | Ask |
| Herdrel terminal | Current terminal's machine | Ask |
| Agents/List by priority | Ask | Ask |
| Agents/List by group | Ask | Selected group or ask |
| Agents/List by machine | Selected machine or ask | Ask |
| Machines | Selected remote machine | Ask |

In Agents/List, a section heading or row supplies only the field you
grouped by. Pinned rows use their own value for that field. The Pinned
heading and blank lines supply neither field. In Machines, select a row.

Use **`C-u n`** or **`C-u C-c h r`** to choose both machine and group
yourself. Outside the overviews, setting `herdrel-run-inherit-machine`
to `nil` makes new terminals local by default.

Press **`N`** on a terminal row in Agents or List, or run **`M-x herdrel-duplicate`**
in a terminal buffer, to start another terminal on the same machine and in
the same group. Herdrel uses the foreground working directory, falls back
to the launch directory, and stops if neither is available. Enter a new
command or press **`RET`** for the default shell. The original process,
history and pin stay with the original terminal.

## New and resume agents

Agent launch and resume dispatch through the registered backend, so the
commands stay agent-neutral.

- **`M-x herdrel-agent-new`** (`C-c h N`) uses the same
  machine/group/working-directory defaults as `herdrel-run` and asks
  for the agent backend, then starts the backend's new-session command
  in a Core terminal.  Terminal names
  that already exist on live terminals are automatically suffixed
  (`fx`, `fx-2`, ...).  With
  `herdrel-agent-open-chat` enabled (the default), it opens only the
  Org chat view and does not create a Ghostel terminal buffer; set it
  to `nil` to open the terminal view instead.  If chat cannot attach,
  the terminal view is opened as a fallback.
- **`M-x herdrel-agent-resume`** (`C-c h O`) lists saved and live
  sessions in the current workspace directory on the selected machine,
  like fx's `/resume` picker.  With `C-u` it lists sessions from all
  workspaces on that machine.  Choosing a live session opens its
  existing terminal instead of launching a duplicate; choosing a saved
  session launches the backend's resume command in that session's
  directory and then opens chat.  Saved sessions come from the agent's
  own persisted session store (for fx, `fx sessions`), not from Herdr
  Core's finished-terminal history; fx cursor pagination is followed
  until every page is collected.
- **`M-x herdrel-agent-resume-last`** resumes the most recent session
  for the current directory without opening the picker.

From a TRAMP buffer with a unique
[`herdrel-machine-tramp-alist`](configuration.md#writable-remote-editing-via-tramp)
mapping, `herdrel-agent-new` inherits the mapped Core machine and uses
Core's default directory on that machine, matching `herdrel-run`
(only the machine is inherited).  `herdrel-agent-resume` and
`herdrel-agent-resume-last` operate on that machine as well; an
unmapped TRAMP path with no explicit machine is rejected with a clear
configuration error.  Direct Lisp calls and project launches that pass
a TRAMP path as `cwd` still strip the TRAMP prefix automatically.

For `fx`, saved sessions come from `fx sessions --all --json`, live
terminal matching uses the reported pid, new sessions run `fx`, and
resume runs `fx session resume <id>`.  Other agents plug into the same
backend interface (`:list-sessions`, `:new-command`, `:resume-command`,
`:resume-last-command`) without changing these commands.

## fx chat in Org

With an fx terminal open, **`M-x herdrel-chat-open`** (`C-c h T`) opens
a read-only Org view of its transcript.  The input area at the bottom is
editable and starts with a top-level `* ❯` heading so Org folding the
last turn never hides the prompt; `C-c C-c` is context-sensitive: on a
blocked choice line it toggles the checkbox, and in the input area it
sends.  Sending `/new` in the input area starts a new sibling agent
session with the same backend, machine, working directory and logical
group, and opens its chat view.  The chat Org buffer's `default-directory`
follows the terminal's working directory (mapped through TRAMP for
configured remote machines), so local file and project commands use the
session directory.  Session switches started from a chat
buffer (`/new`, `herdrel-agent-new`, `herdrel-agent-resume` and
`herdrel-agent-resume-last`) kill the previous chat buffer by default;
set `herdrel-chat-kill-old-buffer` to `nil` to keep the old chat
buffer.  The old Core terminal/session is left running unless
`herdrel-chat-kill-old-terminal` is set to non-nil, which invokes
`herdrel-kill-terminal` on it after the replacement session opens.
Blocked questions render as Org checkboxes and support multiple
selections or a free-text answer; answered questions stay in the
transcript as read-only checked checkboxes with any free-text answer.
User and Assistant
headings show the first meaningful content line; tool headings show the
command directly and start folded; a new turn auto-folds turns older
than the latest two.  Set
`herdrel-chat-show-tool-input` or `herdrel-chat-show-tool-output` to
show tool inputs or outputs, and see
[Architecture](architecture.md) for the backend contract.

## Send code and prompts

Use `C-c h e` to send the selection or current line, or `C-c h C` to write a
draft. See [Sending context](context.md) for formats, actions and destinations.

## Work per project (`project.el`)

Use these commands in a project recognized by `project.el`.

- **`M-x herdrel-project-run`** (`C-c h J`) starts a terminal at the project root. By default the project name becomes the group. Set `herdrel-project-auto-group` to `nil` to skip grouping.
- **`M-x herdrel-project-run-agent`** (`C-c h K`) starts `herdrel-agent-command` (default `opencode`) at the same root. Use `C-u` to choose a command.
- **`M-x herdrel-project-switch`** (`C-c h j`) selects a live local terminal by its working directory.
- **`M-x herdrel-project-list`** (`C-c h L`) opens `*herdrel-agents*` (all terminals) filtered to the current project group.

Both launch commands use the project root even on a remote machine.
For `/ssh:dev:/srv/app/`, Herdrel passes `/srv/app/` to Core. It asks
you to choose a remote machine if the TRAMP mapping is missing or ambiguous.

## Remote machines, files & uploads

- **`M-x herdrel-machines`** (`C-c h m`) lists remote Core machines (`a` add, `c` connect, `r` rename, `x` forget). Forgetting a machine leaves remote programs running. Press **`n`** on a machine to choose an optional group, then enter a command.
- **`a`** asks for an SSH target such as `devbox` from `~/.ssh/config` or `user@host:2222`, then an optional machine name. Leave the name empty to use the host name.
- **`C-u a`** lets you choose SSH or Via, specify a remote `hc` session and mark the machine as temporary. Via takes a custom connection command such as `ssh -i ~/.ssh/work user@host` and requires a machine name. The command must accept the remote shell line as its last argument and pass bytes in both directions without prompting. Temporary machines stay registered until removed.
- **`M-x herdrel-diff`** (`C-c h d`) runs `git diff` via Core `machine.exec` and opens `diff-mode` for both local and remote terminals.
- **`M-x herdrel-find-file`** (`C-c h f`) opens local files natively, mapped remote machines via TRAMP, or unmapped remote files read-only via Core `file.read`.
- **`M-x herdrel-put-file`** (`C-c h U`) — or dragging/pasting files into a terminal — uploads via `terminal.put_*` and inserts the remote path.

![Updated search.js beside the unstaged Git diff opened by herdrel-diff in Emacs](showcase/review-diff.jpg)

*After applying Pi's suggestion, press `d` on the terminal in the overview to review the changes in `diff-mode`.*

## Inside a terminal buffer

- Standard `ghostel` modes apply: **`C-c C-t`** toggles read-only Copy mode (`isearch`, selection, `M-w`), **`C-q`** forwards the next key literally to the terminal.
- In read-only mode, `goto-address-mode` is enabled automatically, and **`M-x herdrel-open-at-point`** jumps to URLs or `file:line` references.
- Standard Emacs **`bookmark-set`** / **`bookmark-jump`** and **`desktop-save-mode`** save and restore Core terminals by address (compatible with `activities.el` and `burly`).

## Lifecycle & Design

| Action | Effect |
| --- | --- |
| Delete Emacs window (`C-x 0`) | Hides the view; attach stream stays open |
| Kill terminal buffer (`C-x k`) | Detaches (`CLOSE`) silently; Core terminal keeps running |
| `M-x herdrel-kill` | Explicitly terminates the Core program (with confirmation) |
| Exit the shell or top-level program | Keeps the final output in a read-only buffer by default |
| Quit Emacs | Disconnects cleanly; all Core programs keep running |

To close the buffer on a successful exit, use
`(setq herdrel-kill-buffer-on-exit 'success)`. In Bash and Zsh, `exit`
without an argument or `C-d` can inherit the last command's nonzero exit
status. To close the buffer regardless of exit status, use
`(setq herdrel-kill-buffer-on-exit t)`. Exiting an agent started inside a
shell leaves the buffer open until the shell itself exits.

- **No `tab-bar` dependency** — Herdrel stores logical groups in Core’s `herdrel` document. Emacs manages window placement through `display-buffer-alist`.
- **Status from Core only** — Agent status (`blocked`, `error`, `working`, `done`, `idle`) comes exclusively from Core's OSC 7501 reports and turn counter; `herdrel` never scrapes terminal text.
