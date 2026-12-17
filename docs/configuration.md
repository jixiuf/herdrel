# Configuration

[Options](#all-defcustom-options) · [Terminal fields](#terminal-fields) · [Buffer names](#custom-buffer-names) · [Program recognition](#program-recognition) · [Examples](#optional-configuration-examples)

All optional features are opt-in and built on Emacs's own extension points.

## Optional Minor Modes (off by default)

- **`(herdrel-navigation-repeat-mode 1)`** — With Emacs `repeat-mode` enabled, repeat terminal navigation using `n`, `p` and `a`. Press `RET` before typing a prompt that starts with one of these letters. Herdrel leaves the global `repeat-mode` setting unchanged.
- **`(herdrel-mode-line-mode 1)`** — Adds a clickable status summary (e.g. `[H:1! 2✓ 1…]`) to `global-mode-string` (`mouse-1` jumps to next attention, `mouse-3` opens `herdrel-list`). Set `herdrel-mode-line-show-when-idle` to `t` to keep `[H:0]` visible when idle.
- **`(herdrel-notify-mode 1)`** — Sends desktop notifications via built-in `notifications.el` when a background (non-focused) agent becomes `blocked`/`error` or finishes a turn, and optionally plays asynchronous attention sounds (Herdr App's bundled `done.mp3` / `request.mp3`, Emacs bell, or custom audio files) when `herdrel-notify-sound` is enabled. Preview sounds anytime with `M-x herdrel-play-sound`.

## All `defcustom` Options

**Connection, Persistence & Hooks**

| Variable | Default | Description |
| --- | --- | --- |
| `herdrel-hc-executable` | `nil` | Path to `hc` binary (`nil` auto-detects `exec-path`, then `~/.local/bin/hc`) |
| `herdrel-doctor-update-timeout` | `10` | Positive number of seconds to wait for a manual Core release check (`u` in Doctor) |
| `herdrel-kill-buffer-on-exit` | `nil` | Keep the buffer (`nil`), kill it on exit code zero (`'success`), or kill it whenever Core marks the terminal finished (`t`). Disconnects and pending restarts keep the buffer open. |
| `herdrel-auto-reconnect` | `t` | Automatically reconnect and reattach open buffers after an unexpected drop |
| `herdrel-rpc-log-size` | `200000` | Maximum characters in the hidden RPC log. Set to `0` before connecting to stop recording. View recorded events with `M-x herdrel-show-events`. |
| `herdrel-reconnect-delays` | `'(1 2 4 8 15 30)` | Backoff schedule (seconds) for reconnect attempts |
| `herdrel-document-name` | `"herdrel"` | Core document name for logical groups (never set to `"herdr-app"`) |
| `herdrel-default-env` | `(:TERM "xterm-256color" :COLORTERM "truecolor" :TERM_PROGRAM "herdr")` | Default environment variables passed to `terminal.run` (`COLORFGBG` is auto-added from theme background) |
| `herdrel-open-terminal-display` | `'same-window` | How Herdrel displays unshown terminals and org chat buffers (including `herdrel-agent-new`, `herdrel-agent-resume`, `/new` and `herdrel-chat-open`): `'same-window`, `'fullscreen`, or `'default` (always reuses visible windows and respects `display-buffer-alist`) |
| `herdrel-status-change-hook` | `nil` | Called with `(ADDRESS OLD-STATUS NEW-STATUS RECORD)` on OSC 7501 changes |
| `herdrel-turn-finished-hook` | `nil` | Called with `(ADDRESS TURN RECORD)` when a turn completes |

**VT, Contrast & Flow Control**

| Variable | Default | Description |
| --- | --- | --- |
| `herdrel-vt-buffer-name-fields` | `'(name program address)` | Ordered [terminal fields](#terminal-fields) in the buffer name |
| `herdrel-vt-buffer-name-function` | `nil` | Optional [custom naming function](#custom-buffer-names) returning the complete buffer name |
| `herdrel-vt-buffer-name-format` | `"*herdrel: %s*"` | Outer format string. `%s` expands to the label built from the selected fields. |
| `herdrel-vt-attach-history` | `2000` | Scrollback history lines requested on `terminal.attach` |
| `herdrel-vt-chunk-budget` | `32768` (32 KiB) | Max bytes fed to VT per event-loop slice before yielding to Emacs |
| `herdrel-vt-credit-batch` | `32768` (32 KiB) | Consumed bytes threshold for returning batched `CREDIT` frames |
| `herdrel-vt-resize-debounce` | `0.15` | Debounce delay (seconds) for outbound `RESIZE` / `FACTS.size` |
| `herdrel-vt-main-screen-rows-resize` | `'grow-only` | Height-only main-screen resize policy (`'grow-only`, `'ignore`, `'always`, or positive defer seconds); entering alt-screen always syncs exact dimensions |
| `herdrel-vt-minimum-contrast` | `4.5` | Minimum WCAG 2.1 contrast ratio enforced on low-contrast foregrounds (keeps CLI output legible on light themes without darkening the background), or `nil` to disable |
| `herdrel-vt-hide-cursor-while-streaming` | `0.15` | Quiet delay (seconds) to hide the Emacs cursor during active output bursts (guards Evil cursor refresh too), or `nil` to disable |
| `herdrel-vt-osc52-agents` | `nil` | Optional allowlist of agent/program names (e.g. `'("codex" "claude")`) permitted to write clipboard via OSC 52 buffer-locally (`nil` leaves `ghostel-enable-osc52` as-is) |
| `herdrel-vt-readonly-goto-address` | `t` | Enable `goto-address-mode` in read-only Copy/Emacs terminal modes |

**UI, Notifications, Remote & Ecosystem**

| Variable | Default | Description |
| --- | --- | --- |
| `herdrel-agents-default-sort` | `'priority` | Default `herdrel-agents` / `herdrel-list` grouping: `'priority`, `'group` or `'machine` |
| `herdrel-programs-file` | `nil` | Optional local [program name overrides](#program-recognition) in Herdr App JSON format |
| `herdrel-agents-columns` | `'(pin program group name cwd-name address status-duration status)` | [Terminal fields](#terminal-fields) in display order |
| `herdrel-switch-sort` | `'recent` | Order groups and terminals by buffer recency in Switch and Project Switch. Set to `'priority` for the original pin and status order |
| `herdrel-switch-columns` | `'(pin address program name cwd status)` | Columns in Switch and Project Switch |
| `herdrel-agents-column-separator` | `" │ "` | Divider between columns. Set to `"  "` for a borderless table. |
| `herdrel-agents-section-spacing` | `nil` | Set to `t` for one visual blank line between sections in Agents and List. Cursor movement skips the gap. |
| `herdrel-agents-fold` | `nil` | Sections and sub-agent trees start expanded. Set to `t` to fold them by default in all three views. |
| `herdrel-agents-include-non-agents` | `nil` | Include live non-agent shells in `herdrel-agents` by default (`herdrel-list` always passes `:all t`) |
| `herdrel-ui-popup-child-frame` | `nil` | Display Agents, List and Machines in a shared child frame on graphical displays |
| `herdrel-ui-child-frame-parameters` | `((width . 0.72) (height . 0.60) ...)` | Frame parameters for `herdrel-ui-popup-child-frame` |
| `herdrel-notify-sound` | `nil` | Optional sound alerts in `herdrel-notify-mode`: `nil`, `t` (`done` & `blocked`), `'done`, or `'blocked` |
| `herdrel-notify-sound-when-visible` | `nil` | Play attention sound even when the terminal buffer is visible in a focused frame |
| `herdrel-notify-sound-done` | `'bundled` | Done sound: `'bundled` (`assets/sounds/done.mp3`), `'bell`, custom file path, or `nil` |
| `herdrel-notify-sound-blocked` | `'bundled` | Blocked/error sound: `'bundled` (`assets/sounds/request.mp3`), `'bell`, custom file path, or `nil` |
| `herdrel-notify-sound-players` | `afplay`/`paplay`/`pw-play`/`ffplay`/`mpg123`/`mpv` | Ordered list of asynchronous audio players tried for MP3/audio files |
| `herdrel-project-auto-group` | `t` | Auto-tag `herdrel-project-run` terminals with the project name |
| `herdrel-agent-command` | `"opencode"` | Command for `herdrel-project-run-agent` (empty for a shell) and initial input for Send Context → Run (requires a command) |
| `herdrel-mode-line-show-when-idle` | `nil` | Show `[H:0]` in `herdrel-mode-line-mode` when no agents are active/unread |
| `herdrel-run-inherit-machine` | `t` | Inherit the current buffer’s machine for interactive `herdrel-run`. Set to `nil` to default to local execution. |
| `herdrel-machine-tramp-alist` | `nil` | Optional `(MACHINE . "/ssh:host:")` mapping for remote TRAMP cwd & editing |
| `herdrel-put-chunk-size` | `524288` (512 KiB) | Chunk size for `terminal.put_chunk` uploads (Core max 1 MiB) |
| `herdrel-evil-setup` | `t` | Install overview and compose bindings when `evil` is loaded |

## Agents and List fonts

Use `M-x customize-face RET herdrel-agents-default RET` to change the font in
both overviews. By default they use the buffer’s normal font. To use
your Emacs UI font at 90% size, add this to your init file:

```elisp
(custom-set-faces
 '(herdrel-agents-default ((t (:inherit variable-pitch :height 0.9)))))
```

The shared column headings use `herdrel-agents-column-header` (bold by
default). Status colors and column formatters still apply. These faces
leave terminal buffers and completion candidates alone.

In graphical frames, Herdrel measures the customized table font in
pixels. A fixed width of 10 still reserves ten frame columns, so more
than ten narrow letters can fit. Reopen the overview after changing
the font to recalculate the layout. Text terminals use character
widths, so use a fixed-pitch font there.

See the [Showcase](showcase.md#divinedominion-christian-tietze) for a
complete custom borderless setup using `variable-pitch`.

## Terminal fields

`herdrel-agents` and `herdrel-list` share the same columns. The commands
differ in which terminals they include. Each option below takes a list of
symbols in display order. These are the defaults.

```elisp
(setq herdrel-agents-columns
      '(pin program group name cwd-name address status-duration status)
      herdrel-switch-columns
      '(pin address program name cwd status)
      herdrel-vt-buffer-name-fields
      '(name program address))
```

Switch and Project Switch accept the same 13 fields, widths and functions
as the overview. Their rows use two spaces between columns. Widths are
calculated across all candidates when the picker opens and stay fixed
while you type. Keep `address` visible to tell similar terminals apart.
Column choices do not restrict which terminal fields you can search.

For full working directories, replace `cwd-name` with `cwd`. The overview
abbreviates your local home directory to `~` and leaves remote paths intact.
To show a live title alongside a name, add `title` after `name`. Press `g`
to refresh the overview. Sub-agent rows keep their compact tree layout.

The overview shares one column header across all sections. Press `TAB` on
a section heading to fold or expand it.
Widths follow the visible rows, so folding a section can change the layout.
The header disappears when all sections are folded. The default divider
loses its trailing space in narrow windows. Widths count Emacs display
columns. Missing values leave blank cells. The automatic `pin` column
disappears when no visible terminal is pinned. Use `(pin 1 2)` to reserve it
and accommodate a double-width star. If only one column is available,
a double-width `★` is displayed as `*`.

| Entry | Width |
| --- | --- |
| `cwd` or `(cwd)` | Fit the header and visible values. Hide the column if all values are missing. |
| `(cwd 20)` | Reserve 20 columns. |
| `(cwd 10 40)` | Fit the content within 10 to 40 columns. |

Append an optional formatter to any form, such as `(title upcase)`,
`(title 20 upcase)` or `(title 10 40 upcase)`. It takes one display string
and returns a string. The input is plain text. The column face applies
beneath any styling the formatter returns. Herdrel skips missing values,
measures the formatted text, then pads or truncates it. Errors and non-string
results fall back to the original text. Each overview reports a given error
type once per formatter.

```elisp
(defun my-herdrel-path (path)
  "Show the last two directory names in PATH."
  (let* ((dir (directory-file-name path))
         (parent (file-name-directory dir)))
    (if (and parent (file-name-directory (directory-file-name parent)))
        (concat "…/" (file-name-nondirectory (directory-file-name parent))
                "/" (file-name-nondirectory dir))
      path)))

(setq herdrel-agents-columns
      '(pin program (group 10) name (cwd 10 40 my-herdrel-path)
        address status-duration status title))
```

A column function can also read `herdrel-column-record` to combine values
from the current row. Treat the record as read-only. For example, show
the machine and directory together in Switch and Project Switch.

```elisp
(defun my-herdrel-location (directory)
  (format "%s:%s"
          (or (herdrel-terminal-field herdrel-column-record 'machine) "local")
          directory))

(setq herdrel-switch-columns
      '(address program (cwd-name 8 30 my-herdrel-location) status))
```

When the window narrows, columns share the space left after reserving
fixed widths, minimum widths, addresses and status indicators. If those
reservations exceed the window width, they shrink too. Truncated values
end in `…`, or `.` if the ellipsis is wider than the column.

The overview supports all 13 fields. Buffer names support the 10 marked
**Both**. Arrows show the order in which Herdrel tries nonempty values.
Buffer names skip missing fields. An empty label falls back to the terminal address.

| Field | Where | Meaning and source |
| --- | --- | --- |
| `address` | Both | Core terminal address, such as `t7` or `box/t7`. Use this with `hc send` on the same Core. |
| `machine` | Both | Prefix of a remote address (`box` in `box/t7`). Empty for local terminals. |
| `group` | Both | Group in the `herdrel` document. The `herdrel.group` label is used only when the document is unavailable. |
| `name` | Both | User-assigned name. Herdrel alias (`r`, stored in `herdrel.name`) → Core `name`. |
| `title` | Both | Live terminal title set by the running program (Core `title`). |
| `program` | Both | [Recognized application](#program-recognition) with a display name such as `Claude Code`. |
| `agent` | Both | Exact identity reported via OSC 7501 (`status.app`) → `program`. A shell can therefore show `zsh`. |
| `process` | Both | OS name of the foreground process (`foreground.name`), such as `node`. |
| `cwd` | Both | Full directory on the terminal's machine. Foreground directory (`foreground.cwd`) → launch directory (Core `cwd`). |
| `cwd-name` | Both | Last component of the resolved `cwd`. |
| `pin` | Lists and pickers | Star when the shared `herdr.pinned` label is nonempty. |
| `status` | Lists and pickers | Finished on exit. Otherwise Needs you (blocked or error), Working, Done (unread turn when `turn > herdr.seen`), or Idle. A parent can reflect a child's urgency. |
| `status-duration` | Lists and pickers | Time since the terminal's own status change (`status_ms`) or exit (`finished_ms`). Falls back to when Emacs observed the change, treating Done and Idle as one state. |

By default, an unnamed shell appears as `*herdrel: zsh (box/t7)*`. To show
its Herdrel group as well, add `group` to the field list.

```elisp
(setq herdrel-vt-buffer-name-fields '(group name program address))
```

A shell in the `backend` group now appears as `*herdrel: backend · zsh (box/t7)*`.
Ungrouped shells keep their original names. A trailing address
goes in parentheses. A program or agent matching the name appears only once.
Emacs adds a suffix such as `<2>` for duplicate names. Fields update as the
terminal changes, so including `cwd-name` can rename a buffer after `cd`.
A manual `rename-buffer` takes precedence.

## Custom buffer names

For custom separators or conditional fields, set `herdrel-vt-buffer-name-function`.
It receives the terminal address and a Core record (a plist, or `nil` if
unavailable). Return a complete name to override both the field list and
the outer format. Return `nil` to use them for that terminal.

```elisp
(defun my-herdrel-buffer-name (address record)
  (when-let* ((group (herdrel-terminal-field record 'group)))
    (format "[%s] %s (%s)" group (herdrel-terminal-field record 'program) address)))

(setq herdrel-vt-buffer-name-function #'my-herdrel-buffer-name)
```

This produces `[backend] zsh (box/t7)` for a grouped shell. Ungrouped terminals
keep the default format. Keep the function fast because Herdrel calls it
again when terminal metadata changes. Manual renames still take precedence.

## Program recognition

Choose `program` for a readable application name, `agent` to prefer the
reported identity, or `process` to see the executable. For example, when
launching Pi from a shell, the values depend on what Core can see.

| Foreground command | Reported `status.app` | `program` | `agent` | `process` |
| --- | --- | --- | --- | --- |
| `zsh` | — | zsh | zsh | zsh |
| `node /bin/pi` | — | Pi | Pi | node |
| `node /pkg/pi-coding-agent/dist/cli.js` | — | Node | Node | node |
| `node /pkg/pi-coding-agent/dist/cli.js` | `pi` | Pi | pi | node |

Herdrel looks up `status.app` in the [program table](../assets/programs.json).
An unknown reported identity is shown as supplied. Without a report,
Herdrel checks the foreground command (`foreground.argv`) → launch command
(`argv`) → foreground process name → `Shell`. It recognizes Herdr App shell
wrappers and known script names, including aliases. A generic script name
like `cli.js` may only identify the interpreter. Matches affect display only.
They never determine list membership, agent status or clipboard access.

To customize names, set `herdrel-programs-file` to the absolute path of a local
JSON file. You can reuse Herdr App's `programs.json` or write a small overlay.

```json
{"programs": {"claude": {"name": "Claude"}, "mycli": {"name": "My CLI", "match": ["my-cli"]}}}
```

Run `M-x herdrel-programs-reload` after editing the file. A nonempty `match`
list replaces the built-in aliases for that entry. Top-level `shells` and
`interpreters` arrays extend the defaults.

## Optional Configuration Examples

### Floating child-frame popups & sound alerts

With popups enabled, Agents and Machines share a child frame by default.
Rules in `display-buffer-alist` take precedence even when a popup is open.
Press `q` to close it or `n` to start a terminal. Herdrel
returns focus to the parent frame before asking for launch details.
On text terminals the overviews open in ordinary windows.

```elisp
(setopt herdrel-ui-popup-child-frame t
        herdrel-open-terminal-display 'same-window
        herdrel-notify-sound t
        ;; Set non-nil to also play sound when focused on the terminal:
        herdrel-notify-sound-when-visible nil)
```

### Side-window placement (`display-buffer-alist`)

```elisp
(add-to-list 'display-buffer-alist
             '("\\*herdrel-agents\\*"
               (display-buffer-in-side-window)
               (side . left) (window-width . 0.35)))
```

### Writable remote editing via TRAMP

You can start remote terminals directly from Machines without TRAMP.
Add a mapping to edit remote files and infer a machine from a TRAMP buffer.

```elisp
;; Machines listed here sync `default-directory' to TRAMP and open writable
;; buffers in `herdrel-find-file'. Unlisted machines stay safely read-only
;; via Core `file.read' without triggering TRAMP.
(setopt herdrel-machine-tramp-alist
        '(("devbox" . "/ssh:devbox:")
          ("gpu"    . "/ssh:user@gpu.internal:")))
```

With this mapping, running `M-x herdrel-run` from a file under
`/ssh:devbox:/srv/app/` selects the Core machine `devbox`. Only the machine
is inherited. The remote terminal starts in its usual directory. If no
mapping matches the TRAMP prefix, or several machines match, Herdrel asks
you to choose. It never registers a new machine.

### Ecosystem notes

- **Vertico / Marginalia / Orderless / Embark**: `herdrel-switch` registers completion category `herdrel-terminal` with `group-function` and `affixation-function`.
- **Evil**: Configured lazily via `with-eval-after-load 'evil` (zero hard dependency). Preserves `j`/`k`/`G`/`?` in `*herdrel-agents*` and `*herdrel-machines*` (`D` kill, `gr` refresh, `gG` filter group, `g?`/`H` menu), guards terminal hidden/streaming cursors from `evil-refresh-cursor`, and opens `herdrel-compose-mode` in `insert` state. Set `(setopt herdrel-evil-setup nil)` to opt out.
