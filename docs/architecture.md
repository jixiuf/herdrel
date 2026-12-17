# Herdrel architecture

Herdr Core owns PTYs, programs, remote machines, and agent status. Emacs
owns the view. Herdrel uses one `hc connect` process per connection and one
Ghostel terminal per attached buffer. See [Verification status](#verification-status)
for test coverage and remaining manual checks.

## Technical Highlights

- **Session ownership** — Herdr Core owns PTYs and processes. Herdrel maps terminals to Emacs buffers and respects `display-buffer-alist` for window placement.
- **Multiplexed transport** — One long-lived `hc connect` pipe carries JSON-RPC on channel 0, with separate channels for events and terminal streams.
- **Native JSON-RPC** — Herdrel subclasses Emacs's built-in `jsonrpc-connection` in Emacs Lisp to work with Core's binary framing.
- **Flow control** — Herdrel drains terminal output in bounded FIFO batches, yields to the Emacs event loop, and returns `CREDIT` only after the renderer consumes the bytes.
- **Terminal rendering** — [Ghostel](https://github.com/dakra/ghostel) renders each buffer with `libghostty-vt` without a local subprocess per terminal. When supported by Core, Herdrel sends terminal-generated replies separately from keystrokes using `AUTOMATIC_INPUT`.
- **Agent status** — Herdrel tracks OSC 7501 status reports and turn counters from Core without parsing terminal text.

## Object Model and Display Boundaries

| Herdr Concept | Emacs Object / Mechanism |
| --- | --- |
| Desktop App window | Frame (supports GUI, TTY, and daemon multi-client frames) |
| Logical group | Metadata stored in the `herdrel` Core document and `herdrel.group` label; no `tab-bar` dependency — layout stays under native Emacs windows and user workflows |
| Pane | Window |
| Terminal view | Buffer hosting one VT instance attached to one Core terminal |
| Agent / shell | Program running inside a Core terminal |

Boundary rules:

- **Decoupled lifecycles**: Emacs has no standalone pane object — a window is a viewport and a buffer holds content. Deleting a window hides the view; killing a buffer silently detaches (`CLOSE`); terminating a Core program requires an explicit kill command; exiting Emacs keeps Core programs alive. The shared `hc connect` pipe process uses `:noquery t` so detaching or exiting never triggers process-kill confirmation prompts.
- **Delegated window placement**: All terminal buffers, list views, diffs, and file previews open through `display-buffer` / `pop-to-buffer` with stable major modes and configurable buffer names, honoring `display-buffer-alist` and never hijacking user layout tools (`winner-mode`, `tab-bar`, `activities`, frames, etc.).
- **Single buffer in multiple windows**: A terminal buffer can be displayed in multiple windows simultaneously, sharing one VT state, while at most one **leader window** owns outbound resize requests to prevent multi-window resize ping-pong.

## From an Emacs command to a terminal

See [Function layers](function-layers.md) for command entry points,
argument collection and the underlying operations.

1. [herdrel.el](../herdrel.el) loads the full package. Individual commands can
   also autoload [herdrel-ui.el](../herdrel-ui.el) directly. The grouped agent
   overview derives from `special-mode`. The usual fixed-width layout and
   text terminals use `tabulated-list-print-entry`. For a customized
   overview face on graphical frames, one `vtable` aligns
   the shared headings and visible parent rows in pixels. Herdrel still
   owns the keymap and folding. It interleaves section headings and
   spanning helper rows after inserting the table, so neither changes
   column widths. Message previews remain overlays. The flat machine
   list uses `tabulated-list-mode`.
   [herdrel-commands.el](../herdrel-commands.el) provides general interactive
   commands, buffer context and minibuffer readers. Interactive commands
   resolve the target before dismissing a Herdrel popup. The shared reader for
   `herdrel-run` takes launch defaults from the row or heading at point.
   Commands can load without the overview UI. [herdrel-doctor.el](../herdrel-doctor.el)
   is autoloaded on demand to produce redacted environment diagnostics.
2. [herdrel-core.el](../herdrel-core.el) provides the non-interactive API for
   terminal queries, creation and attachment, groups, machines, file transfers
   and command execution. State reads fields from cached records through
   `herdrel-terminal-field`, delegating program recognition to
   [herdrel-programs.el](../herdrel-programs.el). Core writes [editable fields](function-layers.md#terminal-fields)
   by address through `herdrel-terminal-set-field`. Opening a terminal reuses its live buffer or
   requests an attach through [herdrel-rpc.el](../herdrel-rpc.el).
3. [herdrel-session.el](../herdrel-session.el) owns the connection, subscriptions,
   cache refresh, address-to-buffer map and recovery. Session can load on its
   own. Core depends on Session and can load without UI or Extras.
4. [herdrel-transport.el](../herdrel-transport.el) routes channel 0 to RPC,
   subscription bytes to [herdrel-state.el](../herdrel-state.el), and attached
   terminal streams to [herdrel-vt.el](../herdrel-vt.el).
5. The VT layer feeds Ghostel, synchronizes the working directory (including
   explicit TRAMP mappings), and uses [herdrel-color.el](../herdrel-color.el) to
   adapt contrast. These operations work before the optional commands in
   [herdrel-extras.el](../herdrel-extras.el) load.

## Transport and session state

### Transport and Binary Framing

- A single long-lived `hc connect` process is spawned via `make-process` (`:connection-type 'pipe`, `:coding 'binary`, `:noquery t`), multiplexing all RPC calls, event streams, and terminal attach channels.
- The connection starts in **plain mode** (newline-delimited JSON-RPC), sends `hello {"framed": true}`, and switches synchronously to **framed mode** upon receiving the `hello` reply — handling glued packets where the `hello` line and initial binary frames arrive in the same chunk, as well as arbitrary 1-byte splits.
- Frame wire format: `[channel u32 LE][kind u8][len u32 LE][payload]` (max payload 16 MiB):
  - `0 DATA`: channel 0 carries one JSON-RPC message; other channels carry raw stream bytes
  - `1 CREDIT`: u32 LE bytes consumed by the receiver
  - `2 CLOSE`: channel termination (from Core, JSON reason payload)
  - `3 RESIZE`: u16 LE cols + u16 LE rows (viewer → Core, or legacy Core → observer)
  - `4 FOCUS`: viewer → Core (`1` gained focus, `0` lost focus)
  - `5 FACTS`: viewer → Core, JSON display facts (`fg`, `bg`, `cursor`, `cell`, optional preferred `size`)
  - `6 AUTOMATIC_INPUT`: viewer → Core, terminal-generated query replies (not human input)
  - `7 SIZE_CONTROL`: Core → viewer, u16 LE cols + u16 LE rows + u8 flags (bit 0 = this viewer leads)
- Only JSON messages are UTF-8 decoded; terminal output remains raw unibyte bytes all the way into the VT backend.

Receive order matters at two levels. The process filter queues incoming chunks
before dispatch. Only the FIFO head can bypass accumulation, and only if it
contains exactly one valid frame and no earlier bytes are buffered. A callback
that feeds more bytes queues them behind the unread frames in the current
chunk. Each VT then serializes output and resize events in its own queue.

### `jsonrpc.el` Integration and Channel Isolation

- Emacs built-in `jsonrpc.el` separates the `jsonrpc-connection` base class from `Content-Length` framing (`jsonrpc-process-connection`). `herdrel-rpc-connection` subclasses `jsonrpc-connection` directly (zero global advice), implementing `jsonrpc-connection-send`, `jsonrpc-running-p`, and `jsonrpc-shutdown`, and feeding decoded channel-0 messages to `jsonrpc-connection-receive`.
- Three `jsonrpc.el` details handled explicitly:
  1. **`early` frame buffering**: Because `jsonrpc-connection-receive` dispatches asynchronously via 0-second timers (avoiding reentrancy and synchronous `throw` inside process filters), frames on a newly opened non-zero channel can arrive before the `terminal.attach` / `events.subscribe` callback registers its handler. `herdrel-transport` buffers unclaimed frames per channel and replays them in exact arrival order upon registration.
  2. **Disconnect cleanup**: The base `jsonrpc-connection` class does not fail pending requests on disconnect; `herdrel-rpc` cancels all continuation and deferred-action timers and invokes pending error handlers immediately when the transport drops.
  3. **JSON serialization**: Emacs `json-serialize` encodes `nil` as `null` rather than `{}`; empty RPC parameter objects use empty hash tables (`herdrel-rpc-empty-object`), and boolean false uses `:json-false`.

### Independent Event Stream (`events.subscribe`)

- In framed mode, `events.subscribe` returns an initial snapshot (`seq`, `terminals`) and a dedicated **non-zero channel**. Notifications (`event`, `heartbeat`, `missed`) do not arrive on channel 0.
- `DATA` frames on this channel carry `\n`-delimited NDJSON whose frame boundaries may split lines anywhere, and the subscriber must return `CREDIT`.
- `herdrel-state` owns this channel directly with an incremental unibyte line buffer, UTF-8 decoding per complete line, `seq` deduplication, `missed` snapshot resync, document change hooks, and batched `CREDIT` returns.

The state parser scans for newlines in the byte stream and saves the unfinished
tail. A snapshot replaces the address table and rebuilds terminal order in
one pass plus a reversal. A `missed` notification also triggers session
reconciliation, so the UI does not keep showing stale attachments.

### Flow Control, Ordered Size Control, and Automatic Replies

- **Single-thread backpressure**: To avoid freezing single-threaded Emacs under heavy output, `herdrel-vt` never feeds entire floods synchronously inside the process filter. Every attach channel uses a unified FIFO receive queue drained in bounded slices (`herdrel-vt-chunk-budget`, default 32 KiB) via 0-second yield timers, returning batched `CREDIT` strictly after VT consumption.
- **Ordered size control (`SIZE_CONTROL`)**: Negotiated via both `hello.features` and the `terminal.attach` reply (`size_control: true`).
  - `SIZE_CONTROL` (kind 7) and observer `RESIZE` (kind 3) frames share the same FIFO queue as `DATA` so grid changes always apply at their exact stream position before subsequent bytes.
  - Passive joins (`resumed: true`) and read-only observers never steal size ownership; non-leading viewers report preferred dimensions via `FACTS.size` instead of `RESIZE`, and `leads=false` never triggers reciprocal `RESIZE` frames.
  - Zero/invalid dimensions and non-alt-screen minibuffer row shrinks are filtered out; outbound resizes are debounced (`herdrel-vt-resize-debounce`).
  - On `size_control_lost`, the buffer reattaches to negotiate fallback. On paths without `size_control`, observers negotiate `resize_notifications: true` and refuse silent fallback to a sizing viewer.
- **Per-frame `FACTS`**: Collected dynamically from the leader window's frame faces and font metrics (omitting pixel `cell` on TTY frames) and refreshed on `enable-theme-functions` and leader-frame changes.
- **Source-level `AUTOMATIC_INPUT` separation**: Used only when both `hello.features` and `terminal.attach` confirm `automatic_input: true` (otherwise falls back to `DATA`). The `:send` callback recognizes synchronous replies by the buffer dynamically bound around `ghostel-write-output` and `ghostel-set-size`. Input in other buffers still goes to `DATA`. Locally generated DEC mode 2048 size reports are suppressed when `size_control` is active.
- **Reconnect and recovery**: Unexpected disconnects trigger exponential-backoff reconnection (`hello` → `events.subscribe` → refetch `herdrel` document and machines → passive `:resumed t` reattach of open buffers). `lost`, `restarted`, `finished`, `removed`, and `missed` are handled explicitly without mistaking disconnects for process exits.

## VT backend

Ghostel's Bridged Terminal API accepts raw bytes without starting a shell.
Herdrel supplies input and resize callbacks. The [original VT evaluation](p0.1-vt-evaluation.md)
records the alternatives and measurements for the versions tested at the time.

## Native Workflows and Emacs Ecosystem Integration

- **Commands & keymaps**: All commands use the `herdrel-` prefix; options use `defcustom`; `herdrel-command-map` is composable and never bound globally by default; built-in `transient` menus (`?` / `herdrel-menu`) provide interactive discoverability.
- **Rich completion metadata**: Terminal pickers register completion category `herdrel-terminal` with `group-function` (`herdrel-read-terminal` adds `affixation-function`, while `herdrel-switch` formats aligned columns with hidden search terms), integrating natively with `fido`/`icomplete`, Vertico, Marginalia, Orderless, and Embark.
- **`default-directory` synchronization**: Local terminal buffers track `foreground.cwd` (falling back to initial `cwd`) so `find-file`, `project.el`, `vc`, `grep`, `dired`, and Magit follow the agent's current directory. Remote terminals sync `default-directory` only when explicitly mapped in `herdrel-machine-tramp-alist`.
- **Foreground visibility**: Driven by `after-focus-change-function`, `frame-focus-state`, and `window-buffer-change-functions`, unifying Core `FOCUS` frames and `herdr.seen` updates.
- **Editor ↔ Agent & session workflows**: `herdrel-send-context`, `herdrel-send-region`, dedicated `herdrel-compose` buffer, `project.el` commands, `bookmark.el` / `desktop.el` persistence, optional `herdrel-mode-line-mode`, `herdrel-notify-mode`, and `herdrel-navigation-repeat-mode`, read-mode `goto-address-mode` + `herdrel-open-at-point`, `terminal.put_*` uploads, and lazy `with-eval-after-load 'evil` support.

## State Ownership and Remote Files

- **Status source**: Strictly Core's OSC 7501 `status` and `turn`; never inferred from terminal text.
- **Document & label isolation**:
  - Logical groups live in the `herdrel` Core document (CAS updates with `conflict` retry) and `herdrel.*` labels. Local Emacs window layouts, focus, and reading positions are never persisted in Core documents.
  - Herdrel leaves Herdr App’s private layout document and labels untouched. Unassigned terminals appear under `Ungrouped` in the Group view.
  - Shared cross-client label conventions:
    - `herdr.seen=<turn>`: missing is not `0`; newly created terminals initialize `herdr.seen=0`; written at most once per turn while visibly displayed in a focused frame; mark-unread writes `turn - 1`.
    - `herdr.pinned=1`: non-empty means pinned; empty string (`herdr.pinned=`) unpins.
- **Remote files & diffs**: Read-only file inspection and diffs use Core `file.read` and `machine.exec` (opening built-in `diff-mode`) without assuming SSH/TRAMP equivalence. Full writable remote editing is opt-in via `herdrel-machine-tramp-alist`.
- **Chat views and backends**: `herdrel-chat-session` owns agent-agnostic session state, event dispatch, request/live scheduling and send reconciliation; `herdrel-chat` owns views, incremental Org rendering, the editable input area and commands. `herdrel-agent-backend` registers agent backends (`:match`, `:fetch`, optional `:live`, `:on-core-event`, `:send`, `:keys`, `:prompt`, `:answer`, `:open`, `:close`, `:list-sessions`, `:new-command`, `:resume-command`, `:resume-last-command` and capabilities) and provides Core `machine.exec`/terminal send transport helpers; `herdrel-agent-backends` is the only place that loads bundled backends, so chat core does not depend on a concrete agent. `herdrel-agent-commands` provides backend-neutral `herdrel-agent-new`, `herdrel-agent-resume` and `herdrel-agent-resume-last`: it reads capabilities, lists generic session records (`:backend`, `:id`, `:title`, `:machine`, `:cwd`, `:updated`, `:state`, `:live`, optional `:pid` and `:terminal`, opaque `:ref`) using a context with `:machine`, `:cwd` and `:all-workspaces` so backends can scope listing to the current workspace by default and all workspaces with a prefix argument (the fx backend follows `has_more`/`next_cursor` across saved-session pages), attaches existing live terminals, launches backend command plists through `herdrel-create-terminal`, and never contains agent-specific command strings. `herdrel-agent-fx` is the first backend, using the pure parser in `herdrel-fx` and the streaming Markdown-to-Org converter in `herdrel-org`. Backends run through Core `machine.exec` with the terminal's `:machine`; when Core reports a truncated exec result, fx reduces the session detail `--tail` and retries so large histories remain parseable. Core terminal events refresh finished turns, while streaming backends may opt into short polling only while the agent is working; sessions keep one request in flight, views render item diffs in place without touching the input area, and the terminal view remains the VT buffer. Chat views track snapshot freshness and Core's settled (non-working) status before advancing the shared `herdr.seen` label when visibly shown; they never claim a turn seen while hidden, stale, failed, or still working.  Outgoing chat text is sent asynchronously with a timeout above Core's draft-quiet wait, cleared from the input immediately, and reconciled against a fresh transcript snapshot after timeouts or lost connections so a retry cannot duplicate a delivered message.  When a streaming turn finishes and backend detail lags behind the log, chat keeps the live items and performs bounded catch-up retries; completion events also trigger one deferred verification fetch so the last turn is not lost to commit latency.  Live turns are merged by active state and whether the user prompt already appears in committed detail, never by comparing backend turn counters.  fx session selection matches terminal pids strictly when live sessions report pids; a fresh fx terminal with no session of its own gets an empty no-session snapshot rather than another terminal's workspace session. Such a view has no live poll timer and can start a session by sending a message.  Backend snapshot results are plists `(:ok t :session-id ID :state STATE :model MODEL :items ITEMS)` or `(:ok t :no-session t ...)` for an empty session; errors are `(:error STRING)`. Live polls return `(:ok t :turn N :items ITEMS :finished BOOL)`, and Core event callbacks return action plists such as `(:refresh t :reset-ref t)`. Loading chat sources no longer clears active sessions; call `herdrel-chat-reset-sessions` explicitly after a struct layout change. Chat input `/new` is a chat-layer command that starts a sibling session through the same backend new-command path with the current backend, machine, cwd and group; it does not depend on agent-specific slash commands.  After a replacement chat opens from a chat buffer, `/new`, `herdrel-agent-new`, `herdrel-agent-resume` and `herdrel-agent-resume-last` kill the previous chat buffer by default (`herdrel-chat-kill-old-buffer`); the old Core terminal/session remains alive unless `herdrel-chat-kill-old-terminal` is non-nil, in which case the switch calls `herdrel-kill-terminal` on it. Chat items use kinds `user`, `agent`, `reasoning`, `tool`, `question`, `notice` and `blocked`; tool items carry generic fields such as `:name`, `:summary`, `:command`, `:command-language`, `:state`, `:input` and `:output`. Answered `ask_user_question` tool calls become read-only `question` items with `:prompt`, `:options`, `:selected` and optional free-text `:answer`, rendered with checked Org checkboxes so answered questions remain visible in history. Each turn renders as one top-level heading subtree (`* You: FIRST_LINE` with nested `** Assistant: FIRST_LINE`/`*** Tool: NAME: COMMAND`); headings summarize the first meaningful content line so folded turns remain useful, tool subtrees start folded with the command in the heading, and when a new turn arrives turns older than the latest two are folded in bounded regions that never include the input prompt.
  Core `blocked` status is rendered as a multi-line Org section with checkbox choices. Chat core only renders the structured prompt returned by the backend's `:prompt` callback and tracks generic selection state; answering is delegated to the backend's `:answer` callback, so fx-specific question parsing and key/free-text submission stay in `herdrel-agent-fx` and `herdrel-fx`.

## Verification status

[Run the checks](development.md) with `test/check.sh`. It byte-compiles all
modules with warnings as errors, runs `checkdoc`, and executes every ERT suite
in `test/*-test.el` against isolated Core sessions — covering binary framing,
RPC cleanup, state and program recognition, session recovery, overview and
switch columns, context sending, doctor diagnostics, and live Core integration.

Live dual-viewer handoff is gated by the negotiated `size_control` feature.
Core 0.1.23 skips that case. Passing the simulation does not verify a live
handoff. GUI focus, input methods and multi-frame sizing still need manual checks.

## References

- [Implementation history](implementation-history.md) — Original P0–P2 milestones.
- [VT evaluation](p0.1-vt-evaluation.md) — VT backend evaluation, benchmarks, and isolated Core verification.
- Herdr Core protocol & OpenRPC specification (`hc schema` / `rpc.discover`).
- GNU Emacs built-in `jsonrpc.el` (`jsonrpc-connection` extension API).
- `ghostel` Bridged Terminal API (`ghostel-make-terminal`, `ghostel-write-output`, `ghostel-set-size`).
