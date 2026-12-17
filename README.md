# Herdrel — Emacs Frontend for Herdr Core

[![License: GPL-3.0-or-later](https://img.shields.io/badge/license-GPL--3.0--or--later-blue.svg)](LICENSE)

**A native Emacs client and frontend for [Herdr Core](https://github.com/herdrdev/herdr-core) (`herdr-core` / `hc`).**

Run and monitor persistent Herdr terminals, shells, and AI coding agents
(such as Claude Code and Codex) directly inside Emacs.

Herdr Core keeps those terminals running even after you quit Emacs.
Agents can use `hc` to start other agents, delegate tasks, and get results back.

With Herdrel, you can follow agents and their sub-agents in one Emacs buffer,
jump to a terminal that needs your input, and take over at any time.
Send file references or selected code to an agent, and review its changes in `diff-mode`.

![Herdrel in Emacs showing Herdr Core terminals grouped under Atlas API and Orbit Web with shared column headings, alongside search.js and its Git diff](docs/showcase/agent-groups.jpg)

*Press `m` to assign a terminal to a group, `s` to switch to By Group, and `d` to review the selected terminal’s Git diff.*

[Showcase](docs/showcase.md) · [Install](#installation) · [Quick start](#quick-start) · [Keybindings](#essential-keybindings) · [Documentation](#documentation) · [Troubleshooting](docs/troubleshooting.md)

## Features

- **[Agent dashboard](docs/usage.md#monitor-and-jump-between-agents)** — View agents by priority, group or machine and jump to the next agent waiting for input.
- **[Persistent sessions](docs/usage.md#lifecycle--design)** — Quit Emacs and reconnect later to the same running terminals.
- **[Agent new and resume](docs/usage.md#new-and-resume-agents)** — Start or resume registered agent sessions, with live-terminal attach and fx Org chat.
- **[Code and prompts](docs/context.md)** — Send file references or selected code to an agent, or collect snippets from several files in one draft.
- **[Remote work](docs/usage.md#remote-machines-files--uploads)** — Launch remote terminals, upload files and edit them through TRAMP.
- **[Emacs integration](docs/configuration.md#optional-minor-modes-off-by-default)** — Track agent activity in the mode line and get desktop notifications when an agent needs you.

## Showcase

<table>
  <tr>
    <td align="center">
      <a href="docs/showcase.md#divinedominion-christian-tietze">
        <img src="docs/showcase/proportional-overview.png" width="420" alt="Custom borderless proportional-font overview by Christian Tietze" />
      </a><br />
      <a href="docs/showcase.md#divinedominion-christian-tietze">@DivineDominion — Borderless proportional-font overview</a>
    </td>
  </tr>
</table>

Browse community setups and configuration snippets in [docs/showcase.md](docs/showcase.md) (PRs welcome).

## Requirements

- **GNU Emacs 29.1+** built with `--with-modules` (Emacs 30+ recommended for built-in `use-package :vc` and native C JSON).
- **`hc`** (Herdr Core, tested on `0.1.23+`).
- **Ghostel 0.65.0+** with its matching native module. If you already have an older Ghostel MELPA snapshot, upgrade it first.

## Installation

### 1. Install or check Herdr Core (`hc`)

The Herdr desktop app is optional. Run `hc --version` in a shell. If you
already have `hc`, skip to step 2. On macOS or Linux, you can use the
[official Core installer](https://github.com/herdrdev/herdr-core#install).

```sh
curl -fsSL https://releases.herdr.dev/core/install.sh | sh
hc --version
```

### 2. Configure Emacs

On Emacs 30+, add this to your init file. The [Ghostel](https://github.com/dakra/ghostel#quick-start)
package comes from [MELPA](https://melpa.org/#/getting-started). Enable that
archive first if you haven't already.

```elisp
(use-package ghostel
  :ensure t)

(use-package herdrel
  :vc (:url "https://github.com/ChyuWei/herdrel.git" :rev :newest)
  :bind-keymap ("C-c h" . herdrel-command-map))
```

On Emacs 29, install Herdrel with `M-x package-vc-install` first, then omit `:vc`.

Restart Emacs. If Ghostel's native module is missing or outdated, run
`M-x ghostel-download-module`. If Emacs can't find `hc`, see
[Troubleshooting](docs/troubleshooting.md).

The examples below use `C-c h`. You can change the prefix or omit `:bind-keymap`
and use `M-x herdrel-menu` instead.

## Quick start

### Connect to a terminal

Press **`C-c h l`** (`M-x herdrel-list`). Herdrel connects to Core automatically
and lists its terminals, including those started from other clients.
Select a terminal and press `RET` to attach or `o` to observe it read-only.

**No terminals yet?** Open a local project file and press **`C-c h r`**
(`M-x herdrel-run`). Press `RET` to skip the group, choose the project
directory, then enter an installed agent command such as `codex`.
Leave the command empty for a shell.

### Send code and review the result

With an agent ready in your Git project, try a small edit.

1. Return to a source file and select a function.
2. Press **`C-c h e`**, then `c` (code) and `c` (compose) to open a draft. Choose the agent's terminal if prompted.
3. Add a request such as “Add a docstring to this function” and press **`C-c C-c`** to send.
4. Press **`C-c h l`** to find the terminal. Press `RET` if the agent needs your input.
5. Once the agent edits the file, press **`C-c h d`** from the terminal (or `d` on its row in the list) to review unstaged changes in `diff-mode`.

Killing the terminal buffer detaches Emacs and leaves the program running
in Core. Reattach with `C-c h l` and `RET`, or stop it with `M-x herdrel-kill`.

## Essential keybindings

| Key | Command | Use it to |
| --- | --- | --- |
| `C-c h ?` | `herdrel-menu` | Browse commands |
| `C-c h l` | `herdrel-list` | List agents and shells |
| `C-c h r` | `herdrel-run` | Start a terminal in Core |
| `C-c h N` | `herdrel-agent-new` | Start a registered agent |
| `C-c h O` | `herdrel-agent-resume` | Resume an agent session |
| `C-c h A` | `herdrel-agents` | Monitor agents and their sub-agents |
| `C-c h a` | `herdrel-next-attention` | Jump to an agent that needs you |
| `C-c h s` | `herdrel-switch` | Switch terminals |
| `C-c h e` | `herdrel-send-context` | Send a file reference, text or code |
| `C-c h d` | `herdrel-diff` | Review unstaged changes in `diff-mode` |

## Documentation

- [Showcase](docs/showcase.md) — community setups, screenshots and custom configurations.
- [Using Herdrel](docs/usage.md) — launch terminals, monitor agents, work with projects and remote machines.
- [Sending context](docs/context.md) — reference files, paste code and collect selections in a draft.
- [Configuration](docs/configuration.md) — customize the dashboard, notifications, window placement and TRAMP.
- [Writing Lisp commands](docs/lisp.md) — build commands with the [function reference](docs/function-layers.md).
- [Troubleshooting](docs/troubleshooting.md) — resolve connection, status, clipboard and keybinding issues.
- [Development and testing](docs/development.md) — run the checks and explore the [architecture](docs/architecture.md).

## Possible extensions

Separate Emacs packages could use [Herdrel’s Lisp API](docs/lisp.md) to
launch agents, send context and react to status changes.

- **Agent loop** — Run checks after each attempt and send failures back to the agent until the checks pass or a retry limit is reached.
- **Spec dashboard** — Assign tasks from Org or Markdown files to agents and track which changes a reviewer has accepted.
- **Multi-agent orchestration** — Split work across agents and pass their results to a reviewer.
- **Task workspace** — Set up a Git worktree, agents and development servers for a task and clean them up together.

These workflows are outside Herdrel’s scope. Each application would manage
its own state and typically need its own prompts and agent skills. For
example, a loop needs to track attempts and decide when to stop, while a
spec dashboard needs to remember which tasks a reviewer approved.

## License

Herdrel is distributed under the [GNU General Public License, version 3 or later](LICENSE)
(`GPL-3.0-or-later`). See [third-party credits](docs/third-party.md) for the sources
and licenses of the bundled sounds and program recognition data.
