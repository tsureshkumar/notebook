# Notebook

A personal systems engineering and polyglot development environment. Dotfiles, editor configs, utility scripts, and tooling for Neovim, Vim, Emacs, zsh, tmux, and Xmonad.

---

## Structure

```
notebook/
├── dots/              # Dotfiles and configs (symlink to ~)
├── bin/               # Executable utilities (add to PATH)
├── scripts/           # Helper scripts
├── emacs/             # Emacs config and site-lisp
├── vim/               # Vim templates
├── apps/              # Desktop/browser apps
├── notes/             # Personal notes
└── my-source-samples/ # Code samples
```

---

## Dots

Configuration files intended to be symlinked into `$HOME` or `~/.config`.

| File/Dir | Target | Description |
|----------|--------|-------------|
| `dot-zshrc` | `~/.zshrc` | zsh config (oh-my-zsh, conda, PATH, colors, `randpw`, `journal`) |
| `dot-vimrc` | `~/.vimrc` | Vim config (polyglot, systems-oriented, on-demand plugins) |
| `dot-config/nvim` | `~/.config/nvim` | Neovim config (pure Lua, `lazy.nvim`, GTD, on-demand IDE stacks) |
| `dot-config/doom` | `~/.config/doom` | Modern Doom Emacs config (systems engineering, Org/GTD, Eglot) |
| `dot-tmux.conf` | `~/.tmux.conf` | Tmux config (`C-a` prefix, vi mode, pane logging) |
| `dot-Xresources` | `~/.Xresources` | X resources |
| `dot-oh-my-zshrc` | (sourced by zshrc) | oh-my-zsh plugins and theme |
| `dot-bash-rc` | `~/.bashrc` | Bash config |
| `dot-spacemacs.legacy` | (Spacemacs) | Legacy Spacemacs layer config |
| `vim-neosnippets/` | `~/my/notebook/dots/vim-neosnippets` | SnipMate snippets (`cpp.snippets`, `java.snippets`) for LuaSnip & Neosnippet |
| `neosnippets/` | `~/.config/nvim/snippets` or vim runtime | Additional snippets (`cpp.snip`, `python.snip`) |
| `xmonad/` | `~/.xmonad` | Xmonad tiling WM config |

### Symlink setup

```bash
# Example: link Neovim config
ln -sf "$HOME/my/notebook/dots/dot-config/nvim" "$HOME/.config/nvim"

# Example: link zshrc
ln -sf "$HOME/my/notebook/dots/dot-zshrc" "$HOME/.zshrc"
```

---

## Neovim

Pure Lua configuration with `lazy.nvim`. Systems-oriented, polyglot setup with zero-overhead on-demand plugin groups.

### Features

- **Themes**: Catppuccin (default), Kanagawa, Gruvbox, Everforest, Rose Pine, Zenbones, PaperColor
- **Navigation & UI**: FZF-Lua (primary finder), Telescope, Snacks.nvim (dashboard, zen, scratch, floating terminal, notifications), Oil.nvim, Which-Key, Lualine (with Org breadcrumbs), Noice.nvim, vim-tmux-navigator
- **LSP**: Mason + mason-lspconfig (`clangd`, `lua_ls`, `pyright`, `ts_ls`, `gopls`, `terraformls`, `quint-language-server`)
- **On-Demand Plugin Groups (`:Init*Plugins`)**: Heavy or specialized stacks stay unloaded until initialized via `:Init<Tab>`
- **Productivity & Second Brain**: `nvim-orgmode`, `org-roam.nvim`, `obsidian.nvim`, custom GTD workflow (`lua/gtd.lua`), Pandoc exporters
- **Completion & Snippets**: `nvim-cmp` + `LuaSnip` loading curated competitive programming & systems snippets (`dots/vim-neosnippets/`)
- **Formatting & Linting**: `conform.nvim` (`stylua`, `black`, `prettier`, `clang-format`, `terraform_fmt`), `nvim-lint` (`vale` for prose)
- **DAP**: `nvim-dap` + `nvim-dap-ui` with `codelldb`
- **Specialized**: Metals (Scala), `d2-vim`, `vimtex`, `markdown-preview.nvim`, `gitsigns.nvim`, `vim-fugitive`, `auto-session`

---

### Custom Commands Reference

All on-demand plugin initializers follow the **`Init<Group>Plugins`** naming convention so you can simply type **`:Init<Tab>`** in command mode to discover available plugin groups without consulting a manual.

#### 1. On-Demand Plugin Initializers (`:Init<Tab>`)

| Command | Plugins Loaded | Description |
|---------|----------------|-------------|
| `:InitDataEngineeringPlugins` | `tpope/vim-dadbod`, `kristijanhusak/vim-dadbod-ui`, `kristijanhusak/vim-dadbod-completion` | Loads the database querying stack (`:DB`, `:DBUI`, `:DBUIToggle`, `:DBUIAddConnection`, `:DBUIFindBuffer`) and registers SQL table/column autocompletion in `nvim-cmp` (or `omnifunc` in Vim) for `sql`, `mysql`, and `plsql` buffers. |
| `:InitJavaPlugins` | `mfussenegger/nvim-jdtls` | Starts/attaches the Eclipse JDT Language Server for the current project and activates buffer-local Java boilerplate generation & refactoring keymaps (`\j*`). Also bound to `\ji` in Java buffers. |

#### 2. Competitive Programming & Layout Commands

| Command | Description |
|---------|-------------|
| `:CP [name]` | Opens or reuses a 3-pane competitive programming layout (`\| \|-\|`): code (`name.cpp` or `name.java`) on the left, `name.input` top-right, and `name.output` bottom-right. Defaults to current buffer stem or `main`. |
| `:CpLayout [name]` | Alias for `:CP [name]`. (Available in both Neovim and Vim). |

#### 3. GTD & Org Mode Commands

| Command | Description |
|---------|-------------|
| `:GTDCapture [task]` | Appends a new `* TODO` item with a `:CREATED:` property timestamp to `0-Inbox/inbox.org` (prompts if `[task]` is omitted). |
| `:GTDTickler [task]` | Captures a reminder item directly into `GTD-System/tickler.org`. |
| `:GTDClarify` | Interactive step-by-step inbox processor (`vim.ui.select`) to refile items into Next Actions (`NEXT`), Waiting For (`WAITING`), Someday/Maybe (`TODO`), Done, or Trash. |
| `:GTDReflect` | Opens `GTD-System/weekly-review.org` to guide your weekly review checklist. |
| `:GTDEngage` | Opens `:Org agenda` (or `GTD-System/next-actions.org` fallback). |
| `:OrgQuarterlyAgenda` | Prompts for a quarter (`1-4`) and opens a 3-month filtered Org agenda view. |
| `:OrgExportHTML` | Exports the current `.org` file to HTML via Pandoc. |
| `:OrgExportMarkdown` | Exports the current `.org` file to Markdown via Pandoc. |
| `:OrgExportPDF` | Exports the current `.org` file to A4 PDF via Pandoc. |

#### 4. Markdown Export Commands

| Command | Description |
|---------|-------------|
| `:MdExportHTML` | Exports the current `.md` file to HTML via Pandoc. |
| `:MdExportPDF` | Exports the current `.md` file to A4 PDF via Pandoc. |

#### 5. Agent Bridge Commands

| Command | Description |
|---------|-------------|
| `:AgentBridgeStart` | Starts the local TCP server (`127.0.0.1:7777`) for external AI agent integration. |
| `:AgentBridgeStop` | Stops the Agent Bridge TCP server. |
| `:AgentBridgeStatus` | Prints current Agent Bridge server status and active client count. |

---

### Workflows & Key Bindings (`\` is `<leader>`, `,` is `<localleader>`)

#### Systems Engineering, Build & Run Workflow
Smart build/run helpers automatically detect `Makefile`, standalone C/C++ files, or Java projects (Eclipse `.classpath`/`.project`, Maven `pom.xml`, Gradle, or package hierarchies):

| Key | Action |
|-----|--------|
| `\m` | **Smart Compile / Make**: Runs `Makefile` if present; otherwise compiles standalone C (`gcc`), C++17 (`g++`), or Java (`javac` with automatic sourcepath/classpath/package detection). Opens quickfix on error. |
| `\r` / `<F5>` | **Run Target with I/O Redirection**: Runs `./build/<stem> < <stem>.input \| tee <stem>.output` (or `java -cp <out> <pkg.Class>` for Java). |
| `\co` | **Toggle Compiler Output**: Opens or closes the quickfix window. |
| `<F7>` / `<S-F7>` | Run `:make!` / `:make clean all`. |
| `]q` / `[q` | Next / Previous quickfix item (centered). |
| `]d` / `[d` | Next / Previous diagnostic (with float). |
| `\e` / `\q` | Show line diagnostics float / Open buffer diagnostics loclist. |
| `\d` | **D2 Live Preview**: Runs `d2 --watch %` on the current `.d2` diagram file. |
| `\l` | Execute current line as Lua (`:.lua`). |

#### Search, Files & UI Workflow

| Key | Action |
|-----|--------|
| `\ff` / `\fg` / `\fb` | **FZF-Lua (Primary)**: Find files / Live grep / Buffers. |
| `\fw` / `\fd` / `\fD` | **FZF-Lua**: Grep word under cursor / Buffer diagnostics / Workspace diagnostics. |
| `\Tf` / `\Tg` / `\Tb` / `\Td` | **Telescope**: Find files / Live grep / Buffers / Diagnostics. |
| `-` | **Oil.nvim**: Open parent directory as an editable buffer. |
| `\U` | Toggle **Undotree**. |
| `\w` | Wipe buffer cleanly (`Snacks.bufdelete`). |
| `\z` | Toggle **Zen Mode** (80-column centered window). |
| `\t` | Toggle floating **Terminal** (`Snacks.terminal`). |
| `\ss` / `\sS` | Open / Select persistent **Scratch Buffer** (`Snacks.scratch`). |
| `\nh` / `\nc` | Show notification history / Clear notifications (`Snacks.notifier`). |
| `\cp` / `\cP` | Copy relative file path / Copy absolute file path to system clipboard (`+`). |
| `\cs` | Switch word under cursor between `snake_case` and `camelCase`. |
| `\cr` | Rename file (`Snacks.rename`). |
| `ss` / `sv` | Split window horizontally / vertically. |
| `<C-k>` | Expand or jump forward in **LuaSnip** / **Neosnippet** snippets. |
| `ga` | **EasyAlign** operator (Normal & Visual modes). |

#### Data Engineering / Database Workflow (`:InitDataEngineeringPlugins`)
1. Run **`:InitDataEngineeringPlugins`** (discoverable via `:Init<Tab>`) to load `vim-dadbod`, `vim-dadbod-ui`, and `vim-dadbod-completion`.
2. Run **`:DBUI`** or **`:DBUIToggle`** to open the database sidebar drawer, or **`:DBUIAddConnection`** (or set `DATABASE_URL` / `vim.g.dbs`) to register connections (PostgreSQL, MySQL, SQLite, DuckDB, ClickHouse, Snowflake, BigQuery, Redis, MongoDB, etc.).
3. Open a `.sql` query buffer from the drawer or attach an existing buffer via **`:DBUIFindBuffer`** — table and column autocompletion will automatically appear via `nvim-cmp`.
4. Execute queries with `:w` (in DBUI query buffers) or directly via `:DB <url> <query>`.

#### Java On-Demand IDE Workflow (`:InitJavaPlugins` / `\ji`)
In any `.java` file, run **`:InitJavaPlugins`** or press **`\ji`** to start `jdtls` and unlock buffer-local code actions (see [docs/java_guide.md](docs/java_guide.md)):

| Key | Action |
|-----|--------|
| `\ji` | Initialize Java LSP (`jdtls`) & boilerplate keymaps (`:InitJavaPlugins`). |
| `\jgs` | Generate Getters & Setters. |
| `\jc` | Generate Constructor. |
| `\jts` | Generate `toString()`. |
| `\jeq` | Generate `equals()` & `hashCode()`. |
| `\joi` | Organize Imports. |
| `\jev` / `\jec` | Extract Variable / Extract Constant (Normal & Visual modes). |
| `\jem` | Extract Method (Visual mode). |

#### GTD, Org Mode & Prose Workflow
Prose buffers (`org`, `markdown`) automatically configure 80-column soft wrapping,conceal, and Pandoc export bindings (see [docs/nvim_org_cheatsheet.md](docs/nvim_org_cheatsheet.md) and [docs/org_gtd_workflow_guide.md](docs/org_gtd_workflow_guide.md)):

| Key | Action |
|-----|--------|
| `\gc` / `\gt` | **GTD**: Capture task to Inbox (`:GTDCapture`) / Tickler (`:GTDTickler`). |
| `\gp` | **GTD**: Clarify & process Inbox items interactively (`:GTDClarify`). |
| `\gr` / `\ge` | **GTD**: Open Weekly Review (`:GTDReflect`) / Engage Agenda (`:GTDEngage`). |
| `\gi` / `\gn` / `\gk` | **GTD**: Open `inbox.org` / `next-actions.org` / `tickler.org`. |
| `\sn` / `\st` | **GTD**: Live grep Notes (`notes/`) / Active Tasks (`TODO\|NEXT\|WAITING`). |
| `\oa` / `\oc` | **Org Mode**: Open Agenda menu / Open Capture menu (`i` Inbox, `P` Projects, `H` Home & Office, `D` Daily, `W` Weekly, `K` Monthly, `Q` Quarterly, `X` Pick Quarter, `r` Recent Projects, `E` Empty Projects, `S` Stuck Projects, `o` `@office`). |
| `<S-CR>` / `<C-S-CR>` | **Org Buffer**: Insert TODO heading below / Insert TODO heading scheduled for today. |
| `\oeh` / `\oem` / `\oep` | **Org Export**: Export current `.org` file to HTML / Markdown / PDF. |
| `\meh` / `\mep` | **Markdown Export**: Export current `.md` file to HTML / PDF. |

---

### Agent Bridge

`lua/agent-bridge.lua` — TCP server (default `127.0.0.1:7777`) that lets external tools (e.g. AI agents) interact with Neovim safely:

- **get_state**: Buffer content, cursor, selection, diagnostics
- **apply_edits**: Apply text edits with approval
- **exec_ex**: Run allowlisted ex commands
- **run_shell**: Run shell commands (with approval prompt)

Start with `:AgentBridgeStart`, stop with `:AgentBridgeStop`. Shell commands and non-allowlisted ex commands require user confirmation.

---

## Vim (`dots/dot-vimrc`)

Systems-oriented, polyglot Vim configuration (`vim-plug` + `ALE`) mirroring Neovim's core workflows and custom commands:
- **On-Demand Database Stack**: `:InitDataEngineeringPlugins` loads `vim-dadbod`, `vim-dadbod-ui`, and `vim-dadbod-completion` (`omnifunc`) on demand via `plug#load()`.
- **Competitive Programming Layout**: `:CP [name]` / `:CpLayout [name]` builds the 3-pane `| |-|` layout (`name.cpp`, `name.input`, `name.output`).
- **Build & Run**: `\m` (`MakeOrCompile()` for Makefile/C/C++), `\r` / `<F5>` (run binary with `< input | tee output`).
- **Utilities**: `\s` in Normal mode switches `camelCase`/`snake_case` (`SwitchCase()`); `\s` in Visual mode sums selected numbers and appends `Total = ... Count = ...` (`SumVis()`); `<A-o>` swaps between `.h` and `.c`/`.cpp`.

---

## Shell & Tmux (`dots/dot-zshrc`, `dots/dot-tmux.conf`)

- **Zsh Helpers (`dot-zshrc`)**:
  - `randpw [len]`: Generates a random alphanumeric password (default 16 chars).
  - `journal`: Opens yesterday's journal markdown file (`journal_YYYY-MM-DD.md`).
- **Tmux Keybindings (`dot-tmux.conf`)**:
  - Prefix is remapped to **`Ctrl-a`**.
  - `Prefix |` / `Prefix -`: Split pane horizontally / vertically.
  - `Prefix h/j/k/l` & `Prefix H/J/K/L`: Navigate and resize panes.
  - `Prefix Up` / `Prefix Down`: Temporarily maximize current pane to a new window / Restore pane back.
  - `Prefix P`: Toggle piping pane output to `~/#W.log`.
  - `Prefix r`: Reload `~/.tmux.conf`.

---

## Bin

Utilities in `bin/` — add to PATH, e.g. `export PATH="$HOME/my/notebook/bin:$PATH"`.

| Script | Purpose |
|--------|---------|
| `timer.py` | Pomodoro-style timer |
| `csv2json.py` | CSV → JSON |
| `ldap2csv.py` | LDAP → CSV |
| `http_dump.py` | HTTP traffic dump |
| `ajp_dump.py` | AJP protocol dump |
| `python-proxy.py` | Python HTTP proxy |
| `img_clip_capture.py` | Screenshot/clip capture |
| `decrypt-pdf.sh` | PDF decryption |
| `ssl_decrypt.sh` | SSL decrypt helper |
| `uml_text2svg.sh` | UML text → SVG |
| `vimwiki-customwiki-markdown-converter.sh` | Vimwiki → Markdown |
| `ediff3merge.sh` | Git merge driver |
| `photo.sh`, `photo-frame.sh` | Photo utilities |
| `docker-registry.sh` | Docker registry helper |

---

## Emacs

Emacs config in `emacs/` — Spacemacs, CEDET, language-specific configs (Haskell, Clojure, Scala, Go, etc.), ERC, BBDB, AUCTeX.

---

## Snippets & Documentation

- **vim-neosnippets/**: `cpp.snippets`, `java.snippets` (LuaSnip SnipMate format)
- **docs/**:
  - [Java Development Guide](docs/java_guide.md): On-demand Java workflow, build/run keymaps, boilerplate generation, and snippet index
  - [Neovim Org Mode Cheatsheet](docs/nvim_org_cheatsheet.md)
  - [Org GTD Workflow Guide](docs/org_gtd_workflow_guide.md)

---

## Requirements

- **Neovim**: Neovim 0.9+ (0.10+ for `vim.system()` in agent-bridge)
- **LSP**: clangd, lua_ls, pyright, etc. (installed via Mason)
- **Formatters**: stylua, black, isort, clang-format, prettier
- **zsh**: oh-my-zsh, conda (optional)

---

## License

Personal configuration — use and adapt as needed.
