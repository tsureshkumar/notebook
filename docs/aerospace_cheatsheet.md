# AeroSpace Cheatsheet (macOS Tiling Window Manager)

Config: `~/my/notebook/dots/dot-aerospace.toml` (symlinked to `~/.aerospace.toml`, `config-version = 2`)

Reload after edits: `aerospace reload-config` (or `⌥ ⇧ ;` then `Esc`)

> Modifier key legend: `⌥` = **Option** (`alt`), `⇧` = **Shift**

## 3-Monitor Workspace Pinning

| Monitor | Workspaces | Fallback (if unplugged) | Default Apps |
| --- | --- | --- | --- |
| `C27JG5x` (main, straight ahead) | `1`, `2`, `3`, `4` | `main` | `1`: Ghostty, `2`: Browsers |
| `LG ULTRAGEAR` (right) | `5`, `6`, `7` | `secondary`, `main` | — |
| `Built-in Retina Display` (far right) | `8`, `9` | `main` | — |

Floating by default: System Settings, Finder, Calculator, Activity Monitor, Preview.

## Windows & Focus

| Shortcut | Action |
| --- | --- |
| `⌥ H` / `J` / `K` / `L` | Focus window left / down / up / right |
| `⌥ ⇧ H` / `J` / `K` / `L` | Move window left / down / up / right |
| `⌥ F` | Maximize / restore window (`fullscreen`) |
| `⌥ ⇧ Space` | Toggle floating vs. tiling |

## Layouts & Resize

Default layout is **Accordion** (`accordion-padding = 24`).

| Shortcut | Action |
| --- | --- |
| `⌥ ,` | Accordion layout (toggle horizontal / vertical) |
| `⌥ /` | Tiles layout (toggle horizontal / vertical) |
| `⌥ -` / `⌥ =` | Shrink / grow focused window (`50px`) |
| `⌥ R` | Enter Resize mode (`H/J/K/L` resize, `B` balance sizes, `Enter`/`Esc` exit) |

## Workspaces & Monitors

| Shortcut | Action |
| --- | --- |
| `⌥ 1` … `9` | Switch to workspace `1`–`9` (auto-focuses its pinned monitor) |
| `⌥ ⇧ 1` … `9` | Move focused window to workspace `1`–`9` and follow |
| `⌥ Tab` | Toggle back to previous workspace |
| `⌥ ⇧ Tab` | Swap all windows between focused workspace and next monitor's visible workspace |

## Service Mode (`⌥ ⇧ ;`)

Press `⌥ ⇧ ;` first, then:

| Key | Action |
| --- | --- |
| `Esc` | Reload `aerospace.toml` and return to main mode |
| `R` | Flatten / reset workspace tree |
| `F` | Toggle floating / tiling |
| `Backspace` | Close all other windows in current workspace |
| `⌥ ⇧ H` / `J` / `K` / `L` | Join window into adjacent container |
