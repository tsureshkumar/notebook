-- Centralized Hammerspoon configuration

local M = {}

-- Super / Hyper key: Ctrl + Option (avoids AeroSpace alt-* and macOS cmd-* bindings)
M.hyper = { "ctrl", "alt" }

-- Most-used apps (Hyper + key toggles launch/focus/hide)
M.apps = {
  { key = "t", app = "Ghostty",       label = "Terminal (Ghostty)" },
  { key = "b", app = "Google Chrome", label = "Browser (Chrome)" },
  { key = "e", app = "Cursor",        label = "Editor (Cursor)" },
  { key = "a", app = "Antigravity",   label = "AI IDE (Antigravity)" },
  { key = "f", app = "Finder",        label = "Finder" },
  { key = "o", app = "Obsidian",      label = "Notes (Obsidian)" },
  { key = "s", app = "Slack",         label = "Slack" },
  { key = "m", app = "cmux",          label = "cmux" },
  { key = "p", app = "Spotify",       label = "Spotify" },
  { key = "z", app = "Zed",           label = "Zed" },
}

-- Default utility shortcuts (all bound with M.hyper)
M.defaults = {
  reloadKey     = "r",
  consoleKey    = "`",
  lockKey       = "l",
  caffeineKey   = "k",
  clipboardKey  = "v",
  cheatsheetKey = "/",
  clipboardMax  = 40,
}

-- Sliding 4-line top drawer configuration
M.drawer = {
  -- Primary toggle: Ctrl + ` (Quake-style); secondary: Hyper + Space
  hotkeys = {
    { mods = { "ctrl" }, key = "`" },
    { mods = M.hyper,    key = "space" },
  },
  widthRatio     = 0.56,
  minWidth       = 640,
  maxWidth       = 920,
  lines          = 4,
  animDuration   = 0.14,
  qalcPath       = "/opt/homebrew/bin/qalc",
  kittyPath      = "/opt/homebrew/bin/kitty",
  nvimPath       = "/opt/homebrew/bin/nvim",
  scratchpadFile = hs.configdir .. "/scratchpad.md",
  scratchHotkeys = {
    { mods = M.hyper,             key = "n" },
    { mods = { "ctrl", "shift" }, key = "`" },
  },
  termHotkeys = {
    { mods = M.hyper, key = "return" },
  },
  -- Predefined drawer apps (order matches Cmd+1, Cmd+2, Cmd+3, ...)
  apps = {
    { id = "calculator", title = "qalc",           subtitle = "Calculator" },
    { id = "scratchpad", title = "scratch (nvim)", subtitle = "Nvim Scratch Pad" },
    { id = "terminal",   title = "term",           subtitle = "Scratch Terminal" },
  },
}

return M
