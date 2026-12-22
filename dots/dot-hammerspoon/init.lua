-- Hammerspoon Configuration
-- Managed in ~/my/notebook/dots/dot-hammerspoon/

require("hs.ipc")

-- Keep animations snappy (drawer uses its own smooth slide timer)
hs.window.animationDuration = 0.1
hs.menuIcon(true)

local config = require("config")
local defaults = require("defaults")
local apps = require("apps")
local drawer = require("drawer")
local scratch = require("scratch")

defaults.init(config)
apps.init(config)
drawer.init(config)
scratch.init(config)

-- Auto-reload when Lua config files change (ignore scratchpad.txt)
local function reloadOnLuaChange(files)
  for _, file in ipairs(files) do
    if file:sub(-4) == ".lua" then
      hs.reload()
      return
    end
  end
end

_G.hsConfigWatcher = hs.pathwatcher.new(hs.configdir, reloadOnLuaChange):start()

hs.alert.show("Hammerspoon loaded", 1.2)
