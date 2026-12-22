-- Good default utilities: reload, console, lock, caffeine, clipboard history, cheatsheet

local M = {}

local caffeineMenu = nil
local clipboardHistory = {}
local lastChangeCount = hs.pasteboard.changeCount()
local clipboardTimer = nil

local function updateCaffeineDisplay()
  if not caffeineMenu then return end
  local awake = hs.caffeinate.get("displayIdle")
  caffeineMenu:setTitle(awake and "☕" or "zz")
  caffeineMenu:setTooltip(awake and "Caffeine: ON (staying awake)" or "Caffeine: OFF")
end

local function toggleCaffeine()
  local current = hs.caffeinate.get("displayIdle")
  hs.caffeinate.set("displayIdle", not current, true)
  hs.caffeinate.set("systemIdle", not current, true)
  updateCaffeineDisplay()
  hs.alert.show(not current and "Caffeine ON" or "Caffeine OFF", 1.0)
end

local function recordClipboard()
  local count = hs.pasteboard.changeCount()
  if count == lastChangeCount then return end
  lastChangeCount = count

  local text = hs.pasteboard.getContents()
  if not text or text == "" then return end

  for i, item in ipairs(clipboardHistory) do
    if item == text then
      table.remove(clipboardHistory, i)
      break
    end
  end
  table.insert(clipboardHistory, 1, text)
end

local function showClipboardChooser()
  local choices = {}
  for idx, text in ipairs(clipboardHistory) do
    local singleLine = text:gsub("[\r\n]+", " ↵ ")
    if #singleLine > 90 then
      singleLine = singleLine:sub(1, 87) .. "..."
    end
    table.insert(choices, {
      text = singleLine,
      subText = string.format("#%d • %d chars", idx, #text),
      fullText = text,
    })
  end

  local chooser = hs.chooser.new(function(choice)
    if not choice then return end
    hs.pasteboard.setContents(choice.fullText)
    lastChangeCount = hs.pasteboard.changeCount()
    hs.eventtap.keyStroke({ "cmd" }, "v")
  end)
  chooser:placeholderText("Search clipboard history...")
  chooser:choices(choices)
  chooser:show()
end

local function showCheatsheet(config)
  local hyperStr = "Ctrl+Opt"
  local choices = {
    { text = "Ctrl + `  /  " .. hyperStr .. " + Space", subText = "Toggle 4-line sliding top drawer (qalc)" },
    { text = hyperStr .. " + N  /  Ctrl+Shift+`",      subText = "Toggle 4-line sliding nvim scratch pad" },
    { text = hyperStr .. " + Return",                  subText = "Toggle 4-line sliding scratch terminal" },
    { text = hyperStr .. " + " .. config.defaults.reloadKey:upper(),     subText = "Reload Hammerspoon config" },
    { text = hyperStr .. " + " .. config.defaults.consoleKey,             subText = "Toggle Hammerspoon Console" },
    { text = hyperStr .. " + " .. config.defaults.caffeineKey:upper(),   subText = "Toggle Caffeine (prevent sleep)" },
    { text = hyperStr .. " + " .. config.defaults.clipboardKey:upper(),  subText = "Clipboard History" },
    { text = hyperStr .. " + " .. config.defaults.lockKey:upper(),       subText = "Lock Screen" },
    { text = hyperStr .. " + " .. config.defaults.cheatsheetKey,         subText = "Show this Cheatsheet" },
  }

  for _, entry in ipairs(config.apps) do
    table.insert(choices, {
      text = hyperStr .. " + " .. entry.key:upper(),
      subText = "Toggle / Focus " .. (entry.label or entry.app),
    })
  end

  local chooser = hs.chooser.new(function() end)
  chooser:placeholderText("Hammerspoon Shortcuts")
  chooser:choices(choices)
  chooser:show()
end

function M.init(config)
  local hyper = config.hyper
  local d = config.defaults

  hs.hotkey.bind(hyper, d.reloadKey, function()
    hs.reload()
  end)

  hs.hotkey.bind(hyper, d.consoleKey, function()
    hs.toggleConsole()
  end)

  hs.hotkey.bind(hyper, d.lockKey, function()
    hs.caffeinate.lockScreen()
  end)

  -- Caffeine menubar + hotkey
  caffeineMenu = hs.menubar.new()
  if caffeineMenu then
    caffeineMenu:setClickCallback(toggleCaffeine)
    updateCaffeineDisplay()
  end
  hs.hotkey.bind(hyper, d.caffeineKey, toggleCaffeine)

  -- Clipboard history watcher
  local maxItems = d.clipboardMax or 40
  clipboardTimer = hs.timer.doEvery(0.75, function()
    recordClipboard()
    while #clipboardHistory > maxItems do
      table.remove(clipboardHistory)
    end
  end)
  hs.hotkey.bind(hyper, d.clipboardKey, showClipboardChooser)

  -- Cheatsheet
  hs.hotkey.bind(hyper, d.cheatsheetKey, function()
    showCheatsheet(config)
  end)
end

return M
