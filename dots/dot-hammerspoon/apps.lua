-- Most-used application launcher / toggler

local M = {}

local function toggleApp(appName)
  local front = hs.application.frontmostApplication()
  if front and front:name() == appName then
    front:hide()
    return
  end

  local ok = hs.application.launchOrFocus(appName)
  if not ok then
    hs.alert.show("App not found: " .. appName, 1.5)
  end
end

function M.init(config)
  local hyper = config.hyper
  for _, entry in ipairs(config.apps) do
    hs.hotkey.bind(hyper, entry.key, function()
      toggleApp(entry.app)
    end)
  end
end

return M
