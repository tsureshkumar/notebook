-- Sliding 4-line top kitty windows: nvim scratch pad & scratch terminal

local M = {}

local activeConfig = nil
local windows = {}

local function computeGeometry()
  local screen = hs.screen.mainScreen()
  local sf = screen:frame()
  local d = activeConfig.drawer
  local width = math.floor(sf.w * (d.widthRatio or 0.56))
  width = math.max(d.minWidth or 640, math.min(d.maxWidth or 920, width))

  -- 4 lines of monospace text + padding
  local height = 116
  local x = math.floor(sf.x + (sf.w - width) / 2)
  local yTarget = sf.y
  local yHidden = sf.y - height - 4

  return {
    x = x,
    yTarget = yTarget,
    yHidden = yHidden,
    w = width,
    h = height,
  }
end

local function findWindow(title)
  local app = hs.application.get("kitty")
  if not app then return nil end
  for _, win in ipairs(app:allWindows()) do
    if win:title() == title then
      return win, app
    end
  end
  return nil
end

local function stopAnim(state)
  if state.animTimer then
    state.animTimer:stop()
    state.animTimer = nil
  end
  state.isAnimating = false
end

local function animateWindowY(state, win, fromY, toY, geom, onDone)
  stopAnim(state)
  state.isAnimating = true
  local duration = activeConfig.drawer.animDuration or 0.14
  local startTime = hs.timer.secondsSinceEpoch()

  state.animTimer = hs.timer.doEvery(1 / 60, function()
    local elapsed = hs.timer.secondsSinceEpoch() - startTime
    local t = math.min(1, elapsed / duration)
    local eased = 1 - math.pow(1 - t, 3)
    local curY = math.floor(fromY + (toY - fromY) * eased)

    if win and win:isVisible() then
      win:setFrame({ x = geom.x, y = curY, w = geom.w, h = geom.h }, 0)
    end

    if t >= 1 then
      stopAnim(state)
      if onDone then onDone() end
    end
  end)
end

local function slideIn(state, win, app)
  local geom = computeGeometry()
  if app:isHidden() then
    app:unhide()
  end
  win:setFrame({ x = geom.x, y = geom.yHidden, w = geom.w, h = geom.h }, 0)
  win:focus()
  animateWindowY(state, win, geom.yHidden, geom.yTarget, geom, function()
    if win then win:focus() end
  end)
end

local function launchWindow(state)
  if state.launchInProgress then return end
  state.launchInProgress = true

  local d = activeConfig.drawer
  local kittyPath = d.kittyPath or "/opt/homebrew/bin/kitty"
  local args = {
    "--single-instance=no",
    "--title", state.title,
    "-o", "hide_window_decorations=titlebar-only",
    "-o", "confirm_os_window_close=0",
    "-o", "remember_window_size=no",
    "-o", "background_opacity=0.96",
    "-o", "window_padding_width=6",
  }
  for _, extra in ipairs(state.buildArgs(d)) do
    table.insert(args, extra)
  end

  hs.task.new(kittyPath, function()
    state.launchInProgress = false
  end, args):start()

  local attempts = 0
  local waitTimer
  waitTimer = hs.timer.doEvery(0.05, function()
    attempts = attempts + 1
    local win, app = findWindow(state.title)
    if win then
      waitTimer:stop()
      state.launchInProgress = false
      slideIn(state, win, app)
    elseif attempts >= 40 then
      waitTimer:stop()
      state.launchInProgress = false
      hs.alert.show("Could not open " .. state.label, 1.5)
    end
  end)
end

function M.show(id)
  local state = windows[id or "nvim"]
  if not state or state.isAnimating then return end

  local win, app = findWindow(state.title)
  state.prevWindow = hs.window.focusedWindow()

  if win then
    slideIn(state, win, app)
  else
    launchWindow(state)
  end
end

function M.hide(id)
  local state = windows[id or "nvim"]
  if not state or state.isAnimating then return end

  local win, app = findWindow(state.title)
  if not win or app:isHidden() then return end

  local geom = computeGeometry()
  animateWindowY(state, win, geom.yTarget, geom.yHidden, geom, function()
    app:hide()
    if state.prevWindow and state.prevWindow:isStandard() then
      state.prevWindow:focus()
    end
    state.prevWindow = nil
  end)
end

function M.toggle(id)
  local state = windows[id or "nvim"]
  if not state or state.isAnimating then return end

  local win, app = findWindow(state.title)
  if win and not app:isHidden() and hs.window.focusedWindow() == win then
    M.hide(id)
  else
    M.show(id)
  end
end

function M.init(config)
  activeConfig = config

  windows.nvim = {
    title = "hs-scratch",
    label = "nvim scratch pad",
    isAnimating = false,
    launchInProgress = false,
    buildArgs = function(d)
      local nvimPath = d.nvimPath or "/opt/homebrew/bin/nvim"
      local scratchFile = d.scratchpadFile or (hs.configdir .. "/scratchpad.md")
      return {
        nvimPath,
        "-c", "set laststatus=0 noshowmode noruler nonumber norelativenumber signcolumn=no cmdheight=1",
        "-c", "autocmd FocusLost,BufLeave * silent! wall",
        scratchFile,
      }
    end,
  }

  windows.term = {
    title = "hs-term",
    label = "scratch terminal",
    isAnimating = false,
    launchInProgress = false,
    buildArgs = function()
      return {}
    end,
  }

  for _, hk in ipairs(config.drawer.scratchHotkeys or {}) do
    hs.hotkey.bind(hk.mods, hk.key, function() M.toggle("nvim") end)
  end
  for _, hk in ipairs(config.drawer.termHotkeys or {}) do
    hs.hotkey.bind(hk.mods, hk.key, function() M.toggle("term") end)
  end
end

return M
